;;; financial-chart-3d-vol-surface.el --- Implied-volatility surfaces in 3D via graphics.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The vol-surface template (templates/financial/vol-surface.json) and
;; its 3D variant (templates3d/vol-surface.json, "fc3d/vol-surface"):
;; an option chain's implied volatility by strike and days to expiry.
;; In 2D a heatmap of the latest quote time; in 3D a heightfield,
;; strikes across, expiries in depth, IV up, that replays the session
;; quote time by quote time (graphics.el's `encoding.time', mode
;; "frame", the surface tweening between snapshots) while the camera
;; sways.  docs/3d-vol-surface.md has the data contract.
;;
;;   (financial-chart-3d-vol-surface-rows CHAIN)   ; snapshots -> rows
;;   (financial-chart-3d-vol-surface-open CHAIN :chain CONTRACTS :show t)
;;
;; The mark, registered with `graphics-eas-define-mark' when graphics.el
;; loads:
;;
;;   fc-vol-surface3d  the IV heightfield on the whole session's strike,
;;                     expiry and IV scales, solid and coloured low to
;;                     high with a light grid of smiles and term
;;                     structures on it (or a wire mesh), the
;;                     at-the-money term structure traced across it;
;;                     each sample's tooltip names its strike, expiry,
;;                     IV, moneyness and, given the chain (:chain), its
;;                     contracts
;;
;; financial-chart-3d.el loads this file; it needs nothing of graphics.el
;; to load, and its rows and 2D template need none at all.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'financial-chart)

(declare-function graphics-eas-define-mark "graphics-eas-marks" (mark function))
(declare-function graphics-eas--ramp "graphics-eas-marks" (stops v))
(declare-function eas-json-read-file "eas-core" (file))
(declare-function financial-chart-3d-open "financial-chart-3d" (name &rest args))
(declare-function financial-chart-3d--write-json "financial-chart-3d" (file object))
(declare-function financial-chart-3d--field "financial-chart-3d" (graphics channel default))
(declare-function financial-chart-3d--opt "financial-chart-3d" (graphics name &optional default))
(declare-function financial-chart-3d--value "financial-chart-3d" (row key))
(declare-function financial-chart-3d--categories "financial-chart-3d" (values))
(declare-function financial-chart-3d--domain "financial-chart-3d" (rows))
(declare-function financial-chart-3d--r3 "financial-chart-3d" (v))
(declare-function financial-chart-3d--axes "financial-chart-3d" (id x0 x1 y1 z0 z1 &optional color))
(declare-function financial-chart-3d-still "financial-chart-3d" (view &rest keys))
(declare-function financial-chart-3d--restyle "financial-chart-3d" (view options))
(declare-function financial-chart-3d--close "financial-chart-3d" (view))
(declare-function financial-chart-3d--cross "financial-chart-3d" (a b))
(declare-function financial-chart-3d--dot "financial-chart-3d" (a b))
(declare-function graphics-eas-sync "graphics-eas" (view))
(declare-function graphics-eas-show "graphics-eas" (view &optional cols rows window))
(declare-function graphics-eas-get "graphics-eas" (view))
(declare-function graphics-eas-params "graphics-eas" (view))
(declare-function graphics-eas-view-anim "graphics-eas" (view))
(declare-function graphics-eas-view-graphics "graphics-eas" (view))
(declare-function graphics-eas--anim-camera "graphics-eas" (anim camera))
(declare-function graphics-eas-camera "graphics-eas-marks" (graphics params &optional fit))
(declare-function eas-view-data "eas-view" (view))

;;; Rows from chain snapshots

;; (financial-chart-3d--vol-get :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil symbol string (list mixed))) mixed))
(defun financial-chart-3d--vol-get (object key)
  "OBJECT's value at KEY, nil for null or missing."
  (cl-check-type object (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type key (or null symbol string list))
  (let ((v (plist-get object key)))
    (unless (memq v '(:null :false)) v)))

;; (financial-chart-3d--vol-days :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-days (time expiry)
  "Calendar days from quote TIME to EXPIRY (ISO 8601 date strings), or nil."
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type expiry (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (when (and (stringp time) (stringp expiry)
             (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" time)
             (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" expiry))
    (let ((day (lambda (s) (time-to-days (encode-time (list 0 0 12
                                                           (string-to-number (substring s 8 10))
                                                           (string-to-number (substring s 5 7))
                                                           (string-to-number (substring s 0 4))
                                                           nil -1 t))))))
      (- (funcall day expiry) (funcall day time)))))

;; (financial-chart-3d--vol-snapshots :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-snapshots (chain)
  "CHAIN's snapshots as a list.
CHAIN is a plist with :snapshots, or a vector or list of snapshots."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (append (if (keywordp (car-safe chain)) (plist-get chain :snapshots) chain) nil))

;; (financial-chart-3d--vol-iv-surface-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-iv-surface-p (object)
  "Non-nil if OBJECT is one `opt.iv_surface' result: a plist with :iv."
  (cl-check-type object (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (keywordp (car-safe object)) (plist-member object :iv) (plist-member object :strikes)))

;; (financial-chart-3d--vol-series-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-series-p (chain)
  "Non-nil if CHAIN is a sequence of {time, surface} pairs."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (sequencep chain) (not (stringp chain)) (not (keywordp (car-safe chain)))
       (> (length chain) 0)
       (let ((first (elt chain 0))) (and (keywordp (car-safe first)) (plist-member first :surface)))))

;; (financial-chart-3d--vol-now :: (function () mixed))
(defun financial-chart-3d--vol-now ()
  "The local time now, ISO 8601 to the second."
  (format-time-string "%Y-%m-%dT%H:%M:%S"))

;; (financial-chart-3d--vol-surface-snapshot :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number)) mixed))
(defun financial-chart-3d--vol-surface-snapshot (surface time index)
  "SURFACE, one `opt.iv_surface' result, as a chain snapshot at TIME.
SURFACE is {underlying_price?, strikes, moneyness?, days_to_expiry,
iv: [[IV per strike] per expiry]} with null for a missing IV.  The spot
is `underlying_price', else the mean of strike / moneyness.  INDEX
names the snapshot in errors."
  (cl-check-type surface (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type index (or null number))
  (let* ((strikes (append (financial-chart-3d--vol-get surface :strikes) nil))
         (moneyness (append (financial-chart-3d--vol-get surface :moneyness) nil))
         (dtes (append (financial-chart-3d--vol-get surface :days_to_expiry) nil))
         (grid (append (financial-chart-3d--vol-get surface :iv) nil))
         (spot (or (financial-chart-3d--vol-get surface :underlying_price)
                   (let ((spots (cl-loop for k in strikes for m in moneyness
                                         when (and (numberp k) (numberp m) (> m 0)) collect (/ k (float m)))))
                     (and spots (/ (apply (1value #'+) spots) (length spots)))))))
    (1value (unless (and strikes (seq-every-p #'numberp strikes))
      (financial-chart--invalid index "strikes" "missing_strike" "the surface needs numeric strikes")))
    (1value (unless (and dtes (seq-every-p #'numberp dtes))
      (financial-chart--invalid index "days_to_expiry" "missing_dte" "the surface needs numeric days_to_expiry")))
    (1value (unless (numberp spot)
      (financial-chart--invalid index "underlying_price" "missing_spot"
                                "the surface needs underlying_price, or moneyness beside its strikes")))
    (1value (unless (and (= (length grid) (length dtes))
                 (seq-every-p (lambda (row) (and (sequencep row) (= (length row) (length strikes)))) grid))
      (financial-chart--invalid index "iv" "bad_shape" "iv must be %d expiries of %d strikes"
                                (length dtes) (length strikes))))
    (list :time time :spot spot
          :chain (vconcat (cl-loop for dte in dtes for row in grid
                                   nconc (cl-loop for k in strikes for iv across (vconcat row)
                                                  collect (list :strike k :dte dte :iv iv)))))))

;; (financial-chart-3d--vol-normalize :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-normalize (chain time)
  "CHAIN's snapshots as a list, whatever shape CHAIN has.
CHAIN is chain snapshots (see `financial-chart-3d-vol-surface-rows'),
one `opt.iv_surface' result (at TIME, or its own `time', or now), or a
sequence of {time, surface} pairs."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond
   ((financial-chart-3d--vol-iv-surface-p chain)
    (list (financial-chart-3d--vol-surface-snapshot
           chain (or time (financial-chart-3d--vol-get chain :time) (financial-chart-3d--vol-now)) 0)))
   ((financial-chart-3d--vol-series-p chain)
    (cl-loop for pair in (append chain nil) for i from 0
             for at = (financial-chart-3d--vol-get pair :time)
             for surface = (financial-chart-3d--vol-get pair :surface)
             do (unless (stringp at)
                  (financial-chart--invalid i "time" "missing_time" "each pair needs a time (an ISO 8601 string)"))
             (unless (financial-chart-3d--vol-iv-surface-p surface)
               (financial-chart--invalid i "surface" "missing_surface" "each pair needs an opt.iv_surface surface"))
             collect (financial-chart-3d--vol-surface-snapshot surface at i)))
   (t (financial-chart-3d--vol-snapshots chain))))

;; (financial-chart-3d-vol-surface-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest mixed) mixed))
(cl-defun financial-chart-3d-vol-surface-rows (chain &key time contracts)
  "Rows {time, spot, strike, dte, expiry, iv} of option CHAIN, a vector.
CHAIN is any of:

- {snapshots: [{time, spot, chain: [{strike, expiry, dte, iv}
  ...]} ...]} (as the fixture test/fixtures/3d/vol-surface/spy-chain.json
  holds it), or just its snapshots.  A snapshot's quotes may be under
  `chain' or `quotes'; a quote without `dte' gets the calendar days from
  the snapshot's time to its `expiry'.
- One result of `invest metric run opt.iv_surface', verbatim:
  {underlying_price?, strikes, moneyness, days_to_expiry, iv: [[IV per
  strike] per expiry]}, one snapshot at TIME (default its own `time',
  else now).  Without `underlying_price' the spot is strike / moneyness.
- A sequence of {time, surface} pairs, SURFACE such a result: the
  snapshots of a replay.

Quotes without an IV (null) are left out: a chain's far strikes often
have none.  IV is a fraction (0.18 is 18%).  Rows are by quote time,
then days to expiry, then strike.  Signals `financial-chart-invalid-data'
naming the snapshot and field of the first malformed one.

CONTRACTS, optional, are the option contracts behind the quotes (see
`financial-chart-3d-vol-surface-contracts'): each row then carries
`contracts', a line per contract at its strike and expiry (call, then
put), and its `expiry' date if it had none."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type contracts (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rows nil))
    (cl-loop
     for snap in (financial-chart-3d--vol-normalize chain time) for i from 0 do
     (let ((time (financial-chart-3d--vol-get snap :time))
           (spot (financial-chart-3d--vol-get snap :spot))
           (quotes (or (financial-chart-3d--vol-get snap :chain) (financial-chart-3d--vol-get snap :quotes))))
       (unless (stringp time)
         (financial-chart--invalid i "time" "missing_time" "snapshot needs a quote time (an ISO 8601 string)"))
       (unless (numberp spot)
         (financial-chart--invalid i "spot" "missing_spot" "snapshot needs the underlying's spot price"))
       (seq-doseq (q (or quotes []))
         (let* ((strike (financial-chart-3d--vol-get q :strike))
                (expiry (financial-chart-3d--vol-get q :expiry))
                (dte (or (financial-chart-3d--vol-get q :dte) (financial-chart-3d--vol-days time expiry)))
                (iv (financial-chart-3d--vol-get q :iv)))
           (unless (numberp strike)
             (financial-chart--invalid i "strike" "missing_strike" "every quote needs a numeric strike"))
           (unless (numberp dte)
             (financial-chart--invalid i "dte" "missing_dte" "every quote needs dte or an ISO 8601 expiry date"))
           (when (numberp iv)
             (unless (> iv 0)
               (financial-chart--invalid i "iv" "bad_iv" "IV must be positive, got %S" iv))
             (push (list :time time :spot spot :strike strike :dte dte
                         :expiry (or expiry :null) :iv iv)
                   rows))))))
    (unless rows
      (financial-chart--invalid nil "snapshots" "empty_chain" "the chain has no quotes with an IV"))
    (when contracts
      (setq rows (financial-chart-3d-vol-surface-attach rows contracts)))
    (vconcat (sort (nreverse rows)
                   (lambda (a b)
                     (let ((ta (plist-get a :time)) (tb (plist-get b :time)))
                       (cond ((not (equal ta tb)) (string< ta tb))
                             ((/= (plist-get a :dte) (plist-get b :dte)) (< (plist-get a :dte) (plist-get b :dte)))
                             (t (< (plist-get a :strike) (plist-get b :strike))))))))))

;;; Contracts behind the quotes

;; (financial-chart-3d--vol-pairs :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-pairs (object)
  "OBJECT's entries as (KEY . VALUE), KEY a string.
OBJECT is a plist with keyword keys (as eas parses JSON), an alist or a
hash table."
  (cl-check-type object (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond ((hash-table-p object)
         (let (pairs)
           (maphash (lambda (k v) (push (cons (format "%s" k) v) pairs)) object)
           (nreverse pairs)))
        ((keywordp (car-safe object))
         (cl-loop for (k v) on object by #'cddr collect (cons (substring (symbol-name k) 1) v)))
        ((consp (car-safe object))
         (mapcar (lambda (p) (cons (format "%s" (car p)) (cdr p))) object))))

;; (financial-chart-3d--vol-field :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-field (contract &rest keys)
  "CONTRACT's value at the first of KEYS it has, nil for null or missing.
CONTRACT is a plist, an alist or a hash table; KEYS are keywords."
  (cl-check-type contract (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type keys (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop for k in keys
           for v = (cond ((hash-table-p contract)
                          (or (gethash k contract) (gethash (substring (symbol-name k) 1) contract)))
                         ((keywordp (car-safe contract)) (plist-get contract k))
                         (t (cdr (or (assq (intern (substring (symbol-name k) 1)) contract)
                                     (assoc (substring (symbol-name k) 1) contract)))))
           unless (or (null v) (memq v '(:null :false))) return v))

;; (financial-chart-3d--vol-number :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-number (v)
  "V as a number: a number, or a string that reads as one; else nil."
  (cl-check-type v (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond ((numberp v) v)
        ((and (stringp v) (string-match-p "\\`[-+]?[0-9.]+\\(?:[eE][-+]?[0-9]+\\)?\\'" v))
         (string-to-number v))))

;; (financial-chart-3d--vol-map-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-map-p (object)
  "Non-nil if OBJECT is a raw Schwab chain.
It has callExpDateMap or putExpDateMap."
  (cl-check-type object (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (or (hash-table-p object) (consp object))
       (not (keywordp (car-safe (car-safe object))))
       (or (financial-chart-3d--vol-field object :callExpDateMap)
           (financial-chart-3d--vol-field object :putExpDateMap))))

;; (financial-chart-3d--vol-map-contracts :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-map-contracts (chain)
  "The contracts of CHAIN's callExpDateMap and putExpDateMap, as a list.
Each map is {\"EXPIRY:DTE\": {\"STRIKE\": [contract ...]}}; a contract
missing putCall, strike, expiry or days to expiry takes them from where
it sits in the map."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop
   for (key . side) in '((:callExpDateMap . "CALL") (:putExpDateMap . "PUT"))
   nconc (cl-loop
          for (expiry-key . strikes) in (financial-chart-3d--vol-pairs (financial-chart-3d--vol-field chain key))
          for parts = (split-string expiry-key ":")
          nconc (cl-loop
                 for (strike-key . contracts) in (financial-chart-3d--vol-pairs strikes)
                 nconc (cl-loop
                        for c in (append contracts nil)
                        collect (append (list :putCall (or (financial-chart-3d--vol-field c :putCall) side)
                                              :strike (or (financial-chart-3d--vol-number
                                                           (financial-chart-3d--vol-field c :strikePrice :strike))
                                                          (financial-chart-3d--vol-number strike-key))
                                              :expirationDate (or (financial-chart-3d--vol-field c :expirationDate)
                                                                  (car parts))
                                              :daysToExpiration (or (financial-chart-3d--vol-field c :daysToExpiration)
                                                                    (financial-chart-3d--vol-number (cadr parts))))
                                        (if (keywordp (car-safe c)) c
                                          (cl-loop for (k . v) in (financial-chart-3d--vol-pairs c)
                                                   nconc (list (intern (concat ":" k)) v)))))))))

;; (financial-chart-3d-vol-surface-contracts :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-vol-surface-contracts (chain)
  "CHAIN's option contracts, a list of plists, each checked.
CHAIN is a list or vector of contracts, or a raw Schwab chain (its
callExpDateMap and putExpDateMap, see `financial-chart-3d--vol-map-contracts').
A contract has Schwab's fields: symbol, putCall (CALL or PUT), strike
(or strikePrice), daysToExpiration and/or expirationDate, bid, ask,
mark, last, volatility (IV in percent, as Schwab gives it; a value
under 3 is taken as a fraction), delta, gamma, theta, vega, openInterest
and totalVolume; the first five identify it, the rest are shown when
present.  Each comes back as (:symbol :side :strike :dte :expiry
:bid :ask :mark :last :iv :delta :gamma :theta :vega :oi :volume), :side
\"CALL\" or \"PUT\", :expiry a YYYY-MM-DD date or nil, :iv a fraction or
nil.  Signals `financial-chart-invalid-data' (code bad_chain or
bad_contract, naming the contract and field) for a malformed one."
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((contracts (cond ((financial-chart-3d--vol-map-p chain) (financial-chart-3d--vol-map-contracts chain))
                         ((and (sequencep chain) (not (stringp chain)) (not (keywordp (car-safe chain))))
                          (append chain nil))
                         (t (financial-chart--invalid nil "chain" "bad_chain"
                                                      "the chain must be a list of contracts or a Schwab chain with callExpDateMap/putExpDateMap")))))
    (cl-loop
     for c in contracts for i from 0
     collect
     (let* ((get (lambda (&rest keys) (apply #'financial-chart-3d--vol-field c keys)))
            (num (lambda (&rest keys) (financial-chart-3d--vol-number (apply get keys))))
            (side (upcase (format "%s" (or (funcall get :putCall :put_call) ""))))
            (strike (funcall num :strike :strikePrice))
            (date (funcall get :expirationDate :expiry))
            (expiry (and (stringp date) (string-match "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" date)
                         (match-string 0 date)))
            (dte (funcall num :daysToExpiration :dte))
            (iv (let ((v (funcall num :volatility :iv)))
                  ;; Schwab sends -999 or NaN for no IV.
                  (and v (> v 0) (if (< v 3) v (/ v 100.0))))))
       (unless (member side '("CALL" "PUT"))
         (financial-chart--invalid i "putCall" "bad_contract" "putCall must be CALL or PUT, got %S"
                                   (funcall get :putCall :put_call)))
       (unless strike
         (financial-chart--invalid i "strike" "bad_contract" "every contract needs a numeric strike"))
       (unless (or dte expiry)
         (financial-chart--invalid i "daysToExpiration" "bad_contract"
                                   "every contract needs daysToExpiration or an expirationDate"))
       (list :symbol (funcall get :symbol) :side side :strike strike
             :dte (and dte (round dte)) :expiry expiry
             :bid (funcall num :bid) :ask (funcall num :ask) :mark (funcall num :mark)
             :last (funcall num :last) :iv iv
             :delta (funcall num :delta) :gamma (funcall num :gamma)
             :theta (funcall num :theta) :vega (funcall num :vega)
             :oi (funcall num :openInterest) :volume (funcall num :totalVolume))))))

;; (financial-chart-3d--vol-num :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-num (v)
  "Number V as text: an integer without decimals, else as short as reads."
  (cl-check-type v (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if (or (integerp v) (and (= v (ffloor v)) (< (abs v) 1e15))) (format "%d" (truncate v)) (format "%g" v)))

;; (financial-chart-3d--vol-contract-line :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-contract-line (contract)
  "One tooltip line for CONTRACT.
CONTRACT is a plist of `financial-chart-3d-vol-surface-contracts'."
  (cl-check-type contract (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((g (lambda (k) (plist-get contract k)))
        (price (lambda (v) (if v (format "%.2f" v) "-"))))
    (string-join
     (delq nil
           (list (format "%s %s" (funcall g :side) (or (funcall g :symbol) ""))
                 (format "bid %s ask %s mark %s" (funcall price (funcall g :bid))
                         (funcall price (funcall g :ask)) (funcall price (funcall g :mark)))
                 (and (funcall g :iv) (format "IV %.1f%%" (* 100 (funcall g :iv))))
                 (and (funcall g :delta) (format "Δ %.2f" (funcall g :delta)))
                 (and (funcall g :oi) (format "OI %s" (financial-chart-3d--vol-num (funcall g :oi))))
                 (and (funcall g :volume) (format "vol %s" (financial-chart-3d--vol-num (funcall g :volume))))))
     "  ")))

;; (financial-chart-3d--vol-date-plus :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-date-plus (time days)
  "The date DAYS after quote TIME (ISO 8601), as YYYY-MM-DD.
Nil if TIME is not a date."
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type days (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (when (and (stringp time) (numberp days)
             (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" time))
    (format-time-string "%Y-%m-%d"
                        (encode-time (list 0 0 12 (+ (string-to-number (substring time 8 10)) (round days))
                                           (string-to-number (substring time 5 7))
                                           (string-to-number (substring time 0 4))
                                           nil -1 t))
                        t)))

;; (financial-chart-3d-vol-surface-attach :: (function ((or nil number (list mixed) (vector mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-vol-surface-attach (rows chain)
  "ROWS (a list of vol-surface rows) with the contracts of CHAIN attached.
CHAIN is what `financial-chart-3d-vol-surface-contracts' takes.  A
row's contracts are those at its strike and expiry, matched by days to
expiry, else by expiry date (the row's, or its quote time plus its
days to expiry): `contracts' holds a line per contract, call first; a
row without an `expiry' takes the contracts'.  Rows no contract
matches are unchanged.  Returns new rows, as a list."
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((by-dte (make-hash-table :test #'equal))
        (by-date (make-hash-table :test #'equal)))
    (dolist (c (financial-chart-3d-vol-surface-contracts chain))
      (let ((k (float (plist-get c :strike))))
        (when (plist-get c :dte) (push c (gethash (list k (plist-get c :dte)) by-dte)))
        (when (plist-get c :expiry) (push c (gethash (list k (plist-get c :expiry)) by-date)))))
    (mapcar
     (lambda (row)
       (let* ((k (float (plist-get row :strike)))
              (dte (plist-get row :dte))
              (expiry (financial-chart-3d--vol-get row :expiry))
              (date (or expiry (financial-chart-3d--vol-date-plus (plist-get row :time) dte)))
              (found (or (gethash (list k (round dte)) by-dte)
                         (and date (gethash (list k date) by-date))))
              (found (sort (copy-sequence found)
                           (lambda (a b) (string< (plist-get a :side) (plist-get b :side))))))
         (if (not found) row
           (let ((row (copy-sequence row)))
             (unless expiry
               (when-let* ((d (seq-some (lambda (c) (plist-get c :expiry)) found)))
                 (setq row (plist-put row :expiry d))))
             (plist-put row :contracts
                        (mapconcat #'financial-chart-3d--vol-contract-line found "\n"))))))
     rows)))

;;; The mark

;; (financial-chart-3d-vol-surface-low-color :: mixed)
(defconst financial-chart-3d-vol-surface-low-color "#3b528b"
  "Colour of the surface's lowest IV (viridis' blue).")

;; (financial-chart-3d-vol-surface-mid-color :: mixed)
(defconst financial-chart-3d-vol-surface-mid-color "#21918c"
  "Colour of the wire mesh's middle IV (viridis' teal).")

;; (financial-chart-3d-vol-surface-high-color :: mixed)
(defconst financial-chart-3d-vol-surface-high-color "#fde725"
  "Colour of the surface's highest IV (viridis' yellow).")

;; (financial-chart-3d-vol-surface-grid-color :: mixed)
(defconst financial-chart-3d-vol-surface-grid-color "#c4ccd4"
  "Colour of the smiles and term structures drawn on the solid surface.")

;; (financial-chart-3d--vol-gaps :: (function ((or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-3d--vol-gaps (values)
  "Where each gap of VALUES (a vector, nil where missing) is filled from.
A vector: nil at a known value; (BEFORE . AFTER), the known indices on
either side, at a gap between two; (K . K) at an end, K the nearest
known index.  All nil when nothing is known."
  (cl-check-type values (or null list vector hash-table record))
  (let* ((n (length values))
         (before (make-vector n nil)) (after (make-vector n nil)) (out (make-vector n nil)) k)
    (dotimes (i n) (if (aref values i) (setq k i) (aset before i k)))
    (setq k nil)
    (cl-loop for i downfrom (1- n) to 0 do (if (aref values i) (setq k i) (aset after i k)))
    (dotimes (i n)
      (let ((b (aref before i)) (a (aref after i)))
        (when (and (null (aref values i)) (or a b))
          (aset out i (cons (or b a) (or a b))))))
    out))

;; (financial-chart-3d--vol-fill :: (function ((or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-fill (values &optional gaps)
  "VALUES (a vector, nil where missing) with the gaps filled.
Each gap is linear between its neighbours, or the nearest value at an
end; all missing stays all nil.  GAPS is `financial-chart-3d--vol-gaps'
of VALUES, if known."
  (cl-check-type values (or null list vector hash-table record))
  (cl-check-type gaps (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((gaps (or gaps (financial-chart-3d--vol-gaps values)))
        (out (copy-sequence values)))
    (dotimes (i (length values))
      (when-let* ((g (aref gaps i)))
        (let ((b (car g)) (a (cdr g)))
          (aset out i (if (= a b) (aref values b)
                        (+ (aref values b) (* (/ (- i b) (float (- a b)))
                                              (- (aref values a) (aref values b)))))))))
    out))

;; (financial-chart-3d-vol-surface-max-strikes :: mixed)
(defconst financial-chart-3d-vol-surface-max-strikes 41
  "Most strikes the wire mesh draws (option `max_strikes').")

;; (financial-chart-3d--vol-columns :: (function ((or nil number) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-columns (n most)
  "Indices of N strikes the mesh draws: all, or MOST evenly spread.
The first and the last are always among them."
  (cl-check-type n (or null number))
  (cl-check-type most (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if (or (<= n most) (< most 2))
      (number-sequence 0 (1- n))
    (delete-dups (cl-loop for k below most collect (round (* k (1- n)) (1- most))))))

;; (financial-chart-3d--vol-at :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-at (strikes ivs spot)
  "SPOT's place among STRIKES (a list) and its IV from IVS (a vector).
A cons (POSITION . IV): POSITION is SPOT's fractional index among the
strikes, clamped to their range."
  (cl-check-type strikes (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type ivs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type spot (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((v (vconcat strikes)) (n (length v)))
    (cond ((or (< n 2) (<= spot (aref v 0))) (cons 0.0 (aref ivs 0)))
          ((>= spot (aref v (1- n))) (cons (float (1- n)) (aref ivs (1- n))))
          (t (cl-loop for i below (1- n)
                      when (<= (aref v i) spot (aref v (1+ i)))
                      return (let ((u (/ (- spot (aref v i)) (float (- (aref v (1+ i)) (aref v i))))))
                               (cons (+ i u) (+ (aref ivs i) (* u (- (aref ivs (1+ i)) (aref ivs i)))))))))))

;; (financial-chart-3d--vol-grid :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-grid (smiles dtes strikes)
  "SMILES (a vector per expiry of IVs per strike, nil where missing) filled.
DTES and STRIKES (vectors) name the expiries and strikes.  Each smile's
gaps are filled along its strikes, then an expiry with no IV at all
along each strike's term structure.  A cons (FILLED . SOURCES): FILLED
the vector of filled smiles; SOURCES, as deep, nil at a quoted IV and
\"between strikes 95 and 105\" (or \"from strike 95\", the nearest at an
end; or the same by DTE) where filled."
  (cl-check-type smiles (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type dtes (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type strikes (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((nz (length smiles)) (nx (length strikes))
         (filled (make-vector nz nil)) (sources (make-vector nz nil))
         (say (lambda (gap names unit)
                (if (= (car gap) (cdr gap))
                    (format "from %s %s (the nearest)" unit
                            (financial-chart-3d--vol-num (aref names (car gap))))
                  (format "between %ss %s and %s" unit
                          (financial-chart-3d--vol-num (aref names (car gap)))
                          (financial-chart-3d--vol-num (aref names (cdr gap))))))))
    (dotimes (j nz)
      (let ((gaps (financial-chart-3d--vol-gaps (aref smiles j))))
        (aset filled j (financial-chart-3d--vol-fill (aref smiles j) gaps))
        (aset sources j (vconcat (mapcar (lambda (g) (and g (funcall say g strikes "strike"))) gaps)))))
    (when (and (> nx 0) (seq-some (lambda (s) (null (aref s 0))) filled))
      (dotimes (i nx)
        (let* ((column (vconcat (mapcar (lambda (s) (aref s i)) filled)))
               (gaps (financial-chart-3d--vol-gaps column))
               (column (financial-chart-3d--vol-fill column gaps)))
          (dotimes (j nz)
            (when-let* ((g (aref gaps j)))
              (aset (aref filled j) i (aref column j))
              (aset (aref sources j) i
                    (if (= (car g) (cdr g))
                        (format "from %s DTE (the nearest expiry)"
                                (financial-chart-3d--vol-num (aref dtes (car g))))
                      (format "between %s and %s DTE"
                              (financial-chart-3d--vol-num (aref dtes (car g)))
                              (financial-chart-3d--vol-num (aref dtes (cdr g)))))))))))
    (cons filled sources)))

;; (financial-chart-3d--vol-tooltip :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d--vol-tooltip (strike dte expiry iv spot contracts source)
  "The tooltip text of the surface sample at STRIKE and DTE.
EXPIRY is its date (or nil), IV its IV (a fraction), SPOT the
underlying's price (or nil), CONTRACTS its quote row's `contracts' (or
nil) and SOURCE, where the IV was filled in, what from
(`financial-chart-3d--vol-grid')."
  (cl-check-type strike (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type dte (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type expiry (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type iv (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type spot (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type contracts (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type source (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (concat (format (if expiry "K %s  %s (%s DTE)" "K %s  %s%s DTE") (financial-chart-3d--vol-num strike)
                  (or expiry "") (financial-chart-3d--vol-num dte))
          (format "\nIV %.1f%%%s" (* 100 iv) (if source " (interpolated)" ""))
          (if (and spot (> spot 0)) (format "  moneyness %.3f" (/ strike (float spot))) "")
          (cond (source (format "\ninterpolated %s: no quote here" source))
                (contracts (concat "\n" contracts))
                (t ""))))

;; (financial-chart-3d--vol-fine :: (function (integer integer) cons))
(defun financial-chart-3d--vol-fine (k sub)
  "Split fine index K, SUB fine steps to a sample, into (LOW . FRACTION).
LOW is the coarse sample below K and FRACTION the way on to the next;
the caller clamps LOW to its last pair."
  (cl-check-type k integer)
  (cl-check-type sub integer)
  (let ((low (/ k sub)))
    (cons low (/ (- k (* low sub)) (float sub)))))

;; (financial-chart-3d--vol-lerp-grid :: (function (list integer) vector))
(defun financial-chart-3d--vol-lerp-grid (smiles sub)
  "SMILES (a list of IV vectors, one per expiry) cut SUB times finer each way.
A vector of vectors, bilinear between the samples, so it passes through
every one of them."
  (cl-check-type smiles list)
  (cl-check-type sub integer)
  (let* ((rows (vconcat smiles))
         (nz (length rows)) (nx (length (aref rows 0)))
         (lerp (lambda (u v f) (+ u (* f (- v u)))))
         (pair (lambda (k n)
                 ;; Samples I and I+1 around fine index K, clamped at the end.
                 (let* ((lf (financial-chart-3d--vol-fine k sub)) (i (min (car lf) (max 0 (- n 2)))))
                   (list i (min (1- n) (1+ i)) (if (> (car lf) i) 1.0 (cdr lf)))))))
    (vconcat
     (cl-loop for k to (* (1- nz) sub)
              collect (pcase-let* ((`(,j ,j2 ,fz) (funcall pair k nz))
                                   (a (aref rows j)) (b (aref rows j2)))
                        (vconcat
                         (cl-loop for m to (* (1- nx) sub)
                                  collect (pcase-let ((`(,i ,i2 ,fx) (funcall pair m nx)))
                                            (funcall lerp
                                                     (funcall lerp (aref a i) (aref a i2) fx)
                                                     (funcall lerp (aref b i) (aref b i2) fx)
                                                     fz)))))))))

;; (financial-chart-3d--vol-ramp-mesh :: (function (list integer function function function function) list))
(defun financial-chart-3d--vol-ramp-mesh (smiles sub x-at z-at y-at color)
  "The solid surface of SMILES as a mesh primitive coloured by IV.
SMILES are the IV vectors per expiry, their cells cut SUB times finer
\(`financial-chart-3d--vol-lerp-grid').  X-AT and Z-AT place a strike
or an expiry index (fractional between samples), Y-AT an IV, as the mark
does; COLOR maps a mean IV to a hex colour, one per triangle."
  (cl-check-type smiles list)
  (cl-check-type sub integer)
  (cl-check-type x-at function)
  (cl-check-type z-at function)
  (cl-check-type y-at function)
  (cl-check-type color function)
  (let* ((fine (financial-chart-3d--vol-lerp-grid smiles sub))
         (nz (length fine)) (nx (length (aref fine 0)))
         (iv (lambda (p) (aref (aref fine (cdr p)) (car p))))
         vertices triangles colors)
    (dotimes (j nz)
      (dotimes (i nx)
        (push (vector (funcall x-at (/ i (float sub)))
                      (funcall y-at (aref (aref fine j) i))
                      (funcall z-at (/ j (float sub))))
              vertices)))
    (dotimes (j (1- nz))
      (dotimes (i (1- nx))
        (dolist (tri (list (list (cons i j) (cons (1+ i) j) (cons i (1+ j)))
                           (list (cons (1+ i) j) (cons (1+ i) (1+ j)) (cons i (1+ j)))))
          (push (vconcat (mapcar (lambda (p) (+ (* (cdr p) nx) (car p))) tri)) triangles)
          (push (funcall color (/ (apply #'+ (mapcar iv tri)) 3.0)) colors))))
    (list :id "surface" :type "mesh" :vertices (vconcat (nreverse vertices))
          :triangles (vconcat (nreverse triangles)) :colors (vconcat (nreverse colors)))))

;; (financial-chart-3d--vol-surface-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d--vol-surface-mark (graphics rows)
  "Primitives of the fc-vol-surface3d mark: GRAPHICS over chain ROWS.
Channels x (strike), z (days to expiry) and y (IV).  Columns are the
distinct strikes, rows the distinct expiries, nearest at the back; the
height is the IV, coloured `low_color' to `high_color' over the whole
IV range.  A strike an expiry lacks is interpolated along its smile, an
expiry with none along the strikes' term structures.

`style' \"surface\" (the default) draws a solid lit heightfield on
every strike, a light grid of a few smiles (`grid_expiries', default 5)
and term structures (`grid_strikes', default 7) on it; its `tooltips'
are a tooltip per sample, row-major as its `heights' (strike, expiry,
IV, moneyness, the row's `contracts' or where an interpolated IV came
from).  \"wire\" draws a mesh of smiles and term structures instead.
`stops', three or more colours from low to high IV, colours the solid by
that ramp (a heightfield blends only two): a mesh of each cell cut
`subdivide' (default 3) times finer, a triangle coloured by its mean IV.
Its samples carry no tooltips, so it is for stills
\(`financial-chart-3d-vol-surface-still').
The at-the-money IV of each expiry (at the rows' `spot') is traced
across the surface: the term structure.  Under a time encoding the
grid and scales span every snapshot (`graphics-eas-domain-rows'), so
the surface moves in place from one quote time to the next."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((xk (financial-chart-3d--field graphics "x" "strike"))
         (zk (financial-chart-3d--field graphics "z" "dte"))
         (yk (financial-chart-3d--field graphics "y" "iv"))
         (num (lambda (r k) (let ((v (financial-chart-3d--value r k))) (and (numberp v) v))))
         (rows (seq-filter (lambda (r) (and (funcall num r xk) (funcall num r zk) (funcall num r yk))) rows))
         (dom (seq-filter (lambda (r) (and (funcall num r xk) (funcall num r zk) (funcall num r yk)))
                          (financial-chart-3d--domain rows)))
         (strikes (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r xk)) dom)))
         (dtes (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r zk)) dom)))
         (ivs (mapcar (lambda (r) (float (funcall num r yk))) dom))
         (lo (if ivs (apply #'min ivs) 0.0))
         (hi (if ivs (apply #'max ivs) 1.0))
         (height (float (financial-chart-3d--opt graphics "height" 4)))
         (scale (if (> hi lo) (/ height (- hi lo)) 1.0))
         (base (financial-chart-3d--r3 (- (* lo scale))))
         (extent (financial-chart-3d--opt graphics "extent" [12 9]))
         (w (/ (float (elt extent 0)) 2)) (d (/ (float (elt extent 1)) 2))
         (nx (length strikes)) (nz (length dtes))
         (x-at (lambda (i) (financial-chart-3d--r3 (+ (- w) (* 2 w (/ i (float (max 1 (1- nx)))))))))
         ;; The nearest expiry at the back (-z), where its skew stands
         ;; up behind the flatter longer expiries; the furthest in front.
         (z-at (lambda (j) (financial-chart-3d--r3 (+ (- d) (* 2 d (/ j (float (max 1 (1- nz)))))))))
         (y-at (lambda (iv) (financial-chart-3d--r3 (* scale (- iv lo)))))
         (stops (list (financial-chart-3d--opt graphics "low_color" financial-chart-3d-vol-surface-low-color)
                      (financial-chart-3d--opt graphics "mid_color" financial-chart-3d-vol-surface-mid-color)
                      (financial-chart-3d--opt graphics "high_color" financial-chart-3d-vol-surface-high-color)))
         (color (lambda (iv) (graphics-eas--ramp stops (if (> hi lo) (/ (- iv lo) (- hi lo)) 0.5))))
         (cells (make-hash-table :test #'equal))
         (spots (make-hash-table :test #'eql))
         (expiries (make-hash-table :test #'eql))
         (spot nil))
    (dolist (r rows)
      (puthash (cons (funcall num r xk) (funcall num r zk)) r cells)
      (unless (gethash (funcall num r zk) expiries)
        (when-let* ((e (or (financial-chart-3d--value r :expiry)
                           (financial-chart-3d--vol-date-plus (financial-chart-3d--value r :time)
                                                              (funcall num r zk)))))
          (puthash (funcall num r zk) e expiries)))
      (when-let* ((s (funcall num r :spot)))
        (setq spot (float s))
        (puthash (funcall num r zk) (float s) spots)))
    (let* ((grid (financial-chart-3d--vol-grid
                  (vconcat (mapcar (lambda (dte)
                                     (vconcat (mapcar (lambda (k) (when-let* ((r (gethash (cons k dte) cells)))
                                                                    (float (funcall num r yk))))
                                                      strikes)))
                                   dtes))
                  (vconcat dtes) (vconcat strikes)))
           (smiles (append (car grid) nil))
           (complete (and (>= nx 2) (>= nz 2) (seq-every-p (lambda (s) (aref s 0)) smiles)))
           (atm (and complete
                     (cl-loop for dte in dtes for smile in smiles for j from 0
                              for spot = (gethash dte spots)
                              when spot collect (let ((p (financial-chart-3d--vol-at strikes smile spot)))
                                                  (vector (financial-chart-3d--r3
                                                           (+ (- w) (* 2 w (/ (car p) (float (1- nx))))))
                                                          ;; Lifted a hair so it shows on the surface.
                                                          (financial-chart-3d--r3 (+ (funcall y-at (cdr p)) (* 0.03 height)))
                                                          (funcall z-at j))))))
           (solid (not (equal (financial-chart-3d--opt graphics "style" "surface") "wire"))))
      (vconcat
       (list (financial-chart-3d--axes "axes" (- w) w height (- d) d (financial-chart-3d--opt graphics "axes_color")))
       (cond
        ((not complete) (list (list :id "surface" :type "segments" :segments [])))
        (solid
         (let* ((heights (vconcat (mapcar (lambda (smile) (vconcat (mapcar #'financial-chart-3d--r3 smile)))
                                          smiles)))
                (y-scale (financial-chart-3d--r3 scale))
                ;; The grid's vertices where the core puts the surface's,
                ;; lifted a hair: segments win depth ties (scene.md).
                (on (lambda (i j) (financial-chart-3d--r3 (+ base (* (aref (aref heights j) i) y-scale)
                                                              (* 0.01 height)))))
                (grid-rows (financial-chart-3d--vol-columns
                            nz (financial-chart-3d--opt graphics "grid_expiries" 5)))
                (grid-cols (financial-chart-3d--vol-columns
                            nx (financial-chart-3d--opt graphics "grid_strikes" 7)))
                segments)
           (dolist (j grid-rows)
             (dotimes (i (1- nx))
               (push (vector (funcall x-at i) (funcall on i j) (funcall z-at j)
                             (funcall x-at (1+ i)) (funcall on (1+ i) j) (funcall z-at j))
                     segments)))
           (dolist (i grid-cols)
             (dotimes (j (1- nz))
               (push (vector (funcall x-at i) (funcall on i j) (funcall z-at j)
                             (funcall x-at i) (funcall on i (1+ j)) (funcall z-at (1+ j)))
                     segments)))
           (list (if (>= (length (financial-chart-3d--opt graphics "stops" [])) 3)
                     (financial-chart-3d--vol-ramp-mesh
                      smiles (max 1 (financial-chart-3d--opt graphics "subdivide" 3))
                      x-at z-at y-at
                      (let ((ramp (append (financial-chart-3d--opt graphics "stops") nil)))
                        (lambda (iv) (graphics-eas--ramp ramp (if (> hi lo) (/ (- iv lo) (- hi lo)) 0.5)))))
                   (list :id "surface" :type "heightfield" :x (vector (- w) w)
                       ;; Heightfield rows run from z[0] to z[1]: nearest first.
                       :z (vector (- d) d)
                       :base base :y_scale y-scale :heights heights
                       :low_color (car stops) :high_color (car (last stops))
                       :color_range (vector lo hi)
                       :tooltips
                       (vconcat
                        (cl-loop for dte in dtes for smile in smiles for j from 0
                                 nconc (cl-loop for k in strikes for i from 0
                                                for source = (aref (aref (cdr grid) j) i)
                                                for row = (gethash (cons k dte) cells)
                                                for expiry = (gethash dte expiries)
                                                for iv = (aref smile i)
                                                for sample-spot = (or (gethash dte spots) spot)
                                                for contracts = (and row (financial-chart-3d--value row :contracts))
                                                collect (financial-chart-3d--vol-tooltip
                                                         k dte expiry iv sample-spot contracts source))))
                       ;; Heightfield samples are picked row-major, like
                       ;; :heights and :tooltips.  Include interpolated
                       ;; samples too: the mark knows the synthetic value
                       ;; and its source, even when no input row exists.
                       :data
                       (vconcat
                        (cl-loop for dte in dtes for smile in smiles for j from 0
                                 nconc (cl-loop for k in strikes for i from 0
                                                for source = (aref (aref (cdr grid) j) i)
                                                for row = (gethash (cons k dte) cells)
                                                collect (append
                                                         (and row (copy-sequence row))
                                                         (list :strike k :dte dte :iv (aref smile i)
                                                               :spot (or (gethash dte spots) spot)
                                                               :expiry (gethash dte expiries)
                                                               :interpolated (and source t)
                                                               :interpolation source)))))))
                 (list :id "grid" :type "segments"
                       :color (financial-chart-3d--opt graphics "grid_color" financial-chart-3d-vol-surface-grid-color)
                       :segments (vconcat (nreverse segments))))))
        (t
         ;; A wire mesh: each expiry's smile and each strike's term
         ;; structure, every segment coloured by its mean IV.
         ;; A wide chain (a live one has 125 strikes) is drawn on at
         ;; most `max_strikes' of them, evenly spread: every strike's
         ;; segment would blur to a solid sheet.  The ATM line keeps
         ;; them all.
         (let* ((cols (financial-chart-3d--vol-columns
                       nx (financial-chart-3d--opt graphics "max_strikes" financial-chart-3d-vol-surface-max-strikes)))
                (every (max 1 (financial-chart-3d--opt graphics "strike_every" (max 1 (round (length cols) 6)))))
                segments colors)
           (cl-loop for smile in smiles for j from 0 do
                    (cl-loop for (i i2) on cols while i2 do
                      (push (vector (funcall x-at i) (funcall y-at (aref smile i)) (funcall z-at j)
                                    (funcall x-at i2) (funcall y-at (aref smile i2)) (funcall z-at j))
                            segments)
                      (push (funcall color (/ (+ (aref smile i) (aref smile i2)) 2)) colors)))
           (cl-loop for i in cols for c from 0 do
             (when (or (zerop (% c every)) (= i (1- nx)))
              (cl-loop for (a b) on smiles for j from 0 while b do
                      (push (vector (funcall x-at i) (funcall y-at (aref a i)) (funcall z-at j)
                                    (funcall x-at i) (funcall y-at (aref b i)) (funcall z-at (1+ j)))
                            segments)
                      (push (funcall color (/ (+ (aref a i) (aref b i)) 2)) colors))))
           (list (list :id "surface" :type "segments" :segments (vconcat (nreverse segments))
                       :colors (vconcat (nreverse colors)))))))
       (list (list :id "atm" :type "segments" :color (financial-chart-3d--opt graphics "atm_color" "#ffffff")
                   :segments (vconcat (cl-loop for (a b) on atm while b collect (vconcat a b)))))))))

;; (financial-chart-3d-vol-surface-marks :: mixed)
(defconst financial-chart-3d-vol-surface-marks
  '(("fc-vol-surface3d" . financial-chart-3d--vol-surface-mark))
  "The 3D marks this file adds to graphics.el: (MARK . FUNCTION).")

;; Registered when graphics.el's marks load, or now if they have.
(with-eval-after-load 'graphics-eas-marks
  (dolist (m financial-chart-3d-vol-surface-marks)
    (graphics-eas-define-mark (car m) (cdr m))))

;;; From invest metric outputs to bindings

(declare-function financial-chart-3d-metric-entries "financial-chart-3d" (output))
(declare-function financial-chart-3d-metric-stamp "financial-chart-3d" (entry args keys &optional default))

;; (financial-chart-3d-vol-surface--from-iv-surface :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-3d-vol-surface--from-iv-surface (_template output args)
  "vol-surface bindings from opt.iv_surface OUTPUT, verbatim.
One output (at ARGS's :time, else its own, else now) or entries {time,
output}, the snapshots of a replay: `financial-chart-3d-vol-surface-rows'.
ARGS's :symbol titles it (\"NVDA implied volatility\"); its :chain, the
option contracts behind the surface (a list of Schwab contracts or a
raw Schwab chain, `financial-chart-3d-vol-surface-contracts'), puts
each sample's contracts in its tooltip."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type args (or null list vector hash-table record))
  (let* ((entries (financial-chart-3d-metric-entries output))
         (chain (if (and (= (length entries) 1) (not (financial-chart-3d-metric-stamp (car entries) nil '(:time))))
                    (plist-get (car entries) :output)
                  (cl-loop for e in entries for i from 0
                           collect (list :time (or (financial-chart-3d-metric-stamp e nil '(:time :as_of :date))
                                                   (financial-chart--invalid i "time" "missing_time"
                                                                             "each snapshot needs its time"))
                                         :surface (plist-get e :output)))))
         (symbol (plist-get args :symbol)))
    (append (list :data (financial-chart-3d-vol-surface-rows
                         (if (keywordp (car-safe chain)) chain (vconcat chain))
                         :time (plist-get args :time) :contracts (plist-get args :chain)))
            (and symbol (list :title (format "%s implied volatility" symbol))))))

;; (financial-chart-3d-vol-surface-metric-adapters :: mixed)
(defconst financial-chart-3d-vol-surface-metric-adapters
  '(("opt.iv_surface" "vol-surface" financial-chart-3d-vol-surface--from-iv-surface))
  "The vol-surface template's metric adapter, (METRIC-ID TEMPLATE FUNCTION):
`financial-chart-3d-bindings-from-metric' calls it.")

;;; Opening

;; (financial-chart-3d-vol-surface-open :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest mixed) mixed))
(cl-defun financial-chart-3d-vol-surface-open (surface-or-series &key chain symbol title time id show camera)
  "Open the 3D IV surface of SURFACE-OR-SERIES and return its eas view.
SURFACE-OR-SERIES is anything `financial-chart-3d-vol-surface-rows'
takes: one `opt.iv_surface' result verbatim (one keyframe at TIME,
default now), a sequence of {time, surface} pairs (a replay), chain
snapshots, or their rows already.  CHAIN, optional, is the option
contracts behind it: a list or vector of Schwab contract plists, or a
raw Schwab chain with callExpDateMap/putExpDateMap
(`financial-chart-3d-vol-surface-contracts'); each sample's tooltip
then names its call and put, their bid/ask/mark, IV, delta, open
interest and volume.  SYMBOL names the underlying in the
title (\"NVDA implied volatility\"); TITLE overrides it.  ID names the
view (default \"fc3d/vol-surface\"); SHOW draws it in a graphics.el
buffer, where SPC plays the replay.  CAMERA, a plist (:yaw :pitch
:zoom), is laid over the fitted camera: `:yaw' -65 puts the days to
expiry along the front edge, left to right.  Signals
`financial-chart-3d-unavailable' without graphics.el."
  (cl-check-type surface-or-series (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type symbol (or null string symbol))
  (cl-check-type title (or null string))
  (cl-check-type time (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type id (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type show (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type camera list)
  (let ((rows (if (and (sequencep surface-or-series) (not (keywordp (car-safe surface-or-series)))
                       (> (length surface-or-series) 0) (plist-get (elt surface-or-series 0) :strike))
                  (vconcat (if chain (financial-chart-3d-vol-surface-attach (append surface-or-series nil) chain)
                             surface-or-series))
                (financial-chart-3d-vol-surface-rows surface-or-series :time time :contracts chain))))
    (let ((view (financial-chart-3d-open "vol-surface"
                                         :bindings (list :data rows
                                                         :title (or title (if symbol (format "%s implied volatility" symbol) "")))
                                         :id id)))
      ;; Restyled before the first draw, as the camera is read then.
      (financial-chart-3d--restyle view (and camera (list :camera camera)))
      (when show (graphics-eas-show view))
      view)))

;; (financial-chart-3d-vol-surface--still-id :: mixed)
(defvar financial-chart-3d-vol-surface--still-id 0
  "Counter making each still's view id its own.")

;; (financial-chart-3d-vol-surface--camera :: (function (mixed) list))
(defun financial-chart-3d-vol-surface--camera (view)
  "The orbit camera the core draws the first frame of VIEW through, a plist.
`graphics-eas-sync' composes it from the mark's camera, the view's
params, the camera path at its start and the target and distance the fit
to every row supplies; this is that composition, so a point projected
with it (`financial-chart-3d-vol-surface--project') lands where the
still draws it."
  (let* ((g (graphics-eas-sync view))
         (params (cl-loop for (k v) on (graphics-eas-params view) by #'cddr
                          unless (memq k '(:panX :panY)) append (list k v))))
    (graphics-eas--anim-camera (graphics-eas-view-anim g)
                               (graphics-eas-camera (graphics-eas-view-graphics g) params))))

;; (financial-chart-3d-vol-surface--project :: (function (list (vector number number number) integer integer) (or null (cons number number))))
(defun financial-chart-3d-vol-surface--project (camera point width height)
  "Where CAMERA draws the world POINT [X Y Z] in a WIDTH x HEIGHT dot frame.
A (FX . FY) cons, fractions of the frame (0 to 1, y down), or nil for a
point behind the camera.  It is the core's own perspective orbit view:
the eye is `distance' from the `target' along `yaw' and `pitch', and the
shorter side of the frame holds `zoom' times the field of view's half."
  (cl-check-type camera list)
  (cl-check-type point vector)
  (cl-check-type width integer)
  (cl-check-type height integer)
  (let* ((target (plist-get camera :target))
         (yaw (degrees-to-radians (float (or (plist-get camera :yaw) 0))))
         (pitch (degrees-to-radians (float (or (plist-get camera :pitch) 0))))
         (half-fov (/ (degrees-to-radians (float (or (plist-get camera :fov) 40))) 2))
         (offset (vector (* (cos pitch) (sin yaw)) (sin pitch) (* (cos pitch) (cos yaw))))
         (eye (cl-map 'vector (lambda (c o) (+ c (* (plist-get camera :distance) o))) target offset))
         (forward (cl-map 'vector #'- offset))
         (right (let* ((r (financial-chart-3d--cross forward [0.0 1.0 0.0]))
                       (n (sqrt (financial-chart-3d--dot r r))))
                  (if (< n 1e-9)
                      (vector (cos yaw) 0.0 (- (sin yaw)))
                    (cl-map 'vector (lambda (c) (/ c n)) r))))
         (up (financial-chart-3d--cross right forward))
         (scale (/ (* (/ (min width height) 2.0) (or (plist-get camera :zoom) 1)) (tan half-fov)))
         (v (cl-map 'vector #'- point eye))
         (depth (financial-chart-3d--dot v forward)))
    (when (> depth 1e-6)
      (let ((k (/ scale depth)))
        (cons (/ (+ (/ width 2.0) (* k (financial-chart-3d--dot v right))) width)
              (/ (- (/ height 2.0) (* k (financial-chart-3d--dot v up))) height))))))

;; (financial-chart-3d-vol-surface--spread :: (function (list integer) list))
(defun financial-chart-3d-vol-surface--spread (values count)
  "At most COUNT of VALUES, spread evenly by position, first and last included."
  (cl-check-type values list)
  (cl-check-type count integer)
  (let* ((n (length values)) (k (min count n)))
    (if (< k 2)
        (seq-take values k)
      (mapcar (lambda (i) (nth i values))
              (delete-dups (cl-loop for i below k collect (round (* i (/ (1- n) (float (1- k)))))))))))

;; (financial-chart-3d-vol-surface--axis :: (function (list integer integer list integer list function) list))
(defun financial-chart-3d-vol-surface--axis (camera width height values count edges at)
  "The axis of VALUES along the nearer of floor EDGES, labelled at COUNT of them.
EDGES are two functions of a position along the axis (AT of a VALUES
index) returning the world point on an edge of the floor; AT places an
index on the axis's span.  The nearer edge is the one CAMERA draws lower
in the frame.  Returns :from and :to (FX . FY), the edge's ends, and
:ticks, a plist (:value :x :y) for at most COUNT of VALUES spread evenly,
positions as in `financial-chart-3d-vol-surface--project'."
  (cl-check-type camera list)
  (cl-check-type values list)
  (cl-check-type count integer)
  (cl-check-type edges list)
  (cl-check-type at function)
  (let* ((n (length values))
         (project (lambda (edge i) (financial-chart-3d-vol-surface--project
                                    camera (funcall edge (funcall at i)) width height)))
         (mid (lambda (edge) (cdr (funcall project edge (/ n 2)))))
         (edge (car (sort (copy-sequence edges) (lambda (a b) (> (funcall mid a) (funcall mid b)))))))
    (list :from (funcall project edge 0)
          :to (funcall project edge (max 0 (1- n)))
          :ticks (cl-loop for i in (financial-chart-3d-vol-surface--spread (number-sequence 0 (1- n)) count)
                          for p = (funcall project edge i)
                          collect (list :value (nth i values) :x (car p) :y (cdr p))))))

;; (financial-chart-3d-vol-surface--axes :: (function (mixed integer integer integer) list))
(defun financial-chart-3d-vol-surface--axes (view width height count)
  "The strike and expiry axes of eas VIEW's still, WIDTH x HEIGHT dots, a plist.
:strike and :days are `financial-chart-3d-vol-surface--axis' of at most
COUNT strikes and days to expiry along the nearer front edge and the
nearer side edge of the surface's floor, :center the floor's middle
\(FX . FY), which tells a caller which way is outward."
  (let* ((graphics (graphics-eas-view-graphics (graphics-eas-get view)))
         (camera (financial-chart-3d-vol-surface--camera view))
         (rows (append (plist-get (eas-view-data view) :rows) nil))
         (xk (financial-chart-3d--field graphics "x" "strike"))
         (zk (financial-chart-3d--field graphics "z" "dte"))
         (yk (financial-chart-3d--field graphics "y" "iv"))
         (num (lambda (r k) (let ((v (financial-chart-3d--value r k))) (and (numberp v) v))))
         (rows (seq-filter (lambda (r) (and (funcall num r xk) (funcall num r zk) (funcall num r yk))) rows))
         (strikes (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r xk)) rows)))
         (dtes (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r zk)) rows)))
         (extent (financial-chart-3d--opt graphics "extent" [12 9]))
         (w (/ (float (elt extent 0)) 2)) (d (/ (float (elt extent 1)) 2))
         (span (lambda (half n) (lambda (i) (+ (- half) (* 2 half (/ i (float (max 1 (1- n)))))))))
         (x-at (funcall span w (length strikes))) (z-at (funcall span d (length dtes)))
         (project (lambda (&rest xyz)
                    (financial-chart-3d-vol-surface--project camera (apply #'vector xyz) width height))))
    (list :strike (financial-chart-3d-vol-surface--axis
                   camera width height strikes count
                   (list (lambda (x) (vector x 0.0 d)) (lambda (x) (vector x 0.0 (- d))))
                   x-at)
          :days (financial-chart-3d-vol-surface--axis
                 camera width height dtes count
                 (list (lambda (z) (vector (- w) 0.0 z)) (lambda (z) (vector w 0.0 z)))
                 z-at)
          :center (funcall project 0.0 0.0 0.0))))

;; (financial-chart-3d-vol-surface-still-axes :: (function ((or nil number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function) &rest mixed) list))
(cl-defun financial-chart-3d-vol-surface-still-axes (surface-or-series &key chain symbol width height palette
                                                                         stops grid-color atm-color axes-color zoom
                                                                         camera (ticks 5))
  "One 3D frame of SURFACE-OR-SERIES and where its axes fall in it, a plist.
The keys are those of `financial-chart-3d-vol-surface-still', and TICKS
\(default 5, 0 for none) the most strikes and days to expiry to place,
and CAMERA a plist (:yaw :pitch ...) laid over the fitted camera.
:png is the PNG bytes, :size its (WIDTH . HEIGHT) in pixels and :axes,
unless TICKS is 0, the strike and expiry axes as
`financial-chart-3d-vol-surface--axes' gives them: :strike along the
nearer floor edge it runs parallel to (the front edge at the fitted
camera) and :days along the nearer edge it runs parallel to (the left
side), each
with :from and :to (the edge's ends) and :ticks (:value :x :y) in
fractions of :size, and :center, the floor's middle.  A host sets the
numbers beside the picture, in its own font and colours, since the core
draws no text.  Signals `financial-chart-3d-unavailable' without
graphics.el."
  (cl-check-type surface-or-series (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type symbol (or null string symbol))
  (cl-check-type width (or null integer))
  (cl-check-type height (or null integer))
  (cl-check-type palette (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type stops (or null list vector))
  (cl-check-type grid-color (or null string))
  (cl-check-type atm-color (or null string))
  (cl-check-type axes-color (or null string))
  (cl-check-type zoom (or null number))
  (cl-check-type camera list)
  (cl-check-type ticks integer)
  (let ((view (financial-chart-3d-vol-surface-open
               surface-or-series :chain chain :symbol symbol
               :id (format "fc3d/vol-surface-still-%d"
                           (cl-incf financial-chart-3d-vol-surface--still-id))))
        (width (or width 600)) (height (or height 300)))
    (unwind-protect
        (progn
          (financial-chart-3d--restyle
           view (append (and stops (list :stops (vconcat stops)
                                         :low_color (elt stops 0)
                                         :high_color (elt stops (1- (length stops)))))
                        (and grid-color (list :grid_color grid-color))
                        (and atm-color (list :atm_color atm-color))
                        (and axes-color (list :axes_color axes-color))
                        (and (or zoom camera)
                             (list :camera (append camera (and zoom (list :zoom zoom)))))))
          (let* ((png (financial-chart-3d-still view :width width :height height :palette palette))
                 ;; The core draws 2 x 4 pixels per cell.
                 (dots-w (* 2 (ceiling width 2))) (dots-h (* 4 (ceiling height 4))))
            (append (list :png png :size (cons dots-w dots-h))
                    (and (> ticks 0)
                         (list :axes (financial-chart-3d-vol-surface--axes view dots-w dots-h ticks))))))
      (financial-chart-3d--close view))))

;; (financial-chart-3d-vol-surface-still :: (function ((or nil number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function) &rest mixed) string))
(cl-defun financial-chart-3d-vol-surface-still (surface-or-series &key chain symbol width height palette
                                                                  stops grid-color atm-color axes-color zoom)
  "One 3D frame of the IV surface of SURFACE-OR-SERIES, as PNG bytes.
SURFACE-OR-SERIES, CHAIN and SYMBOL are as for
`financial-chart-3d-vol-surface-open'; the frame is
`financial-chart-3d-still' at WIDTH x HEIGHT pixels (default 600 x 300)
on PALETTE.  The colours follow the caller's theme: STOPS are colours
from low IV to high, three or more shading the surface by that ramp (the
mark's `stops' option) and two blending them.  GRID-COLOR is the smiles
and term structures on it, ATM-COLOR the at-the-money line and
AXES-COLOR the axes; nil colours are the package's own.  ZOOM (default
1) scales the picture on the fitted camera: a wide frame leaves room.
The view is made and closed here: nothing is left open and no buffer is
made.  `financial-chart-3d-vol-surface-still-axes' also says where the
axes fall.  Signals `financial-chart-3d-unavailable' without
graphics.el."
  (cl-check-type surface-or-series (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type chain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type symbol (or null string symbol))
  (cl-check-type width (or null integer))
  (cl-check-type height (or null integer))
  (cl-check-type palette (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type stops (or null list vector))
  (cl-check-type grid-color (or null string))
  (cl-check-type atm-color (or null string))
  (cl-check-type axes-color (or null string))
  (cl-check-type zoom (or null number))
  (plist-get (financial-chart-3d-vol-surface-still-axes
              surface-or-series :chain chain :symbol symbol :width width :height height :palette palette
              :stops stops :grid-color grid-color :atm-color atm-color :axes-color axes-color :zoom zoom
              :ticks 0)
             :png))

;;; The example

;; (financial-chart-3d-vol-surface-fixture :: mixed)
(defconst financial-chart-3d-vol-surface-fixture
  "test/fixtures/3d/vol-surface/spy-chain.json"
  "The SPY chain fixture the example is made from, under `financial-chart-root'.")

;; (financial-chart-3d-vol-surface-write-example :: (function ((or nil string)) mixed))
(defun financial-chart-3d-vol-surface-write-example (&optional file)
  "Write FILE (examples/vol-surface.data.json): the fixture chain's rows."
  (cl-check-type file (or null string))
  (let ((chain (eas-json-read-file (expand-file-name financial-chart-3d-vol-surface-fixture
                                                     financial-chart-root))))
    (financial-chart-3d--write-json
     (or file (expand-file-name "examples/vol-surface.data.json" financial-chart-root))
     (list :title (format "%s implied volatility, %s" (plist-get chain :symbol) (plist-get chain :date))
           :data (financial-chart-3d-vol-surface-rows chain)))))

(provide 'financial-chart-3d-vol-surface)
;;; financial-chart-3d-vol-surface.el ends here
