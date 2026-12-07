;;; financial-chart-detector-api.el --- event/v1, the detector registry and the detect verb -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Layer M2 of docs/design/markups.md (fc-gty.5).  A detector is a pure
;; function of bars and parameters that returns events; drawing is a
;; view of them (`financial-chart-eas-markups').  An event (event/v1)
;; is a plist that encodes as JSON:
;;
;;   (:id "pattern.hammer@2026-05-26" :detector "pattern.hammer"
;;    :params (:trend 10) :index 81 :time "2026-05-26"
;;    :confirmed_index 81 :confirmed_time "2026-05-26"
;;    :direction "bullish" :strength 0.74
;;    :geometry (:at "2026-05-26" :y 111.14)
;;    :evidence (:lower_shadow 1.9 ...))
;;
;; :confirmed_index is the first bar on which the event is knowable:
;; the event depends only on bars at or before it (no look-ahead).
;; :strength is in [0, 1].  :evidence holds the dimensionless predicate
;; values that made the event fire.  :geometry is (:at :y), a level
;; (:y :from :to), (:points [[T Y] ...]) or Fibonacci (:levels
;; [(:ratio :y) ...] :from [T Y] :to [T Y] [:anchor [T Y]]); T is the
;; bar's time (ISO),
;; or its index when the bars have no times.
;;
;; `financial-chart-register-detector' registers one with metadata
;; (:params typed, :lag, :definition with its citation, :oracle,
;; :invariance, :mark, :example); `financial-chart-detect' runs one,
;; `financial-chart-detectors-describe' lists them and
;; `financial-chart-detector-lint' checks every entry carries what the
;; generic harness (fc-gty.6) needs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'financial-chart-core)

(define-error 'financial-chart-invalid-detection
  "financial-chart: invalid detection request" 'financial-chart-error)

;; (financial-chart-detector-registry :: mixed)
(defvar financial-chart-detector-registry nil
  "Registered detectors as (NAME . PLIST), NAME a symbol such as `pattern.hammer'.
PLIST holds :fn and the metadata of `financial-chart-register-detector'.")

;; (financial-chart-detector--generation :: mixed)
(defvar financial-chart-detector--generation 0
  "Counts registrations, so a re-registered detector's memo entries die.")

;; (financial-chart-detect-memo :: mixed)
(defvar financial-chart-detect-memo t
  "Non-nil memoizes `financial-chart-detect' on (bars-id, detector, params,
registration).  Memoized events are shared: do not modify them.")

;; (financial-chart-detect-memo-size :: mixed)
(defvar financial-chart-detect-memo-size 256
  "How many detections the memo keeps; the oldest go first.")

;; (financial-chart-detect--memo :: mixed)
(defvar financial-chart-detect--memo (make-hash-table :test #'equal)
  "Memoized detections: key to events.")

;; (financial-chart-detect--memo-order :: mixed)
(defvar financial-chart-detect--memo-order nil
  "Memo keys, newest first.")

;; (financial-chart-detect--last-cached :: mixed)
(defvar financial-chart-detect--last-cached nil
  "Non-nil when the last `financial-chart-detect' was answered from the memo.")

;; (financial-chart-detector-param-types :: mixed)
(defconst financial-chart-detector-param-types
  '(integer number boolean string choice numbers)
  "Parameter types a detector may declare.")

;; (financial-chart-detection-fail :: (function ((or nil string) (or nil string) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detection-fail (path code format-string &rest args)
  "Signal `financial-chart-invalid-detection' at PATH with CODE."
  (cl-check-type path (or null string))
  (cl-check-type code (or null string))
  (cl-check-type format-string (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type args (or null list vector hash-table record))
  (1value
   (signal 'financial-chart-invalid-detection
           (list (apply #'format format-string args) :code code :path path))))

;; (financial-chart-register-detector :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-register-detector (name fn &rest metadata)
  "Register detector NAME (a symbol) computed by FN with METADATA.
FN is called with the bars (a vector of bar/v1 plists, oldest first) and
the parameters (a plist with every declared parameter, defaults filled)
and returns raw events: plists with :index, :confirmed (the confirming
bar index), :direction (`bullish', `bearish' or `neutral'), :strength,
:geometry (bar indices for times, see `financial-chart-detector--geometry')
and :evidence (a plist of dimensionless numbers or strings).

METADATA keys:
  :kind        pattern, swing, level, fib, trend
  :direction   the direction it signals, or `both'
  :params      ((:name SYM :type TYPE :default D [:min :max :choices :doc]) ...)
               TYPE one of `financial-chart-detector-param-types'
  :lag         confirmation bars after the event bar: an integer, a
               parameter name whose value it is, or `variable'
  :lookback    bars of history before the first possible event
  :needs       bar fields read, e.g. (open high low close)
  :definition  the primary definition it implements, with its citation
  :oracle      \"talib:CDLHAMMER\" when an external reference exists
  :oracle-params  parameters under which it must equal the oracle exactly
  :oracle-sign    non-nil when the oracle's sign is the event's direction
  :deviations  strings: where and why it differs from the oracle
  :invariance  (scale shift): price transforms that leave events unchanged
  :variants    ((PARAMS . INVARIANCE) ...): more parameter sets the
               harness tests, each with the transforms it is invariant to
  :mark        how a view draws it, e.g. (:type marker :below t :label \"H\")
  :example     a chart under the package root that draws it
  :doc         one line"
  (cl-check-type name (or null string symbol))
  (cl-check-type fn (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type metadata (or null list hash-table vector string symbol))
  (unless (and (symbolp name) (functionp fn) (zerop (% (length metadata) 2)))
    (financial-chart-detection-fail "" "INVALID_DETECTOR"
                                    "register needs a symbol, a function and a keyword plist"))
  (setf (alist-get name financial-chart-detector-registry)
        (append (list :fn fn :generation (cl-incf financial-chart-detector--generation)) metadata))
  (clrhash financial-chart-detect--memo)
  name)

;; (financial-chart-detector :: (function ((or nil string symbol)) mixed))
(defun financial-chart-detector (name)
  "Detector NAME's registry plist, or nil.  NAME is a symbol or string."
  (cl-check-type name (or null string symbol))
  (alist-get (if (stringp name) (intern name) name) financial-chart-detector-registry))

;; (financial-chart-detector-names :: (function () mixed))
(defun financial-chart-detector-names ()
  "Every registered detector's name as a string, sorted."
  (sort (mapcar (lambda (e) (symbol-name (car e))) financial-chart-detector-registry) #'string<))

;; (financial-chart-detector--did-you-mean :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--did-you-mean (name names)
  "The NAMES closest to NAME, at most three."
  (cl-check-type name (or null string symbol))
  (cl-check-type names (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((name (format "%s" name)))
    (seq-take (sort (seq-filter (lambda (n) (or (string-search name n) (string-search n name)
                                                (<= (string-distance name n) (max 3 (/ (length name) 3)))))
                                names)
                    (lambda (a b) (< (string-distance name a) (string-distance name b))))
              3)))

;; (financial-chart-detector--entry :: (function ((or nil string symbol) (or nil string)) mixed))
(defun financial-chart-detector--entry (name path)
  "Detector NAME's plist; UNKNOWN_DETECTOR at PATH when there is none."
  (cl-check-type name (or null string symbol))
  (cl-check-type path (or null string))
  (or (and (or (symbolp name) (stringp name)) (financial-chart-detector name))
      (1value (let ((close (financial-chart-detector--did-you-mean name (financial-chart-detector-names))))
                (1value (financial-chart-detection-fail path "UNKNOWN_DETECTOR" "Unknown detector %S%s" name
                                                        (if close (format "; did you mean %s?" (string-join close ", "))
                                                          (format "; detectors: %s"
                                                                  (string-join (financial-chart-detector-names) ", ")))))))))

;;; Parameters

;; (financial-chart-detector--check-param :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string)) mixed))
(defun financial-chart-detector--check-param (spec value path)
  "VALUE checked against parameter SPEC; INVALID_PARAM at PATH."
  (cl-check-type spec (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type value (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type path (or null string))
  (let ((type (plist-get spec :type)) (min (plist-get spec :min)) (max (plist-get spec :max))
        (fail (lambda (what) (financial-chart-detection-fail path "INVALID_PARAM" "%s is %s, got %S"
                                                             (plist-get spec :name) what value))))
    (pcase type
      ('integer (unless (integerp value) (1value (funcall fail "an integer"))))
      ('number (unless (numberp value) (1value (funcall fail "a number"))))
      ('boolean (unless (memq value '(t nil :false)) (1value (funcall fail "true or false"))))
      ('string (unless (stringp value) (1value (funcall fail "a string"))))
      ('choice (unless (member value (plist-get spec :choices))
                 (1value (funcall fail (format "one of %s" (string-join (plist-get spec :choices) ", "))))))
      ('numbers (unless (and (or (vectorp value) (listp value)) (seq-every-p #'numberp value))
                  (1value (funcall fail "an array of numbers")))))
    (when (and (numberp value) min (< value min)) (1value (funcall fail (format "at least %s" min))))
    (when (and (numberp value) max (> value max)) (1value (funcall fail (format "at most %s" max))))
    (if (eq value :false) nil value)))

;; (financial-chart-detector-params :: (function ((or nil string symbol) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil string)) mixed))
(defun financial-chart-detector-params (name params &optional path)
  "PARAMS (a plist or parsed JSON object, keyword keys) for detector NAME,
checked and with every declared parameter's default filled, in
declaration order.  PATH locates PARAMS for errors (default /params)."
  (cl-check-type name (or null string symbol))
  (cl-check-type params (or null list hash-table vector string symbol))
  (cl-check-type path (or null string))
  (let* ((path (or path "/params"))
         (entry (financial-chart-detector--entry name "/detector"))
         (specs (plist-get entry :params))
         (known (mapcar (lambda (s) (symbol-name (plist-get s :name))) specs)))
    (cl-loop for (k _) on params by #'cddr
             for key = (substring (symbol-name k) 1)
             unless (member key known)
             do (1value (let ((close (financial-chart-detector--did-you-mean key known)))
                  (1value (financial-chart-detection-fail (format "%s/%s" path key) "INVALID_PARAM"
                                                  "%s takes no parameter %S%s" name key
                                                  (if close (format "; did you mean %s?" (string-join close ", "))
                                                    (format "; parameters: %s"
                                                            (if known (string-join known ", ") "none"))))))))
    (cl-loop for spec in specs
             for key = (intern (concat ":" (symbol-name (plist-get spec :name))))
             for given = (plist-member params key)
             for value = (if given (cadr given) (plist-get spec :default))
             append (list key (if (and given (not (eq value :null)))
                                  (financial-chart-detector--check-param
                                   spec value (format "%s/%s" path (plist-get spec :name)))
                                (if (eq value :null) nil value))))))

;;; Times and geometry

;; (financial-chart-detector--time :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number)) mixed))
(defun financial-chart-detector--time (bars i)
  "Bar I of BARS as a time for events: its ISO time, else I."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type i (or null number))
  (let ((time (plist-get (aref bars i) :time)))
    (cond ((stringp time) time)
          ((numberp time)
           (let ((secs (floor time 1000)))
             (if (zerop (% time 86400000))
                 (format-time-string "%F" secs t)
               (format-time-string "%FT%TZ" secs t))))
          (t i))))

;; (financial-chart-detector--point :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--point (bars point)
  "POINT, (INDEX . Y), as [TIME Y]."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type point (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (vector (financial-chart-detector--time bars (car point)) (cdr point)))

;; (financial-chart-detector--geometry :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--geometry (bars g)
  "Raw geometry G (bar indices) as event/v1 geometry over BARS."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type g (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond ((plist-member g :at)
         (list :at (financial-chart-detector--time bars (plist-get g :at)) :y (plist-get g :y)))
        ((plist-member g :levels)
         (append (list :levels (vconcat (mapcar (lambda (l) (list :ratio (car l) :y (cdr l))) (plist-get g :levels)))
                       :from (financial-chart-detector--point bars (plist-get g :from))
                       :to (financial-chart-detector--point bars (plist-get g :to)))
                 (when (plist-get g :anchor)
                   (list :anchor (financial-chart-detector--point bars (plist-get g :anchor))))))
        ((plist-member g :points)
         (list :points (vconcat (mapcar (lambda (p) (financial-chart-detector--point bars p))
                                        (plist-get g :points)))))
        (t (list :y (plist-get g :y)
                 :from (financial-chart-detector--time bars (plist-get g :from))
                 :to (financial-chart-detector--time bars (plist-get g :to))))))

;; (financial-chart-detector--finish :: (function ((or nil string symbol) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--finish (name params bars raw)
  "RAW events of detector NAME with PARAMS over BARS as event/v1 plists.
Ids are NAME@TIME, with #2, #3 ... for a second event on one bar."
  (cl-check-type name (or null string symbol))
  (cl-check-type params (or null list hash-table vector string symbol))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type raw (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar
     (lambda (e)
       (let* ((i (plist-get e :index)) (c (plist-get e :confirmed))
              (base (format "%s@%s" name (financial-chart-detector--time bars i)))
              (k (cl-incf (gethash base seen 0))))
         (list :id (if (> k 1) (format "%s#%d" base k) base)
               :detector (symbol-name name)
               :params (cl-loop for (k v) on params by #'cddr
                                append (list k (cond ((null v) :null) ((listp v) (vconcat v)) (t v))))
               :index i :time (financial-chart-detector--time bars i)
               :confirmed_index c :confirmed_time (financial-chart-detector--time bars c)
               :direction (symbol-name (plist-get e :direction))
               :strength (float (max 0 (min 1 (plist-get e :strength))))
               :geometry (financial-chart-detector--geometry bars (plist-get e :geometry))
               :evidence (plist-get e :evidence))))
     (sort (copy-sequence raw)
           (lambda (a b) (or (< (plist-get a :confirmed) (plist-get b :confirmed))
                             (and (= (plist-get a :confirmed) (plist-get b :confirmed))
                                  (< (plist-get a :index) (plist-get b :index)))))))))

;;; Bars

;; (financial-chart-detector--bars :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--bars (bars needs)
  "BARS (a list or vector of bar/v1 plists) as a vector.
INVALID_BAR when a bar lacks a number for a field of NEEDS (symbols,
default open high low close)."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type needs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((v (vconcat bars))
        (keys (mapcar (lambda (f) (intern (concat ":" (symbol-name f)))) (or needs '(open high low close)))))
    (seq-do-indexed
     (lambda (b i)
       (dolist (k keys)
         (unless (numberp (plist-get b k))
           (financial-chart-detection-fail (format "/bars/%d/%s" i (substring (symbol-name k) 1))
                                           "INVALID_BAR" "Bar %d needs a number %s" i
                                           (substring (symbol-name k) 1)))))
     v)
    v))

;;; Bars identity

;; (financial-chart-bars-id :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-bars-id (bars)
  "A content hash of BARS: the first 16 hex digits of the SHA-256 of their
canonical rows (time, open, high, low, close, volume), so the same bars
have the same id however they were read."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (substring
   (secure-hash 'sha256
                (mapconcat (lambda (b)
                             (mapconcat (lambda (k) (format "%S" (plist-get b k)))
                                        '(:time :open :high :low :close :volume) ","))
                           (append bars nil) "\n"))
   0 16))

;;; Checking bars (M0)

;; (financial-chart-check-bars :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-check-bars (bars)
  "Problems with BARS before anything is computed: a list of
\(:index I :field F :problem TEXT), empty when the bars are sound.
Checks numbers, high >= low, open and close within high..low, times
rising and not repeated, and volume not negative."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((v (vconcat bars)) problems prev)
    (dotimes (i (length v))
      (let* ((b (aref v i))
             (num (lambda (k) (let ((x (plist-get b k))) (and (numberp x) x))))
             (o (funcall num :open)) (h (funcall num :high)) (l (funcall num :low)) (c (funcall num :close))
             (time (plist-get b :time)) (vol (plist-get b :volume))
             (add (lambda (field text) (push (list :index i :field field :problem text) problems))))
        (dolist (k '(:open :high :low :close))
          (unless (funcall num k) (funcall add (substring (symbol-name k) 1) "not a number")))
        (when (and h l (< h l)) (funcall add "high" "below the low"))
        (when (and o h l (or (> o h) (< o l))) (funcall add "open" "outside high..low"))
        (when (and c h l (or (> c h) (< c l))) (funcall add "close" "outside high..low"))
        (when (and (numberp vol) (< vol 0)) (funcall add "volume" "negative"))
        (when (and time prev)
          (let ((a (if (stringp prev) prev (format "%020d" prev)))
                (z (if (stringp time) time (format "%020d" time))))
            (cond ((equal a z) (funcall add "time" "repeats the bar before"))
                  ((string< z a) (funcall add "time" "earlier than the bar before")))))
        (setq prev time)))
    (nreverse problems)))

;; (financial-chart-check-bars-verb :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-check-bars-verb (bars)
  "`financial-chart-check-bars' in the chart/v1 envelope with the bars' id."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((problems (financial-chart-check-bars bars)) (v (vconcat bars)))
    (append (list :contract "chart/v1" :ok (if problems :false t))
            (when problems (list :reason "INVALID_BAR"
                                 :evidence (list :path (format "/bars/%d/%s" (plist-get (car problems) :index)
                                                               (plist-get (car problems) :field)))))
            (list :data (list :bars-id (if (> (length v) 0) (financial-chart-bars-id v) :null)
                              :n (length v)
                              :first (if (> (length v) 0) (financial-chart-detector--time v 0) :null)
                              :last (if (> (length v) 0) (financial-chart-detector--time v (1- (length v))) :null)
                              :problems (vconcat (seq-take problems 20)))
                  :next (vector "(financial-chart-detect NAME BARS)")))))

;;; The verb

;; (financial-chart-detect :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(cl-defun financial-chart-detect (name bars &optional params &key since limit)
  "Events of detector NAME over BARS with PARAMS, oldest confirmation first.
NAME is a symbol or string; BARS a list or vector of bar/v1 plists;
PARAMS a plist (or parsed JSON object) of the detector's parameters.
SINCE keeps events confirmed in the last SINCE bars (an integer) or at
or after a time (a string); LIMIT keeps the last LIMIT.  Signal
`financial-chart-invalid-detection' with :code and :path."
  (cl-check-type name (or null string symbol))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type params (or null list hash-table vector string symbol))
  (cl-check-type since (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type limit (or null integer))
  (let* ((entry (financial-chart-detector--entry name "/detector"))
         (name (if (stringp name) (intern name) name))
         (params (financial-chart-detector-params name params))
         (v (financial-chart-detector--bars bars (plist-get entry :needs)))
         (key (and financial-chart-detect-memo (> (length v) 0)
                   (list (financial-chart-bars-id v) name params (plist-get entry :generation))))
         (cached (and key (gethash key financial-chart-detect--memo)))
         (events (cond ((zerop (length v)) nil)
                       (cached (car cached))
                       (t (financial-chart-detector--finish name params v (funcall (plist-get entry :fn) v params)))))
         (n (length v)))
    (setq financial-chart-detect--last-cached (and cached t))
    (when (and key (not cached))
      (puthash key (list events) financial-chart-detect--memo)
      (push key financial-chart-detect--memo-order)
      (when (> (length financial-chart-detect--memo-order) financial-chart-detect-memo-size)
        (remhash (car (last financial-chart-detect--memo-order)) financial-chart-detect--memo)
        (setq financial-chart-detect--memo-order (butlast financial-chart-detect--memo-order))))
    (when since
      (setq events (seq-filter (lambda (e)
                                 (if (integerp since) (>= (plist-get e :confirmed_index) (- n since))
                                   (not (string< (format "%s" (plist-get e :confirmed_time)) since))))
                               events)))
    (when (and limit (> (length events) limit))
      (setq events (last events limit)))
    events))

;; (financial-chart-detect-verb :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil int)) mixed))
(defun financial-chart-detect-verb (name bars &optional params since limit)
  "`financial-chart-detect' answered in the chart/v1 envelope.
Return (:contract \"chart/v1\" :ok t :data (:events [...]) :next [...]
:cost (:ms :bars :events)), or :ok :false with :reason and :evidence."
  (cl-check-type name (or null string symbol))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type params (or null list hash-table vector string symbol))
  (cl-check-type since (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type limit (or null integer))
  (let ((start (float-time)))
    (condition-case err
        (let ((events (financial-chart-detect name bars params :since since :limit limit)))
          (list :contract "chart/v1" :ok t
                :data (list :detector (format "%s" name) :events (vconcat events))
                :next (vector (format "(financial-chart-detector-describe '%s)" name))
                :cost (list :ms (round (* 1000 (- (float-time) start))) :bars (length bars)
                            :events (length events)
                            :cached (if financial-chart-detect--last-cached t :false))))
      (financial-chart-invalid-detection
       (list :contract "chart/v1" :ok :false :reason (plist-get (cddr err) :code)
             :message (cadr err) :evidence (list :path (plist-get (cddr err) :path))
             :next (vector "(financial-chart-detector-names)"))))))

;;; Describe and lint

;; (financial-chart-detector-describe :: (function ((or nil string symbol)) mixed))
(defun financial-chart-detector-describe (name)
  "Detector NAME as JSON-ready data: its metadata without the function."
  (cl-check-type name (or null string symbol))
  (let ((entry (financial-chart-detector--entry name "/detector")))
    (append (list :name (format "%s" name))
            (cl-loop for (k v) on entry by #'cddr
                     unless (eq k :fn)
                     append (list k (pcase k
                                      (:params (vconcat (mapcar (lambda (s)
                                                                  (cl-loop for (pk pv) on s by #'cddr
                                                                           append (list pk (if (symbolp pv) (format "%s" pv)
                                                                                             (if (listp pv) (vconcat pv) pv)))))
                                                                v)))
                                      ((or :needs :invariance :deviations :oracle-params)
                                       (if (and (listp v) (keywordp (car v))) v (vconcat (mapcar (lambda (x) (format "%s" x)) v))))
                                      (_ (if (and v (symbolp v) (not (keywordp v))) (symbol-name v) v))))))))

(declare-function financial-chart-evidence-verdict "financial-chart-evaluate" (name &optional directory))

;; (financial-chart-detector-describe-with-verdict :: (function ((or nil string symbol)) mixed))
(defun financial-chart-detector-describe-with-verdict (name)
  "`financial-chart-detector-describe' of NAME with its evidence :verdict."
  (cl-check-type name (or null string symbol))
  (append (financial-chart-detector-describe name)
          (list :verdict (or (and (fboundp 'financial-chart-evidence-verdict)
                                  (financial-chart-evidence-verdict (format "%s" name)))
                             '(:status "untested")))))

;; (financial-chart-detectors-describe :: (function () mixed))
(defun financial-chart-detectors-describe ()
  "Every detector as JSON-ready data, by name."
  (vconcat (mapcar #'financial-chart-detector-describe-with-verdict (financial-chart-detector-names))))

;; (financial-chart-detector--lag-valid-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector--lag-valid-p (lag params)
  "Whether LAG is an integer, variable, or named parameter in PARAMS."
  (cl-check-type lag (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type params (or null number symbol string list vector hash-table marker buffer process window overlay char-table cons record function))
  (cond ((integerp lag) 'integer)
        ((eq lag 'variable) 'variable)
        ((symbolp lag)
         (if (cl-find lag params :key (lambda (s) (plist-get s :name)))
             'parameter nil))))

;; (financial-chart-detector-lint :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-detector-lint (&optional root)
  "Problems with the registry as (NAME . MESSAGE), empty when clean.
Every entry needs :kind, a :definition citing its source (a year or
TradingView), a :lag, typed :params, an explicit :invariance and an
:example file under ROOT (default `financial-chart-root')."
  (cl-check-type root (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop for entry in financial-chart-detector-registry
           for example-root = (if root root financial-chart-root)
             append
             (let ((name (car entry)) (e (cdr entry)))
               (delq nil
                     (list
                              (unless (plist-get e :kind) (cons name "no :kind"))
                              (unless (and (stringp (plist-get e :definition))
                                           (string-match-p "\\(?:(?[12][0-9]\\{3\\}\\)\\|TradingView\\|Pine"
                                                           (plist-get e :definition)))
                                (cons name ":definition does not cite a source (a year or TradingView)"))
                              (unless (financial-chart-detector--lag-valid-p
                                       (plist-get e :lag) (plist-get e :params))
                                (cons name ":lag is not an integer, a parameter or variable"))
                              (cl-loop for s in (plist-get e :params)
                                       unless (memq (plist-get s :type) financial-chart-detector-param-types)
                                       return (cons name (format "parameter %s has no valid :type" (plist-get s :name))))
                              (unless (and (plist-member e :invariance)
                                           (cl-subsetp (plist-get e :invariance) '(scale shift)))
                                (cons name ":invariance is not a subset of (scale shift)"))
                              (cl-loop for (params . inv) in (plist-get e :variants)
                                       for bad = (or (condition-case err (progn (financial-chart-detector-params name params) nil)
                                                       (financial-chart-invalid-detection (cadr err)))
                                                     (unless (cl-subsetp inv '(scale shift)) "invariance not a subset of (scale shift)"))
                                       when bad return (cons name (format ":variants %S: %s" params bad)))
                       (unless (and (stringp (plist-get e :example))
                                    (file-readable-p (expand-file-name (plist-get e :example) example-root)))
                         (cons name (format ":example %S is not a readable file" (plist-get e :example)))))))))

(provide 'financial-chart-detector-api)
;;; financial-chart-detector-api.el ends here
