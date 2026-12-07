;;; financial-chart-eas-parity.el --- Check that eas templates plot financial-chart's numbers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Every financial-chart kind is drawn by an eas template.  Some
;; templates compute in Vega-Lite what financial-chart also computes in
;; Lisp (drawdowns, breakevens, return statistics, cumulative depth,
;; volume per level).  `financial-chart-eas-parity' checks, as data,
;; that a template plots the same numbers as financial-chart's own
;; functions; `financial-chart-eas-parity-checks' maps each kind to its
;; check.

;;; Code:

(require 'cl-lib)
(require 'eas)
(require 'financial-chart-plot)
(require 'financial-chart-indicators)
(require 'financial-chart-returns)
(require 'financial-chart-multi)
(require 'financial-chart-matrix)
(require 'financial-chart-depth)
(require 'financial-chart-payoff-curves)
(require 'financial-chart-risk-contribution)
(require 'financial-chart-scenario-heatmap)
(require 'financial-chart-greeks)
(require 'financial-chart-risk-profile)
(require 'financial-chart-frontier)

;; (financial-chart-eas-parity-checks :: mixed)
(defvar financial-chart-eas-parity-checks
  '((ohlc . financial-chart-eas--ohlc-parity)
    (area . financial-chart-eas--series-parity)
    (line . financial-chart-eas--series-parity)
    (sparkline . financial-chart-eas--series-parity)
    (payoff . financial-chart-eas--payoff-parity)
    (bars . financial-chart-eas--bars-parity)
    (multi . financial-chart-eas--multi-parity)
    (payoff-curves . financial-chart-eas--payoff-curves-parity)
    (drawdown . financial-chart-eas--drawdown-parity)
    (histogram . financial-chart-eas--histogram-parity)
    (heatmap . financial-chart-eas--heatmap-parity)
    (depth . financial-chart-eas--depth-parity)
    (risk-contribution . financial-chart-eas--risk-contribution-parity)
    (volume-profile . financial-chart-eas--volume-profile-parity)
    (scenario-heatmap . financial-chart-eas--scenario-heatmap-parity)
    (greeks-by-strike . financial-chart-eas--greeks-by-strike-parity)
    (frontier . financial-chart-eas--frontier-parity)
    (risk-profile . financial-chart-eas--risk-profile-parity))
  "KIND -> (FN DATA PROPS SCENE) returning checks (NAME EXPECTED ACTUAL)
of the numbers KIND's template plots against financial-chart's own.")

;; (financial-chart-eas--frontier-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--frontier-parity (data _props scene)
  "Check that frontier, method and current rows preserve supplied points."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((frontier (financial-chart-eas--rows scene "frontier"))
        (methods (financial-chart-eas--rows scene "methods"))
        (current (financial-chart-eas--rows scene "current portfolio")))
    (list (list "frontier risk" (mapcar (lambda (r) (plist-get r :risk))
                                         (seq-filter (lambda (r) (eq (plist-get r :kind) :frontier)) data))
                (mapcar (lambda (r) (plist-get r :risk)) frontier))
          (list "frontier return" (mapcar (lambda (r) (plist-get r :return))
                                           (seq-filter (lambda (r) (eq (plist-get r :kind) :frontier)) data))
                (mapcar (lambda (r) (plist-get r :return)) frontier))
          (list "method labels" (mapcar (lambda (r) (plist-get r :label))
                                        (seq-filter (lambda (r) (eq (plist-get r :kind) :method)) data))
                (mapcar (lambda (r) (plist-get r :label)) methods))
          (list "current portfolio" (mapcar (lambda (r) (list (plist-get r :label)
                                                               (plist-get r :risk)
                                                               (plist-get r :return)))
                                             (seq-filter (lambda (r) (eq (plist-get r :kind) :current)) data))
                (mapcar (lambda (r) (list (plist-get r :label) (plist-get r :risk)
                                          (plist-get r :return))) current)))))

;; (financial-chart-eas--rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--rows (scene mark)
  "The rows SCENE's MARK (an id) plots, as a list."
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type mark (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (append (plist-get (eas-scene-mark scene mark) :rows) nil))

;; (financial-chart-eas--column :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--column (scene mark field)
  "FIELD (a keyword) of each row of SCENE's MARK, nulls dropped."
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type mark (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type field (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (delq nil (mapcar (lambda (row) (let ((v (plist-get row field))) (and (numberp v) v)))
                    (financial-chart-eas--rows scene mark))))

;; (financial-chart-eas--same-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--same-p (a b)
  "Non-nil when A and B are equal, numbers within a relative 1e-9."
  (cl-check-type a (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type b (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond ((and (numberp a) (numberp b))
         (<= (abs (- a b)) (* 1e-9 (max 1.0 (abs a) (abs b)))))
        ((and (consp a) (consp b))
         (and (= (length a) (length b)) (cl-every #'financial-chart-eas--same-p a b)))
        (t (equal a b))))

;; (financial-chart-eas--series-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--series-parity (data props scene)
  "The plotted points and their range against financial-chart's summary."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((summary (financial-chart--data-summary 'series data props))
        (ys (financial-chart-eas--column scene "series" :y)))
    (list (list "points" (plist-get summary :points) (length (financial-chart-eas--rows scene "series")))
          (list "values" (financial-chart-series-values data) ys))))

;; (financial-chart-eas--payoff-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--payoff-parity (data _props scene)
  "P/L points and breakevens against `financial-chart-payoff-breakevens'."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list (list "pnl" (financial-chart-series-values data) (financial-chart-eas--column scene "payoff" :pnl))
        (list "breakevens" (financial-chart-payoff-breakevens data)
              (sort (financial-chart-eas--column scene "breakevens" :breakeven) #'<))))

;; (financial-chart-eas--bars-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--bars-parity (data _props scene)
  "Labels and values, in order."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list (list "bars" (mapcar (lambda (p) (list (format "%s" (car p)) (cdr p))) data)
              (mapcar (lambda (r) (list (plist-get r :label) (plist-get r :value)))
                      (financial-chart-eas--rows scene "bars")))))

;; (financial-chart-eas--multi-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--multi-parity (data props scene)
  "Each series' plotted values against `financial-chart-multi--prepare'."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rows (financial-chart-eas--rows scene "series")))
    (cl-loop for (label . values) in (financial-chart-multi--prepare data (plist-get props :normalize))
             collect (list (format "series %s" label) values
                           (cl-loop for r in rows
                                    when (equal (plist-get r :series) (format "%s" label))
                                    collect (plist-get r :value))))))

;; (financial-chart-eas--payoff-curves-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--payoff-curves-parity (data _props scene)
  "Every curve's P/L points."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rows (financial-chart-eas--rows scene "curves")))
    (cl-loop for (label . curve) in data
             collect (list (format "curve %s" label) (financial-chart-series-values curve)
                           (cl-loop for r in rows
                                    when (equal (plist-get r :curve) (format "%s" label))
                                    collect (plist-get r :pnl))))))

;; (financial-chart-eas--drawdown-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--drawdown-parity (data _props scene)
  "Running drawdowns against `financial-chart-drawdowns'."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list (list "drawdowns" (mapcar #'cdr (financial-chart-drawdowns data))
              (financial-chart-eas--column scene "drawdown" :drawdown))))

;; (financial-chart-eas--histogram-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--histogram-parity (data _props scene)
  "Return count, mean and sample deviation against financial-chart's."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((returns (financial-chart-returns data))
         (stats (financial-chart-returns--statistics returns))
         (row (car (financial-chart-eas--rows scene "mean"))))
    (list (list "returns" (length returns) (plist-get row :n))
          (list "mean" (car stats) (plist-get row :mean))
          (list "stdev" (cdr stats) (plist-get row :stdev)))))

;; (financial-chart-eas--heatmap-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--heatmap-parity (data _props scene)
  "Every cell, row-major."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list (list "cells" (apply #'append (plist-get data :rows))
              (financial-chart-eas--column scene "cells" :value))))

;; (financial-chart-eas--scenario-heatmap-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--scenario-heatmap-parity (data _props scene)
  "Spot/IV shocks, P/L and Greeks in every plotted scenario cell."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rows (financial-chart-eas--rows scene "cells")))
    (cl-loop for field in '(spot-shock iv-shock pnl delta gamma vega theta)
             collect (list (symbol-name field)
                           (mapcar (lambda (cell) (plist-get cell (intern (concat ":" (symbol-name field))))) data)
                           (mapcar (lambda (row) (plist-get row (intern (concat ":" (symbol-name field))))) rows)))))

;; (financial-chart-eas--depth-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--depth-parity (data _props scene)
  "Cumulative size per level against `financial-chart-depth--cumulative-levels'."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop for (side mark) in '((:bids "bids") (:asks "asks"))
           collect (list (format "cumulative %s" (substring (symbol-name side) 1))
                         (mapcar #'caddr (financial-chart-depth--cumulative-levels
                                          (financial-chart-depth--sorted-levels data side)))
                         (mapcar (lambda (r) (plist-get r :cumulative))
                                 (sort (financial-chart-eas--rows scene mark)
                                       (lambda (a b) (< (plist-get a :distance) (plist-get b :distance))))))))

;; (financial-chart-eas--risk-contribution-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--risk-contribution-parity (data props scene)
  "Grouped signed contributions against the diverging-bars template."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((bindings (financial-chart-risk-contribution--bindings data props))
         (expected (mapcar (lambda (row)
                             (list (plist-get row :label) (plist-get row :value)))
                           (append (plist-get bindings :data) nil)))
         (actual (mapcar (lambda (row)
                           (list (plist-get row :label) (plist-get row :value)))
                         (financial-chart-eas--rows scene "bars"))))
    (list (list "grouped contributions" expected actual))))

;; (financial-chart-eas--volume-profile-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--volume-profile-parity (data props scene)
  "Volume per level and the point of control against financial-chart's."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((profile (financial-chart-volume-profile data (or (plist-get props :bins) 24)))
        (rows (financial-chart-eas--rows scene "levels")))
    (list (list "volumes" (plist-get profile :volumes) (mapcar (lambda (r) (plist-get r :volume)) rows))
          (list "poc" (plist-get profile :poc)
                (cl-loop for r in rows when (eq (plist-get r :poc) t) return (plist-get r :bin))))))

;; (financial-chart-eas--greeks-by-strike-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--greeks-by-strike-parity (data _props _scene)
  "Each dollar Greek by expiry and strike against the resolved template rows."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((expected (sort
                    (cl-loop for row in data append
                             (cl-loop for greek in '(:delta :gamma :vega :theta)
                                      collect (list (plist-get row :expiry) (plist-get row :strike)
                                                    (substring (symbol-name greek) 1)
                                                    (plist-get row greek))))
                    (lambda (a b) (string-lessp (format "%S" a) (format "%S" b)))))
         (actual (sort
                  (cl-loop for expiry in (delete-dups (mapcar (lambda (row) (plist-get row :expiry)) data))
                           append
                           (let ((expiry-rows (cl-remove-if-not
                                               (lambda (row) (equal (plist-get row :expiry) expiry)) data)))
                             (mapcar (lambda (row) (list expiry (plist-get row :strike)
                                                         (plist-get row :greek) (plist-get row :dollars)))
                                     (financial-chart-eas--rows
                                      (financial-chart-eas-scene 'greeks-by-strike expiry-rows 'svg)
                                      "greeks"))))
                  (lambda (a b) (string-lessp (format "%S" a) (format "%S" b))))))
    (list (list "dollar Greeks by expiry and strike" expected actual))))

;; (financial-chart-eas--risk-profile-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--risk-profile-parity (data _props scene)
  "Expiry points, breakevens and T+0 curve against the risk-profile math."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((rows (financial-chart-eas--rows scene "expiry"))
         (regions (financial-chart-risk-profile-regions data))
         (t0 (cl-remove-if-not (lambda (row) (equal (plist-get row :series) "T+0"))
                               (financial-chart-eas--rows scene "curves"))))
    (list (list "expiry pnl"
                (cl-loop for r in regions append (mapcar #'cadr (plist-get r :points)))
                (mapcar (lambda (row) (plist-get row :pnl)) rows))
          (list "breakevens" (financial-chart-risk-profile-breakevens data)
                (cl-loop for r in (butlast regions)
                         collect (car (car (last (plist-get r :points))))))
          (list "T+0 pnl"
                (mapcar #'cadr (financial-chart-risk-profile-curve
                                data (plist-get data :date)))
                (mapcar (lambda (row) (plist-get row :pnl)) t0)))))

;; (financial-chart-eas--ohlc-parity :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--ohlc-parity (data _props scene)
  "Candles and each configured overlay against financial-chart's series."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((bars (financial-chart--window-bars data))
         (candles (financial-chart-eas--rows scene "candles")))
    (append
     (cl-loop for key in '(:open :high :low :close)
              collect (list (format "candles %s" (substring (symbol-name key) 1))
                            (mapcar (lambda (b) (plist-get b key)) bars)
                            (mapcar (lambda (r) (plist-get r key)) candles)))
     (cl-loop for series in (financial-chart--compute-series bars financial-chart-indicators)
              for i from 1
              ;; Overlay I is the price view's layer 1+I: after wicks and candles.
              collect (list (format "overlay %d" i) (delq nil (copy-sequence (plist-get series :series)))
                            (financial-chart-eas--column scene (format "price/%d" (1+ i)) :value))))))

;; (financial-chart-eas--parity-check :: (function ((or nil list) string (or nil symbol) (or nil list)) list))
(defun financial-chart-eas--parity-check (checks name pass properties)
  "Prepend one parity check named NAME to CHECKS.
PASS is non-nil for a matching result; PROPERTIES carries its evidence."
  (cl-check-type checks (or null list))
  (cl-check-type name string)
  (cl-check-type pass (or null symbol))
  (cl-check-type properties (or null list))
  (cons (append (list :check name :pass (and pass t)) properties) checks))

;; (financial-chart-eas-parity :: (function ((or nil symbol string) (or nil number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function) &rest (or nil number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function)) mixed))
(defun financial-chart-eas-parity (kind &optional data &rest props)
  "Check that KIND's eas template plots what financial-chart computes.
DATA defaults to the kind's example.  Returns (:kind :template :pass
:checks), each check (:check NAME :pass BOOL [:expected E :actual A]):
the template resolves to the native subset, draws as text and svg, and
every :parity number matches financial-chart's own computation."
  (cl-check-type kind (or null symbol string))
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (let* ((check-fn (or (alist-get kind financial-chart-eas-parity-checks)
                       (signal 'financial-chart-unknown-kind
                               (list (format "%S has no parity check; checked kinds: %s" kind
                                             (mapconcat (lambda (e) (symbol-name (car e)))
                                                        financial-chart-eas-parity-checks ", "))
                                     :code "unknown_kind" :kind kind))))
         (data (or data (plist-get (alist-get (plist-get (financial-chart--kind kind) :shape)
                                              financial-chart-shapes)
                                   :example)))
         checks)
    (condition-case err
        (let* ((resolved (financial-chart-eas-resolve kind data props))
               (unsupported (eas-spec-unsupported resolved)))
          (setq checks (financial-chart-eas--parity-check
                        checks "native" (null unsupported)
                        (list :detail (mapcar (lambda (f) (plist-get f :path)) unsupported))))
          (let ((scene (financial-chart-eas-scene kind data 'svg props)))
            (setq checks (financial-chart-eas--parity-check
                          checks "renders" (and (stringp (eas-svg-render scene))
                                                 (stringp (eas-text-render
                                                           (financial-chart-eas-scene kind data 'text props))))
                          nil))
            (dolist (c (funcall check-fn data props scene))
              (setq checks (financial-chart-eas--parity-check
                            checks (nth 0 c) (financial-chart-eas--same-p (nth 1 c) (nth 2 c))
                            (list :expected (nth 1 c) :actual (nth 2 c)))))))
      (error (setq checks (financial-chart-eas--parity-check
                           checks "renders" nil (list :detail (error-message-string err))))))
    (setq checks (nreverse checks))
    (list :kind kind :template (plist-get (financial-chart--kind kind) :template)
          :pass (cl-every (lambda (c) (plist-get c :pass)) checks) :checks checks)))

;; (financial-chart-eas-parity-doctor-checks :: (function () mixed))
(defun financial-chart-eas-parity-doctor-checks ()
  "Eager doctor rows: each kind's template plots financial-chart's numbers."
  (mapcar (lambda (entry)
            (let* ((result (financial-chart-eas-parity (car entry)))
                   (failed (cl-remove-if (lambda (c) (plist-get c :pass))
                                         (plist-get result :checks))))
              (financial-chart--check
               (format "kind %s template parity" (car entry)) (plist-get result :pass)
               (if failed
                   (format "mismatched: %s"
                           (mapconcat (lambda (c) (format "%s" (plist-get c :check))) failed ", "))
                 (format "template %s plots the same numbers" (plist-get result :template)))
               (format "(financial-chart-eas-parity '%s) shows expected and actual" (car entry)))))
          financial-chart-eas-parity-checks))

(provide 'financial-chart-eas-parity)
;;; financial-chart-eas-parity.el ends here
