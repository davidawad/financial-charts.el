;;; financial-chart-eas-summarize.el --- a composed chart's scene digest for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `financial-chart-summarize' (fc-gty.8, docs/design/markups.md
;; "Reading a chart without looking at it") reads what a composed chart
;; shows as a few hundred tokens of data:
;;
;;   {"bars-id": "...", "last": {"time", "close"},
;;    "levels": [{"id", "y", "side", "distance_pct", "touches"}],
;;    "fib": {"nearest": {"ratio", "y"}, "swing": [FROM, TO]},
;;    "recent_events": [{"id", "bars_ago", "direction", "strength"}],
;;    "series_state": {"sma-7": {"value", "state": "up"}, "rsi": {"value", "state": "overbought"}},
;;    "evidence": {"pattern.hammer": {"status": "untested"}},  (recent events' detectors)
;;    "text": "Close 134.76 ..."}
;;
;; Levels come from the chart's support-resistance annotations, the
;; Fibonacci swing from its fibonacci annotations, events from every
;; detector-backed annotation (`financial-chart-chart-events') confirmed
;; in the last SINCE bars, series states from
;; `financial-chart-series-state-functions' (by indicator) or the
;; defaults: a bounded oscillator against its reference levels, anything
;; else by its slope over the last 5 bars.  Evidence comes from
;; `financial-chart-evidence-verdict-function' (the newest evidence/v1
;; record, fc-gty.9), else "untested".

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'financial-chart-detector-api)
(require 'financial-chart-patterns)
(require 'financial-chart-eas-series)
(require 'financial-chart-eas-catalog)
(require 'financial-chart-eas-presets)
(require 'financial-chart-eas-markups)
(require 'financial-chart-evaluate)

(eval-when-compile
  (defvar financial-chart-compose-read)
  (defvar financial-chart-compose--bars)
  (defvar financial-chart-compose--pane-series))
(declare-function financial-chart-compose-read "financial-chart-eas-compose")
(declare-function financial-chart-compose--bars "financial-chart-eas-compose")
(declare-function financial-chart-compose--pane-series "financial-chart-eas-compose")

;; (financial-chart-series-reference-levels :: mixed)
(defvar financial-chart-series-reference-levels
  '(("rsi" 70 30) ("money-flow-index" 80 20) ("stochastic" 80 20) ("williams-r" -20 -80)
    ("ultimate-oscillator" 70 30))
  "Overbought and oversold levels of bounded oscillators, by indicator.")

;; (financial-chart-series-state-functions :: mixed)
(defvar financial-chart-series-state-functions
  '(("adx" . financial-chart-summarize--adx-state)
    ("dmi" . financial-chart-summarize--adx-state))
  "Indicator name to a function of (VALUES BARS) returning a state string.
An indicator not listed uses `financial-chart-series-reference-levels'
or its slope.")

;; (financial-chart-evidence-verdict-function :: mixed)
(defvar financial-chart-evidence-verdict-function #'financial-chart-evidence-verdict
  "Function of a detector name returning its evidence plist, or nil (untested).
Default: the newest record in `financial-chart-evidence-directory'.")

;; (financial-chart-summarize--adx-state :: (function ((or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--adx-state (values _bars)
  "Trending when the last of VALUES is 25 or more, else ranging."
  (cl-check-type values (or null list vector hash-table record))
  (let ((v (car (last (delq nil (append values nil))))))
    (and v (if (>= v 25) "trending" "ranging"))))

;; (financial-chart-summarize--slope-state :: (function ((or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--slope-state (values bars)
  "up, down or flat: the last of VALUES against 5 bars before, in average ranges."
  (cl-check-type values (or null list vector hash-table record))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((v (vconcat values)) (n (length v)) (k 5))
    (when (and (> n k) (aref v (1- n)) (aref v (- n 1 k)))
      (let* ((ranges (mapcar (lambda (offset)
                               (let ((bar (nth (+ (- n k) offset) bars)))
                                 (- (plist-get bar :high) (plist-get bar :low))))
                             (number-sequence 0 (1- k))))
             (range (/ (apply #'+ ranges) (float k)))
             (slope (/ (- (aref v (1- n)) (aref v (- n 1 k))) (* k (if (> range 0) range 1.0)))))
        (cond ((> slope 0.05) "up") ((< slope -0.05) "down") (t "flat"))))))

;; (financial-chart-summarize--state :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--state (indicator values bars)
  "The state of series VALUES of INDICATOR over BARS."
  (cl-check-type indicator (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type values (or null list vector hash-table record))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((fn (cdr (assoc indicator financial-chart-series-state-functions)))
        (levels (cdr (assoc indicator financial-chart-series-reference-levels)))
        (last (car (last (delq nil (append values nil))))))
    (cond (fn (funcall fn values bars))
          ((and levels last) (cond ((>= last (car levels)) "overbought")
                                   ((<= last (cadr levels)) "oversold")
                                   (t "neutral")))
          (t (financial-chart-summarize--slope-state values bars)))))

;; (financial-chart-summarize--annotations :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--annotations (chart type)
  "Every annotation of TYPE in CHART's panes."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type type (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop for pane in (cons (financial-chart-series-get chart :price)
                             (append (financial-chart-series-get chart :panes) nil))
           append (seq-filter (lambda (a) (equal (financial-chart-series-get a :type) type))
                              (append (financial-chart-series-get pane :annotations) nil))))

;; (financial-chart-summarize--fib-params :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) (or nil (list mixed))))
(defun financial-chart-summarize--fib-params (annotation)
  "The detector parameters from Fibonacci ANNOTATION."
  (cl-check-type annotation (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((keys '(:window :levels)) result)
    (while keys
      (let ((key (pop keys)))
        (when (plist-member annotation key)
          (setq result (append result (list key (plist-get annotation key)))))))
    result))

;; (financial-chart-summarize--round :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--round (x)
  "X to 2 decimals."
  (cl-check-type x (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (numberp x) (/ (fround (* (float x) 100)) 100.0)))

(eval-when-compile (defvar financial-chart-live-view-chart))
(defvar eas-views)
(declare-function financial-chart-live-view-chart "financial-chart-eas-live")

;; (financial-chart-summarize--source :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--source (chart)
  "CHART as a description: an open view's name gives the chart behind it."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (or (and (stringp chart) (boundp 'eas-views) (gethash chart eas-views)
           (or (financial-chart-live-view-chart chart)
               (financial-chart-series-fail "" "NOT_A_FINANCIAL_CHART"
                                            "View %s was not composed by financial-chart" chart)))
      (financial-chart-compose-read chart)))

;; (financial-chart-summarize :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(cl-defun financial-chart-summarize (chart &key (since 20) (max-events 8))
  "A scene digest of CHART: what it shows.
CHART is a description (a plist, JSON text or file) or the name of an
open eas view of a composed chart, read from its current rows.  SINCE is
how many bars back counts as recent (20); MAX-EVENTS caps the recent
events (8).  Pure for a description."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type since (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type max-events (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((chart (financial-chart-presets-apply (financial-chart-summarize--source chart)))
         (bars (car (financial-chart-compose--bars chart)))
         (v (vconcat bars)) (n (length v))
         (last-bar (aref v (1- n)))
         (close (plist-get last-bar :close))
         (expanded (financial-chart-catalog-expand chart bars))
         ;; Levels.
         (levels (cl-loop for a in (financial-chart-summarize--annotations chart "support-resistance")
                          append (financial-chart-support-resistance
                                  bars :left (financial-chart-series-get a :left)
                                  :right (financial-chart-series-get a :right)
                                  :atr (financial-chart-series-get a :atr)
                                  :tolerance (financial-chart-series-get a :tolerance)
                                  :max (or (financial-chart-series-get a :max) 4))))
         (levels (mapcar (lambda (l)
                           (list :id (plist-get l :id)
                                 :y (financial-chart-summarize--round (plist-get l :price))
                                 :side (if (< (plist-get l :price) close) "below" "above")
                                 :distance_pct (financial-chart-summarize--round
                                                (* 100 (/ (- (plist-get l :price) close) close)))
                                 :touches (plist-get l :touches)))
                         (sort levels (lambda (a b) (< (abs (- (plist-get a :price) close))
                                                       (abs (- (plist-get b :price) close)))))))
         ;; Fibonacci.
         (fib-a (car (financial-chart-summarize--annotations chart "fibonacci")))
         (fib (when fib-a
                (let* ((e (car (last (financial-chart-detect
                                      "fib.retracement" v
                                      (financial-chart-summarize--fib-params fib-a)))))
                       (g (plist-get e :geometry))
                       (nearest (car (sort (append (plist-get g :levels) nil)
                                           (lambda (a b) (< (abs (- (plist-get a :y) close))
                                                            (abs (- (plist-get b :y) close))))))))
                  (when e
                    (list :nearest (list :ratio (plist-get nearest :ratio)
                                         :y (financial-chart-summarize--round (plist-get nearest :y)))
                          :swing (vector (aref (plist-get g :from) 0) (aref (plist-get g :to) 0)))))))
         ;; Events.
         (events (seq-remove (lambda (e) (or (string-prefix-p "constant." (plist-get e :detector))
                                             (member (plist-get e :detector) '("level.auto-sr" "fib.retracement"))))
                             (financial-chart-chart-events chart)))
         (recent (seq-filter (lambda (e) (>= (plist-get e :confirmed_index) (- n since))) events))
         (recent (seq-take (sort recent (lambda (a b) (> (plist-get a :index) (plist-get b :index)))) max-events))
         (recent (mapcar (lambda (e) (list :id (plist-get e :id) :bars_ago (- n 1 (plist-get e :index))
                                           :direction (plist-get e :direction)
                                           :strength (financial-chart-summarize--round (plist-get e :strength))))
                         recent))
         ;; Series.
         (series (cl-loop for pane in (cons (financial-chart-series-get expanded :price)
                                            (append (financial-chart-series-get expanded :panes) nil))
                          for i from 0
                          append (financial-chart-compose--pane-series pane bars (format "/s/%d" i))))
         (states (cl-loop for s in series
                          for values = (plist-get s :values)
                          for value = (car (last (delq nil (append values nil))))
                          when value
                          append (list (intern (concat ":" (plist-get s :id)))
                                       (list :value (financial-chart-summarize--round value)
                                             :state (or (financial-chart-summarize--state
                                                         (car (plist-get s :key)) values bars)
                                                        :null)))))
         ;; Evidence.
         (detectors (delete-dups (mapcar (lambda (e) (car (split-string (plist-get e :id) "@"))) recent)))
         (evidence (cl-loop for d in detectors
                            append (list (intern (concat ":" d))
                                         (or (and financial-chart-evidence-verdict-function
                                                  (funcall financial-chart-evidence-verdict-function d))
                                             (list :status "untested")))))
         (time (financial-chart-detector--time v (1- n))))
    (list :bars-id (financial-chart-bars-id bars)
          :last (list :time time :close close)
          :levels (vconcat levels)
          :fib (or fib :null)
          :recent_events (vconcat recent)
          :series_state states
          :evidence evidence
          :text (financial-chart-summarize--text close levels fib recent states evidence))))

;; (financial-chart-summarize--text :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed) record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--text (close levels fib recent states evidence)
  "One paragraph of the digest: CLOSE, LEVELS, FIB, RECENT, STATES, EVIDENCE."
  (cl-check-type close (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type levels (or null number list vector record))
  (cl-check-type fib (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type recent (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type states (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type evidence (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((below (seq-find (lambda (l) (equal (plist-get l :side) "below")) levels))
         (above (seq-find (lambda (l) (equal (plist-get l :side) "above")) levels))
         (pairs (seq-partition states 2))
         (osc (delq nil
                    (mapcar (lambda (pair)
                              (let ((k (car pair)) (v (cadr pair)))
                                (when (member (plist-get v :state) '("overbought" "oversold"))
                                  (format "%s %s %s" (substring (symbol-name k) 1) (plist-get v :value)
                                          (plist-get v :state)))))
                            pairs)))
         (trend (delq nil
                      (mapcar (lambda (pair)
                                (let ((k (car pair)) (v (cadr pair)))
                                  (when (member (plist-get v :state) '("up" "down"))
                                    (format "%s %s" (substring (symbol-name k) 1) (plist-get v :state)))))
                              pairs)))
         (event (car recent)))
    (string-join
     (delq nil
           (list (format "Close %s%s." close
                         (cond ((and below above) (format " between support %s (%d touches, %s%%) and resistance %s (%d, +%s%%)"
                                                          (plist-get below :y) (plist-get below :touches) (plist-get below :distance_pct)
                                                          (plist-get above :y) (plist-get above :touches) (plist-get above :distance_pct)))
                               (below (format ", above every level; nearest support %s (%d touches, %s%%)"
                                              (plist-get below :y) (plist-get below :touches) (plist-get below :distance_pct)))
                               (above (format ", below every level; nearest resistance %s (%d touches, +%s%%)"
                                              (plist-get above :y) (plist-get above :touches) (plist-get above :distance_pct)))
                               (t "")))
                 (when fib (format "Nearest Fibonacci level %s%% at %s."
                                   (financial-chart-summarize--round (* 100 (plist-get (plist-get fib :nearest) :ratio)))
                                   (plist-get (plist-get fib :nearest) :y)))
                 (when osc (concat (string-join osc ", ") "."))
                 (when trend (concat (string-join trend ", ") "."))
                 (when event
                   (let ((d (car (split-string (plist-get event :id) "@"))))
                     (format "Last event: %s %d bars ago (%s)." d (plist-get event :bars_ago)
                             (plist-get (plist-get evidence (intern (concat ":" d))) :status))))))
     " ")))

;; (financial-chart-summarize-verb :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize-verb (chart &optional since)
  "`financial-chart-summarize' of CHART (a description or a view's name) in
the chart/v1 envelope with its cost."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type since (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((start (float-time)))
    (condition-case err
        (let ((digest (apply #'financial-chart-summarize
                             (list chart :since (or since 20) :max-events 8))))
          (list :contract "chart/v1" :ok t :data digest
                :next ["(financial-chart-chart-events CHART)" "(financial-chart-expand CHART)"]
                :cost (list :ms (round (* 1000 (- (float-time) start)))
                            :events (length (plist-get digest :recent_events)))))
      (error (list :contract "chart/v1" :ok :false
                   :reason (or (plist-get (cddr err) :code) (symbol-name (car err)))
                   :message (if (stringp (cadr err)) (cadr err) (error-message-string err))
                   :evidence (list :path (or (plist-get (cddr err) :path) :null)))))))

;; (financial-chart-summarize--agent-verb :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-summarize--agent-verb (pos opts)
  "Answer summarize VIEW (first of POS) for the eas agent door; OPTS :since."
  (cl-check-type pos (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type opts (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((id (format "%s" (eas-agent-arg-required pos 0 "a view id (see views)" "summarize")))
         (answer (financial-chart-summarize-verb id (eas-agent-arg-number opts :since))))
    (if (eq (plist-get answer :ok) t)
        (eas-agent-ok (plist-get answer :data) (eas-agent-live-cmd "markups" id))
      (eas-agent-fail (plist-get answer :reason) (plist-get answer :evidence) nil
                      (eas-agent-live-cmd "views")))))

(eval-when-compile
  (defvar eas-agent-register-verb)
  (defvar eas-agent-ok)
  (defvar eas-agent-fail)
  (defvar eas-agent-live-cmd)
  (defvar eas-agent-arg-required)
  (defvar eas-agent-arg-number))
(declare-function eas-agent-register-verb "eas-agent-core")
(declare-function eas-agent-ok "eas-agent-core")
(declare-function eas-agent-fail "eas-agent-core")
(declare-function eas-agent-live-cmd "eas-agent-core")
(declare-function eas-agent-arg-required "eas-agent-core")
(declare-function eas-agent-arg-number "eas-agent-core")

(with-eval-after-load 'eas-agent-core
  (eas-agent-register-verb
   "summarize" #'financial-chart-summarize--agent-verb :live t
   :doc "Scene digest of a financial-chart VIEW: levels, Fibonacci, recent events, series states"
   :usage "summarize VIEW [--since N]" :options '(:since)))

(provide 'financial-chart-eas-summarize)
;;; financial-chart-eas-summarize.el ends here
