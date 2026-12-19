;;; financial-chart-eas-compose.el --- declarative financial charts compiled to eas specs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The composition DSL (fc-gbo.2).  A chart is a JSON object (or the
;; same plist) the caller supplies; `financial-chart-compose' compiles
;; it to one plain eas (Vega-Lite) spec with the data inline:
;;
;;   {"title": "TSM daily",
;;    "bars": [{"time": "2026-08-20", "open": .., "high": .., "low": ..,
;;              "close": .., "volume": ..}, ...],
;;    "colors": {"up": "#26a69a", "down": "#ef5350"},
;;    "price": {"style": "candles",
;;              "series": [{"indicator": "sma", "params": [20]},
;;                         {"indicator": "sma", "params": [50], "dash": [4, 2]}],
;;              "fills": [{"between": ["sma-20", "sma-50"],
;;                         "above": "#26a69a", "below": "#ef5350"}]},
;;    "panes": [{"volume": true},
;;              {"series": ["rsi"], "rules": [30, 70],
;;               "fills": [{"between": ["rsi", 70], "color": "#ef5350"}]}]}
;;
;; The price pane draws a price style (`financial-chart-styles') with
;; overlays; each entry of "panes" is one more pane under it.  Every
;; pane shares the x axis, one crosshair and one zoom.  Bars with times
;; sit on a trading-time axis (one slot per bar, no weekend or overnight
;; gaps, date labels) unless "x": "calendar"
;; (`financial-chart-eas-trading-time').  Series, fills
;; and colours are `financial-chart-eas-series' and
;; `financial-chart-eas-palette'.  A bad description signals
;; `financial-chart-invalid-chart' with :code and the JSON :path.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'eas)
(require 'financial-chart-plot)
(require 'financial-chart-eas-palette)
(require 'financial-chart-eas-styles)
(require 'financial-chart-eas-series)
(require 'financial-chart-eas-shift)
(require 'financial-chart-overlay-indicators)
(require 'financial-chart-eas-catalog)
(require 'financial-chart-eas-annotations)
(require 'financial-chart-eas-markups)
(require 'financial-chart-eas-setups)
(require 'financial-chart-eas-presets)
(require 'financial-chart-eas-trading-time)
(require 'financial-chart-eas-labels)
(require 'financial-chart-eas-colours)
(require 'financial-chart-eas-themes)

;; (financial-chart-compose-pane-height :: mixed)
(defvar financial-chart-compose-pane-height 70
  "Default height of a pane under the price pane.")

;; (financial-chart-compose-price-height :: mixed)
(defvar financial-chart-compose-price-height 200
  "Default height of the price pane.")

;;; Bars

;; (financial-chart-compose--times-indexed-p :: (function ((or nil list)) mixed))
(defun financial-chart-compose--times-indexed-p (times)
  "Non-nil when TIMES has no timestamps and bars should use integer slots."
  (cl-check-type times (or null list))
  (not (seq-some (lambda (time) (and time t)) times)))

;; (financial-chart-compose--bars :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--bars (chart)
  "CHART's bars as a validated list of plists, and their x positions.
Return (BARS XS X-TYPE): XS are epoch ms when every bar has a time,
else bar indices."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((bars (append (financial-chart-series-get chart :bars) nil)))
    (unless bars
      (financial-chart-series-fail "/bars" "NO_BARS"
                                   "A chart needs \"bars\": [{open, high, low, close[, volume, time]}, ...]"))
    (1value
     (condition-case err
         (financial-chart-validate 'ohlc bars)
       (financial-chart-invalid-data
        (let* ((index (plist-get (cddr err) :index))
               ;; A bad or missing time is the DSL's own INVALID_TIME.
               (time (equal (format "%s" (plist-get (cddr err) :field)) "time")))
          (signal 'financial-chart-invalid-chart
                  (list (cadr err) :code (if time "INVALID_TIME" "INVALID_BAR") :index index
                        :path (format "/bars/%s%s" (or index "") (if time "/time" ""))))))))
    ;; `financial-chart-validate' rejects :null for an optional volume, so
    ;; no validated row can take a separate normalization branch here.
    (let* ((times (mapcar (lambda (b) (financial-chart-series-get b :time)) bars)))
      (cond
       ((financial-chart-compose--times-indexed-p times)
        (list bars (number-sequence 0 (1- (length bars))) "quantitative"))
       (t (let ((xs (cl-loop for time in times
                             collect (eas-time-parse time))))
            ;; Indicators see epoch ms (calendar pivots bucket by it).
            (list (cl-mapcar (lambda (b x) (plist-put (copy-sequence b) :time x)) bars xs)
                  xs "temporal")))))))

;; (financial-chart-compose--rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--rows (bars xs columns &optional dates)
  "One row per bar of BARS at XS with every (FIELD . VECTOR) of COLUMNS.
DATES, the bars' epoch ms on a trading-time axis, add a date field."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type xs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type columns (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type dates (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (vconcat
   (cl-loop for bar in bars for x in xs for i from 0
            collect (append (list :time x)
                            (when dates (list :date (aref dates i)))
                            (cl-loop for key in '(:open :high :low :close :volume)
                                     append (list key (or (plist-get bar key) :null)))
                            (cl-loop for (field . values) in columns
                                     append (list (intern (concat ":" field))
                                                  (or (aref values i) :null)))))))

;;; Layers

;; (financial-chart-compose--y-domain :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--y-domain (layers domain)
  "LAYERS with DOMAIN (a [LO HI] vector) on every quantitative y scale."
  (cl-check-type layers (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type domain (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if (not domain) layers
    (mapcar (lambda (layer)
              (let* ((enc (plist-get layer :encoding)) (y (plist-get enc :y)))
                (if (not (equal (plist-get y :type) "quantitative")) layer
                  (plist-put (copy-sequence layer) :encoding
                             (plist-put (copy-sequence enc) :y
                                        (plist-put (copy-sequence y) :scale
                                                   (list :domain (vconcat domain))))))))
            layers)))

;; (financial-chart-compose--series-layer :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--series-layer (ctx s legend)
  "A layer drawing series S of CTX; LEGEND is the pane's (LABELS . COLOURS)."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type s (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type legend (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((field (plist-get s :column))
         (style (plist-get s :style))
         (two-tone (and (equal style "histogram") (or (plist-get s :above) (plist-get s :below))))
         (colour (if two-tone
                     (list :condition (list :test (format "datum.%s >= 0" field)
                                            :value (or (plist-get s :above) (plist-get ctx :up)))
                           :value (or (plist-get s :below) (plist-get ctx :down)))
                   (list :datum (plist-get s :label) :type "nominal" :title :null
                         :scale (list :domain (vconcat (car legend)) :range (vconcat (cdr legend))))))
         (mark (pcase style
                 ("histogram" (financial-chart-styles-bar-mark (list :type "bar" :opacity 0.8)))
                 ("dots" (list :type "point" :filled t :size 12))
                 ("area" (list :type "area" :opacity 0.3))
                 (_ (financial-chart-styles-line-mark
                     "line" nil (or (plist-get s :width) 1.5) (plist-get s :dash)
                     :interpolate (if (equal style "step") "step-after" "linear"))))))
    (append
     (list :name (format "series-%s" (plist-get s :id)))
     (financial-chart-shift-layer-data ctx s)
     ;; A line keeps its null rows so eas breaks the path there: a series
     ;; with gaps (SuperTrend's legs) never draws a segment across one.
     (unless (equal (plist-get mark :type) "line")
       (list :transform (vector (list :filter (format "isValid(datum.%s)" field)))))
     (list :mark (cl-loop for (k v) on mark by #'cddr unless (null v) append (list k v))
           :encoding (list :x (financial-chart-styles-x ctx)
                           :y (financial-chart-styles-y field)
                           :color colour)))))

;; (financial-chart-compose--rule :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--rule (rule)
  "A reference rule layer of RULE: a number, or {y, color, dash, width}."
  (cl-check-type rule (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rule (if (numberp rule) (list :y rule) rule)))
    (financial-chart-styles-rule-layer
     (financial-chart-series-get rule :y)
     (or (financial-chart-series-get rule :color) "gray")
     (or (financial-chart-series-get rule :dash) [2 2])
     (financial-chart-series-get rule :width))))

;; (financial-chart-compose--hit :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--hit (ctx name series)
  "The invisible layer NAME the crosshair snaps to, with the readout of SERIES."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type name (or null string symbol))
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (list :name name
        :mark (list :type "rule" :opacity 0)
        :encoding
        (list :x (financial-chart-styles-x ctx)
              :tooltip
              (vconcat
               (list (if (plist-get ctx :times) '(:field "date" :type "temporal" :title "date")
                       (list :field "time" :type (plist-get ctx :x-type) :title "date")))
               (mapcar (lambda (f) (list :field f :type "quantitative"))
                       (if (plist-get ctx :volume) '("open" "high" "low" "close" "volume")
                         '("open" "high" "low" "close")))
               (mapcar (lambda (s) (list :field (plist-get s :column) :type "quantitative"
                                         :format ".2f" :title (plist-get s :label)))
                       series)))))

;; (financial-chart-compose--crosshair-rule :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--crosshair-rule (ctx)
  "The rule drawn at the crosshair's bar in CTX."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list :transform (vector (list :filter (list :param "crosshair" :empty :false)))
        :mark (list :type "rule" :color "gray" :strokeDash [2 2])
        :encoding (list :x (financial-chart-styles-x ctx))))

;;; Panes

;; (financial-chart-compose--two-tone-histogram-p :: (function ((or nil list hash-table record)) mixed))
(defun financial-chart-compose--two-tone-histogram-p (series)
  "Non-nil when SERIES' directional histogram has its own two-tone colour."
  (cl-check-type series (or null list hash-table record))
  (and (equal (plist-get series :style) "histogram")
       (or (plist-get series :above) (plist-get series :below))))

;; (financial-chart-compose--pane :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--pane (ctx pane spec)
  "PANE's vconcat entry in CTX.
SPEC is (:name :height :base BASE-LAYERS :series SERIES :fills FILLS
:title TITLE :domain DOMAIN :path PATH)."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type pane (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type spec (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((series (plist-get spec :series))
         (legend-series (cl-remove-if #'financial-chart-compose--two-tone-histogram-p series))
         (legend (cons (mapcar (lambda (s) (plist-get s :label)) legend-series)
                       (mapcar (lambda (s) (plist-get s :color)) legend-series)))
         (hit (format "%s-hit" (plist-get spec :name)))
         (fills (cl-loop for fill in (plist-get spec :fills) for i from 0
                         append (financial-chart-styles-fill-layers
                                 ctx (financial-chart-styles-fill-rows
                                      (financial-chart-shift-xs ctx) (plist-get fill :a) (plist-get fill :b))
                                 (if (or (plist-get fill :color) (plist-get fill :above)
                                         (plist-get fill :below))
                                     fill
                                   (plist-put (copy-sequence fill) :color financial-chart-catalog-zone-color))
                                 (format "%s-fill-%d" (plist-get spec :name) i))))
         (rules (mapcar #'financial-chart-compose--rule
                        (append (financial-chart-series-get pane :rules) nil)))
         ;; Annotation lines with a legend entry (an anchored VWAP) join the
         ;; series' legend in a colour of their own.
         (annotations (financial-chart-colours-legend
                       (financial-chart-annotation-layers ctx pane (plist-get spec :name) (plist-get spec :path))
                       legend))
         (legend (cdr annotations))
         (layers (append fills (plist-get spec :base) rules
                         (mapcar (lambda (s) (financial-chart-compose--series-layer ctx s legend))
                                 series)
                         (car annotations)))
         (layers (if (seq-some #'financial-chart-labels--text-layer-p layers)
                     (let ((scale (financial-chart-labels-scale
                                   layers (financial-chart-shift-xs ctx) (plist-get ctx :width) (plist-get spec :height)
                                   (let ((d (plist-get spec :domain)))
                                     (cond (d (cons (elt d 0) (elt d 1)))
                                           ((equal (plist-get spec :path) "/price") (financial-chart-annotation--range ctx))))
                                   (seq-max (plist-get ctx :xs)))))
                       (financial-chart-labels-declutter
                        layers scale
                        (financial-chart-labels--merge-obstacles
                         (financial-chart-labels-obstacles
                          scale (plist-get ctx :xs)
                          (and (equal (plist-get spec :path) "/price") (plist-get ctx :bars))
                          (mapcar (lambda (s) (plist-get s :values)) series))
                         ;; Level and trend lines and markers count too (fc-gty.27).
                         (financial-chart-labels-layer-obstacles scale layers))))
                   layers))
         (layers (financial-chart-compose--y-domain layers (plist-get spec :domain))))
    (when-let* ((title (plist-get spec :title)))
      (setq layers (cons (let ((first (car layers)))
                           (plist-put (copy-sequence first) :encoding
                                      (plist-put (copy-sequence (plist-get first :encoding)) :y
                                                 (plist-put (copy-sequence
                                                             (plist-get (plist-get first :encoding) :y))
                                                            :title title))))
                         (cdr layers))))
    (list :name (plist-get spec :name)
          :width (plist-get ctx :width) :height (plist-get spec :height)
          :layer (vconcat layers
                          (list (financial-chart-compose--hit ctx hit series)
                                (financial-chart-compose--crosshair-rule ctx))))))

;; (financial-chart-compose--volume-layer :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--volume-layer (ctx)
  "The volume bars of CTX, coloured like their candle (aggregated with them)."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (car (financial-chart-styles--aggregated
        ctx (list (list :name "volume" :mark (financial-chart-styles-bar-mark (list :type "bar" :opacity 0.6))
                        :encoding (list :x (financial-chart-styles-x ctx)
                                        :y (list :field "volume" :type "quantitative" :axis '(:tickCount 2))
                                        :color (financial-chart-styles-up-down ctx "open" "close")))))))

;; (financial-chart-compose--pane-domain :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--pane-domain (pane series)
  "PANE's y domain: its \"domain\", else the bounds all its SERIES share."
  (cl-check-type pane (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (or (financial-chart-series-get pane :domain)
      (let ((bounds (delete-dups (mapcar (lambda (s) (plist-get s :bounds)) series))))
        (when (and series (= (length bounds) 1) (car bounds))
          (vector (car (car bounds)) (cdr (car bounds)))))))

;;; The chart

;; (financial-chart-compose-examples-directory :: mixed)
(defconst financial-chart-compose-examples-directory
  (expand-file-name "examples/compose" financial-chart-root)
  "Example chart descriptions, one per price style (STYLE.json).
calendar.json is the candles example on calendar time.")

;; (financial-chart-compose-read :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose-read (chart)
  "CHART as a parsed description: a plist, a JSON string or a JSON file."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cond ((and (stringp chart) (string-match-p "\\`[[:space:]]*{" chart)) (eas-json-parse chart))
        ((stringp chart)
         (unless (file-readable-p chart)
           (financial-chart-series-fail "" "NOT_FOUND" "No chart file %s" chart))
         (eas-json-read-file chart))
        ((and (listp chart) (keywordp (car chart))) chart)
        (t (financial-chart-series-fail "" "INVALID_CHART"
                                        "A chart is an object (plist), JSON text or a JSON file, got %S"
                                        chart))))

;; (financial-chart-compose--pane-series :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string)) mixed))
(defun financial-chart-compose--pane-series (pane bars path)
  "The resolved series of PANE (at PATH) over BARS."
  (cl-check-type pane (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type path (or null string))
  (cl-loop for item in (append (financial-chart-series-get pane :series) nil) for i from 0
           append (financial-chart-series-resolve item bars (format "%s/series/%d" path i))))

;; (financial-chart-compose--context :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--context (chart bars xs x-type)
  "The layer-building context of CHART over BARS at XS on an X-TYPE axis.
On a trading-time axis (temporal XS, CHART's \"x\" not calendar) the
x positions become bar ordinals and :times keeps XS."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type xs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type x-type (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((colors (financial-chart-series-get chart :colors))
         (options (financial-chart-trading-options chart))
         (trading (and (equal x-type "temporal") (equal (car options) "trading"))))
    (append
     (when trading
       (list :times (vconcat xs) :max-ticks (cdr options)))
     (list :bars bars :xs (if trading (vconcat (number-sequence 0 (1- (length xs)))) (vconcat xs))
          :x-type (if trading "quantitative" x-type)
          :up (or (financial-chart-series-get colors :up) financial-chart-palette-up)
          :down (or (financial-chart-series-get colors :down) financial-chart-palette-down)
          :price-color (or (financial-chart-series-get colors :price) financial-chart-palette-price)
          :closes (vconcat (mapcar (lambda (b) (plist-get b :close)) bars))
          :volume (cl-some (lambda (b) (numberp (plist-get b :volume))) bars)
          :width (or (financial-chart-series-get chart :width) "container")))))

;; (financial-chart-compose--pane-context :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number)) mixed))
(defun financial-chart-compose--pane-context (ctx p n)
  "CTX for pane P (-1 for price) of N panes under the price pane.
Only the bottom pane labels and titles the shared x axis."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type p (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type n (or null number))
  (append (if (= p (1- n)) (list :x-title "date") (list :x-hidden t)) ctx))

;; (financial-chart-compose--check-panes :: (function ((or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-compose--check-panes (panes)
  "Signal unless PANES, the \"panes\" value, is an array of objects."
  (cl-check-type panes (or null list vector hash-table record))
  (seq-do-indexed
   (lambda (pane i)
     (unless (and (listp pane) (or (null pane) (keywordp (car pane))))
       (financial-chart-series-fail (format "/panes/%d" i) "INVALID_PANE"
                                    "A pane is an object with \"series\", \"volume\", \"fills\", \"rules\", got %S"
                                    pane))
     (unless (cl-some (lambda (key) (financial-chart-series-get pane key))
                      '(:series :volume :fills :rules :annotations))
       (financial-chart-series-fail (format "/panes/%d" i) "EMPTY_PANE"
                                    "Pane %d draws nothing; give it \"series\", \"study\", \"volume\": true, \"fills\", \"rules\" or \"annotations\""
                                    i)))
   panes))

;; (financial-chart-compose-tag-margin :: mixed)
(defvar financial-chart-compose-tag-margin 0.12
  "The margin made for price tags, as a share of the bars.")

;; (financial-chart-compose--tags-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--tags-p (spec)
  "Non-nil when compiled SPEC draws price tags (a \"-tags\" layer)."
  (cl-check-type spec (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-loop for pane across (plist-get spec :vconcat)
           thereis (cl-loop for l across (plist-get pane :layer)
                            thereis (string-suffix-p "-tags" (or (plist-get l :name) "")))))

(defvar eas-text-ink-terminal)

;; (financial-chart-compose--theme :: mixed)
(defvar financial-chart-compose--theme nil
  "The resolved theme of the chart being composed (fc-gty.34).")

;; (financial-chart-compose :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose (chart)
  "Compile CHART, a financial chart description, to a plain eas spec.
When a label has to become a price tag (fc-gty.30) the chart is
compiled once more with a margin of empty slots after the last bar
\(`financial-chart-compose-tag-margin'), where the tags sit."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((chart (financial-chart-presets-apply (financial-chart-compose-read chart)))
         (theme (financial-chart-theme-resolve (financial-chart-series-get chart :theme)
                                               financial-chart-theme-backend)))
    (financial-chart-theme-call
     theme
     (lambda (theme)
       (let* ((financial-chart-compose--theme theme)
              (spec (financial-chart-compose--once chart)))
         (if (and (zerop financial-chart-shift-gutter) (financial-chart-compose--tags-p spec))
             (let ((financial-chart-shift-gutter
                    (max 3 (ceiling (* financial-chart-compose-tag-margin
                                       (length (financial-chart-series-get chart :bars)))))))
               (financial-chart-compose--once chart))
           spec))))))

;; (financial-chart-compose--once :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--once (chart)
  "Compile CHART, a financial chart description, to a plain eas spec.
CHART is a plist or JSON (see `financial-chart-compose-read'); the
commentary of this file and README.md describe its keys.  The spec
carries the bars and every derived series inline, so it renders with
eas alone (`eas-compile', `bin/eas render SPEC.json').  Signal
`financial-chart-invalid-chart' with :code and :path on a bad CHART."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (pcase-let* ((chart (financial-chart-presets-apply (financial-chart-compose-read chart)))
               (`(,bars ,xs ,x-type) (financial-chart-compose--bars chart))
               ;; "visible": indicators see every bar, only the last N draw.
               (start (financial-chart-compose--start chart (length bars)))
               (chart (financial-chart-catalog-expand chart bars))
               (ctx (financial-chart-compose--context chart bars xs x-type))
               (price (or (financial-chart-series-get chart :price) '(:style "candles")))
               (panes (append (financial-chart-series-get chart :panes) nil))
               (_ (financial-chart-compose--check-panes panes))
               (n (length panes))
               (all-series (financial-chart-series-finish
                            (cl-loop for pane in (cons price panes) for p from -1
                                     append (mapcar (lambda (s) (append (list :pane p) s))
                                                    (financial-chart-compose--pane-series
                                                     pane bars (if (< p 0) "/price" (format "/panes/%d" p)))))))
               (all-series (financial-chart-shift-series all-series (length bars)))
               ;; Each pane's overlays in colours of their own (fc-gty.23).
               (distinct (financial-chart-colours-distinct all-series))
               (all-series (car distinct))
               (remaps (cdr distinct))
               (ctx (financial-chart-trading-context
                     (append (list :start start) (financial-chart-shift-context ctx all-series))))
               (style (financial-chart-styles-price (financial-chart-compose--pane-context ctx -1 n)
                                                    price))
               (columns (append (plist-get style :columns)
                                (cl-remove-duplicates
                                 (mapcar (lambda (s) (cons (plist-get s :column) (plist-get s :values))) all-series)
                                 :key #'car :test #'equal)))
               (entries
                (cl-loop for pane in (cons price panes) for p from -1
                         for path = (if (< p 0) "/price" (format "/panes/%d" p))
                         for series = (cl-remove-if-not (lambda (s) (eql (plist-get s :pane) p)) all-series)
                         for volume = (and (>= p 0) (financial-chart-series-get pane :volume))
                         for pctx = (financial-chart-compose--pane-context ctx p n)
                         do (when (and volume (not (plist-get ctx :volume)))
                              (financial-chart-series-fail (concat path "/volume") "NO_VOLUME"
                                                           "A volume pane needs bars with \"volume\""))
                         collect
                         (financial-chart-compose--pane
                          pctx pane
                          (list :name (or (financial-chart-series-get pane :id)
                                          (cond ((< p 0) "price") (volume "volume")
                                                (t (format "pane-%d" (1+ p)))))
                                :height (or (financial-chart-series-get pane :height)
                                            (if (< p 0) financial-chart-compose-price-height
                                              financial-chart-compose-pane-height))
                                :base (cond ((< p 0) (plist-get style :layers))
                                            (volume (list (financial-chart-compose--volume-layer pctx))))
                                :title (or (financial-chart-series-get pane :title)
                                           (cond ((< p 0) "price") (volume "volume")
                                                 (series (mapconcat (lambda (s) (plist-get s :label))
                                                                    series ", "))))
                                :domain (financial-chart-compose--pane-domain pane series)
                                :path path
                                :series series
                                :fills (cl-loop for fill in (append (financial-chart-series-get pane :fills) nil)
                                                for i from 0
                                                collect (financial-chart-series-fill
                                                         (financial-chart-colours-remap-fill fill p all-series remaps)
                                                         all-series bars (format "%s/fills/%d" path i)))))))
               (hits (mapcar (lambda (e) (format "%s-hit" (plist-get e :name))) entries))
               (title (financial-chart-series-get chart :title)))
    (financial-chart-compose--trim
     (append
     (list :$schema "https://vega.github.io/schema/vega-lite/v6.json")
     (when title (list :title title))
     (when-let* ((config (financial-chart-theme-config financial-chart-compose--theme)))
       (list :config config))
     (list :description (or (financial-chart-series-get chart :description)
                            (format "%s price%s of %d bars%s."
                                    (or (financial-chart-series-get price :style) "candles")
                                    (if all-series (format " with %d series" (length all-series)) "")
                                    (length bars)
                                    (if panes (format " and %d pane%s below" n (if (> n 1) "s" "")) "")))
           :data (list :values (financial-chart-compose--rows bars (append (plist-get ctx :xs) nil) columns
                                                              (plist-get ctx :times)))
           :resolve '(:scale (:x "shared" :y "independent" :color "independent")))
     (unless (and (plist-member chart :crosshair)
                  (not (financial-chart-series-get chart :crosshair)))
       (list :params (financial-chart-compose--params hits)))
     (list :vconcat (vconcat entries))
     (let* ((markups (and (financial-chart-live-markups-p chart)
                          (financial-chart-live-markups chart (plist-get ctx :xs))))
            (readout (or (financial-chart-series-get chart :readout)
                         (financial-chart-compose--readout ctx price panes entries all-series markups))))
       (list :x-eas (append (list :readout readout)
                            (when markups (list :markups markups))
                            ;; The description without its bars: a live view rebuilds
                            ;; the chart from it and its rows (`financial-chart-summarize').
                            (list :chart (cl-loop for (k v) on chart by #'cddr
                                                  unless (eq k :bars) append (list k v)))))))
     (and (> start 0) (aref (vconcat (plist-get ctx :xs)) start)))))

;; (financial-chart-compose--shown :: (function (t) integer))
(defun financial-chart-compose--shown (chart)
  "How many of CHART's bars draw: its \"visible\" count, else all of them."
  (let ((n (length (financial-chart-series-get chart :bars)))
        (k (financial-chart-series-get chart :visible)))
    (if (and (integerp k) (< 0 k n)) k n)))

;; (financial-chart-compose--start :: (function (t integer) integer))
(defun financial-chart-compose--start (chart n)
  "The index of the first of CHART's N bars that draws (see \"visible\").
Signal INVALID_VISIBLE unless \"visible\" is absent or a positive integer."
  (let ((k (financial-chart-series-get chart :visible)))
    (unless (or (null k) (and (integerp k) (> k 0)))
      (financial-chart-series-fail "/visible" "INVALID_VISIBLE"
                                   "visible is a positive integer of bars to draw, got %S" k))
    (if (and k (< k n)) (- n k) 0)))

;; (financial-chart-compose--row-p :: (function (t) boolean))
(defun financial-chart-compose--row-p (x)
  "Non-nil when X is a data row: a plist with a numeric :time."
  (and (consp x) (keywordp (car x)) (proper-list-p x) (numberp (plist-get x :time))))

;; (financial-chart-compose--trim :: (function (t (or null number)) t))
(defun financial-chart-compose--trim (spec x0)
  "SPEC without the data rows before X0 (an x position); SPEC when X0 is nil.
Every row of every inline data (bars, series, fills, markers) whose
:time is below X0 goes, so the indicators computed over the warm-up
bars start drawing at the left edge."
  (cond
   ((null x0) spec)
   ((and (vectorp spec) (> (length spec) 0) (financial-chart-compose--row-p (aref spec 0)))
    (vconcat (seq-remove (lambda (r) (and (financial-chart-compose--row-p r) (< (plist-get r :time) x0))) spec)))
   ((vectorp spec) (vconcat (mapcar (lambda (x) (financial-chart-compose--trim x x0)) spec)))
   ((and (consp spec) (financial-chart-compose--row-p (car spec)))
    (seq-remove (lambda (r) (and (financial-chart-compose--row-p r) (< (plist-get r :time) x0))) spec))
   ((and (consp spec) (keywordp (car spec)) (proper-list-p spec))
    (cl-loop for (k v) on spec by #'cddr
             append (list k (if (eq k :chart) v (financial-chart-compose--trim v x0)))))
   ((and (consp spec) (proper-list-p spec)) (mapcar (lambda (x) (financial-chart-compose--trim x x0)) spec))
   (t spec)))

;; (financial-chart-compose--readout :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record) (or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--readout (ctx price panes entries series &optional markups)
  "The hover readout of a composed chart: its x-eas.readout (fc-gy6).
The bar's prices (`ohlc-readout', the fields PRICE's style draws, in
CTX's up and down colours), then every SERIES in its colour, bold in
the pane under the cursor (ENTRIES, one per pane of PRICE and PANES)."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type price (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type panes (or null list vector hash-table record))
  (cl-check-type entries (or null list vector hash-table record))
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type markups (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((pane-name (lambda (p) (plist-get (nth (1+ p) entries) :name))))
    (list :max_lines 1 :component "row"
          :children
          (vconcat (delq nil (list '(:component "text" :props (:text (:expr "at") :priority 10 :style (:dim t)))
                  (list :component "ohlc-readout"
                        :props (list :style (or (financial-chart-series-get price :style) "candles")
                                     :up (plist-get ctx :up) :down (plist-get ctx :down)
                                     :date_field (if (plist-get ctx :times) "date" "time")
                                     :price_pane (funcall pane-name -1)
                                     :volume_pane (or (cl-loop for pane in panes for p from 0
                                                               when (financial-chart-series-get pane :volume)
                                                               return (funcall pane-name p))
                                                      "volume")))
                  (list :component "indicator-values"
                        :props (list :series
                                     (vconcat
                                      (mapcar (lambda (s)
                                                (list :field (plist-get s :column) :label (plist-get s :label)
                                                      :color (plist-get s :color)
                                                      :pane (funcall pane-name (plist-get s :pane))))
                                              series))))
                  (when (> (length markups) 0)
                    (list :component "markup-events"
                          :props (list :events markups :up (plist-get ctx :up) :down (plist-get ctx :down))))))))))

;; (financial-chart-compose--params :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--params (hits)
  "The shared crosshair and zoom params over the HITS layers."
  (cl-check-type hits (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (vector (list :name "crosshair"
                :select '(:type "point" :on "pointermove" :nearest t :encodings ["x"]
                                :clear "pointerleave")
                :views (vconcat hits))
          (list :name "zoom" :select '(:type "interval" :encodings ["x"]) :bind "scales"
                :views (vconcat hits))))

;; (financial-chart-compose-render :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil symbol string) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(cl-defun financial-chart-compose-render (chart &key (backend 'text) width height)
  "CHART (see `financial-chart-compose') drawn by eas on BACKEND.
BACKEND is `text' (WIDTH columns, HEIGHT rows; default 80x24) or `svg'
\(WIDTH by HEIGHT pixels, else eas's size).  Return a string; text keeps
eas's help-echo and datum properties.  An SVG of a chart that names a
theme draws in that theme's colours, not the Emacs frame's."
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type backend (or null symbol string))
  (cl-check-type width (or null number string))
  (cl-check-type height (or null number string))
  (let* ((size (if (eq backend 'text) (list :cols (or width 80) :rows (or height 24))
                 (and width height (cons width height))))
         (financial-chart-theme-backend backend)
         ;; ANSI names (the "terminal" theme) draw in the terminal's palette.
         (eas-text-ink-terminal (eq backend 'text))
         (chart (financial-chart-compose-read chart))
         (spec (financial-chart-compose chart))
         (scene (eas-compile spec :target backend :size size))
         ;; Text: more bars than price columns draws each column as one
         ;; aggregated candle, so no bar is dropped (fc-gty.33).
         (k (and (eq backend 'text) (financial-chart-compose--text-group scene chart))))
    (when (and k (> k 1))
      (let ((financial-chart-styles-aggregate k))
        (setq scene (eas-compile (financial-chart-compose chart) :target backend :size size))))
    ;; SVG: candle bodies and volume bars fill a share of their slot
    ;; instead of eas's fixed 5px, so dense charts have no wide gaps.
    (when-let* (((not (eq backend 'text)))
                ((null financial-chart-styles-bar-size))
                (slot (financial-chart-compose--slot-px scene chart)))
      (let ((financial-chart-styles-bar-size
             (max 1.0 (* financial-chart-compose-bar-fill slot))))
        (setq scene (eas-compile (financial-chart-compose chart) :target backend :size size))))
    (if (eq backend 'text)
        (eas-text-render scene)
      ;; A chart that names a theme draws in it; only a chart without one
      ;; takes the Emacs frame's colours (eas's default in a GUI frame).
      (eas-svg-render scene (and (financial-chart-series-get chart :theme)
                                 (plist-get spec :config))))))

;; (financial-chart-compose-bar-fill :: mixed)
(defvar financial-chart-compose-bar-fill 0.8
  "Share of each bar's slot an SVG candle body or volume bar fills.")

;; (financial-chart-compose--hit-xs :: (function (t t) list))
(defun financial-chart-compose--hit-xs (scene chart)
  "The x of each of CHART's bars in SCENE: the price pane's crosshair targets."
  (let* ((n (financial-chart-compose--shown chart))
         (hit (cl-loop for view across (vconcat (plist-get scene :views))
                       thereis (seq-find (lambda (m) (and (string-suffix-p "-hit" (or (plist-get m :id) ""))
                                                         (= (length (plist-get m :items)) n)))
                                         (plist-get view :marks)))))
    (and hit (cl-loop for item across (vconcat (plist-get hit :items))
                      for x = (or (plist-get item :x1) (plist-get item :x))
                      when (numberp x) collect x))))

;; (financial-chart-compose--slot-px :: (function (t t) (or null number)))
(defun financial-chart-compose--slot-px (scene chart)
  "Pixels between consecutive bars of CHART in SCENE, or nil (fewer than two)."
  (let ((xs (financial-chart-compose--hit-xs scene chart)))
    (when (cdr xs)
      (/ (- (apply #'max xs) (apply #'min xs)) (float (1- (length xs)))))))

;; (financial-chart-compose--text-group :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose--text-group (scene chart)
  "Bars per candle (a ratio) so CHART's bars fill the columns of SCENE
they span.  The span is the price pane's crosshair targets, one per
bar, from the first bar's column to the last's: a price-tag margin
after the last bar is not theirs."
  (cl-check-type scene (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type chart (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((cw (aref (plist-get (plist-get scene :size) :cell) 0))
         (n (financial-chart-compose--shown chart))
         (hit (cl-loop for view across (vconcat (plist-get scene :views))
                       thereis (seq-find (lambda (m) (and (string-suffix-p "-hit" (or (plist-get m :id) ""))
                                                         (= (length (plist-get m :items)) n)))
                                         (plist-get view :marks))))
         (xs (and hit (cl-loop for item across (vconcat (plist-get hit :items))
                               for x = (or (plist-get item :x1) (plist-get item :x))
                               when (numberp x) collect x)))
         (cols (and xs (1+ (- (floor (apply #'max xs) cw) (floor (apply #'min xs) cw))))))
    (if (and cols (> cols 0) (> n cols)) (/ n (float cols)) 1)))

;; (financial-chart-compose-example :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose-example (&optional style)
  "The example description for price STYLE (default candles), parsed.
STYLE may also be \"calendar\": the candles example on calendar time."
  (cl-check-type style (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((file (expand-file-name (format "%s.json" (or style "candles"))
                                financial-chart-compose-examples-directory)))
    (unless (file-readable-p file)
      (financial-chart-series-fail "/price/style" "UNKNOWN_STYLE" "No example for style %s; styles: %s"
                                   style (mapconcat #'car financial-chart-styles ", ")))
    (eas-json-read-file file)))

;; (financial-chart-compose-describe :: (function () mixed))
(defun financial-chart-compose-describe ()
  "The composition DSL as JSON-ready data: styles, series, fills, panes."
  (list :contract "financial-chart/compose/v1"
        :entry-points '(:compile "financial-chart-compose" :render "financial-chart-compose-render"
                        :example "financial-chart-compose-example"
                  :indicator-example "financial-chart-catalog-example"
                        :shell "financial-chart-compose-main")
        :styles (vconcat (mapcar (lambda (s) (list :name (car s) :doc (cdr s))) financial-chart-styles))
        :chart '(:bars "bar/v1 rows {time?, open, high, low, close, volume?}, oldest first"
                 :title "string" :description "string" :width "pixels, default container"
                 :x "\"trading\" (default: one slot per bar, no non-trading gaps, date ticks), \"calendar\" (dates to scale) or {scale, ticks}"
                 :colors "{up, down, price}: over the theme's" :crosshair "boolean, default true"
                 :visible "a positive integer: only the last N bars draw; indicators still compute over every bar, so none starts mid-chart"
                 :theme "a theme name or {base, background, foreground, grid, muted, up, down, price, palette, halo}; default financial-chart-image-theme, or financial-chart-text-theme in text"
                 :preset "a preset name or an array of them, merged in order under the chart (README, \"Markup presets\")"
                 :presets "{NAME: chart fragment}: inline presets, over the preset files of the same name"
                 :readout "an eas x-eas.readout component tree; default: ohlc-readout and indicator-values (README, \"Hover readout\")"
                 :price "{style, field, color, width, dash, baseline, above, below, height, series, fills, rules, studies, zones, annotations}"
                 :panes "[{series, fills, rules, volume, title, domain, height, id, study, studies, zones, annotations}]")
        :series '(:forms ["\"sma\"" "{indicator, params, output}" "{values, label}" "{field}"]
                  :keys "id label color width dash style above below shift"
                  :ids "indicator-params (sma-20); each output of a multi-output indicator, or one picked by output, adds .OUTPUT (macd-12-26-9.macd-signal)")
        :series-styles (vconcat financial-chart-series-styles)
        :fills "{between: [A, B], color} or {between: [A, B], above, below, opacity}; A and B are series ids, labels, bar fields or numbers"
        :rules "a number or {y, color, dash, width}"
        :studies (financial-chart-catalog-describe)
        :study "a name or {study, params, id, levels}; a pane may be one study: {\"study\": \"rsi\", \"levels\": [80, 20]}"
        :zones "[{from, to, color, opacity}]: a band shaded between two levels"
        :annotations (list :types (vconcat financial-chart-annotation-types)
                           :keys "type at y from to then through offset points label labels color dash width extend window levels opacity left right tolerance atr max touches bands only deviation kind anchor scale"
                           :at "a bar's time (ISO date or epoch ms; on trading time a date with no bar takes the nearest), or its index when bars have no time")
        :presets (financial-chart-presets-describe)
        :detectors (vconcat (financial-chart-detector-names))
        :candle-patterns (vconcat (mapcar (lambda (p) (list :name (car p) :label (nth 1 p)
                                                            :direction (symbol-name (nth 2 p))))
                                          (financial-chart-candle-pattern-names)))
        :themes (financial-chart-theme-describe)
        :palette (list :series (vconcat financial-chart-palette) :up financial-chart-palette-up
                       :down financial-chart-palette-down)
        :indicators (vconcat (mapcar (lambda (e) (symbol-name (car e)))
                                     (reverse financial-chart-indicator-registry)))))

;; (financial-chart-compose-failure :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-compose-failure (err)
  "ERR (a condition) as {ok: false, reason, message, path?, index?}."
  (cl-check-type err (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((props (and (stringp (cadr err)) (cddr err))))
    (append (list (1value :ok) (1value :false)
                  (1value :reason) (or (plist-get props :code) (symbol-name (car err)))
                  (1value :message) (if (stringp (cadr err)) (cadr err) (error-message-string err)))
            (let ((path (plist-get props :path)))
              (when path (list (1value :path) path)))
            (let ((index (plist-get props :index)))
              (when index (list (1value :index) index))))))

;; (financial-chart-compose-main :: (function () mixed))
(defun financial-chart-compose-main ()
  "Batch entry: compile the chart file in `command-line-args-left'.
Prints the eas spec as JSON, or with --backend text|svg the drawing
\(--cols/--rows, --width/--height).  On failure it prints
`financial-chart-compose-failure' as JSON on stderr and exits 1."
  (let ((args command-line-args-left) file backend width height)
    (setq command-line-args-left nil)
    (while args
      (pcase (pop args)
        ("--" nil)
        ("--backend" (setq backend (intern (pop args))))
        ((or "--cols" "--width") (setq width (string-to-number (pop args))))
        ((or "--rows" "--height") (setq height (string-to-number (pop args))))
        (arg (setq file arg))))
    (condition-case err
        (princ (if backend
                   (substring-no-properties
                    (financial-chart-compose-render file :backend backend :width width :height height))
                 (eas-json-pretty (financial-chart-compose file))))
      (error (message "%s" (eas-json-encode (financial-chart-compose-failure err)))
             (noreturn (kill-emacs 1))))
    (terpri)))

(require 'financial-chart-eas-summarize)
(require 'financial-chart-eas-live)

(provide 'financial-chart-eas-compose)
;;; financial-chart-eas-compose.el ends here
