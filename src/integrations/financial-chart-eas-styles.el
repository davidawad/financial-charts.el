;;; financial-chart-eas-styles.el --- price styles and fills as eas layers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The layer builders behind `financial-chart-compose' (fc-gbo.2):
;;
;;   price styles  candles, hollow, heikin-ashi, ohlc, line, step, area
;;                 and baseline, each a list of plain Vega-Lite layers
;;                 over the chart's rows (plus derived columns, such as
;;                 Heikin-Ashi's, computed here from the supplied bars)
;;   fills         the area between two series, one colour or two: the
;;                 crossings are interpolated into the rows, so a fill
;;                 that is one colour where A is above B and another
;;                 where it is below switches exactly where they cross
;;
;; Everything here is pure: bars in, plists out.  The rows carry the x
;; position as a number: the bar's slot on a trading-time axis, epoch ms
;; on a calendar one, the bar index without times.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'financial-chart-core)

(define-error 'financial-chart-invalid-chart
  "financial-chart: invalid chart description" 'financial-chart-error)

;; (financial-chart-styles :: mixed)
(defconst financial-chart-styles
  '(("candles" . "Japanese candlesticks: a low-high wick and an open-close body, filled, up/down coloured")
    ("hollow" . "hollow candlesticks: rising bodies outlined, falling bodies filled")
    ("heikin-ashi" . "Heikin-Ashi candles, averaged from the supplied bars")
    ("ohlc" . "OHLC bars: a low-high rule with an open tick left and a close tick right")
    ("line" . "a line through each bar's close (or FIELD)")
    ("step" . "a step line: each close held until the next bar")
    ("area" . "a mountain: the close line with the area under it filled")
    ("baseline" . "the close against a BASELINE level, filled ABOVE/BELOW colours either side"))
  "Price styles of `financial-chart-compose' with what each draws.")

;;; Rows and encodings

;; (financial-chart-styles-x :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-x (ctx)
  "The x encoding of CTX's rows.
CTX's :x-title titles the axis; :x-hidden drops its labels (a pane
above the bottom one).  On a trading-time axis CTX's :x-scale and
:x-axis place the bar slots and their date ticks."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((axis (append (plist-get ctx :x-axis)
                      (when (plist-get ctx :x-hidden) '(:labels :false)))))
    (append (list :field "time" :type (plist-get ctx :x-type)
                  :title (or (plist-get ctx :x-title) :null))
            (when-let* ((scale (plist-get ctx :x-scale))) (list :scale scale))
            (when axis (list :axis axis)))))

;; (financial-chart-styles-y :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string)) mixed))
(defun financial-chart-styles-y (field &optional title)
  "A quantitative y encoding of FIELD with an unzeroed scale and TITLE."
  (cl-check-type field (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type title (or null string))
  (list :field field :type "quantitative" :scale '(:zero :false)
        :title (or title :null)))

;; (financial-chart-styles-up-down :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-up-down (ctx open close)
  "A colour encoding: CTX's up colour when CLOSE >= OPEN, else down."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type open (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type close (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (list :condition (list :test (format "datum.%s >= datum.%s" close open)
                         :value (plist-get ctx :up))
        :value (plist-get ctx :down)))

;; (financial-chart-styles-line-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number string) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-line-mark (type color width dash &rest more)
  "A TYPE mark plist with COLOR, stroke WIDTH, DASH and MORE properties."
  (cl-check-type type (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type color (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type width (or null number string))
  (cl-check-type dash (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type more (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (append (list :type type :color color)
          (when width (list :strokeWidth width))
          (when (and dash (> (length dash) 0)) (list :strokeDash (vconcat dash)))
          more))

;;; Heikin-Ashi

;; (financial-chart-styles-heikin-ashi :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-heikin-ashi (bars)
  "Heikin-Ashi columns of BARS: an alist (FIELD . VECTOR).
ha_close is the bar's OHLC mean; ha_open the mean of the previous
Heikin-Ashi open and close (the first bar's open and close); ha_high
and ha_low extend the high and low to the Heikin-Ashi body."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let (;; (var prev-open (or nil number))
        (prev-open nil)
        ;; (var prev-close (or nil number))
        (prev-close nil)
        opens closes highs lows)
    (dolist (bar bars)
      (let* ((o (plist-get bar :open)) (h (plist-get bar :high))
             (l (plist-get bar :low)) (c (plist-get bar :close))
             (ha-close (/ (+ o h l c) 4.0))
             (ha-open (if prev-open
                          (/ (+ (or prev-open 0) (or prev-close 0)) 2.0)
                        (/ (+ o c) 2.0))))
        (push ha-open opens) (push ha-close closes)
        (push (max h ha-open ha-close) highs) (push (min l ha-open ha-close) lows)
        (setq prev-open ha-open prev-close ha-close)))
    (list (cons "ha_open" (vconcat (nreverse opens)))
          (cons "ha_high" (vconcat (nreverse highs)))
          (cons "ha_low" (vconcat (nreverse lows)))
          (cons "ha_close" (vconcat (nreverse closes))))))

;;; Candles and bars

;; (financial-chart-styles-bar-size :: mixed)
(defvar financial-chart-styles-bar-size nil
  "Pixel width of candle bodies and volume bars, or nil for eas's default.
`financial-chart-compose-render' binds it on an SVG render to a share of
each bar's slot, so candles sit side by side without wide gaps.")

;; (financial-chart-styles-bar-mark :: (function (list) list))
(defun financial-chart-styles-bar-mark (mark)
  "Bar MARK (a plist), square-cornered, `financial-chart-styles-bar-size' wide.
A theme's rounded bar ends (eas's default cornerRadiusEnd) never reach
a candle body, a volume bar or a histogram bar."
  (append mark (list :cornerRadius 0 :cornerRadiusEnd 0)
          (and (numberp financial-chart-styles-bar-size)
               (list :size financial-chart-styles-bar-size))))

;; (financial-chart-styles-aggregate :: mixed)
(defvar financial-chart-styles-aggregate 1
  "Bars per drawn candle, a number: above 1 when the bars outnumber the
columns of a text render, so every bar shows in an aggregated candle
\(fc-gty.33; set by `financial-chart-compose-render').")

;; (financial-chart-styles-aggregate-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-aggregate-rows (ctx k)
  "CTX's bars in runs of K (a number) consecutive bars, one OHLC row each.
Bar I joins run floor(I / K), so N bars make ceiling(N / K) runs of
one or more whole bars, evenly spaced K bars apart: one per text
column when K is bars per column.  A row has the first open, the
highest high, the lowest low, the last close and the mean volume (runs
of one and of two bars stay comparable)."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type k (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((bars (vconcat (plist-get ctx :bars)))
         (xs (plist-get ctx :xs))
         (n (length bars))
         (runs (truncate (ceiling (/ n (float k)))))
         rows)
    (dotimes (g runs)
      (let* ((start (truncate (ceiling (* g k))))
             (end (min n (truncate (ceiling (* (1+ g) k))))))
        (when (< start end)
          (let* ((vols (seq-filter #'numberp
                                   (mapcar (lambda (i) (plist-get (aref bars i) :volume))
                                           (number-sequence start (1- end)))))
                 (high (apply #'max (mapcar (lambda (i) (plist-get (aref bars i) :high))
                                            (number-sequence start (1- end)))))
                 (low (apply #'min (mapcar (lambda (i) (plist-get (aref bars i) :low))
                                           (number-sequence start (1- end)))))
                 (p (max 0.0 (min (float (1- n)) (- (* (+ g 0.5) k) 0.5))))
                 (i (floor p))
                 (j (min (1- n) (1+ i)))
                 (x (+ (aref xs (truncate i))
                       (* (- p i) (- (aref xs (truncate j)) (aref xs (truncate i))))))
                 (row (append (list :time x
                                    :open (plist-get (aref bars start) :open)
                                    :high high :low low
                                    :close (plist-get (aref bars (1- end)) :close))
                              (when vols (list :volume (/ (apply #'+ vols) (float (length vols))))))))
            (push row rows)))))
    (vconcat (nreverse rows))))

;; (financial-chart-styles--aggregated :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--aggregated (ctx layers)
  "LAYERS drawing CTX's aggregated bars, while
`financial-chart-styles-aggregate' is above 1."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type layers (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if (<= financial-chart-styles-aggregate 1) layers
    (let ((rows (financial-chart-styles-aggregate-rows ctx financial-chart-styles-aggregate)))
      (mapcar (lambda (l) (append (list :data (list :values rows)) l)) layers))))

;; (financial-chart-styles--candles :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--candles (ctx o h l c &optional hollow)
  "Candle layers of CTX over fields O H L C; HOLLOW outlines rising bodies.
With `financial-chart-styles-aggregate' above 1 they draw aggregated bars."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type o (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type h (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type l (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type c (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type hollow (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (financial-chart-styles--aggregated ctx (financial-chart-styles--candles-1 ctx o h l c hollow)))

;; (financial-chart-styles--candles-1 :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--candles-1 (ctx o h l c &optional hollow)
  "Candle layers of CTX over fields O H L C; HOLLOW outlines rising bodies."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type o (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type h (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type l (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type c (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type hollow (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((x (financial-chart-styles-x ctx))
        (colour (financial-chart-styles-up-down ctx o c))
        (up (format "datum.%s >= datum.%s" c o)))
    (append
     (list (list :name "wicks" :mark "rule"
                 :encoding (list :x x :y (financial-chart-styles-y l "price")
                                 :y2 (list :field h) :color colour)))
     (if hollow
         (list (list :name "bodies-up" :transform (vector (list :filter up))
                     :mark (financial-chart-styles-bar-mark
                            (list :type "bar" :fill "white" :stroke (plist-get ctx :up)
                                  :strokeWidth 1))
                     :encoding (list :x x :y (financial-chart-styles-y o) :y2 (list :field c)))
               (list :name "bodies-down" :transform (vector (list :filter (format "!(%s)" up)))
                     :mark (financial-chart-styles-bar-mark (list :type "bar" :color (plist-get ctx :down)))
                     :encoding (list :x x :y (financial-chart-styles-y o) :y2 (list :field c))))
       (list (list :name "bodies" :mark (financial-chart-styles-bar-mark (list :type "bar"))
                   :encoding (list :x x :y (financial-chart-styles-y o) :y2 (list :field c)
                                   :color colour)))))))

;; (financial-chart-styles--tick-width :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--tick-width (xs)
  "Half the median gap between consecutive XS, times 0.8: an OHLC tick."
  (cl-check-type xs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((values (append xs nil))
         (gaps (seq-mapn (lambda (a b) (- b a)) values (cdr values)))
         (gaps (seq-sort #'< gaps)))
    (* 0.4 (if gaps (nth (/ (length gaps) 2) gaps) 1))))

;; (financial-chart-styles--ohlc :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--ohlc (ctx)
  "OHLC bar layers of CTX: a low-high rule, open tick left, close tick right."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((x (financial-chart-styles-x ctx))
         (colour (financial-chart-styles-up-down ctx "open" "close"))
         (w (financial-chart-styles--tick-width (plist-get ctx :xs))))
    (list (list :name "ranges" :mark "rule"
                :encoding (list :x x :y (financial-chart-styles-y "low" "price")
                                :y2 (list :field "high") :color colour))
          (list :name "opens" :transform (vector (list :calculate (format "datum.time - %s" w)
                                                       :as "tick_left"))
                :mark "rule"
                :encoding (list :x (list :field "tick_left" :type (plist-get ctx :x-type))
                                :x2 (list :field "time")
                                :y (financial-chart-styles-y "open") :color colour))
          (list :name "closes" :transform (vector (list :calculate (format "datum.time + %s" w)
                                                        :as "tick_right"))
                :mark "rule"
                :encoding (list :x x :x2 (list :field "tick_right")
                                :y (financial-chart-styles-y "close") :color colour)))))

;;; Lines

;; (financial-chart-styles--price-line :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--price-line (ctx price type &rest more)
  "A TYPE (line or area) layer of PRICE's field in CTX with MORE mark props."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type price (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type type (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type more (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((field (or (plist-get price :field) "close")))
    (list :name (format "price-%s" type)
          :mark (apply #'financial-chart-styles-line-mark type
                       (or (plist-get price :color) (plist-get ctx :price-color))
                       (plist-get price :width) (plist-get price :dash) more)
          :encoding (list :x (financial-chart-styles-x ctx)
                          :y (financial-chart-styles-y field "price")))))

;; (financial-chart-styles-rule-layer :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number string) (or nil string symbol)) mixed))
(defun financial-chart-styles-rule-layer (y color dash width &optional name)
  "A horizontal rule at Y drawn in COLOR, DASH and WIDTH, named NAME."
  (cl-check-type y (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type color (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type dash (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type width (or null number string))
  (cl-check-type name (or null string symbol))
  (append (when name (list :name name))
          (list :data (list :values (vector (list :level y)))
                :mark (financial-chart-styles-line-mark "rule" color width dash)
                :encoding (list :y (list :field "level" :type "quantitative")))))

;; (financial-chart-styles-price :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-price (ctx price)
  "PRICE's style as (:columns ALIST :layers LIST) over CTX's rows.
CTX carries :bars :xs :x-type :up :down :price-color and :closes.
PRICE is the price pane: :style, :field, :color, :width, :dash,
:baseline, :above, :below."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type price (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((style (or (plist-get price :style) "candles")))
    (pcase style
      ("candles" (list :layers (financial-chart-styles--candles ctx "open" "high" "low" "close")))
      ("hollow" (list :layers (financial-chart-styles--candles ctx "open" "high" "low" "close" t)))
      ("heikin-ashi"
       (list :columns (financial-chart-styles-heikin-ashi (plist-get ctx :bars))
             :layers (financial-chart-styles--candles ctx "ha_open" "ha_high" "ha_low" "ha_close")))
      ("ohlc" (list :layers (financial-chart-styles--ohlc ctx)))
      ("line" (list :layers (list (financial-chart-styles--price-line ctx price "line"))))
      ("step" (list :layers (list (financial-chart-styles--price-line
                                   ctx price "line" :interpolate "step-after"))))
      ("area" (list :layers (list (financial-chart-styles--price-line ctx price "area" :opacity 0.25)
                                  (financial-chart-styles--price-line ctx price "line"))))
      ("baseline" (financial-chart-styles--baseline ctx price))
      (_ (signal 'financial-chart-invalid-chart
                 (list (format "Unknown price style %S; styles: %s" style
                               (mapconcat #'car financial-chart-styles ", "))
                       :code "UNKNOWN_STYLE" :path "/price/style" :field "style"))))))

;; (financial-chart-styles--baseline :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--baseline (ctx price)
  "Baseline style of PRICE in CTX: fills either side of a level, then the line."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type price (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((field (or (plist-get price :field) "close"))
         (values (plist-get ctx :closes))
         (level (or (plist-get price :baseline)
                    (seq-find #'numberp values)))
         (fill (list :above (or (plist-get price :above) (plist-get ctx :up))
                     :below (or (plist-get price :below) (plist-get ctx :down))
                     :opacity 0.3)))
    (list :layers
          (append (financial-chart-styles-fill-layers
                   ctx (financial-chart-styles-fill-rows
                        (plist-get ctx :xs) values (make-vector (length values) level))
                   (append fill nil) "baseline")
                  (list (financial-chart-styles-rule-layer level "gray" [3 3] 1 "baseline")
                        (financial-chart-styles--price-line
                         ctx (append (list :field field) price) "line"))))))

;;; Fills between two series

;; (financial-chart-styles--cross :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles--cross (x0 a0 b0 x1 a1 b1)
  "The row where A crosses B between (X0 A0 B0) and (X1 A1 B1), or nil."
  (cl-check-type x0 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type a0 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type b0 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type x1 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type a1 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type b1 (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((d0 (- a0 b0)) (d1 (- a1 b1)))
    (when (< (* d0 d1) 0)
      (let* ((f (/ (float d0) (- d0 d1)))
             (x (+ x0 (* f (- x1 x0))))
             (y (+ a0 (* f (- a1 a0)))))
        (list :time x :a y :b y :lo y)))))

;; (financial-chart-styles-fill-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-styles-fill-rows (xs as bs)
  "Rows {time, a, b, lo, seg} for the fill between series AS and BS.
XS, AS and BS are aligned sequences; a nil (or :null) in either series
starts a new segment SEG.  Where A and B cross between two bars a row
at the interpolated crossing is inserted, so a two-colour fill switches
exactly there.  lo is min(a, b)."
  (cl-check-type xs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type as (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type bs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((xs (vconcat xs)) (as (vconcat as)) (bs (vconcat bs))
         (len (min (length xs) (length as) (length bs)))
         (seg -1) prev (rows []))
    (dotimes (i len)
      (let ((x (aref xs i)) (a (aref as i)) (b (aref bs i)))
        (if (not (and (numberp a) (numberp b)))
            (setq prev nil)
          (unless prev (setq seg (1+ seg)))
          (when prev
            (let ((cross (apply #'financial-chart-styles--cross (append prev (list x a b)))))
              (when cross
                (setq rows (vconcat rows (vector (append cross (list :seg seg))))))))
          (setq rows (vconcat rows (vector (list :time x :a a :b b :lo (min a b) :seg seg))))
          (setq prev (list x a b)))))
    (append rows nil)))

;; (financial-chart-styles-fill-layers :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string symbol)) mixed))
(defun financial-chart-styles-fill-layers (ctx rows fill &optional name)
  "Area layers shading ROWS (from `financial-chart-styles-fill-rows') in CTX.
FILL has :color (one colour) or :above and :below (A above B, A below
B; \"none\" leaves that side unshaded), and :opacity (default 0.2).
NAME prefixes the layer names."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type fill (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type name (or null string symbol))
  (let* ((name (or name "fill"))
         (opacity (or (plist-get fill :opacity) 0.2))
         (x (financial-chart-styles-x ctx))
         (data (list :values (vconcat rows)))
         (detail (when (> (cl-reduce #'max rows :key (lambda (r) (plist-get r :seg))
                                     :initial-value 0)
                          0)
                   (list :detail (list :field "seg" :type "nominal"))))
         (area (lambda (suffix color y y2)
                 (list :name (format "%s-%s" name suffix) :data data
                       :mark (list :type "area" :color color :opacity opacity)
                       :encoding (append (list :x x :y (financial-chart-styles-y y)
                                               :y2 (list :field y2))
                                         detail)))))
    (when rows
      (if (plist-get fill :color)
          (list (funcall area "band" (plist-get fill :color) "a" "b"))
        (delq nil
              (list (unless (equal (plist-get fill :above) "none")
                      (funcall area "above" (or (plist-get fill :above) (plist-get ctx :up)) "a" "lo"))
                    (unless (equal (plist-get fill :below) "none")
                      (funcall area "below" (or (plist-get fill :below) (plist-get ctx :down)) "b" "lo"))))))))

(provide 'financial-chart-eas-styles)
;;; financial-chart-eas-styles.el ends here
