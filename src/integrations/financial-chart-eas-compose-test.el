;;; financial-chart-eas-compose-test.el --- the composition DSL -*- lexical-binding: t; -*-

;;; Commentary:

;; fc-gbo.2: a declarative chart (price style, overlays, fills, panes)
;; compiles to one plain eas spec.  Every price style has an example
;; (examples/compose/STYLE.json, and calendar.json for calendar time)
;; with text and SVG goldens under
;; test/golden/compose/; EAS_UPDATE_GOLDEN=1 (or
;; FINANCIAL_CHART_UPDATE_GOLDEN=1) rewrites them.

;;; Code:

(require 'ert)
(require 'financial-chart-test-support)
(require 'financial-chart)
(require 'eas-agent)

(defun financial-chart-compose-test--golden (name actual)
  "Compare ACTUAL with golden NAME under test/golden/compose/."
  (let ((file (expand-file-name name (expand-file-name "test/golden/compose"
                                                       financial-chart-test-root)))
        (update (or (getenv "EAS_UPDATE_GOLDEN") (getenv "FINANCIAL_CHART_UPDATE_GOLDEN"))))
    (if (or update (not (file-exists-p file)))
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file
            (set-buffer-file-coding-system 'utf-8-unix)
            (insert actual))
          (unless update
            (ert-fail (format "Golden %s was missing and has been written; review and rerun" name))))
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) actual)))))

(defun financial-chart-compose-test--bars ()
  "The ohlc shape's example bars (48, epoch-ms times)."
  (plist-get (alist-get 'ohlc financial-chart-shapes) :example))

(defun financial-chart-compose-test--layers (spec pane)
  "Layers of SPEC's PANE (an index) as a list."
  (append (plist-get (aref (plist-get spec :vconcat) pane) :layer) nil))

(defun financial-chart-compose-test--layer (spec pane name)
  "The layer NAME of SPEC's PANE."
  (cl-find name (financial-chart-compose-test--layers spec pane)
           :key (lambda (l) (plist-get l :name)) :test #'equal))

(defmacro financial-chart-compose-test--fails (code path &rest body)
  "Assert BODY signals `financial-chart-invalid-chart' with CODE and PATH."
  (declare (indent 2))
  `(let ((err (should-error (progn ,@body) :type 'financial-chart-invalid-chart)))
     (should (equal (plist-get (cddr err) :code) ,code))
     (should (equal (plist-get (cddr err) :path) ,path))
     (should (stringp (cadr err)))
     err))

;;; Every style

(ert-deftest financial-chart-compose-every-style-has-an-example-that-draws-natively ()
  (should (= (length financial-chart-styles) 8))
  (dolist (style (mapcar #'car financial-chart-styles))
    (let* ((chart (financial-chart-compose-example style))
           (spec (financial-chart-compose chart)))
      (should (equal (list style (financial-chart-series-get (plist-get chart :price) :style))
                     (list style style)))
      (should (equal (list style (eas-spec-unsupported spec)) (list style nil)))
      ;; eas alone renders the compiled spec: the verb envelope is ok.
      (should (eq (plist-get (eas-agent "render" (eas-json-encode spec) :backend "text"
                                        :cols 60 :rows 20)
                             :ok)
                  t)))))

(defun financial-chart-compose-test--examples ()
  "Every example name: one per price style, then calendar (candles on calendar time)."
  (append (mapcar #'car financial-chart-styles) '("calendar")))

(ert-deftest financial-chart-compose-text-goldens ()
  (dolist (style (financial-chart-compose-test--examples))
    (financial-chart-compose-test--golden
     (format "%s.txt" style)
     (substring-no-properties
      (financial-chart-compose-render (financial-chart-compose-example style)
                                      :width 90 :height 30)))))

(ert-deftest financial-chart-compose-svg-goldens ()
  (dolist (style (financial-chart-compose-test--examples))
    (let ((svg (financial-chart-compose-render (financial-chart-compose-example style)
                                               :backend 'svg :width 640 :height 420)))
      (should (string-prefix-p "<svg" svg))
      (financial-chart-compose-test--golden
       (format "%s.svg" style) (concat (replace-regexp-in-string "><" ">\n<" svg) "\n")))))

;;; Structure

(ert-deftest financial-chart-compose-panes-share-x-crosshair-and-zoom ()
  (let* ((spec (financial-chart-compose (financial-chart-compose-example "candles")))
         (panes (plist-get spec :vconcat))
         (params (plist-get spec :params))
         (names (mapcar (lambda (p) (plist-get p :name)) panes)))
    (should (equal names '("price" "volume" "pane-2" "pane-3")))
    (should (equal (plist-get (plist-get spec :resolve) :scale)
                   '(:x "shared" :y "independent" :color "independent")))
    (should (equal (mapcar (lambda (p) (plist-get p :name)) params) '("crosshair" "zoom")))
    (dolist (param (append params nil))
      (should (equal (plist-get param :views)
                     ["price-hit" "volume-hit" "pane-2-hit" "pane-3-hit"])))
    ;; Each pane has its hit layer and a crosshair rule; only the bottom
    ;; pane labels the x axis.
    (seq-doseq (pane panes)
      (let ((layers (append (plist-get pane :layer) nil)))
        (should (cl-find (format "%s-hit" (plist-get pane :name)) layers
                         :key (lambda (l) (plist-get l :name)) :test #'equal))
        (should (equal (plist-get (car (last layers)) :transform)
                       [(:filter (:param "crosshair" :empty :false))]))))
    (should (equal (plist-get (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "wicks")
                                                    :encoding)
                                         :x)
                              :axis)
                   '(:values [22 44 65]
                     :labelExpr "datum.value == 22 ? 'Apr' : datum.value == 44 ? 'May' : datum.value == 65 ? 'Jun' : ''"
                     :labels :false)))
    (should (equal (plist-get (plist-get (plist-get (financial-chart-compose-test--layer spec 3 "pane-3-hit")
                                                    :encoding)
                                         :x)
                              :title)
                   "date"))
    (should-not (plist-get (financial-chart-compose
                            (list :bars (financial-chart-compose-test--bars) :crosshair :false))
                           :params))
    (should-not (plist-member (financial-chart-compose
                               (list :bars (financial-chart-compose-test--bars) :crosshair :false))
                              :params))
    (should (equal (plist-get (financial-chart-compose (list :bars (financial-chart-compose-test--bars)))
                              :params)
                   (financial-chart-compose--params ["price-hit"])))))

(ert-deftest financial-chart-compose-pane-builds-its-layers ()
  (let* ((ctx '(:xs [0 1] :x-type "quantitative" :width 80
                :bars [(:open 1 :high 2 :low 0.5 :close 1.5)
                       (:open 1.5 :high 2.5 :low 1 :close 2)]
                :up "green" :down "red" :price-color "blue"))
         (pane (financial-chart-compose--pane
                ctx nil '(:name "direct" :height 30
                          :base ((:mark (:type "text")
                                  :data (:values [(:time 0 :y 1 :label "direct label")])
                                  :encoding (:x (:field "time") :y (:field "y"))))
                          :series nil :fills nil
                          :path "/price")))
         (series-pane (financial-chart-compose--pane
                       ctx nil '(:name "series" :height 30
                                 :base ((:mark (:type "text")
                                         :data (:values [(:time 1 :y 2 :label "series label")])
                                         :encoding (:x (:field "time") :y (:field "y"))))
                                 :series ((:id "h" :column "h" :label "Histogram"
                                           :values [1 2] :style "histogram" :above "green")
                                          (:id "line" :column "line" :label "Line"
                                           :values [1 2] :style "line"))
                                 :fills nil :domain [0 3] :path "/panes/0"))))
    (should (equal (plist-get pane :name) "direct"))
    (should (= (plist-get pane :width) 80))
    (should (= (plist-get pane :height) 30))
    (should (seq-find (lambda (layer) (equal (plist-get layer :name) "direct-hit"))
                      (append (plist-get pane :layer) nil)))
    (should (equal (plist-get series-pane :name) "series"))
    (should (seq-find (lambda (layer) (equal (plist-get layer :name) "series-h"))
                      (append (plist-get series-pane :layer) nil)))
    (should (seq-find (lambda (layer) (equal (plist-get layer :name) "series-line"))
                      (append (plist-get series-pane :layer) nil)))))

(ert-deftest financial-chart-compose-two-tone-histograms-stay-out-of-the-colour-legend ()
  (should (financial-chart-compose--two-tone-histogram-p
           '(:style "histogram" :above "green")))
  (should (financial-chart-compose--two-tone-histogram-p
           '(:style "histogram" :below "red")))
  (should-not (financial-chart-compose--two-tone-histogram-p '(:style "histogram")))
  (should-not (financial-chart-compose--two-tone-histogram-p '(:style "line" :above "green"))))

(ert-deftest financial-chart-compose-bars-uses-time-or-index-positions ()
  (should (financial-chart-compose--times-indexed-p '(nil nil)))
  (should-not (financial-chart-compose--times-indexed-p '("2026-01-02" "2026-01-03")))
  (let* ((timed '((:open 1 :high 2 :low 0.5 :close 1.5 :time "2026-01-02")
                  (:open 1.5 :high 2.5 :low 1 :close 2 :time "2026-01-03")))
         (untimed '((:open 1 :high 2 :low 0.5 :close 1.5)
                    (:open 1.5 :high 2.5 :low 1 :close 2)))
         (time-result (financial-chart-compose--bars (list :bars timed)))
         (index-result (financial-chart-compose--bars (list :bars untimed))))
    (should (equal (nth 2 time-result) "temporal"))
    (should (= (length (nth 1 time-result)) 2))
    (should (equal (nth 2 index-result) "quantitative"))
    (should (equal (nth 1 index-result) '(0 1)))))

(ert-deftest financial-chart-compose-readout-includes-price-and-indicator-values ()
  (let* ((ctx '(:up "green" :down "red" :times [1000 2000]))
         (readout (financial-chart-compose--readout
                   ctx '(:style "line") nil '((:name "price") (:name "rsi"))
                   [(:column :rsi :label "RSI" :color "purple" :pane 0)] []))
         (children (append (plist-get readout :children) nil)))
    (should (= (plist-get readout :max_lines) 1))
    (should (equal (mapcar (lambda (c) (plist-get c :component)) children)
                   '("text" "ohlc-readout" "indicator-values")))
    (should (equal (plist-get (plist-get (nth 1 children) :props) :date_field) "date"))
    (should (equal (plist-get (plist-get (nth 2 children) :props) :series)
                   [(:field :rsi :label "RSI" :color "purple" :pane "rsi")]))
    (let* ((with-markup (financial-chart-compose--readout ctx '(:style "line") nil
                                                           '((:name "price")) nil
                                                           [(:id "event" :x 1)]))
           (components (mapcar (lambda (c) (plist-get c :component))
                               (append (plist-get with-markup :children) nil))))
      (should (equal components '("text" "ohlc-readout" "indicator-values" "markup-events"))))))

(ert-deftest financial-chart-compose-carries-live-annotation-markups ()
  (let* ((chart (financial-chart-catalog-example "preset-swing-trader"))
         (spec (financial-chart-compose chart))
         (x-eas (plist-get spec :x-eas))
         (markups (plist-get x-eas :markups))
         (readout (plist-get x-eas :readout))
         (components (mapcar (lambda (child) (plist-get child :component))
                             (append (plist-get readout :children) nil))))
    (should (> (length markups) 0))
    (should (member "markup-events" components))
    (should (seq-find (lambda (event) (plist-get event :id)) (append markups nil)))))

(ert-deftest financial-chart-compose-tags-retry-with-margin-and-applies-theme-config ()
  (let ((calls nil)
        (financial-chart-shift-gutter 0))
    (cl-letf (((symbol-function 'financial-chart-compose--tags-p) (lambda (_) t))
              ((symbol-function 'financial-chart-compose--once)
               (lambda (_) (push financial-chart-shift-gutter calls)
                 (list :gutter financial-chart-shift-gutter))))
      (let ((spec (financial-chart-compose (list :bars (financial-chart-compose-test--bars)))))
        (should (= (plist-get spec :gutter) 6))
        (should (equal (nreverse calls) '(0 6))))))
  (let* ((spec (financial-chart-compose
                (list :bars (financial-chart-compose-test--bars)
                      :theme '(:background "#000000" :foreground "#ffffff"))))
         (config (plist-get spec :config)))
    (should (equal (plist-get config :background) "#000000"))
    (should (equal (plist-get (plist-get config :title) :color) "#ffffff"))))

(ert-deftest financial-chart-compose-y-domain-updates-only-quantitative-layers ()
  (let* ((layers '((:name "quantitative" :encoding (:y (:type "quantitative")))
                   (:name "nominal" :encoding (:y (:type "nominal")))))
         (result (financial-chart-compose--y-domain layers [0 10])))
    (should (equal (plist-get (plist-get (plist-get (car result) :encoding) :y) :scale)
                   '(:domain [0 10])))
    (should (equal (cadr result) (cadr layers)))))

(ert-deftest financial-chart-compose-overlays-carry-the-indicator-numbers ()
  (let* ((bars (financial-chart-compose-test--bars))
         (spec (financial-chart-compose
                (list :bars bars
                      :price '(:series [(:indicator "sma" :params [5]) (:indicator "bollinger-bands")])
                      :panes [(:series ["rsi"])])))
         (rows (append (plist-get (plist-get spec :data) :values) nil))
         (sma (plist-get (financial-chart-indicator-evaluate 'sma bars 5) :values))
         (upper (plist-get (car (financial-chart-indicator-evaluate 'bollinger-bands bars)) :values))
         (rsi (plist-get (financial-chart-indicator-evaluate 'rsi bars) :values)))
    (should (= (length rows) 48))
    ;; Each row sits at its bar's slot and carries the bar's date.
    (should (equal (mapcar (lambda (r) (plist-get r :time)) rows) (number-sequence 0 47)))
    (should (equal (mapcar (lambda (r) (plist-get r :date)) rows)
                   (mapcar (lambda (b) (plist-get b :time)) bars)))
    (cl-loop for (col . expected) in `((:s0 . ,sma) (:s1 . ,upper) (:s4 . ,rsi))
             do (should (equal (mapcar (lambda (r) (let ((v (plist-get r col))) (if (eq v :null) nil v)))
                                       rows)
                               expected)))
    ;; Bollinger's three outputs are three series, ids with .OUTPUT.
    (should (equal (mapcar (lambda (l) (plist-get l :name))
                           (cl-remove-if-not (lambda (l) (string-prefix-p "series-" (plist-get l :name)))
                                             (financial-chart-compose-test--layers spec 0)))
                   '("series-sma-5" "series-bollinger-bands.bollinger-upper"
                     "series-bollinger-bands.bollinger-middle" "series-bollinger-bands.bollinger-lower")))
    ;; RSI's bounds become the pane's domain.
    (should (equal (plist-get (plist-get (plist-get (plist-get (financial-chart-compose-test--layer
                                                                spec 1 "series-rsi")
                                                               :encoding)
                                                    :y)
                                         :scale)
                              :domain)
                   [0 100]))))

(ert-deftest financial-chart-compose-series-styling ()
  (let* ((spec (financial-chart-compose
                (list :bars (financial-chart-compose-test--bars)
                      :price '(:style "line" :color "#111111" :width 3 :dash [5 1]
                               :series [(:indicator "ema" :params [10] :color "#abcdef" :width 2.5 :dash [4 2])
                                        (:indicator "sma" :params [5] :style "step")
                                        (:field "high" :style "dots")])
                      :panes [(:series [(:indicator "macd" :output "macd-histogram"
                                                      :above "#00ff00" :below "#ff0000")])])))
         (ema (financial-chart-compose-test--layer spec 0 "series-ema-10"))
         (price (financial-chart-compose-test--layer spec 0 "price-line"))
         (hist (financial-chart-compose-test--layer spec 1 "series-macd.macd-histogram")))
    (should (equal (plist-get price :mark)
                   '(:type "line" :color "#111111" :strokeWidth 3 :strokeDash [5 1])))
    (should (equal (plist-get (plist-get ema :mark) :strokeWidth) 2.5))
    (should (equal (plist-get (plist-get ema :mark) :strokeDash) [4 2]))
    (should (equal (plist-get (plist-get (plist-get ema :encoding) :color) :datum) "EMA 10"))
    (should (member "#abcdef" (append (plist-get (plist-get (plist-get (plist-get ema :encoding) :color)
                                                            :scale)
                                                 :range)
                                      nil)))
    (should (equal (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "series-sma-5") :mark)
                              :interpolate)
                   "step-after"))
    (should (equal (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "series-high") :mark)
                              :type)
                   "point"))
    (should (equal (plist-get (plist-get hist :mark) :type) "bar"))
    (should (equal (plist-get (plist-get hist :encoding) :color)
                   '(:condition (:test "datum.s3 >= 0" :value "#00ff00") :value "#ff0000")))))

;;; Price styles

(ert-deftest financial-chart-compose-heikin-ashi-math ()
  (let ((ha (financial-chart-styles-heikin-ashi
             '((:open 10 :high 14 :low 9 :close 12) (:open 12 :high 13 :low 8 :close 9)))))
    (should (equal (cdr (assoc "ha_close" ha)) [11.25 10.5]))
    (should (equal (cdr (assoc "ha_open" ha)) [11.0 11.125]))
    (should (equal (cdr (assoc "ha_high" ha)) [14 13]))
    (should (equal (cdr (assoc "ha_low" ha)) [9 8])))
  (let* ((spec (financial-chart-compose (financial-chart-compose-example "heikin-ashi")))
         (row (aref (plist-get (plist-get spec :data) :values) 1)))
    (should (numberp (plist-get row :ha_open)))
    (should (equal (plist-get (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "bodies")
                                                    :encoding)
                                         :y)
                              :field)
                   "ha_open"))))

(ert-deftest financial-chart-compose-price-styles-and-up-down-colours ()
  (let ((bars (financial-chart-compose-test--bars)))
    (cl-flet ((names (style &rest more)
                (mapcar (lambda (l) (plist-get l :name))
                        (financial-chart-compose-test--layers
                         (financial-chart-compose (list :bars bars :price (append (list :style style) more)))
                         0))))
      (should (equal (names "candles") '("wicks" "bodies" "price-hit" nil)))
      (should (equal (names "hollow") '("wicks" "bodies-up" "bodies-down" "price-hit" nil)))
      (should (equal (names "ohlc") '("ranges" "opens" "closes" "price-hit" nil)))
      (should (equal (names "area") '("price-area" "price-line" "price-hit" nil)))
      (should (equal (names "baseline" :baseline 101)
                     '("baseline-above" "baseline-below" "baseline" "price-line" "price-hit" nil))))
    (let* ((spec (financial-chart-compose (list :bars bars :colors '(:up "#0000ff" :down "#ffa500")
                                                :price '(:style "hollow"))))
           (up (financial-chart-compose-test--layer spec 0 "bodies-up")))
      (should (equal (plist-get (plist-get up :mark) :stroke) "#0000ff"))
      (should (equal (plist-get (plist-get up :mark) :fill) "white"))
      (should (equal (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "bodies-down") :mark)
                                :color)
                     "#ffa500")))
    ;; The baseline's level defaults to the first close.
    (let ((rule (financial-chart-compose-test--layer
                 (financial-chart-compose (list :bars bars :price '(:style "baseline"))) 0 "baseline")))
      (should (equal (plist-get (plist-get rule :data) :values)
                     (vector (list :level (plist-get (car bars) :close))))))))

(ert-deftest financial-chart-compose-bars-without-time-use-their-index ()
  (let* ((spec (financial-chart-compose
                '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5) (:open 1.5 :high 3 :low 1 :close 2.5)])))
         (rows (plist-get (plist-get spec :data) :values)))
    (should (equal (mapcar (lambda (r) (plist-get r :time)) rows) '(0 1)))
    (should (equal (plist-get (plist-get (plist-get (financial-chart-compose-test--layer spec 0 "wicks")
                                                    :encoding)
                                         :x)
                              :type)
                   "quantitative"))
    (should (stringp (financial-chart-compose-render
                      '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5) (:open 1.5 :high 3 :low 1 :close 2.5)])
                      :width 40 :height 10)))))

;;; Fills

(ert-deftest financial-chart-compose-fill-rows-switch-where-the-lines-cross ()
  (let ((rows (financial-chart-styles-fill-rows [0 10 20 30] [1 3 nil 5] [2 2 2 2])))
    ;; 1<2 then 3>2: a crossing row at x=5 where both are 2; the nil
    ;; at x=20 starts segment 1.
    (should (equal rows '((:time 0 :a 1 :b 2 :lo 1 :seg 0)
                          (:time 5.0 :a 2.0 :b 2.0 :lo 2.0 :seg 0)
                          (:time 10 :a 3 :b 2 :lo 2 :seg 0)
                          (:time 30 :a 5 :b 2 :lo 2 :seg 1)))))
  (let* ((spec (financial-chart-compose (financial-chart-compose-example "candles")))
         (above (financial-chart-compose-test--layer spec 0 "price-fill-0-above"))
         (below (financial-chart-compose-test--layer spec 0 "price-fill-0-below"))
         (sma10 (plist-get (financial-chart-indicator-evaluate
                            'sma (append (plist-get (financial-chart-compose-example "candles") :bars) nil) 10)
                           :values))
         (rows (append (plist-get (plist-get above :data) :values) nil)))
    (should (equal (plist-get (plist-get above :mark) :color) "#26a69a"))
    (should (equal (plist-get (plist-get below :mark) :color) "#ef5350"))
    (should (equal (plist-get (plist-get above :encoding) :y2) '(:field "lo")))
    ;; Every bar where both SMAs exist, plus the crossings.
    (should (> (length rows) (- 80 29)))
    (should (cl-some (lambda (r) (= (plist-get r :a) (plist-get r :b))) rows))
    (should (equal (plist-get (car rows) :a) (nth 29 sma10))))
  ;; One colour: a single band between A and B; numbers are levels.
  (let ((spec (financial-chart-compose
               (list :bars (financial-chart-compose-test--bars)
                     :panes [(:series ["rsi"] :fills [(:between ["rsi" 70] :color "#ff0000")])]))))
    (should (equal (plist-get (plist-get (financial-chart-compose-test--layer spec 1 "pane-1-fill-0-band") :mark)
                              :color)
                   "#ff0000"))))

;;; Palette

(ert-deftest financial-chart-compose-palette-is-stable-and-distinct ()
  (let ((financial-chart-palette '("c0" "c1" "c2" "c3"))
        (financial-chart-palette-homes '(("sma" . 0) ("ema" . 1))))
    (should (equal (financial-chart-palette-assign '((a . "sma") (b . "sma") (c . "ema") (a . "sma")))
                   '((a . "c0") (b . "c2") (c . "c1"))))
    ;; EMA keeps its home whatever comes before it, unless taken.
    (should (equal (financial-chart-palette-assign '((c . "ema"))) '((c . "c1"))))
    (should (equal (financial-chart-palette-home "unlisted") (financial-chart-palette-home "unlisted"))))
  (let* ((spec (financial-chart-compose
                (list :bars (financial-chart-compose-test--bars)
                      :price '(:series [(:indicator "sma" :params [20]) (:indicator "sma" :params [5])])
                      :panes [(:series [(:indicator "sma" :params [20])])])))
         (colour (lambda (pane name)
                   (let* ((enc (plist-get (financial-chart-compose-test--layer spec pane name) :encoding))
                          (c (plist-get enc :color))
                          (scale (plist-get c :scale)))
                     (aref (plist-get scale :range)
                           (seq-position (plist-get scale :domain) (plist-get c :datum)))))))
    (should (equal (funcall colour 0 "series-sma-20") (car financial-chart-palette)))
    (should-not (equal (funcall colour 0 "series-sma-5") (funcall colour 0 "series-sma-20")))
    ;; The same series in another pane keeps its colour and its column.
    (should (equal (funcall colour 1 "series-sma-20") (funcall colour 0 "series-sma-20")))
    (should (= (length (cl-remove-if-not (lambda (k) (string-match-p "\\`:s[0-9]" (symbol-name k)))
                                         (eas-plist-keys (aref (plist-get (plist-get spec :data) :values) 0))))
               2))))

(ert-deftest financial-chart-compose-palette-repeats-when-every-colour-is-held ()
  (let ((financial-chart-palette '("c0" "c1"))
        (financial-chart-palette-homes '(("sma" . 0) ("ema" . 1))))
    (should (equal (financial-chart-palette-assign
                    '((first-sma . "sma") (ema . "ema") (second-sma . "sma")))
                   '((first-sma . "c0") (ema . "c1") (second-sma . "c0"))))
    (should-not (= (financial-chart-palette-home "unlisted")
                   (financial-chart-palette-home "unknown")))))

;;; Doors and failures

(ert-deftest financial-chart-compose-reads-json-text-and-files ()
  (let* ((file (expand-file-name "step.json" financial-chart-compose-examples-directory))
         (json (with-temp-buffer (insert-file-contents file) (buffer-string))))
    (should (equal (financial-chart-compose file) (financial-chart-compose json)))
    (should (equal (financial-chart-compose file)
                   (financial-chart-compose (financial-chart-compose-example "step"))))))

(ert-deftest financial-chart-compose-shell-door ()
  (let* ((file (expand-file-name "ohlc.json" financial-chart-compose-examples-directory))
         (spec (with-output-to-string
                 (let ((command-line-args-left (list "--" file)))
                   (financial-chart-compose-main))))
         (text (with-output-to-string
                 (let ((command-line-args-left (list file "--backend" "text" "--cols" "50" "--rows" "12")))
                   (financial-chart-compose-main)))))
    (should (equal (eas-json-canonical (eas-json-parse spec))
                   (eas-json-canonical (eas-json-parse (eas-json-encode (financial-chart-compose file))))))
    (should (string-match-p "OHLC bars" text))
    (should (string-match-p "%K" text)))
  (let ((failure (financial-chart-compose-failure
                  (should-error (financial-chart-compose '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5)]
                                                           :price (:style "renko")))))))
    (should (equal (plist-get failure :reason) "UNKNOWN_STYLE"))
    (should (equal (plist-get failure :path) "/price/style"))
    (should (eq (plist-get failure :ok) :false))))

(ert-deftest financial-chart-compose-describe-names-every-style-and-indicator ()
  (let ((d (financial-chart-compose-describe)))
    (should (equal (mapcar (lambda (s) (plist-get s :name)) (plist-get d :styles))
                   (mapcar #'car financial-chart-styles)))
    (should (seq-contains-p (plist-get d :indicators) "rsi"))
    (should (string-match-p "\"calendar\"" (plist-get (plist-get d :chart) :x)))
    (should (stringp (eas-json-encode d)))
    (dolist (style (mapcar #'car financial-chart-styles))
      (should (file-exists-p (expand-file-name (concat style ".json")
                                               financial-chart-compose-examples-directory))))))

(ert-deftest financial-chart-compose-series-resolution-covers-names-values-and-shifts ()
  (let* ((bars (financial-chart-compose-test--bars))
         (named (financial-chart-series--indicator '(:name "sma" :params [5]) bars "/series"))
         (multi (financial-chart-series--indicator '(:indicator "macd" :label "MACD") bars "/series"))
         (values-input (vconcat (number-sequence 1 (length bars))))
         (bad-values (vconcat (number-sequence 1 (length bars))))
         (values (progn (aset values-input 1 :null)
                        (financial-chart-series--values (list :label "my values" :values values-input)
                                                        bars "/series")))
         (shifted (financial-chart-series-resolve (list :values values-input :shift -1)
                                                  bars "/series")))
    (should (= (length named) 1))
    (should (= (length multi) 3))
    (should (equal (financial-chart-series-array '(:params [2 3]) :params "/series") '(2 3)))
    (should-not (financial-chart-series-array '(:params nil) :params "/series"))
    (should-error (financial-chart-series-array '(:params (:fast 2)) :params "/series")
                  :type 'financial-chart-invalid-chart)
    (should (equal (mapcar (lambda (series) (plist-get series :label)) multi)
                   '("MACD macd" "MACD macd-signal" "MACD macd-histogram")))
    (should (equal (plist-get (car values) :id) "my-values"))
    (should (equal (seq-take (append (plist-get (car values) :values) nil) 3) '(1 nil 3)))
    (should (= (plist-get (car shifted) :shift) -1))
    (aset bad-values 1 "bad")
    (should-error (financial-chart-series--values (list :values bad-values) bars "/series")
                  :type 'financial-chart-invalid-chart)
    (should-error (financial-chart-series-resolve 17 bars "/series")
                  :type 'financial-chart-invalid-chart)
    (should-error (financial-chart-series-resolve '(:other t) bars "/series")
                  :type 'financial-chart-invalid-chart)
    (should-error (financial-chart-series-resolve (list :values (make-vector (length bars) 1)
                                                         :shift (1+ financial-chart-series-max-shift))
                                                   bars "/series")
                  :type 'financial-chart-invalid-chart)
    (cl-letf (((symbol-function 'financial-chart-series--indicator)
               (lambda (&rest _)
                 (list (list :id "bad" :label "bad" :key '("bad")
                             :shift (1+ financial-chart-series-max-shift))))))
      (let ((err (should-error (financial-chart-series-resolve '(:indicator "sma") bars "/series")
                               :type 'financial-chart-invalid-chart)))
        (should (equal (plist-get (cddr err) :code) "INVALID_SHIFT"))))
    (let* ((finished (financial-chart-series-finish
                      '((:key (a) :label "duplicate" :palette "a" :values [1])
                        (:key (b) :label "duplicate" :palette "b" :values [2]))))
           (labels (mapcar (lambda (series) (plist-get series :label)) finished)))
      (should (equal labels '("duplicate" "duplicate (2)"))))
    (should (equal (append (financial-chart-series-ref "high" nil bars "/fill") nil)
                   (mapcar (lambda (bar) (plist-get bar :high)) bars)))))

(ert-deftest financial-chart-compose-failures-name-code-and-path ()
  (let ((bars (financial-chart-compose-test--bars)))
    (financial-chart-compose-test--fails "NO_BARS" "/bars" (financial-chart-compose '(:bars [])))
    (financial-chart-compose-test--fails "UNKNOWN_STYLE" "/price/style"
      (financial-chart-compose (list :bars bars :price '(:style "renko"))))
    (financial-chart-compose-test--fails "UNKNOWN_INDICATOR" "/panes/0/series/1/indicator"
      (financial-chart-compose (list :bars bars :panes [(:series ["rsi" "nope"])])))
    (financial-chart-compose-test--fails "UNKNOWN_OUTPUT" "/price/series/0/output"
      (financial-chart-compose (list :bars bars :price '(:series [(:indicator "macd" :output "x")]))))
    (financial-chart-compose-test--fails "INDICATOR_FAILED" "/price/series/0/params"
      (financial-chart-compose (list :bars bars :price '(:series [(:indicator "sma" :params ["x"])]))))
    (financial-chart-compose-test--fails "LENGTH_MISMATCH" "/price/series/0/values"
      (financial-chart-compose (list :bars bars :price '(:series [(:values [1 2] :label "v")]))))
    (financial-chart-compose-test--fails "UNKNOWN_FIELD" "/price/series/0/field"
      (financial-chart-compose (list :bars bars :price '(:series [(:field "vwap")]))))
    (financial-chart-compose-test--fails "UNKNOWN_STYLE" "/price/series/0/style"
      (financial-chart-compose (list :bars bars :price '(:series [(:indicator "sma" :style "ribbon")]))))
    (financial-chart-compose-test--fails "UNKNOWN_SERIES" "/price/fills/0/between/1"
      (financial-chart-compose (list :bars bars :price '(:series ["sma"] :fills [(:between ["sma" "ema"])]))))
    (financial-chart-compose-test--fails "INVALID_FILL" "/price/fills/0/between"
      (financial-chart-compose (list :bars bars :price '(:fills [(:between ["close"])]))))
    (financial-chart-compose-test--fails "INVALID_PANE" "/panes/0"
      (financial-chart-compose (list :bars bars :panes ["rsi"])))
    (financial-chart-compose-test--fails "EMPTY_PANE" "/panes/1"
      (financial-chart-compose (list :bars bars :panes [(:rules [1]) ()])))
    (financial-chart-compose-test--fails "NO_VOLUME" "/panes/0/volume"
      (financial-chart-compose '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5)] :panes [(:volume t)])))
    (financial-chart-compose-test--fails "INVALID_TIME" "/bars/1/time"
      (financial-chart-compose '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5 :time "2026-01-02")
                                        (:open 1 :high 2 :low 0.5 :close 1.5)])))
    (financial-chart-compose-test--fails "INVALID_TIME" "/bars/0/time"
      (financial-chart-compose '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5 :time "not-a-time")])))
    (let ((err (financial-chart-compose-test--fails "INVALID_BAR" "/bars/1"
                 (financial-chart-compose '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5)
                                                   (:open 1 :high 2 :low 0.5)])))))
      (should (equal (plist-get (cddr err) :index) 1)))
    ;; Every failure is a financial-chart-error.
    (should-error (financial-chart-compose '(:bars [])) :type 'financial-chart-error)))

(ert-deftest financial-chart-compose-series-layers-and-read-errors ()
  (let* ((ctx '(:up "up" :down "down"))
         (legend '(nil . nil))
         (hist (financial-chart-compose--series-layer
                ctx '(:id "h" :column "h" :label "Histogram" :style "histogram" :above "green") legend))
         (area (financial-chart-compose--series-layer
                ctx '(:id "a" :column "a" :label "Area" :style "area") legend))
         (dots (financial-chart-compose--series-layer
                ctx '(:id "d" :column "d" :label "Dots" :style "dots") legend))
         (step (financial-chart-compose--series-layer
                ctx '(:id "s" :column "s" :label "Step" :style "step") legend)))
    (should (equal (plist-get hist :mark) '(:type "bar" :opacity 0.8 :cornerRadius 0 :cornerRadiusEnd 0)))
    (should (equal (plist-get (plist-get hist :encoding) :color)
                   '(:condition (:test "datum.h >= 0" :value "green") :value "down")))
    (should (equal (plist-get area :mark) '(:type "area" :opacity 0.3)))
    (should (equal (plist-get dots :mark) '(:type "point" :filled t :size 12)))
    (should (equal (plist-get (plist-get (plist-get step :encoding) :x) :field) "time")))
  (should-error (financial-chart-compose-read :bad) :type 'financial-chart-invalid-chart)
  (should-error (financial-chart-compose-read "/no/such/financial-chart.json")
                :type 'financial-chart-invalid-chart))

(ert-deftest financial-chart-compose-bars-reject-null-volume ()
  (financial-chart-compose-test--fails "INVALID_BAR" "/bars/0"
    (financial-chart-compose--bars
     '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5 :volume :null)]))))

(ert-deftest financial-chart-compose-valid-times-fill-defaults-and-empty-scene-size ()
  (let* ((bars (financial-chart-compose-test--bars))
         (resolved (financial-chart-compose--bars
                    '(:bars [(:open 1 :high 2 :low 0.5 :close 1.5 :time "2026-03-02")]))))
    (should (equal (nth 2 resolved) "temporal"))
    (should (numberp (car (nth 1 resolved))))
    (should (= (financial-chart-compose--text-group
                '(:size (:cell [8 16]) :views []) (list :bars bars))
               1)))
  (should-error (financial-chart-compose-example "missing-style")
                :type 'financial-chart-invalid-chart)
  (let* ((bars (financial-chart-compose-test--bars))
         (spec (financial-chart-compose
                (list :bars bars
                      :price '(:series ["sma"] :fills [(:between ["sma" 100])]))))
         (fill (financial-chart-compose-test--layer spec 0 "price-fill-0-band")))
    (should (equal (plist-get (plist-get fill :mark) :color)
                   financial-chart-catalog-zone-color))))

(ert-deftest financial-chart-compose-two-tone-series-and-directional-fills ()
  (let* ((layer (financial-chart-compose--series-layer
                 '(:x-type "quantitative" :up "green" :down "red")
                 '(:id "momentum" :column "momentum" :style "histogram"
                   :above "lime" :below "rose")
                 '(nil . nil)))
         (colour (plist-get (plist-get layer :encoding) :color))
         (fallback (plist-get (plist-get
                              (financial-chart-compose--series-layer
                               '(:x-type "quantitative" :up "green" :down "red")
                               '(:id "momentum" :column "momentum" :style "histogram") '(nil . nil))
                              :encoding) :color))
         (below-only (plist-get (plist-get
                                 (financial-chart-compose--series-layer
                                  '(:x-type "quantitative" :up "green" :down "red")
                                  '(:id "momentum" :column "momentum" :style "histogram" :below "rose")
                                  '(nil . nil))
                                 :encoding) :color))
         (fills (financial-chart-styles-fill-layers
                 '(:x-type "quantitative" :up "green" :down "red")
                 '((:time 0 :a 2 :b 1 :lo 1 :seg 0))
                 '(:above "lime" :below "rose") "test"))
         (marks (mapcar (lambda (fill) (plist-get (plist-get fill :mark) :color)) fills)))
    (should (equal colour '(:condition (:test "datum.momentum >= 0" :value "lime") :value "rose")))
    (should (equal fallback '(:datum nil :type "nominal" :title :null
                              :scale (:domain [] :range []))))
    (should (equal below-only
                   '(:condition (:test "datum.momentum >= 0" :value "green") :value "rose")))
    (should (equal marks '("lime" "rose")))))

(ert-deftest financial-chart-compose-fill-colours-fall-back-to-context ()
  (let ((fills (financial-chart-styles-fill-layers
                '(:x-type "quantitative" :up "green" :down "red")
                '((:time 0 :a 2 :b 1 :lo 1 :seg 0))
                nil "test")))
    (should (equal (mapcar (lambda (fill) (plist-get (plist-get fill :mark) :color)) fills)
                   '("green" "red")))))

(ert-deftest financial-chart-compose-text-group-uses-hit-spans-and-reports-index ()
  (let* ((chart '(:bars [1 2 3 4 5]))
         (scene (lambda (items)
                  (list :size '(:cell [10 10])
                        :views (vector (list :marks (vector (list :id "price-hit" :items items))))))))
    (should (= (financial-chart-compose--text-group
                (funcall scene [(:x 100 :x1 0) (:x 110 :x1 10) (:x 120 :x1 20)
                                (:x 130 :x1 30) (:x 140 :x1 40)]) chart) 1))
    (should (= (financial-chart-compose--text-group
                (funcall scene [(:x 20) (:x 110 :x1 10) (:x 120 :x1 20)
                                (:x 130 :x1 30) (:x 140 :x1 40)]) chart) 1.25)))
  (let ((failure (financial-chart-compose-failure
                  '(financial-chart-invalid-chart "bad" :code "BAD" :index 3))))
    (should (= (plist-get failure :index) 3))))

(ert-deftest financial-chart-compose-failure-and-cli-report-unstructured-error ()
  (let ((failure (financial-chart-compose-failure '(error 23))))
    (should (eq (plist-get failure :ok) :false))
    (should (equal (plist-get failure :reason) "error"))
    (should (stringp (plist-get failure :message))))
  (let ((failure (financial-chart-compose-failure
                  '(financial-chart-invalid-chart "another message"
                    :code "OTHER" :path "/other"))))
    (should (equal (plist-get failure :reason) "OTHER"))
    (should (equal (plist-get failure :message) "another message"))
    (should (equal (plist-get failure :path) "/other"))
    (should-not (plist-member failure :index)))
  (let ((failure (financial-chart-compose-failure '(wrong-type-argument 42))))
    (should (equal (plist-get failure :reason) "wrong-type-argument"))
    (should (equal (plist-get failure :message) "Wrong type argument: 42")))
  (let ((failure (financial-chart-compose-failure
                  '(financial-chart-invalid-chart "indexed" :code "INDEXED" :index 7))))
    (should (equal (plist-get failure :index) 7)))
  (let ((status nil)
        (command-line-args-left '("/no/such/chart.json")))
    (cl-letf (((symbol-function 'kill-emacs) (lambda (code) (throw 'compose-cli-exit code)))
              ((symbol-function 'message) (lambda (&rest _args) nil)))
      (setq status (catch 'compose-cli-exit (financial-chart-compose-main))))
    (should (equal status 1))))

(defun financial-chart-compose-test--wave (n)
  "N synthetic daily bars, a deterministic wave with volume."
  (cl-loop for i from 0 below n
           for c = (+ 100 (* 8 (sin (/ i 9.0))) (* 3 (sin (/ i 2.3))))
           for o = (+ c (* 1.5 (sin (* i 1.7))))
           collect (list :time (format-time-string "%F" (+ 1767225600 (* i 86400)) t)
                         :open o :high (+ (max o c) 1.2) :low (- (min o c) 1.1) :close c
                         :volume (+ 1000 (* 300 (abs (sin (/ i 4.0))))))))

;;; "visible": indicators warmed up over bars that do not draw

(ert-deftest financial-chart-visible-draws-the-last-bars-with-warmed-up-indicators ()
  (let* ((bars (vconcat (financial-chart-compose-test--wave 120)))
         (chart (list :bars bars :visible 60
                      :price '(:style "candles" :series [(:indicator "sma" :params [50])])))
         (spec (financial-chart-compose chart))
         (rows (append (plist-get (plist-get spec :data) :values) nil))
         (sma :s0))
    ;; 60 rows drawn, the first at bar 60 on the trading axis.
    (should (= (length rows) 60))
    (should (= (plist-get (car rows) :time) 60))
    ;; SMA 50 has a value on the first drawn bar: no warm-up gap.
    (should (numberp (plist-get (car rows) sma)))
    ;; The x scale starts at the first drawn bar.
    (let* ((price (aref (plist-get spec :vconcat) 0))
           (x (plist-get (plist-get (aref (plist-get price :layer) 0) :encoding) :x)))
      (should (equal (plist-get (plist-get x :scale) :domain) [59.5 119.5])))))

(ert-deftest financial-chart-visible-rejects-a-non-count ()
  (financial-chart-compose-test--fails "INVALID_VISIBLE" "/visible"
    (financial-chart-compose (list :bars (vconcat (financial-chart-compose-test--wave 10)) :visible "x"))))

(ert-deftest financial-chart-bars-are-square-cornered ()
  (let* ((chart (list :bars (vconcat (financial-chart-compose-test--wave 40)) :price '(:style "candles")
                      :panes [(:volume t)]))
         (svg (financial-chart-compose-render chart :backend 'svg :width 800 :height 400)))
    ;; eas's default theme rounds bar ends (an arc in the path): never here.
    (should-not (string-match-p "A[0-9.]+,[0-9.]+ 0 0 1" svg))))

;;; Every bar in text (fc-gty.33)

(ert-deftest financial-chart-aggregate-rows-partition-the-bars ()
  (let* ((bars (financial-chart-compose-test--wave 7))
         (ctx (list :bars bars :xs (vconcat (number-sequence 0 6))))
         (rows (append (financial-chart-styles-aggregate-rows ctx 1.75) nil)))
    ;; 7 bars at 1.75 per run: 4 runs, of bars 0-1, 2-3, 4-5 and 6.
    (should (= (length rows) 4))
    (should (equal (mapcar (lambda (r) (plist-get r :open)) rows)
                   (mapcar (lambda (i) (plist-get (nth i bars) :open)) '(0 2 4 6))))
    (should (equal (mapcar (lambda (r) (plist-get r :close)) rows)
                   (mapcar (lambda (i) (plist-get (nth i bars) :close)) '(1 3 5 6))))
    (should (= (plist-get (car rows) :high) (max (plist-get (nth 0 bars) :high) (plist-get (nth 1 bars) :high))))
    (should (= (plist-get (car rows) :low) (min (plist-get (nth 0 bars) :low) (plist-get (nth 1 bars) :low))))
    ;; Evenly spaced, 1.75 bars apart.
    (should (equal (mapcar (lambda (r) (plist-get r :time)) rows) '(0.375 2.125 3.875 5.625)))))

(ert-deftest financial-chart-text-draws-every-bar ()
  "300 bars at 80 columns: one aggregated candle per price column."
  (let* ((chart (list :bars (vconcat (financial-chart-compose-test--wave 300)) :price '(:style "candles")
                      :panes [(:volume t)]))
         (scene (eas-compile (financial-chart-compose chart) :target 'text :size '(:cols 80 :rows 24)))
         (k (financial-chart-compose--text-group scene chart))
         (cols (/ 300 k)))
    (should (> k 1))
    (let* ((financial-chart-styles-aggregate k)
           (scene (eas-compile (financial-chart-compose chart) :target 'text :size '(:cols 80 :rows 24)))
           (price (seq-find (lambda (v) (equal (plist-get v :id) "price")) (plist-get scene :views)))
           (bodies (seq-find (lambda (m) (string-suffix-p "bodies" (or (plist-get m :name) (plist-get m :id) "")))
                             (plist-get price :marks)))
           (cw (aref (plist-get (plist-get scene :size) :cell) 0))
           (xs (mapcar (lambda (it) (floor (+ (plist-get it :x) (/ (plist-get it :w) 2.0)) cw))
                       (append (plist-get bodies :items) nil))))
      (should (= (length xs) (round cols)))
      ;; Each candle in a column of its own.
      (should (= (length (delete-dups (copy-sequence xs))) (length xs))))
    ;; The rendered text keeps one body or wick glyph per price column.
    (should (string-match-p "[█▒│]" (financial-chart-compose-render chart :width 80 :height 24)))))

(ert-deftest financial-chart-series-get-normalizes-null-and-reads-plists ()
  (should (null (financial-chart-series-get nil :close)))
  (should (null (financial-chart-series-get [(:close 100)] :close)))
  (should (null (financial-chart-series-get '(:close :null) :close)))
  (should (null (financial-chart-series-get '(:close :false) :close)))
  (should (= (financial-chart-series-get '(:close 100) :close) 100)))

(provide 'financial-chart-eas-compose-test)
;;; financial-chart-eas-compose-test.el ends here
