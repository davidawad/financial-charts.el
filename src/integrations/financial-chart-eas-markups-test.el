;;; financial-chart-eas-markups-test.el --- automatic levels, patterns, drawing tools and presets -*- lexical-binding: t; -*-

;;; Commentary:

;; fc-gty: the markup annotations of `financial-chart-eas-markups' and
;; the presets of `financial-chart-eas-presets' on composed charts.

;;; Code:

(require 'ert)
(require 'financial-chart-test-support)
(require 'financial-chart)
(require 'eas-agent-core)
(require 'financial-chart-detectors-harness-test)

(defun financial-chart-markups-test--bars ()
  "The catalog examples' 100 bars."
  (plist-get (financial-chart-catalog-example "fibonacci") :bars))

(defun financial-chart-markups-test--layers (annotations &optional chart)
  "Price-pane layers named after an annotation for ANNOTATIONS on the example bars.
CHART adds top-level keys."
  (let ((spec (financial-chart-compose
               (append chart (list :bars (financial-chart-markups-test--bars)
                                   :price (list :annotations annotations))))))
    (cl-remove-if-not (lambda (l) (string-match-p "annotation" (or (plist-get l :name) "")))
                      (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil))))

(defun financial-chart-markups-test--named (layers name)
  "The layer of LAYERS called NAME."
  (cl-find name layers :key (lambda (l) (plist-get l :name)) :test #'equal))

(defun financial-chart-markups-test--rows (layer)
  "LAYER's own data rows."
  (append (plist-get (plist-get layer :data) :values) nil))

(defmacro financial-chart-markups-test--fails (code path &rest body)
  "Assert BODY signals `financial-chart-invalid-chart' with CODE and PATH."
  (declare (indent 2))
  `(let ((err (should-error (progn ,@body) :type 'financial-chart-invalid-chart)))
     (should (equal (list (plist-get (cddr err) :code) (plist-get (cddr err) :path)) (list ,code ,path)))))

(ert-deftest financial-chart-markup-scalar-options-validate-and-default ()
  (should (= (financial-chart-markup--int '(:width 5) :width "/price/annotations/0" 2) 5))
  (should (= (financial-chart-markup--int nil :width "/price/annotations/0" 2) 2))
  (should (= (financial-chart-markup--int '(:width 2) :width "/price/annotations/0" 4 2) 2))
  (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/width"
    (financial-chart-markup--int '(:width 1.5) :width "/price/annotations/0" 2))
  (should (= (financial-chart-markup--positive '(:stroke 1.5) :stroke "/price/annotations/0" 2) 1.5))
  (should (= (financial-chart-markup--positive nil :stroke "/price/annotations/0" 2) 2))
  (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/stroke"
    (financial-chart-markup--positive '(:stroke 0) :stroke "/price/annotations/0" 2))
  (should (equal (financial-chart-markup--choice nil :style "/price/annotations/0" '("solid" "dash")) "solid"))
  (should (equal (financial-chart-markup--choice '(:style "dash") :style "/price/annotations/0" '("solid" "dash")) "dash"))
  (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/style"
    (financial-chart-markup--choice '(:style "dots") :style "/price/annotations/0" '("solid" "dash")))
  (should (equal (financial-chart-markup--ratios nil "/price/annotations/0" [1.0 1.618]) '(1.0 1.618)))
  (should (equal (financial-chart-markup--ratios '(:levels (1.0 2.0)) "/price/annotations/0" nil) '(1.0 2.0)))
  (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/levels"
    (financial-chart-markup--ratios '(:levels [1.0 "bad"]) "/price/annotations/0" nil)))

(ert-deftest financial-chart-markups-every-type-is-registered-and-described ()
  (dolist (type (mapcar #'car financial-chart-markup-types))
    (should (member type financial-chart-annotation-types))
    (should (seq-contains-p (plist-get (plist-get (financial-chart-compose-describe) :annotations) :types)
                            type)))
  (should (= (length (plist-get (financial-chart-compose-describe) :candle-patterns))
             (length (financial-chart-candle-pattern-list)))))

(ert-deftest financial-chart-markups-support-resistance-draws-ranked-levels ()
  (let* ((layers (financial-chart-markups-test--layers [(:type "support-resistance" :max 3 :bands t)]))
         (levels (financial-chart-support-resistance
                  (car (financial-chart-compose--bars (list :bars (financial-chart-markups-test--bars))))
                  :max 3))
         (rows (financial-chart-markups-test--rows
                (financial-chart-markups-test--named layers "price-annotation-0-support"))))
    (should levels)
    (should (= (length rows) (length (seq-filter (lambda (l) (eq (plist-get l :kind) 'support)) levels))))
    (should (string-match-p "\\`S [0-9.]+ x[0-9]+\\'" (plist-get (car rows) :label)))
    (should (financial-chart-markups-test--named layers "price-annotation-0-support-bands"))
    (should (equal (plist-get (plist-get (financial-chart-markups-test--named layers "price-annotation-0-support") :mark)
                              :color)
                   financial-chart-palette-up))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/max"
      (financial-chart-markups-test--layers [(:type "support-resistance" :max 0)]))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/atr"
      (financial-chart-markups-test--layers [(:type "support-resistance" :atr -1)]))
    ;; Each drawn level is the newest event of a level.auto-sr cluster.
    (should (string-prefix-p "level.auto-sr@" (plist-get (car rows) :id)))))

(ert-deftest financial-chart-markups-patterns-mark-bars-by-direction ()
  (let* ((layers (financial-chart-markups-test--layers [(:type "patterns")]))
         (bull (financial-chart-markups-test--named layers "price-annotation-0-bullish"))
         (bear (financial-chart-markups-test--named layers "price-annotation-0-bearish"))
         (bars (vconcat (financial-chart-markups-test--bars))))
    (should (equal (plist-get (plist-get bull :mark) :shape) "triangle-up"))
    (should (equal (plist-get (plist-get bear :mark) :shape) "triangle-down"))
    ;; Bullish marks sit under their bar's low.
    (dolist (row (financial-chart-markups-test--rows bull))
      (should (< (plist-get row :y) (plist-get (aref bars (plist-get row :time)) :low)))
      (should (member (plist-get row :name) (financial-chart-candle-pattern-list)))
      (should (string-prefix-p "pattern." (plist-get row :id))))
    (let ((only (financial-chart-markups-test--layers [(:type "patterns" :only ["doji"] :labels "name")])))
      (should (seq-every-p (lambda (r) (equal (plist-get r :label) "doji"))
                           (financial-chart-markups-test--rows
                            (financial-chart-markups-test--named only "price-annotation-0-neutral"))))
      (should-not (financial-chart-markups-test--named only "price-annotation-0-bullish")))
    (should-not (financial-chart-markups-test--named
                 (financial-chart-markups-test--layers [(:type "patterns" :labels "none")])
                 "price-annotation-0-bullish-labels"))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/only/1"
      (financial-chart-markups-test--layers [(:type "patterns" :only ["hammer" "rising-hammer"])]))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/labels"
      (financial-chart-markups-test--layers [(:type "patterns" :labels "long")]))))

(ert-deftest financial-chart-markups-zigzag-and-auto-trendlines ()
  (let* ((layers (financial-chart-markups-test--layers [(:type "zigzag" :deviation 4 :labels t)
                                                        (:type "auto-trendlines" :left 2)]))
         (zig (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-0")))
         (support (car (financial-chart-markups-test--rows
                        (financial-chart-markups-test--named layers "price-annotation-1-support")))))
    (should (>= (length zig) 2))
    (should (financial-chart-markups-test--named layers "price-annotation-0-running"))
    ;; Legs join end to start.
    (cl-loop for (a b) on zig while b do (should (equal (plist-get a :time2) (plist-get b :time))))
    (should (seq-every-p (lambda (r) (member (plist-get r :label) '("HH" "HL" "LH" "LL")))
                         (financial-chart-markups-test--rows
                          (financial-chart-markups-test--named layers "price-annotation-0-labels"))))
    ;; Extended right to the last bar.
    (should (= (plist-get support :time2) 99))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/deviation"
      (financial-chart-markups-test--layers [(:type "zigzag" :deviation -1)]))))

(ert-deftest financial-chart-markups-fib-extension-and-time-zones ()
  (let* ((layers (financial-chart-markups-test--layers
                  [(:type "fib-extension" :from ["2026-03-18" 128.72] :to ["2026-05-08" 104.89]
                    :then ["2026-05-22" 111.95] :levels [1 1.618] :extend t)
                   (:type "fib-timezones" :at "2026-02-02")]))
         (ext (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-0")))
         (zones (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-1"))))
    (should (equal (mapcar (lambda (r) (/ (round (* 100 (plist-get r :y))) 100.0)) ext)
                   (list (/ (round (* 100 (+ 111.95 (- 104.89 128.72)))) 100.0)
                         (/ (round (* 100 (+ 111.95 (* 1.618 (- 104.89 128.72))))) 100.0))))
    (should (equal (mapcar (lambda (r) (plist-get r :time)) zones) '(0 1 2 3 5 8 13 21 34 55 89)))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/then"
      (financial-chart-markups-test--layers [(:type "fib-extension" :from ["2026-03-18" 1] :to ["2026-05-08" 2])]))
    ;; Without points it uses the last confirmed zigzag pivots.
    (should (financial-chart-markups-test--layers [(:type "fib-extension" :deviation 4)]))))

(ert-deftest financial-chart-markups-channel-and-pitchfork ()
  (let* ((layers (financial-chart-markups-test--layers
                  [(:type "channel" :from ["2026-05-08" 104] :to ["2026-06-01" 117] :offset 5 :extend "none")
                   (:type "channel" :window 30)
                   (:type "pitchfork" :points [["2026-04-17" 114] ["2026-05-07" 105] ["2026-05-22" 112]])]))
         (fixed (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-0")))
         (fork (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-2"))))
    (should (equal (mapcar (lambda (r) (list (plist-get r :y) (plist-get r :y2))) fixed)
                   '((104.0 117.0) (109.0 122.0))))
    (should (= (length (financial-chart-markups-test--rows
                        (financial-chart-markups-test--named layers "price-annotation-1"))) 2))
    ;; Median line from the first point through the middle of the others.
    (should (= (length fork) 3))
    (should (= (plist-get (car fork) :y) 114))
    (should (financial-chart-markups-test--named
             (financial-chart-markups-test--layers [(:type "pitchfork" :deviation 4)])
             "price-annotation-0"))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/through"
      (financial-chart-markups-test--layers [(:type "channel" :from ["2026-05-08" 104] :to ["2026-06-01" 117])]))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/points"
      (financial-chart-markups-test--layers [(:type "pitchfork" :points [["2026-04-17" 114]])]))))

(ert-deftest financial-chart-markups-anchored-vwap-measure-measured-move ()
  (let* ((layers (financial-chart-markups-test--layers
                  [(:type "anchored-vwap" :at "2026-05-01")
                   (:type "measure" :from ["2026-03-18" 128.72] :to ["2026-05-08" 104.89])
                   (:type "measured-move" :from ["2026-05-08" 104.89] :to ["2026-05-22" 111.95]
                    :then ["2026-05-21" 109.6])]))
         (vwap (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-0")))
         (label (car (financial-chart-markups-test--rows
                      (financial-chart-markups-test--named layers "price-annotation-1-label"))))
         (target (car (financial-chart-markups-test--rows
                       (financial-chart-markups-test--named layers "price-annotation-2-target")))))
    (should (= (plist-get (car vwap) :time) 64))
    (should (= (length vwap) 36))
    (should (string-match-p "\\`-23\\.83 (-18\\.5%) 37 bars\\'" (plist-get label :label)))
    (should (< (abs (- (plist-get target :y) (+ 109.6 (- 111.95 104.89)))) 1e-9))
    (financial-chart-markups-test--fails "NO_VOLUME" "/price/annotations/0"
      (financial-chart-compose
       (list :bars (vconcat (mapcar (lambda (b) (cl-loop for (k v) on b by #'cddr unless (eq k :volume) append (list k v)))
                                    (financial-chart-markups-test--bars)))
             :price '(:annotations [(:type "anchored-vwap")]))))))

(ert-deftest financial-chart-presets-merge-files-inline-and-the-chart ()
  (let* ((chart (financial-chart-presets-apply
                 (list :bars [] :preset ["swing-trader" "mine"]
                       :presets '(:mine (:price (:annotations [(:type "zigzag")] :style "line")
                                         :panes [(:study "macd")]))
                       :price '(:style "hollow" :series [(:indicator "ema" :params [9])]))))
         (price (plist-get chart :price)))
    ;; The chart's own scalar keys win; lists append in order.
    (should (equal (plist-get price :style) "hollow"))
    (should (equal (mapcar (lambda (s) (aref (plist-get s :params) 0)) (plist-get price :series))
                   '(7 20 50 9)))
    (should (equal (mapcar (lambda (a) (plist-get a :type)) (plist-get price :annotations))
                   '("fibonacci" "support-resistance" "patterns" "zigzag")))
    (should (equal (mapcar (lambda (p) (plist-get p :study)) (plist-get chart :panes))
                   '("volume" "rsi" "macd")))
    (should-not (plist-get chart :doc))
    ;; Every shipped preset compiles.
    (dolist (name (financial-chart-presets-list))
      (should (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset name))))
    (should (member "swing-trader" (financial-chart-presets-list)))))

(ert-deftest financial-chart-presets-fail-with-their-path ()
  (financial-chart-markups-test--fails "UNKNOWN_PRESET" "/preset/1"
    (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset ["trend" "nope"])))
  (financial-chart-markups-test--fails "UNKNOWN_PRESET" "/preset"
    (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset "../trend")))
  (financial-chart-markups-test--fails "INVALID_PRESET" "/preset"
    (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset 3)))
  (financial-chart-markups-test--fails "PRESET_CYCLE" "/preset/preset"
    (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset "a"
                                   :presets '(:a (:preset "a"))))))

(ert-deftest financial-chart-presets-merge-laws-and-provenance ()
  (let* ((chart (list :bars (financial-chart-markups-test--bars) :preset ["swing-trader" "fibonacci"]
                      :colors '(:up "#00ff00")
                      :price '(:series [(:indicator "sma" :params [20] :color "#000000")]
                               :annotations [(:type "fibonacci")])))
         (x (financial-chart-expand chart))
         (price (plist-get x :price)))
    ;; A repeated id replaces the earlier entry in its place.
    (should (equal (mapcar (lambda (s) (list (aref (plist-get s :params) 0) (plist-get s :origin)))
                           (plist-get price :series))
                   '((7 "preset:swing-trader") (20 "chart") (50 "preset:swing-trader"))))
    (should (equal (plist-get (nth 1 (append (plist-get price :series) nil)) :color) "#000000"))
    ;; Two presets' fibonacci and the chart's are one entry, the chart's.
    (should (equal (seq-count (lambda (a) (equal (plist-get a :type) "fibonacci")) (plist-get price :annotations)) 1))
    (should (equal (plist-get (seq-find (lambda (a) (equal (plist-get a :type) "fibonacci")) (plist-get price :annotations))
                              :origin)
                   "chart"))
    (should (seq-every-p (lambda (p) (equal (plist-get p :origin) "preset:swing-trader")) (plist-get x :panes)))
    (should (equal (plist-get (plist-get x :colors) :up) "#00ff00"))
    ;; The expansion composes like the chart.
    (should (equal (financial-chart-compose-render x) (financial-chart-compose-render chart)))
    (should (eq (plist-get (financial-chart-expand-verb chart) :ok) t))
    (should (equal (plist-get (financial-chart-expand-verb (list :bars [] :preset "nope")) :reason) "UNKNOWN_PRESET"))))

(ert-deftest financial-chart-presets-owner-directories-and-lint ()
  (should (equal (financial-chart-presets-lint) nil))
  (let* ((dir (make-temp-file "fc-presets" t))
         (financial-chart-preset-directories (list dir)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "trend.json" dir)
            (insert "{\"preset/v1\": \"trend\", \"doc\": \"mine\", \"price\": {\"studies\": [\"psar\"]}}"))
          (with-temp-file (expand-file-name "bad.json" dir)
            (insert "{\"price\": {}}"))
          ;; The owner's file shadows the package's.
          (should (equal (plist-get (financial-chart-preset-get "trend") :doc) "mine"))
          (should (equal (plist-get (financial-chart-presets-apply (list :preset "trend")) :price)
                         '(:studies ["psar"])))
          (should (assoc "bad" (financial-chart-presets-lint))))
      (delete-directory dir t))))

(ert-deftest financial-chart-markups-chart-events-are-data ()
  (let ((events (financial-chart-chart-events (expand-file-name "examples/indicators/annotations.json"
                                                                financial-chart-root))))
    (should (equal (mapcar (lambda (e) (plist-get e :detector)) events)
                   '("constant.level" "constant.level" "constant.trendline" "constant.event"
                     "constant.box" "constant.text" "constant.event")))
    (should (equal (plist-get (car events) :geometry) '(:y 127.3 :from "2026-03-09" :to "2026-04-17"))))
  (let* ((events (financial-chart-chart-events
                  (list :bars (financial-chart-markups-test--bars) :preset "swing-trader")))
         (detectors (delete-dups (mapcar (lambda (e) (plist-get e :detector)) events))))
    (should (member "level.auto-sr" detectors))
    (should (member "fib.retracement" detectors))
    (should (seq-some (lambda (d) (string-prefix-p "pattern." d)) detectors))
    ;; The drawn S/R ids are among them.
    (let* ((layers (financial-chart-markups-test--layers [(:type "support-resistance")]))
           (ids (mapcar (lambda (r) (plist-get r :id))
                        (append (financial-chart-markups-test--rows
                                 (financial-chart-markups-test--named layers "price-annotation-0-support"))
                                (financial-chart-markups-test--rows
                                 (financial-chart-markups-test--named layers "price-annotation-0-resistance"))))))
      (should ids)
      (dolist (id ids) (should (member id (mapcar (lambda (e) (plist-get e :id)) events)))))))

(ert-deftest financial-chart-cohorts-are-presets ()
  (let ((cohorts (financial-chart--cohorts)))
    (dolist (name '(trend-following mean-reversion momentum))
      (should (string-prefix-p "preset " (plist-get (cdr (assq name cohorts)) :provenance))))
    (should (equal (plist-get (cdr (assq 'trend-following cohorts)) :members)
                   '((:fn financial-chart-sma :args (20) :face font-lock-keyword-face)
                     (:fn financial-chart-sma :args (50) :face font-lock-type-face)
                     (:fn financial-chart-vwap :args nil :face font-lock-constant-face))))
    (should (equal (plist-get (cdr (assq 'momentum cohorts)) :members)
                   '((:indicator "finance.market.rsi-14" :params (:period 14)))))
    ;; A cohort preset is an ordinary preset too.
    (should (financial-chart-compose (list :bars (financial-chart-markups-test--bars) :preset "mean-reversion")))
    (should (eq (plist-get (car (last (financial-chart-resolve-cohort 'mean-reversion))) :panel) 'oscillator))
    ;; The obsolete defcustom still adds and shadows.
    (let ((financial-chart-indicator-cohorts '((momentum :doc "mine" :members ((:fn financial-chart-sma :args (3)))))))
      (should (equal (plist-get (financial-chart--cohort 'momentum) :doc) "mine")))))

(ert-deftest financial-chart-summarize-reads-the-chart ()
  (let* ((chart (financial-chart-catalog-example "preset-swing-trader"))
         (d (financial-chart-summarize chart))
         (bars (financial-chart-markups-test--bars)))
    (should (equal (plist-get d :bars-id) (financial-chart-bars-id (car (financial-chart-compose--bars chart)))))
    (should (= (length (plist-get d :bars-id)) 16))
    (should (equal (plist-get (plist-get d :last) :time) "2026-06-19"))
    ;; Levels nearest first, with the drawn ids.
    (let ((levels (append (plist-get d :levels) nil)))
      (should levels)
      (should (cl-every (lambda (l) (string-prefix-p "level.auto-sr@" (plist-get l :id))) levels))
      (should (apply #'<= (mapcar (lambda (l) (abs (plist-get l :distance_pct))) levels))))
    (should (equal (plist-get (plist-get (plist-get d :series_state) :rsi) :state) "overbought"))
    (should (member (plist-get (plist-get (plist-get d :series_state) :sma-7) :state) '("up" "down" "flat")))
    (should (cl-every (lambda (e) (<= (plist-get e :bars_ago) 20)) (plist-get d :recent_events)))
    (should (string-match-p "\\`Close 134.76" (plist-get d :text)))
    ;; A few hundred tokens.
    (should (< (length (eas-json-encode d)) 2400))
    ;; Same bars, same id; other bars, another.
    (should-not (equal (financial-chart-bars-id (car (financial-chart-compose--bars (list :bars bars))))
                       (financial-chart-bars-id (cdr (car (financial-chart-compose--bars (list :bars bars)))))))
    (should (eq (plist-get (financial-chart-summarize-verb chart) :ok) t))
    (should (equal (plist-get (financial-chart-summarize-verb (list :bars [])) :reason) "NO_BARS")))
  (let* ((chart (financial-chart-catalog-example "fibonacci"))
         (digest (financial-chart-summarize chart)))
    (should (plist-get (plist-get digest :fib) :nearest))
    (should (string-match-p "Nearest Fibonacci level" (plist-get digest :text)))))

(ert-deftest financial-chart-summarize-state-helpers-cover-thresholds-and-slopes ()
  (should-not (financial-chart-summarize--adx-state nil nil))
  (should (equal (financial-chart-summarize--adx-state [24] nil) "ranging"))
  (should (equal (financial-chart-summarize--adx-state [25] nil) "trending"))
  (let ((bars (make-list 6 '(:high 2 :low 1))))
    (should (equal (financial-chart-summarize--slope-state [0 0 0 0 0 2] bars) "up"))
    (should (equal (financial-chart-summarize--slope-state [2 2 2 2 2 0] bars) "down"))
    (should (equal (financial-chart-summarize--slope-state [1 1 1 1 1 1.1] bars) "flat"))
    (should-not (financial-chart-summarize--slope-state [1 2] bars)))
  (should (equal (financial-chart-summarize--state "rsi" [80] nil) "overbought"))
  (should (equal (financial-chart-summarize--state "rsi" [20] nil) "oversold"))
  (should (equal (financial-chart-summarize--state "rsi" [50] nil) "neutral"))
  (should (equal (financial-chart-summarize--state "adx" [25] nil) "trending")))

(ert-deftest financial-chart-summarize-fibonacci-params-keep-only-known-keys ()
  (should (equal (financial-chart-summarize--fib-params '(:window 20 :levels [0.5 0.618] :ignored t))
                 '(:window 20 :levels [0.5 0.618])))
  (should-not (financial-chart-summarize--fib-params '(:ignored t))))

(ert-deftest financial-chart-summarize-text-describes-level-and-error-fallbacks ()
  (should (string-match-p "between support"
                          (financial-chart-summarize--text
                           10 '((:side "below" :y 8 :touches 2 :distance_pct -20)
                                (:side "above" :y 12 :touches 3 :distance_pct 20))
                           nil nil nil nil)))
  (should (string-match-p "above every level"
                          (financial-chart-summarize--text
                           10 '((:side "below" :y 8 :touches 2 :distance_pct -20))
                           nil nil nil nil)))
  (should (string-match-p "below every level"
                          (financial-chart-summarize--text
                           10 '((:side "above" :y 12 :touches 3 :distance_pct 20))
                           nil nil nil nil)))
  (cl-letf (((symbol-function 'financial-chart-summarize)
             (lambda (&rest _) (signal 'error '(bad-summary)))))
    (let ((answer (financial-chart-summarize-verb '(:bars [(:close 1)]))))
      (should (eq (plist-get answer :ok) :false))
      (should (equal (plist-get answer :reason) "error"))
      (should (stringp (plist-get answer :message)))))
  (cl-letf (((symbol-function 'financial-chart-summarize-verb)
             (lambda (&rest _) '(:ok :false :reason "NO_VIEW" :evidence (:path "/view")))))
    (let ((answer (financial-chart-summarize--agent-verb '("missing-view") nil)))
      (should (eq (plist-get answer :ok) :false))
      (should (equal (plist-get answer :reason) "NO_VIEW")))))

(ert-deftest financial-chart-markups-tool-detectors ()
  (let* ((bars (car (financial-chart-compose--bars (list :bars (financial-chart-markups-test--bars)))))
         (crosses (financial-chart-detect "vwap.anchored" bars))
         (vwap (financial-chart-anchored-vwap bars 64)))
    (should crosses)
    ;; Each cross flips the close's side of the VWAP.
    (should (cl-every (lambda (e) (equal (plist-get e :direction)
                                         (if (> (plist-get (plist-get e :evidence) :distance) 0) "bullish" "bearish")))
                      crosses))
    ;; With the first bar as anchor the VWAP is the plain anchored VWAP.
    (let ((e (car (financial-chart-detect "vwap.anchored" bars '(:anchor "first")))))
      (should (financial-chart-harness-test--close
               (plist-get (plist-get e :geometry) :y) (nth (plist-get e :index) (financial-chart-anchored-vwap bars 0)))))
    (should (numberp (car (last vwap))))
    (let ((c (car (last (financial-chart-detect "channel.regression" bars '(:window 30))))))
      (should (= (plist-get c :index) 99))
      (should (= (length (plist-get (plist-get c :geometry) :points)) 4))
      (should (<= 0 (plist-get (plist-get c :evidence) :position) 1))))
  (let ((m (seq-find (lambda (e) (equal (plist-get e :detector) "constant.measure"))
                     (financial-chart-chart-events
                      (list :bars (financial-chart-markups-test--bars)
                            :price '(:annotations [(:type "measure" :from ["2026-03-18" 128.72] :to ["2026-05-08" 104.89])]))))))
    (should (= (plist-get (plist-get m :evidence) :bars) 37))
    (should (< (abs (- (plist-get (plist-get m :evidence) :change_pct) -18.513)) 0.01))))

(ert-deftest financial-chart-detect-memo-and-check ()
  (let* ((bars (car (financial-chart-compose--bars (list :bars (financial-chart-markups-test--bars)))))
         (financial-chart-detect-memo t))
    (clrhash financial-chart-detect--memo)
    (let ((a (financial-chart-detect "swing.pivot" bars)))
      (should-not financial-chart-detect--last-cached)
      (should (eq (financial-chart-detect "swing.pivot" (copy-sequence bars)) a))
      (should financial-chart-detect--last-cached)
      (should (eq (plist-get (plist-get (financial-chart-detect-verb "swing.pivot" bars) :cost) :cached) t))
      ;; Other params, other bars: computed.
      (financial-chart-detect "swing.pivot" bars '(:left 2))
      (should-not financial-chart-detect--last-cached)
      (financial-chart-detect "swing.pivot" (seq-take bars 50))
      (should-not financial-chart-detect--last-cached)
      ;; Re-registering a detector forgets its memo.
      (let ((entry (financial-chart-detector 'swing.pivot)))
        (apply #'financial-chart-register-detector 'swing.pivot (plist-get entry :fn)
               (cl-loop for (k v) on entry by #'cddr unless (memq k '(:fn :generation)) append (list k v))))
      (financial-chart-detect "swing.pivot" bars)
      (should-not financial-chart-detect--last-cached)))
  (let* ((answer (financial-chart-check-chart
                  (list :bars (vconcat (financial-chart-markups-test--bars))
                        :price '(:annotations [(:type "unknown-a")
                                               (:type "unknown-b")
                                               (:type "zigzag" :deviation -1)
                                               (:type "zigzag" :atr -1)
                                               (:type "support-resistance" :atr -1)]))))
         (problems (plist-get (plist-get answer :data) :problems)))
    (should (eq (plist-get answer :ok) :false))
    (should (= (length problems) 5))
    (should (equal (mapcar (lambda (problem) (plist-get problem :code))
                           (append problems nil))
                   '("UNKNOWN_ANNOTATION" "UNKNOWN_ANNOTATION" "INVALID_ANNOTATION"
                     "INVALID_ANNOTATION" "INVALID_ANNOTATION"))))
  (let* ((answer (financial-chart-check-chart
                  (list :bars (vconcat (financial-chart-markups-test--bars))
                        :price '(:annotations [(:type "zigzag" :deviation 5)
                                               (:type "fib-extension" :levels [1.0 1.618])]))))
         (problems (plist-get (plist-get answer :data) :problems)))
    (should (eq (plist-get answer :ok) t))
    (should (equal problems [])))
  (let ((answer (financial-chart-check-chart
                 (list :bars (vconcat (financial-chart-markups-test--bars))
                       :price '(:annotations [(:type "support-resistance" :left 2 :right 2)
                                              (:type "fib-extension"
                                                 :from ["2026-03-02" 100]
                                                 :to ["2026-03-03" 101])
                                              (:type "pitchfork"
                                                 :points [["2026-03-02" 100]
                                                          ["2026-03-03" 101]
                                                          ["2026-03-04" 100]])
                                              (:type "unknown-check-path")])))))
    (should (eq (plist-get answer :ok) :false))
    (should (equal (plist-get answer :reason) "UNKNOWN_ANNOTATION")))
  (let* ((answer (financial-chart-check-chart
                  (list :bars (vconcat (financial-chart-markups-test--bars))
                        :price '(:annotations [(:type "zigzag" :deviation -1)
                                               (:type "zigzag" :atr -2)]))))
         (problems (plist-get (plist-get answer :data) :problems)))
    (should (eq (plist-get answer :ok) :false))
    (should (equal (mapcar (lambda (problem) (plist-get problem :code))
                           (append problems nil))
                   '("INVALID_ANNOTATION" "INVALID_ANNOTATION"))))
  ;; check: bars, presets, annotations, before computing.
  (should (eq (plist-get (financial-chart-check-chart (financial-chart-catalog-example "preset-swing-trader")) :ok) t))
  (let* ((bars (vconcat (financial-chart-markups-test--bars)))
         (bad (vconcat (list (plist-put (copy-sequence (aref bars 0)) :high 1.0)) (seq-drop bars 1)))
         (answer (financial-chart-check-chart (list :bars bad :preset "trend"
                                              :price '(:annotations [(:type "zigzag" :deviation -1) (:type "nope")])))))
    (should (eq (plist-get answer :ok) :false))
    (should (equal (mapcar (lambda (p) (plist-get p :path)) (plist-get (plist-get answer :data) :problems))
                   '("/bars/0/high" "/bars/0/open" "/bars/0/close"
                     "/price/annotations/2/deviation" "/price/annotations/3/type"))))
  (let* ((bars (vconcat (financial-chart-markups-test--bars)))
         (bad (vconcat (seq-take bars 1)
                       (list (plist-put (copy-sequence (aref bars 1)) :high 1.0))
                       (seq-drop bars 2)))
         (answer (financial-chart-check-chart (list :bars bad :preset "trend"))))
    (should (equal (mapcar (lambda (p) (plist-get p :path))
                           (plist-get (plist-get answer :data) :problems))
                   '("/bars/1/high" "/bars/1/open" "/bars/1/close"))))
  (let* ((answer (financial-chart-check-chart
                  (list :bars (vconcat (financial-chart-markups-test--bars))
                        :price '(:annotations [(:type "unknown-price")])
                        :panes [(:annotations [(:type "unknown-pane")])]))))
    (should (equal (mapcar (lambda (p) (plist-get p :path))
                           (plist-get (plist-get answer :data) :problems))
                   '("/price/annotations/0/type" "/panes/0/annotations/0/type"))))
  (let* ((answer (financial-chart-check-chart
                  (list :bars (vconcat (financial-chart-markups-test--bars))
                        :price '(:annotations [(:type "level" :y 12)])
                        :panes [(:annotations [(:type "level" :y 11)])
                                (:annotations [(:type "zigzag" :deviation -2)
                                               (:type "unknown-pane")])]))))
    (should (equal (mapcar (lambda (p) (plist-get p :path))
                           (plist-get (plist-get answer :data) :problems))
                   '("/panes/1/annotations/0/deviation" "/panes/1/annotations/1/type"))))
  (should (eq (plist-get (financial-chart-check-chart
                          (list :bars (vconcat (financial-chart-markups-test--bars))
                                :price '(:annotations [(:type "zigzag" :deviation 5)
                                                       (:type "zigzag" :deviation 8)
                                                       (:type "fib-extension"
                                                          :from ["2026-03-02" 100]
                                                          :to ["2026-03-03" 101])])))
                         :ok)
                 t))
  (should (equal (plist-get (financial-chart-check-chart (list :bars [] :preset "nope")) :reason) "UNKNOWN_PRESET"))
  (should (equal (plist-get (financial-chart-check-chart (list :bars [] :preset "missing")) :reason)
                 "UNKNOWN_PRESET"))
  (should (equal (plist-get (financial-chart-check-chart (list :bars [] :preset 123)) :reason)
                 "INVALID_PRESET"))
  (should (equal (plist-get (financial-chart-check-chart "./definitely-not-a-financial-chart.json") :reason)
                 "NOT_FOUND"))
  (should (equal (plist-get (plist-get (financial-chart-check-bars-verb
                                         (list '(:open 1 :high 2 :low 0 :close 1 :time "2026-01-02")
                                               '(:open 1 :high 2 :low 0 :close 1 :time "2026-01-01")))
                                        :data)
                             :problems)
                 [(:index 1 :field "time" :problem "earlier than the bar before")])))

(ert-deftest financial-chart-markups-fib-extension-clips-to-the-bars ()
  (let* ((bars (financial-chart-markups-test--bars))
         (range (let ((v (append bars nil)))
                  (cons (apply #'min (mapcar (lambda (b) (plist-get b :low)) v))
                        (apply #'max (mapcar (lambda (b) (plist-get b :high)) v)))))
         (a '(:type "fib-extension" :from ["2026-03-18" 128.72] :to ["2026-05-08" 104.89] :then ["2026-05-22" 111.95]))
         (ys (lambda (layers) (mapcar (lambda (r) (plist-get r :y))
                                      (financial-chart-markups-test--rows (financial-chart-markups-test--named layers "price-annotation-0")))))
         (clipped (funcall ys (financial-chart-markups-test--layers (vector a))))
         (all (funcall ys (financial-chart-markups-test--layers (vector (append a '(:extend t)))))))
    ;; 1.618 and beyond fall below the bars: left out unless extend.
    (should (cl-every (lambda (y) (<= (car range) y (cdr range))) clipped))
    (should (< (length clipped) (length all)))
    (should (= (length all) 7))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/extend"
      (financial-chart-markups-test--layers (vector (append a '(:extend "yes")))))))

(ert-deftest financial-chart-markups-channel-is-cut-to-the-bars ()
  (should (equal (financial-chart-markup--clip-row '(:time 0 :time2 10 :y 0.0 :y2 20.0) 5.0 15.0)
                 '(:time 2.5 :time2 7.5 :y 5.0 :y2 15.0)))
  (should-not (financial-chart-markup--clip-row '(:time 0 :time2 10 :y 30.0 :y2 40.0) 5.0 15.0))
  (should (equal (financial-chart-markup--clip-row '(:time 0 :time2 10 :y 8.0 :y2 8.0) 5.0 15.0)
                 '(:time 0.0 :time2 10.0 :y 8.0 :y2 8.0)))
  (let ((layers (financial-chart-markups-test--layers
                 [(:type "channel" :from ["2026-05-08" 104] :to ["2026-06-01" 117]
                   :offset 5 :extend "both" :label "channel")])))
    (should (financial-chart-markups-test--named layers "price-annotation-0-label")))
  (let* ((bars (financial-chart-markups-test--bars))
         (v (append bars nil))
         (lo (apply #'min (mapcar (lambda (b) (plist-get b :low)) v)))
         (hi (apply #'max (mapcar (lambda (b) (plist-get b :high)) v)))
         ;; A steep hand-drawn channel running far off the bars.
         (a '(:type "channel" :from ["2026-02-02" 60] :to ["2026-06-19" 200] :offset 30))
         (ys (lambda (layers) (cl-loop for r in (financial-chart-markups-test--rows
                                                 (financial-chart-markups-test--named layers "price-annotation-0"))
                                       append (list (plist-get r :y) (plist-get r :y2))))))
    (should (cl-every (lambda (y) (<= lo y hi)) (funcall ys (financial-chart-markups-test--layers (vector a)))))
    (should (cl-some (lambda (y) (> y hi))
                     (funcall ys (financial-chart-markups-test--layers (vector (append a '(:clip :false)))))))))

(ert-deftest financial-chart-markups-channel-through-and-first-vwap-anchor ()
  (let* ((bars (financial-chart-markups-test--bars))
         (layers (financial-chart-markups-test--layers
                  [(:type "channel" :from ["2026-05-08" 104] :to ["2026-06-01" 117]
                    :through ["2026-05-22" 111] :extend "none")])))
    (should (financial-chart-markups-test--named layers "price-annotation-0"))
    (let* ((spec (financial-chart-compose
                  (list :bars (vconcat bars)
                        :price '(:annotations [(:type "anchored-vwap" :anchor "first")]))))
           (layer (financial-chart-markups-test--named
                   (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil)
                   "price-annotation-0"))
           (rows (append (plist-get (plist-get layer :data) :values) nil))
           (expected (car (financial-chart-anchored-vwap bars 0))))
      (should (= (plist-get (car rows) :y) expected)))))

(ert-deftest financial-chart-markups-clip-row-clips-both-endpoints ()
  (should (= (financial-chart-markup--clip-x 0.0 10.0 0.0 10.0 5.0) 5))
  (should (= (financial-chart-markup--clip-x 3 10 5 5 9) 3))
  (should (equal (financial-chart-markup--clip-row '(:time 0 :time2 10 :y 0 :y2 10) 2 8)
                 '(:time 2.0 :time2 8.0 :y 2 :y2 8)))
  (should (equal (financial-chart-markup--clip-row '(:time 0 :time2 10 :y 10 :y2 0) 2 8)
                 '(:time 2.0 :time2 8.0 :y 8 :y2 2))))

(ert-deftest financial-chart-markups-cover-automatic-geometry-branches ()
  (let* ((bars (vector '(:high 10 :low 3 :close 6) '(:high 8 :low 5 :close 6)
                       '(:high 12 :low 1 :close 6)))
         (ctx (list :bars bars :xs [0 1 2] :x-type "ordinal")))
    (cl-letf (((symbol-function 'financial-chart-markup--events)
               (lambda (&rest _) '((:index 0 :evidence (:side "low") :geometry (:y 3)))))
              ((symbol-function 'financial-chart-markup--segments)
               (lambda (_ctx name rows &rest _) (list :name name :rows rows)))
              ((symbol-function 'financial-chart-markup--labels) (lambda (&rest _) nil)))
      (let* ((layers (financial-chart-markup--zigzag ctx '(:deviation 4) "zig" "/price/annotations/0"))
             (running (car layers)))
        (should (equal (plist-get running :name) "zig-running"))
        (should (= (plist-get (car (plist-get running :rows) ) :y2) 12))))
    (cl-letf (((symbol-function 'financial-chart-markup--events)
               (lambda (&rest _) '((:index 0 :evidence (:side "high") :geometry (:y 10)))))
              ((symbol-function 'financial-chart-markup--segments)
               (lambda (_ctx name rows &rest _) (list :name name :rows rows)))
              ((symbol-function 'financial-chart-markup--labels) (lambda (&rest _) nil)))
      (let* ((bars (vector '(:high 10 :low 3 :close 6) '(:high 8 :low 5 :close 6)
                           '(:high 12 :low 1 :close 6)))
             (ctx (list :bars bars :xs [0 1 2] :x-type "ordinal"))
             (running (car (financial-chart-markup--zigzag ctx '(:deviation 4) "zig" "/price"))))
        (should (= (plist-get (car (plist-get running :rows)) :y2) 1))))
  (cl-letf (((symbol-function 'financial-chart-markup--events) (lambda (&rest _) nil)))
    (let ((err (should-error (financial-chart-markup--channel '(:bars []) '(:window 30) "channel" "/price")
                             :type 'financial-chart-invalid-chart)))
      (should (equal (plist-get (cddr err) :path) "/price/window"))))))

(ert-deftest financial-chart-markups-cover-geometry-and-automatic-input-edges ()
  (should (= (financial-chart-markup--line '(2 . 8) '(2 . 11) 99) 11))
  (let ((err (should-error
              (financial-chart-markup--points nil '(:type "pitchfork") :points "/price/annotations/0" 3
                                              (lambda () nil))
              :type 'financial-chart-invalid-chart)))
    (should (equal (plist-get (cddr err) :path) "/price/annotations/0/points"))
    (should (string-match-p "too few pivots" (cadr err))))
  (let ((bars (financial-chart-markups-test--bars)))
    ;; Scalar pattern names are accepted as a convenience; since/trend are
    ;; independently optional detector controls.
    (should-not (financial-chart-markup--patterns
                 (list :bars bars :xs (vconcat (number-sequence 0 (1- (length bars)))) :x-type "ordinal")
                 '(:only "doji" :since 1 :trend 0 :labels "none") "patterns" "/price/annotations/0"))
    (should-not (financial-chart-markup--patterns
                 (list :bars bars :xs (vconcat (number-sequence 0 (1- (length bars)))) :x-type "ordinal")
                 '(:only "morning-star" :trend 0 :labels "none") "patterns" "/price/annotations/0"))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/only"
      (financial-chart-markups-test--layers [(:type "patterns" :only 7)]))
    (financial-chart-markups-test--fails "INVALID_ANNOTATION" "/price/annotations/0/trend"
      (financial-chart-markups-test--layers [(:type "patterns" :trend -1)]))
    ;; Detector driven measured moves fall back to the latest confirmed ABC.
    (should (financial-chart-markups-test--named
             (financial-chart-markups-test--layers [(:type "measured-move" :deviation 4)])
             "price-annotation-0"))
    ;; Both automatic VWAP anchors and a bounded window are usable.
    (dolist (anchor '("low" "high"))
      (should (financial-chart-markups-test--named
               (financial-chart-markups-test--layers
                (vector (list :type "anchored-vwap" :anchor anchor :window 30)))
               "price-annotation-0")))
    ;; Explicit detector options are forwarded and affect the selection.
    (should (financial-chart-markups-test--named
             (financial-chart-markups-test--layers [(:type "support-resistance" :left 2 :right 2
                                                      :atr 1.5 :tolerance 0.2 :window 20 :touches 1)])
             "price-annotation-0-support"))
    (should-not (financial-chart-chart-events
             (list :bars bars :price '(:annotations [(:type "patterns" :only ["morning-star"] :trend 0)]))))
    (should (= (plist-get (financial-chart-markup--constant-event
                           '((:open 1 :high 2 :low 0 :close 1) (:open 1 :high 2 :low 0 :close 2))
                           '(:type "buy" :at [1 2]) "/price/annotations/0")
                          :index)
               1)))
  (should (= (plist-get (financial-chart-markup--constant-event
                         '((:open 1 :high 2 :low 0 :close 1) (:open 1 :high 2 :low 0 :close 2))
                         '(:type "buy" :at 7) "/price/annotations/0")
                        :index)
             1)))

(ert-deftest financial-chart-detect-main-covers-plain-json-and-option-fallbacks ()
  (let ((command-line-args-left '("--detector" "sma" "--bars" "bars.json" "--since" "latest"))
        call output)
    (cl-letf (((symbol-function 'eas-json-read-file) (lambda (_) '[(:close 1) (:close 2)]))
              ((symbol-function 'financial-chart-compose--bars) (lambda (chart) (list (plist-get chart :bars))))
              ((symbol-function 'financial-chart-detect-verb)
               (lambda (&rest args) (setq call args) '(:contract "chart/v1" :ok t)))
              ((symbol-function 'eas-json-encode) #'prin1-to-string))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (financial-chart-detect-main)
          (setq output (buffer-string)))))
    (should (equal call '("sma" [(:close 1) (:close 2)] nil "latest" nil)))
    (should (string-match-p "chart/v1" output)))
  (let ((command-line-args-left '("--detector" "sma" "--bars" "bars.json")) output)
    (cl-letf (((symbol-function 'eas-json-read-file) (lambda (_) '[(:close 1)]))
              ((symbol-function 'financial-chart-compose--bars) (lambda (chart) (list (plist-get chart :bars))))
              ((symbol-function 'financial-chart-detect-verb) (lambda (&rest _) (signal 'error (list 17))))
              ((symbol-function 'eas-json-encode) #'prin1-to-string)
              ((symbol-function 'kill-emacs) (lambda (&optional _) nil)))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (financial-chart-detect-main)
          (setq output (buffer-string)))))
    (should (string-match-p "peculiar error" output))))

(ert-deftest financial-chart-detect-main-parses-detector-options-and-prints-envelope ()
  (let ((command-line-args-left '("--detector" "sma" "--bars" "bars.json"
                                  "--params" "{\"period\":2}" "--since" "12" "--limit" "3"))
        call output)
    (cl-letf (((symbol-function 'eas-json-parse)
               (lambda (text) (should (equal text "{\"period\":2}")) '(:period 2)))
              ((symbol-function 'eas-json-read-file)
               (lambda (file) (should (equal file "bars.json")) '(:bars [(:close 1) (:close 2)])))
              ((symbol-function 'financial-chart-presets--object-p) (lambda (_data) t))
              ((symbol-function 'financial-chart-compose--bars)
               (lambda (chart) (list (plist-get chart :bars))))
              ((symbol-function 'financial-chart-detect-verb)
               (lambda (&rest args) (setq call args) '(:contract "chart/v1" :ok t :data [])))
              ((symbol-function 'eas-json-encode) #'prin1-to-string))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (financial-chart-detect-main)
          (setq output (buffer-string)))))
    (should (equal call '("sma" [(:close 1) (:close 2)] (:period 2) 12 3)))
    (should (equal (car (read-from-string output)) '(:contract "chart/v1" :ok t :data [])))))

(ert-deftest financial-chart-detect-main-chart-mode-and-error-envelope ()
  (let ((command-line-args-left '("--chart" "chart.json")) output)
    (cl-letf (((symbol-function 'eas-json-read-file) (lambda (_file) (error "bad chart file")))
              ((symbol-function 'financial-chart-chart-events) (lambda (_chart) '((:type "marker"))))
              ((symbol-function 'eas-json-encode) #'prin1-to-string)
              ((symbol-function 'kill-emacs) (lambda (&optional _status) nil)))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (financial-chart-detect-main)
          (setq output (buffer-string)))))
    (let ((answer (car (read-from-string output))))
      (should (eq (plist-get answer :ok) t))
      (should (equal (plist-get (plist-get answer :data) :events) [(:type "marker")])))
    (let ((command-line-args-left '("--detector" "sma" "--bars" "missing.json"))
          (exited nil))
      (cl-letf (((symbol-function 'eas-json-read-file) (lambda (_file) (error "missing file")))
                ((symbol-function 'eas-json-encode) #'prin1-to-string)
                ((symbol-function 'kill-emacs) (lambda (&optional status) (setq exited status))))
        (with-temp-buffer
          (let ((standard-output (current-buffer)))
            (financial-chart-detect-main)
            (setq output (buffer-string)))))
      (let ((answer (car (read-from-string output))))
        (should (eq (plist-get answer :ok) :false))
        (should (equal (plist-get answer :reason) "error"))
        (should (equal exited 1))))))

(provide 'financial-chart-eas-markups-test)
;;; financial-chart-eas-markups-test.el ends here
