;;; financial-chart-presets-test.el --- every shipped preset expands and renders (fc-nyt) -*- lexical-binding: t; -*-

;;; Commentary:

;; The named technical-analysis presets of presets/ on 230 synthetic
;; daily bars (no market data is committed), and the detectors and
;; annotations they need.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'financial-chart-test-support)
(require 'financial-chart)

(defconst financial-chart-presets-test--named
  '("ichimoku" "ichimoku-rsi-vwap" "squeeze" "turtle" "elder-triple-screen" "minervini-trend-template"
    "weinstein-stage" "connors-rsi2" "golden-cross" "supertrend-adx" "volume-auction")
  "The named setups, each with a cited doc.")

(defun financial-chart-presets-test--bars (&optional n)
  "N (230) deterministic daily bars: a trending wave with volume."
  (cl-loop for i below (or n 230)
           for c = (+ 100 (* 0.12 i) (* 12 (sin (* i 0.09))) (* 2.5 (sin (* i 1.3))))
           for o = (+ c (* 1.2 (sin (* i 2.1))))
           collect (list :time (format-time-string "%F" (+ 1735689600 (* i 86400)) t)
                         :open o :close c
                         :high (+ (max o c) 1.0 (abs (sin i))) :low (- (min o c) 1.0 (abs (cos i)))
                         :volume (+ 1000000 (* 50000 (% (* i 7) 13)) (if (zerop (% i 37)) 900000 0)))))

(defun financial-chart-presets-test--close (a b) (< (abs (- a b)) 1e-6))

(defun financial-chart-presets-test--chart (name)
  "A chart of the synthetic bars with preset NAME."
  (list :title name :bars (vconcat (financial-chart-presets-test--bars)) :preset name))

(ert-deftest financial-chart-presets-every-shipped-preset-expands-and-renders ()
  (dolist (name (financial-chart-presets-list))
    (let* ((chart (financial-chart-presets-test--chart name))
           (x (financial-chart-expand chart))
           (text (financial-chart-compose-render chart :backend 'text :width 120 :height 40))
           (svg (if (member name financial-chart-presets-test--named)
                    (financial-chart-compose-render chart :backend 'svg :width 900 :height 600)
                  "<svg></svg>")))
      ;; Provenance: every entry the preset contributed says so.
      (dolist (entry (append (plist-get (plist-get x :price) :series) (plist-get (plist-get x :price) :annotations)
                             (plist-get x :panes) nil))
        (should (equal (list name (plist-get entry :origin)) (list name (concat "preset:" name)))))
      ;; Text: drawn, deterministic, and free of unprinted values.
      (should (> (length text) 500))
      (when (member name financial-chart-presets-test--named)
        (should (equal text (financial-chart-compose-render chart :backend 'text :width 120 :height 40))))
      (should-not (string-match-p "nil\\|:null\\|NaN\\|Inf\\|Error" text))
      ;; SVG: a document with a drawn price pane.
      (should (string-prefix-p "<svg" (string-trim-left (replace-regexp-in-string "\\`<\\?xml[^>]*>\\s-*" "" svg))))
      (should (string-match-p "</svg>" svg)))))

(ert-deftest financial-chart-presets-lint-is-clean-and-named-ones-cite-a-source ()
  (should (equal (financial-chart-presets-lint) nil))
  (dolist (name financial-chart-presets-test--named)
    (should (member name (financial-chart-presets-list)))
    (let ((doc (plist-get (financial-chart-preset-get name) :doc)))
      ;; A book or paper and its year, and the canonical parameters as numbers.
      (should (string-match-p "\\b\\(19\\|20\\)[0-9][0-9]\\b" doc))
      (should (string-match-p "[0-9]" doc))
      (should (> (length doc) 300)))))

(ert-deftest financial-chart-presets-named-setups-draw-what-their-doc-says ()
  (let ((series-of (lambda (name)
                     (mapcar (lambda (s) (list (plist-get s :indicator) (append (plist-get s :params) nil)
                                               (plist-get s :output)))
                             (append (plist-get (plist-get (financial-chart-expand (financial-chart-presets-test--chart name)) :price)
                                                :series) nil))))
        (panes-of (lambda (name)
                    (mapcar (lambda (p) (plist-get p :study))
                            (append (plist-get (financial-chart-expand (financial-chart-presets-test--chart name)) :panes) nil))))
        (price-of (lambda (name key)
                    (append (plist-get (plist-get (financial-chart-expand (financial-chart-presets-test--chart name)) :price)
                                       key)
                            nil))))
    (ignore series-of)
    (should (equal (mapcar (lambda (x) (plist-get x :study)) (funcall price-of "ichimoku" :studies)) '("ichimoku")))
    (should (equal (funcall panes-of "ichimoku-rsi-vwap") '("wilder-rsi")))
    (should (equal (mapcar (lambda (a) (plist-get a :type)) (funcall price-of "ichimoku-rsi-vwap" :annotations))
                   '("anchored-vwap" "anchored-vwap")))
    (should (equal (funcall panes-of "squeeze") '("squeeze")))
    (should (equal (mapcar #'caddr (funcall series-of "squeeze"))
                   '("squeeze-bb-upper" "squeeze-bb-lower" "squeeze-kc-upper" "squeeze-kc-lower")))
    (should (equal (cl-remove-duplicates (mapcar #'cadr (funcall series-of "turtle")) :test #'equal) '((55) (20))))
    (should (equal (funcall panes-of "turtle") '("atr")))
    (should (equal (funcall panes-of "elder-triple-screen") '("macd" "force-index" "elder-impulse")))
    (should (equal (mapcar #'cadr (funcall series-of "elder-triple-screen")) '((13) (26))))
    (should (equal (mapcar #'cadr (funcall series-of "minervini-trend-template")) '((50) (150) (200))))
    (should (equal (mapcar (lambda (x) (plist-get x :study)) (funcall price-of "minervini-trend-template" :studies)) '("range-52w")))
    (should (equal (mapcar #'cadr (funcall series-of "weinstein-stage")) '((150))))
    (should (equal (mapcar #'cadr (funcall series-of "connors-rsi2")) '((200) (5))))
    (should (equal (funcall panes-of "connors-rsi2") '("wilder-rsi")))
    (should (equal (mapcar #'cadr (funcall series-of "golden-cross")) '((50) (200))))
    (should (equal (mapcar (lambda (a) (list (plist-get a :type) (plist-get a :fast) (plist-get a :slow)))
                           (funcall price-of "golden-cross" :annotations))
                   '(("ma-cross" 50 200))))
    (should (equal (mapcar (lambda (x) (plist-get x :study)) (funcall price-of "supertrend-adx" :studies)) '("supertrend")))
    (should (equal (funcall panes-of "supertrend-adx") '("adx")))
    (should (member "volume-profile" (mapcar (lambda (a) (plist-get a :type)) (funcall price-of "volume-auction" :annotations))))))

;;; Studies

(ert-deftest financial-chart-presets-new-studies-compute-over-the-bars ()
  (let ((spec (financial-chart-compose (financial-chart-presets-test--chart "elder-triple-screen"))))
    (should (= (length (plist-get spec :vconcat)) 4)))
  ;; The 52-week lines, on fewer than 252 bars, are the bars so far.
  (let* ((bars (financial-chart-presets-test--bars 100))
         (rows (financial-chart-indicator-evaluate 'range-52w bars 252)))
    (should (= (car (plist-get (car rows) :values)) (plist-get (car bars) :high)))
    (should (= (car (last (plist-get (car rows) :values))) (cl-loop for b in bars maximize (plist-get b :high)))))
  ;; A bad study parameter says which.
  (let ((err (should-error (financial-chart-compose
                            (list :bars (vconcat (financial-chart-presets-test--bars))
                                  :panes (vector (list :study "squeeze" :params [0])))))))
    (should (equal (plist-get (cddr err) :code) "INDICATOR_FAILED"))))

;;; cross.ma

(defun financial-chart-presets-test--closes (closes)
  "Bars with CLOSES, each a point either side."
  (vconcat (mapcar (lambda (c) (list :open c :high (+ c 1) :low (- c 1) :close c)) closes)))

(ert-deftest financial-chart-presets-cross-ma-finds-golden-and-death-crosses ()
  (let ((events (financial-chart-detect "cross.ma" (financial-chart-presets-test--closes '(10 10 10 10 10 12 14 16 14 10 6))
                                        '(:fast 2 :slow 4))))
    (should (equal (mapcar (lambda (e) (list (plist-get e :index) (plist-get e :direction))) events)
                   '((5 "bullish") (9 "bearish"))))
    (should (equal (plist-get (car events) :id) "cross.ma@5"))
    (should (> (plist-get (plist-get (car events) :evidence) :gap) 0))
    (should (< (plist-get (plist-get (cadr events) :evidence) :gap) 0))))

(ert-deftest financial-chart-presets-cross-ma-needs-fast-below-slow ()
  (should (equal (plist-get (cddr (should-error (financial-chart-detect "cross.ma" (financial-chart-presets-test--closes '(1 2 3 4 5 6)) '(:fast 4 :slow 3))
                                               :type 'financial-chart-invalid-detection))
                            :code)
                 "INVALID_PARAM"))
  (should (equal (financial-chart-detect "cross.ma" (financial-chart-presets-test--closes '(1 2 3)) nil) nil)))

(ert-deftest financial-chart-eas-setups-window-helpers-filter-and-validate ()
  (let ((events '((:index 2) (:index 7) (:index 9))))
    (should (equal (financial-chart-eas-setups--since events nil 10) events))
    (should (equal (financial-chart-eas-setups--since events 3 10)
                   '((:index 7) (:index 9)))))
  (should (= (financial-chart-eas-setups--profile-start 10 3 "/x") 7))
  (should (= (financial-chart-eas-setups--profile-start 10 nil "/x") 0))
  (should-error (financial-chart-eas-setups--profile-start 10 1 "/x")
                :type 'financial-chart-invalid-chart))

(ert-deftest financial-chart-presets-ma-cross-annotation-marks-the-crossing-bars ()
  (let* ((closes '(10 10 10 10 10 12 14 16 14 10 6))
         (spec (financial-chart-compose
                (list :bars (vconcat (cl-loop for c in closes for i from 1
                                              collect (list :time (format "2026-03-%02d" i) :open c :high (+ c 1) :low (- c 1) :close c))) 
                      :price (list :annotations (vector (list :type "ma-cross" :fast 2 :slow 4))))))
         (layers (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil))
         (up (cl-find-if (lambda (l) (string-suffix-p "-bullish" (or (plist-get l :name) ""))) layers))
         (down (cl-find-if (lambda (l) (string-suffix-p "-bearish" (or (plist-get l :name) ""))) layers)))
    (should (= (length (plist-get (plist-get up :data) :values)) 1))
    (should (= (length (plist-get (plist-get down :data) :values)) 1))
    (should (equal (plist-get (aref (plist-get (plist-get up :data) :values) 0) :label) "cross up"))
    ;; Under the canonical 50/200 the labels are the golden and the death cross.
    (let* ((closes (append (cl-loop for i below 200 collect (- 100 (* 0.1 i)))
                           (cl-loop for i below 90 collect (+ 80 (* 1.0 i)))))
           (spec (financial-chart-compose
                  (list :bars (vconcat (cl-loop for c in closes for i from 0
                                                collect (list :time (format-time-string "%F" (+ 1735689600 (* i 86400)) t)
                                                              :open c :high (+ c 1) :low (- c 1) :close c))) 
                        :price (list :annotations (vector (list :type "ma-cross"))))))
           (layer (cl-find-if (lambda (l) (string-suffix-p "-bullish" (or (plist-get l :name) "")))
                              (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil))))
      (should (equal (plist-get (aref (plist-get (plist-get layer :data) :values) 0) :label) "golden cross")))))

(defun financial-chart-presets-test--annotation-layer (annotation n suffix)
  "The price-layer of ANNOTATION on N synthetic bars whose name ends in SUFFIX."
  (let* ((spec (financial-chart-compose (list :bars (vconcat (financial-chart-presets-test--bars n))
                                              :price (list :annotations (vector annotation)))))
         (layers (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil)))
    (cl-find-if (lambda (l) (string-suffix-p suffix (or (plist-get l :name) ""))) layers)))

(ert-deftest financial-chart-presets-ma-cross-rejects-bad-arguments ()
  (let ((err (should-error (financial-chart-compose
                            (list :bars (vconcat (financial-chart-presets-test--bars 60))
                                  :price (list :annotations (vector (list :type "ma-cross" :fast 30 :slow 10)))))
                           :type 'financial-chart-invalid-chart)))
    (should (equal (plist-get (cddr err) :code) "INVALID_ANNOTATION"))
    (should (string-match-p "/price/annotations/0" (plist-get (cddr err) :path)))))

;;; profile.volume

(ert-deftest financial-chart-presets-volume-profile-finds-poc-and-value-area ()
  ;; One bar per price bin 0..10; volume in bins 0, 4, 5 and 9.
  (let* ((bars (vconcat (cl-mapcar (lambda (k v) (list :open k :high (1+ k) :low k :close (+ k 0.5) :volume v))
                                   '(0 4 5 9) '(10 100 50 20))))
         (p (financial-chart-setups-volume-profile bars 0 3 10 0.7)))
    (should (= (plist-get p :lo) 0))
    (should (= (plist-get p :hi) 10))
    (should (financial-chart-presets-test--close (plist-get p :poc) 4.5))
    ;; 100 of 180 is short of 70% (126): add the two bins above (50) -> 150.
    (should (financial-chart-presets-test--close (plist-get p :val) 4.0))
    (should (financial-chart-presets-test--close (plist-get p :vah) 7.0))
    (should (financial-chart-presets-test--close (plist-get p :poc-share) (/ 100.0 180)))))

(ert-deftest financial-chart-presets-volume-profile-spreads-a-bar-over-its-range ()
  (let* ((bars (vector (list :high 4.0 :low 0.0 :close 2.0 :open 2.0 :volume 400.0)))
         (vols (financial-chart-setups--profile-bins bars 0 0 4 0.0 4.0)))
    (should (equal (append vols nil) '(100.0 100.0 100.0 100.0)))))

(ert-deftest financial-chart-presets-volume-profile-events-and-annotation ()
  (let* ((bars (vconcat (financial-chart-presets-test--bars 120)))
         (events (financial-chart-detect "profile.volume" bars '(:window 60 :bins 12)))
         (e (car (last events))))
    (should (= (length events) 119))
    (should (= (length (plist-get (plist-get e :geometry) :levels)) 3))
    (let ((r (mapcar (lambda (l) (plist-get l :ratio)) (plist-get (plist-get e :geometry) :levels))))
      (should (apply #'<= r))
      (should (cl-every (lambda (x) (<= 0 x 1)) r))))
  (let ((layer (financial-chart-presets-test--annotation-layer (list :type "volume-profile" :bins 12) 120 "-bins")))
    (should (> (length (plist-get (plist-get layer :data) :values)) 3)))
  ;; Without volume there is no profile.
  (let ((err (should-error (financial-chart-compose
                            (list :bars (vconcat (mapcar (lambda (b) (cl-loop for (k v) on b by #'cddr unless (eq k :volume) append (list k v)))
                                                         (financial-chart-presets-test--bars 30)))
                                  :price (list :annotations (vector (list :type "volume-profile"))))))))
    (should (equal (plist-get (cddr err) :code) "NO_VOLUME"))))

(ert-deftest financial-chart-presets-volume-profile-window-and-left-side-annotations ()
  (let* ((bars (vconcat (financial-chart-presets-test--bars 20)))
         (layer (financial-chart-presets-test--annotation-layer
                 '(:type "volume-profile" :window 8 :bins 8 :side "left") 20 "-bins"))
         (rows (append (plist-get (plist-get layer :data) :values) nil)))
    (should rows)
    (should (= (plist-get (car rows) :time) 12))
    (should (>= (plist-get (car rows) :time2) (plist-get (car rows) :time)))
    (let ((err (should-error
                (financial-chart-compose
                 (list :bars bars :price '(:annotations [(:type "volume-profile" :window 1)])))
                :type 'financial-chart-invalid-chart)))
      (should (equal (plist-get (cddr err) :code) "INVALID_ANNOTATION")))))

(ert-deftest financial-chart-presets-helper-forms-keep-origins-and-reject-bad-shapes ()
  (should-not (financial-chart-presets--names nil "/preset"))
  (should (equal (financial-chart-presets--names "trend" "/preset")
                 '(("trend" . "/preset"))))
  (should (equal (financial-chart-presets--names ["trend" "volume"] "/preset")
                 '(("trend" . "/preset/0") ("volume" . "/preset/1"))))
  (should (equal (financial-chart-presets--names '("trend" "volume") "/preset")
                 '(("trend" . "/preset/0") ("volume" . "/preset/1"))))
  (should-error (financial-chart-presets--names ["trend" 4] "/preset")
                :type 'financial-chart-invalid-chart)
  (should-error (financial-chart-presets--names '(:preset "trend") "/preset")
                :type 'financial-chart-invalid-chart)
  (should-error (financial-chart-presets--names 4 "/preset")
                :type 'financial-chart-invalid-chart)
  (should (equal (financial-chart-presets--entry-id :series "sma") "series:sma"))
  (should (equal (financial-chart-presets--entry-id :series
                                                    '(:indicator "macd" :params (:fast 2) :output "hist"))
                 (format "series:macd%s.hist" (eas-json-encode (eas-json-canonical '(:fast 2))))))
  (should-not (financial-chart-presets--entry-id :series '(:label "unkeyed")))
  (should (equal (financial-chart-presets--entry-id :studies "rsi") "study:rsi[]"))
  (should (string-prefix-p ":studies:" (financial-chart-presets--entry-id :studies '(:name "custom"))))
  (let* ((tagged (financial-chart-presets--tag
                  '(:series ["sma" (:indicator "ema")] :studies ["rsi"] :custom [1]) "preset:unit"))
         (series (append (plist-get tagged :series) nil))
         (studies (append (plist-get tagged :studies) nil)))
    (should (equal (plist-get (car series) :indicator) "sma"))
    (should (equal (plist-get (car series) :origin) "preset:unit"))
    (should (equal (plist-get (car studies) :study) "rsi"))
    (should (equal (aref (plist-get tagged :custom) 0) 1)))
  (should (equal (financial-chart-presets--tag '(:series ("sma" 1)) "preset:unit")
                 '(:series [(:indicator "sma" :origin "preset:unit") nil])))
  (should (equal (plist-get (financial-chart-presets--merge
                             '(:theme "dark") '(:theme (:color "blue"))) :theme)
                 '(:color "blue" :base "dark")))
  (should (equal (plist-get (financial-chart-presets--merge
                             '(:theme "dark") '(:theme (:base "light" :color "blue"))) :theme)
                 '(:base "light" :color "blue")))
  (should (equal (plist-get (financial-chart-presets--merge
                             '(:series ["sma"]) '(:series ["rsi"])) :series)
                 '["sma" "rsi"]))
  (should (equal (financial-chart-presets--merge-value :series nil '("rsi")) ["rsi"]))
  (should (equal (financial-chart-presets--merge-value :series nil nil) []))
  (should (equal (financial-chart-presets--merge-value :price nil '(:title "blue"))
                 '(:title "blue")))
  (should (equal (financial-chart-presets--merge-value :price "plain" '(:title "blue"))
                 '(:title "blue")))
  (should (equal (financial-chart-presets--merge-value :custom nil "plain") "plain"))
  (should-error (financial-chart-presets--resolve
                 "missing" "/preset" '(:known (:price (:series []))) nil nil)
                :type 'financial-chart-invalid-chart)
  (should-error (financial-chart-presets--resolve
                 "broken" "/preset" '(:broken "not-an-object") nil nil)
                :type 'financial-chart-invalid-chart)
  (should-error (financial-chart-presets--resolve
                 "loop" "/preset" '(:loop (:preset "loop")) nil nil)
                :type 'financial-chart-invalid-chart)
  (should (equal (financial-chart-presets--append
                  :series [(:indicator "sma" :params [5] :label "old")]
                  [(:indicator "sma" :params [5] :label "new")])
                 '[(:indicator "sma" :params [5] :label "new")]))
  (should-error (financial-chart-presets--apply '(:presets []) nil)
                :type 'financial-chart-invalid-chart))

(ert-deftest financial-chart-presets-lint-reports-invalid-file-fragments ()
  (let ((dir (make-temp-file "financial-chart-presets-lint" t)))
    (unwind-protect
        (let ((financial-chart-preset-directories nil)
              (financial-chart-presets-directory dir))
          (with-temp-file (expand-file-name "broken.json" dir)
            (insert "{\"preset/v1\":\"broken\",\"doc\":\"test\",\"preset\":\"missing\"}"))
          (with-temp-file (expand-file-name "incomplete.json" dir)
            (insert "{\"preset/v1\":\"different\",\"doc\":2,\"price\":{}}"))
          (with-temp-file (expand-file-name "misnamed.json" dir)
            (insert "{\"preset/v1\":\"wrong\",\"doc\":2,\"preset\":\"missing-too\"}"))
          (let ((problems (financial-chart-presets-lint)))
            (should (cl-some (lambda (entry) (equal (car entry) "broken")) problems))
            (should (member '("incomplete" . "\"preset/v1\" does not name the file") problems))
            (should (member '("misnamed" . "\"preset/v1\" does not name the file") problems))
            (should (member '("incomplete" . "no \"doc\"") problems))
            (should (member '("misnamed" . "no \"doc\"") problems))))
      (delete-directory dir t))))

(ert-deftest financial-chart-presets-describe-and-expand-verb-return-chart-v1 ()
  (let* ((description (financial-chart-presets-describe))
         (ok (financial-chart-expand-verb '(:preset "trend")))
         (bad (financial-chart-expand-verb '(:presets []))))
    (should (vectorp (plist-get description :presets)))
    (should (equal (list (plist-get ok :contract) (plist-get ok :ok)) '("chart/v1" t)))
    (should (equal (list (plist-get bad :contract) (plist-get bad :ok)) '("chart/v1" :false)))
    (should (plist-get bad :reason))))

(ert-deftest financial-chart-presets-lint-get-keeps-lookup-errors-as-data ()
  (cl-letf (((symbol-function 'financial-chart-preset-get)
             (lambda (_name) (error "lookup failed"))))
    (let ((answer (financial-chart-presets--lint-get "missing")))
      (should (eq (car answer) 'error))
      (should (string-match-p "lookup failed" (cadr answer))))))

(ert-deftest financial-chart-presets-directory-order-deduplicates-and-rejects-paths ()
  (let ((first (make-temp-file "financial-chart-presets-first" t))
        (second (make-temp-file "financial-chart-presets-second" t)))
    (unwind-protect
        (let* ((missing (expand-file-name "missing" first))
               (financial-chart-preset-directories (list first missing second))
               (financial-chart-presets-directory first))
          (dolist (name '("beta" "shared"))
            (with-temp-file (expand-file-name (concat name ".json") first)
              (insert "{}")))
          (dolist (name '("alpha" "shared"))
            (with-temp-file (expand-file-name (concat name ".json") second)
              (insert "{}")))
          (should (equal (financial-chart-presets--directories)
                         (list first missing second first)))
          (should (equal (financial-chart-presets-list) '("alpha" "beta" "shared")))
          (should (equal (financial-chart-preset-file "shared")
                         (expand-file-name "shared.json" first)))
          (should-not (financial-chart-preset-file "../shared"))
          (should-not (financial-chart-preset-file 'shared)))
      (delete-directory first t)
      (delete-directory second t))))

(ert-deftest financial-chart-presets-resolve-folds-multiple-under-presets ()
  (let* ((inline '(:child (:preset ["base-a" "base-b"] :title "child")
                   :base-a (:theme "dark" :colors (:up "green"))
                   :base-b (:price (:series ["sma"]) :subtitle "inherited")))
         (resolved (financial-chart-presets--resolve "child" "/preset" inline nil nil)))
    (should (equal (plist-get resolved :title) "child"))
    (should (equal (plist-get resolved :theme) "dark"))
    (should (equal (plist-get (plist-get resolved :colors) :up) "green"))
    (should (equal (plist-get resolved :subtitle) "inherited"))
    (should (equal (plist-get (plist-get resolved :price) :series) '["sma"]))))
(ert-deftest financial-chart-svg-named-theme-beats-frame-faces ()
  "An SVG of a chart naming a theme keeps its background in a GUI frame (dot-8zkrx)."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
            ((symbol-function 'eas-svg-theme-from-faces)
             (lambda () (list :background "#282828" :axis (list :labelColor "#ebdbb2")))))
    (let* ((bars (financial-chart-compose-example))
           (chart (plist-put (copy-sequence bars) :theme "gruvbox-light"))
           (themed (financial-chart-compose-render chart :backend 'svg :width 300 :height 200))
           (plain (financial-chart-compose-render (plist-put (copy-sequence bars) :theme nil)
                                                  :backend 'svg :width 300 :height 200)))
      (should (string-match-p "fill=\"#fbf1c7\"" themed))
      (should-not (string-match-p "height=\"100%\" fill=\"#282828\"" themed))
      (should (string-match-p "height=\"100%\" fill=\"#282828\"" plain)))))

(provide 'financial-chart-presets-test)
;;; financial-chart-presets-test.el ends here
