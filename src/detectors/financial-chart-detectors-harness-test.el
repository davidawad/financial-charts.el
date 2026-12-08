;;; financial-chart-detectors-harness-test.el --- tests every registered detector gets -*- lexical-binding: t; -*-

;;; Commentary:

;; fc-gty.6: the generic harness of docs/design/markups.md, keyed off
;; `financial-chart-detector-registry', so a new detector is tested the
;; moment it registers:
;;
;;   lint         every entry has its citation, lag, typed params,
;;                invariance and an example that compiles
;;   schema       events are event/v1, confirmed no earlier than they
;;                happen, a fixed lag where one is declared
;;   truncation   detecting on bars 0..k gives exactly the full run's
;;                events confirmed by k (no look-ahead)
;;   invariance   scaling prices (and shifting them, where declared)
;;                changes no event: same ids, strength and evidence,
;;                geometry transformed
;;
;; Truncation and invariance run on the defaults and on each of an
;; entry's :variants, with the invariance each declares.
;;   determinism  two runs encode to the same JSON
;;   oracle       with :oracle-params an entry equals its TA-Lib
;;                function bar for bar on the oracle bars; with its
;;                defaults it fires on a subset of them
;;
;; The oracle goldens are test/fixtures/detectors/talib.json, written by
;; test/oracles/talib-goldens; the tests skip when they are absent.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'financial-chart-test-support)
(require 'financial-chart)

(defconst financial-chart-harness-test--fixtures
  (expand-file-name "test/fixtures/detectors" financial-chart-test-root)
  "The oracle bars and goldens.")

(defvar financial-chart-harness-test--bars-cache nil)

(defun financial-chart-harness-test--bars (&optional n)
  "The first N (default all) oracle bars as a vector."
  (unless financial-chart-harness-test--bars-cache
    (setq financial-chart-harness-test--bars-cache
          (vconcat (eas-json-read-file (expand-file-name "oracle-bars.json" financial-chart-harness-test--fixtures)))))
  (if n (seq-subseq financial-chart-harness-test--bars-cache 0 n) financial-chart-harness-test--bars-cache))

(defun financial-chart-harness-test--close (a b)
  "Non-nil when numbers A and B agree to a relative 1e-6."
  (<= (abs (- a b)) (* 1e-6 (max 1.0 (abs a) (abs b)))))

(defun financial-chart-harness-test--map-y (geometry fn)
  "GEOMETRY with FN applied to every price in it."
  (let ((point (lambda (p) (vector (aref p 0) (funcall fn (aref p 1))))))
    (cl-loop for (k v) on geometry by #'cddr
             append (list k (pcase k
                              (:y (funcall fn v))
                              (:levels (vconcat (mapcar (lambda (l) (list :ratio (plist-get l :ratio)
                                                                          :y (funcall fn (plist-get l :y))))
                                                        v)))
                              (:points (vconcat (mapcar point v)))
                              ((or :anchor (guard (and (memq k '(:from :to)) (vectorp v)))) (funcall point v))
                              (_ v))))))

(defun financial-chart-harness-test--same (a b)
  "Non-nil when A and B are equal, numbers to a relative 1e-6."
  (cond ((and (numberp a) (numberp b)) (financial-chart-harness-test--close a b))
        ((and (vectorp a) (vectorp b)) (and (= (length a) (length b)) (cl-every #'financial-chart-harness-test--same a b)))
        ((and (consp a) (consp b)) (and (= (length a) (length b)) (cl-every #'financial-chart-harness-test--same a b)))
        (t (equal a b))))

(ert-deftest financial-chart-harness-registry-lint-is-clean ()
  (should (> (length (financial-chart-detector-names)) 20))
  (should (equal (financial-chart-detector-lint) nil))
  ;; Each entry's example compiles.
  (dolist (example (delete-dups (mapcar (lambda (e) (plist-get (cdr e) :example)) financial-chart-detector-registry)))
    (should (financial-chart-compose (expand-file-name example financial-chart-root)))))

(ert-deftest financial-chart-harness-registry-lint-reports-malformed-entry ()
  (let ((financial-chart-detector-registry '((broken . nil))))
    (should (equal (mapcar #'cdr (financial-chart-detector-lint))
                   '("no :kind"
                     ":definition does not cite a source (a year or TradingView)"
                     ":lag is not an integer, a parameter or variable"
                     ":invariance is not a subset of (scale shift)"
                     ":example nil is not a readable file"))))
  (should (financial-chart-detector-lint "/missing-detector-examples")))

(ert-deftest financial-chart-harness-registry-lint-varies-per-entry-checks ()
  (let* ((base (assq 'profile.volume financial-chart-detector-registry))
         (bad-param (copy-sequence (cdr base)))
         (bad-variant (copy-sequence (cdr base)))
         (bad-invariance (copy-sequence (cdr base)))
         (param-lag (copy-sequence (cdr base)))
         (bad-lag (copy-sequence (cdr base)))
         (bad-lag-type (copy-sequence (cdr base)))
         (financial-chart-detector-registry
          (list base '(broken . nil) '(broken-again . nil)
                (cons 'param-lag
                      (plist-put (plist-put param-lag :lag 'window) :variants nil))
                (cons 'bad-lag
                      (plist-put (plist-put bad-lag :lag 'missing) :variants nil))
                (cons 'bad-lag-type
                      (plist-put (plist-put bad-lag-type :lag "missing") :variants nil))
                (cons 'bad-param
                      (plist-put bad-param :params '((:name weird :type unknown))))
                (cons 'bad-variant
                      (plist-put bad-variant :variants '(((:unknown 1) scale))))
                (cons 'bad-invariance
                      (plist-put bad-invariance :variants '((nil unknown)))))))
    (let ((problems (financial-chart-detector-lint)))
      (should (member '(bad-param . "parameter weird has no valid :type") problems))
      (should (member '(bad-variant . ":variants (:unknown 1): bad-variant takes no parameter \"unknown\"; parameters: window, bins, value_area") problems))
      (should (member '(bad-invariance . ":variants nil: invariance not a subset of (scale shift)") problems))
      (should-not (assq 'param-lag problems))
      (should (member '(bad-lag . ":lag is not an integer, a parameter or variable") problems))
      (should (member '(bad-lag-type . ":lag is not an integer, a parameter or variable") problems))
      (should (> (length problems) 5)))))

(ert-deftest financial-chart-harness-ma-cross-rejects-reversed-periods ()
  (let ((err (should-error (financial-chart-setups--crosses
                            (financial-chart-harness-test--bars 30)
                            '(:fast 20 :slow 10))
                           :type 'financial-chart-invalid-detection)))
    (should (equal (plist-get (cddr err) :code) "INVALID_PARAM"))
    (should (equal (plist-get (cddr err) :path) "/params/fast"))))

(ert-deftest financial-chart-harness-registry-lint-validates-lag-forms ()
  (should (financial-chart-detector--lag-valid-p 0 nil))
  (should (financial-chart-detector--lag-valid-p 'variable nil))
  (should (financial-chart-detector--lag-valid-p 'right '((:name right))))
  (should-not (financial-chart-detector--lag-valid-p 'right nil)))

(ert-deftest financial-chart-harness-events-are-event-v1 ()
  (let ((bars (financial-chart-harness-test--bars 800)))
    (dolist (name (financial-chart-detector-names))
      (let* ((entry (financial-chart-detector name))
             (params (financial-chart-detector-params name nil))
             (lag (plist-get entry :lag))
             (lag (cond ((integerp lag) lag)
                        ((and (symbolp lag) (not (eq lag 'variable)))
                         (plist-get params (intern (concat ":" (symbol-name lag))))))))
        (dolist (e (financial-chart-detect name bars))
          (should (equal (list name (cl-loop for k in '(:id :detector :params :index :time :confirmed_index
                                                          :confirmed_time :direction :strength :geometry :evidence)
                                             always (plist-member e k)))
                         (list name t)))
          (should (string-prefix-p (concat name "@") (plist-get e :id)))
          (should (member (plist-get e :direction) '("bullish" "bearish" "neutral")))
          (should (<= 0 (plist-get e :strength) 1))
          (should (>= (plist-get e :confirmed_index) (plist-get e :index)))
          (when lag (should (= (- (plist-get e :confirmed_index) (plist-get e :index)) lag)))
          ;; Evidence is data: numbers, strings or booleans.
          (cl-loop for (_ v) on (plist-get e :evidence) by #'cddr
                   do (should (or (numberp v) (stringp v) (memq v '(t :false))))))
        ;; Ids are unique.
        (let ((ids (mapcar (lambda (e) (plist-get e :id)) (financial-chart-detect name bars))))
          (should (= (length ids) (length (delete-dups (copy-sequence ids))))))))))

(defun financial-chart-harness-test--cases (name)
  "Detector NAME's parameter sets to test: ((PARAMS . INVARIANCE) ...).
Its defaults with its :invariance, then each of its :variants."
  (let ((e (financial-chart-detector name)))
    (cons (cons nil (plist-get e :invariance)) (plist-get e :variants))))

(ert-deftest financial-chart-harness-no-look-ahead ()
  (let* ((bars (financial-chart-harness-test--bars 500))
         (cuts (number-sequence 15 499 41)))
    (dolist (name (financial-chart-detector-names))
      (pcase-dolist (`(,params . ,_) (financial-chart-harness-test--cases name))
        (let ((full (financial-chart-detect name bars params)))
          (dolist (k cuts)
            (should (equal (list name params k (financial-chart-detect name (seq-subseq bars 0 (1+ k)) params))
                           (list name params k (seq-filter (lambda (e) (<= (plist-get e :confirmed_index) k)) full))))))))))

(ert-deftest financial-chart-harness-price-invariance ()
  (let ((bars (financial-chart-harness-test--bars 600)))
    (dolist (name (financial-chart-detector-names))
     (pcase-dolist (`(,params . ,invariance) (financial-chart-harness-test--cases name))
      (let ((a (financial-chart-detect name bars params)))
        (dolist (transform (list (cons 'scale (lambda (y) (* 4.0 y)))
                                 (cons 'scale (lambda (y) (* 0.37 y)))
                                 (cons 'shift (lambda (y) (+ y 250.0)))))
          (when (memq (car transform) invariance)
            (let* ((fn (cdr transform))
                   (moved (vconcat (mapcar (lambda (b) (cl-loop for (k v) on b by #'cddr
                                                                append (list k (if (memq k '(:open :high :low :close))
                                                                                   (funcall fn v) v))))
                                           bars)))
                   (b (financial-chart-detect name moved params)))
            (should (equal (list name (car transform) (mapcar (lambda (e) (plist-get e :id)) b))
                           (list name (car transform) (mapcar (lambda (e) (plist-get e :id)) a))))
            (cl-loop for x in a for y in b
                     do (should (equal (list name (plist-get x :id) t)
                                       (list name (plist-get x :id)
                                             (and (equal (plist-get x :direction) (plist-get y :direction))
                                                  (= (plist-get x :confirmed_index) (plist-get y :confirmed_index))
                                                  (financial-chart-harness-test--close (plist-get x :strength) (plist-get y :strength))
                                                  (financial-chart-harness-test--same (plist-get x :evidence) (plist-get y :evidence))
                                                  (financial-chart-harness-test--same
                                                   (financial-chart-harness-test--map-y (plist-get x :geometry) fn)
                                                   (plist-get y :geometry)))))))))))))))

(ert-deftest financial-chart-harness-determinism ()
  (let ((bars (financial-chart-harness-test--bars 400)))
    (dolist (name (financial-chart-detector-names))
      (should (equal (eas-json-encode (vconcat (financial-chart-detect name bars)))
                     (eas-json-encode (vconcat (financial-chart-detect name (copy-sequence bars)))))))))

(defun financial-chart-harness-test--oracle ()
  "The TA-Lib goldens, or nil when not generated."
  (let ((file (expand-file-name "talib.json" financial-chart-harness-test--fixtures)))
    (and (file-readable-p file) (eas-json-read-file file))))

(defun financial-chart-harness-test--hits (names params-of)
  "(INDEX . VALUE) of detectors NAMES on the oracle bars as TA-Lib scores them.
PARAMS-OF gives a detector's parameters."
  (sort (cl-loop for n in names
                 for entry = (financial-chart-detector n)
                 append (mapcar (lambda (e)
                                  (cons (plist-get e :index)
                                        (* (if (and (plist-get entry :oracle-sign)
                                                    (equal (plist-get e :direction) "bearish"))
                                               -1 1)
                                           (if (eq (plist-get (plist-get e :evidence) :strict) :false) 80 100))))
                                (financial-chart-detect n (financial-chart-harness-test--bars) (funcall params-of n))))
        (lambda (a b) (< (car a) (car b)))))

(ert-deftest financial-chart-harness-talib-oracle ()
  (let ((gold (financial-chart-harness-test--oracle)) (by (make-hash-table :test #'equal)))
    (skip-unless gold)
    (dolist (name (financial-chart-detector-names))
      (when-let* ((o (plist-get (financial-chart-detector name) :oracle)))
        (push name (gethash (string-remove-prefix "talib:" o) by))))
    (should (> (hash-table-count by) 15))
    (maphash
     (lambda (fn names)
       (let* ((g (plist-get (plist-get gold :functions) (intern (concat ":" fn))))
              (theirs (mapcar (lambda (h) (cons (aref h 0) (aref h 1))) (plist-get g :hits))))
         (should g)
         ;; Enough bars fire for the comparison to mean something.
         (should (equal (list fn (>= (length theirs) 20)) (list fn t)))
         (should (equal (list fn (plist-get g :lookback))
                        (list fn (plist-get (financial-chart-detector (car names)) :lookback))))
         ;; Under the oracle's parameters: bar for bar.
         (should (equal (list fn (financial-chart-harness-test--hits
                                  names (lambda (n) (plist-get (financial-chart-detector n) :oracle-params))))
                        (list fn theirs)))
         ;; With the defaults (Nison's trend): a subset, as each entry's :deviations says.
         (let ((ours (financial-chart-harness-test--hits names (lambda (_) nil))))
           (should (equal (list fn (cl-set-difference ours theirs :test #'equal)) (list fn nil)))
           (when (cl-some (lambda (n) (plist-get (financial-chart-detector n) :oracle-params)) names)
             (should (cl-every (lambda (n) (plist-get (financial-chart-detector n) :deviations)) names))))))
     by)))

(ert-deftest financial-chart-harness-detect-validates-and-filters ()
  (let ((bars (financial-chart-harness-test--bars 300)))
    (let ((err (should-error (financial-chart-detect "pattern.hamer" bars) :type 'financial-chart-invalid-detection)))
      (should (equal (plist-get (cddr err) :code) "UNKNOWN_DETECTOR"))
      (should (string-match-p "pattern\\.hammer" (cadr err))))
    (let ((err (should-error (financial-chart-detect "pattern.hammer" bars '(:trnd 3))
                             :type 'financial-chart-invalid-detection)))
      (should (equal (list (plist-get (cddr err) :code) (plist-get (cddr err) :path)) '("INVALID_PARAM" "/params/trnd"))))
    (let ((err (should-error (financial-chart-detect "swing.pivot" bars '(:left 0))
                             :type 'financial-chart-invalid-detection)))
      (should (equal (plist-get (cddr err) :path) "/params/left")))
    (let ((all (financial-chart-detect "swing.pivot" bars)))
      (should (equal (financial-chart-detect "swing.pivot" bars nil :limit 2) (last all 2)))
      (should (seq-every-p (lambda (e) (>= (plist-get e :confirmed_index) 250))
                           (financial-chart-detect "swing.pivot" bars nil :since 50))))
    (let ((answer (financial-chart-detect-verb "swing.pivot" bars nil nil 1)))
      (should (eq (plist-get answer :ok) t))
      (should (= (length (plist-get (plist-get answer :data) :events)) 1))
      (should (stringp (eas-json-encode answer))))
    (should (equal (plist-get (financial-chart-detect-verb "nope" bars) :reason) "UNKNOWN_DETECTOR"))))

(ert-deftest financial-chart-harness-parameter-types-are-checked ()
  "Every declared detector parameter type accepts and rejects its values."
  (let ((path "/params/test"))
    (dolist (case '((:type integer :min 1 :max 3 :valid 2 :invalid "2")
                    (:type number :min 0 :valid 1.5 :invalid "1.5")
                    (:type boolean :valid :false :invalid yes)
                    (:type string :valid "daily" :invalid 2)
                    (:type choice :choices ("close" "open") :valid "open" :invalid "high")
                    (:type numbers :valid [1 2.5] :invalid [1 no])))
      (let* ((spec (append (list :name 'value) (copy-sequence case)))
             (valid (plist-get case :valid))
             (invalid (plist-get case :invalid)))
        (should (equal (financial-chart-detector--check-param spec valid path)
                       (if (eq valid :false) nil valid)))
        (should-error (financial-chart-detector--check-param spec invalid path)
                      :type 'financial-chart-invalid-detection)))
    (should-error
     (financial-chart-detector--check-param '(:name count :type integer :min 2) 1 path)
     :type 'financial-chart-invalid-detection)
    (should-error
     (financial-chart-detector--check-param '(:name count :type integer :max 4) 5 path)
     :type 'financial-chart-invalid-detection)))

(ert-deftest financial-chart-harness-detector-params-fill-defaults ()
  "Parameter normalization preserves explicit false and fills omitted defaults."
  (let ((financial-chart-detector-registry
         '((fixture . (:params ((:name enabled :type boolean :default t)
                                (:name window :type integer :default 14)))))))
    (should (equal (financial-chart-detector-params 'fixture '(:enabled :false))
                   '(:enabled nil :window 14)))
    (should (equal (financial-chart-detector-params 'fixture '(:enabled :null))
                   '(:enabled nil :window 14))))
  (let ((financial-chart-detector-registry '((bare . (:params nil)))))
    (let ((err (should-error (financial-chart-detector-params 'bare '(:unknown 1))
                             :type 'financial-chart-invalid-detection)))
      (should (string-match-p "parameters: none" (cadr err))))))

(ert-deftest financial-chart-harness-detector-description-normalizes-metadata ()
  "Detector descriptions omit executable functions and normalize symbols and sequences."
  (let ((financial-chart-detector-registry
         '((fixture . (:fn ignore :kind pattern :direction bullish
                       :params ((:name mode :type choice :default trend
                                 :choices (trend reversal) :doc "mode"))
                       :needs (open high) :invariance (scale shift)
                       :deviations ("deviation") :oracle-params (:mode trend)
                       :style nil :mode :fixed)))))
    (let ((description (financial-chart-detector-describe 'fixture)))
      (should (equal (plist-get description :name) "fixture"))
      (should-not (plist-member description :fn))
      (should (equal (plist-get description :direction) "bullish"))
      (should (equal (plist-get description :needs) ["open" "high"]))
      (should (equal (plist-get description :oracle-params) '(:mode trend)))
      (should-not (plist-get description :style))
      (should (eq (plist-get description :mode) :fixed))
      (should (equal (plist-get (aref (plist-get description :params) 0) :default) "trend")))
    (let ((was-defined (fboundp 'financial-chart-evidence-verdict))
          (old-definition (and (fboundp 'financial-chart-evidence-verdict)
                               (symbol-function 'financial-chart-evidence-verdict))))
      (unwind-protect
          (progn
            (when was-defined (fmakunbound 'financial-chart-evidence-verdict))
            (should (equal (plist-get (financial-chart-detector-describe-with-verdict 'fixture)
                                      :verdict)
                           '(:status "untested")))
            (fset 'financial-chart-evidence-verdict
                  (lambda (name)
                    (should (equal name "fixture"))
                    '(:status "pass")))
            (should (equal (plist-get (financial-chart-detector-describe-with-verdict 'fixture)
                                      :verdict)
                           '(:status "pass")))
            (should (= (length (financial-chart-detectors-describe)) 1))))
        (when was-defined (fset 'financial-chart-evidence-verdict old-definition)))))

(ert-deftest financial-chart-harness-check-bars-reports-each-invalid-shape ()
  "Bar validation distinguishes malformed prices, bounds and times."
  (let* ((bars [(:time 3 :open "bad" :high 2 :low 1 :close 4 :volume -1)
                (:time 3 :open 5 :high 2 :low 3 :close "bad" :volume 0)
                (:time 2 :open 1 :high 3 :low 0 :close 1 :volume 1)])
         (problems (financial-chart-check-bars bars)))
    (dolist (expected '((0 "open" "not a number")
                        (0 "close" "outside high..low")
                        (0 "volume" "negative")
                        (1 "high" "below the low")
                        (1 "open" "outside high..low")
                        (1 "close" "not a number")
                        (1 "time" "repeats the bar before")
                        (2 "time" "earlier than the bar before")))
      (should (member (list :index (nth 0 expected)
                            :field (nth 1 expected) :problem (nth 2 expected))
                      problems)))))

(ert-deftest financial-chart-harness-check-bars-verb-envelopes-valid-and-invalid-results ()
  (let* ((valid [(:time 1 :open 1 :high 2 :low 0 :close 1 :volume 3)])
         (ok (financial-chart-check-bars-verb valid))
         (bad (financial-chart-check-bars-verb
               [(:time 1 :open 1 :high 0 :low 2 :close 1 :volume -1)])))
    (should (eq (plist-get ok :ok) t))
    (should (= (plist-get (plist-get ok :data) :n) 1))
    (should (= (length (plist-get (plist-get ok :data) :bars-id)) 16))
    (should (eq (plist-get bad :ok) :false))
    (should (equal (plist-get bad :reason) "INVALID_BAR"))
    (should (string-match-p "/bars/0/" (plist-get (plist-get bad :evidence) :path)))
    (should (> (length (plist-get (plist-get bad :data) :problems)) 0)))
  (let ((empty (financial-chart-check-bars-verb [])))
    (should (eq (plist-get empty :ok) t))
    (should (eq (plist-get (plist-get empty :data) :bars-id) :null))
    (should (eq (plist-get (plist-get empty :data) :first) :null))
    (should (eq (plist-get (plist-get empty :data) :last) :null)))
  (should-not
   (financial-chart-check-bars
    '((:time "2026-01-01" :open 1 :high 2 :low 0 :close 1 :volume 1)
      (:time "2026-01-02" :open 1 :high 2 :low 0 :close 1 :volume 1)))))

(ert-deftest financial-chart-harness-detector-lint-locates-invalid-metadata ()
  "The detector linter reports each missing or malformed metadata field."
  (let* ((financial-chart-detector-registry
          '((healthy . (:kind pattern :definition "Example 2024" :lag 1
                        :params nil :invariance (scale shift) :variants nil :example "/tmp"))
            (broken . (:kind nil :definition "uncited" :lag wrong
                       :params ((:name count :type unknown :default 1))
                       :invariance (price)
                       :variants (((:missing 1) . (price)))
                       :example "missing.json"))))
         (problems (financial-chart-detector-lint "/tmp"))
         (messages (mapcar #'cdr problems)))
    (should (equal (car (car problems)) 'broken))
    (dolist (message '("no :kind"
                       ":definition does not cite a source (a year or TradingView)"
                       ":lag is not an integer, a parameter or variable"
                       "parameter count has no valid :type"
                       ":invariance is not a subset of (scale shift)"
                       ":variants (:missing 1): broken takes no parameter \"missing\"; parameters: count"
                       ":example \"missing.json\" is not a readable file"))
      (should (member message messages)))
    (let ((financial-chart-detector-registry
           '((healthy . (:kind pattern :definition "Example 2024" :lag 1
                         :params nil :invariance (scale shift) :variants nil :example "/tmp")))))
      (should-not (financial-chart-detector-lint "/tmp")))))

(ert-deftest financial-chart-harness-candle-ranges-and-moving-averages ()
  (let* ((bars (vector '(:open 2 :high 6 :low 1 :close 4)
                       '(:open 2 :high 3 :low 1 :close 2)
                       '(:open 6 :high 7 :low 1 :close 6)
                       '(:open 3 :high 4 :low 2 :close 3)
                       '(:open 9 :high 10 :low 8 :close 9)))
         (sma (financial-chart-setups--average bars "sma" 3))
         (ema (financial-chart-setups--average bars "ema" 3)))
    (should (= (financial-chart-candle--range-of bars 0 'body) 2))
    (should (= (financial-chart-candle--range-of bars 0 'hl) 5))
    (should (= (financial-chart-candle--range-of bars 0 'shadows) 3))
    (should (equal sma (list nil nil 4.0 (/ 11.0 3) 6.0)))
    (should (equal ema '(nil nil 4.0 3.5 6.25)))
    (let ((failure (condition-case err
                       (financial-chart-setups--average
                        (vector '(:close 4)) "ema" 0)
                     (wrong-type-argument err))))
      (should (equal failure '(wrong-type-argument number-or-marker-p nil))))))

(ert-deftest financial-chart-harness-volume-profile-assigns-flat-bars-and-flat-ranges ()
  (let* ((bars [(:high 2 :low 2 :volume 5)])
         (bins (financial-chart-setups--profile-bins bars 0 0 2 1.0 3.0))
         (profile (financial-chart-setups-volume-profile bars 0 0 4 0.7)))
    (should (equal bins [0.0 5.0]))
    (should (= (plist-get profile :lo) 2))
    (should (> (plist-get profile :hi) (plist-get profile :lo)))
    (should (= (apply #'+ (append (plist-get profile :bins) nil)) 5.0))))

(ert-deftest financial-chart-harness-zigzag-confirms-percent-and-atr-pivots ()
  (let* ((bars [(:high 100 :low 95 :close 99)
                (:high 110 :low 105 :close 108)
                (:high 120 :low 115 :close 118)
                (:high 115 :low 110 :close 112)
                (:high 105 :low 100 :close 102)
                (:high 108 :low 107 :close 107)])
         (falling [(:high 120 :low 115 :close 118)
                   (:high 115 :low 110 :close 112)
                   (:high 108 :low 100 :close 102)
                   (:high 103 :low 95 :close 99)
                   (:high 105 :low 100 :close 104)])
         (percent (financial-chart-swing--zigzag bars 5 nil))
         (atr (financial-chart-swing--zigzag bars 5 1.0))
         (falling-percent (financial-chart-swing--zigzag falling 5 nil))
         (falling-atr (financial-chart-swing--zigzag falling 5 1.0)))
    (should (equal (mapcar (lambda (event)
                             (list (plist-get event :index)
                                   (plist-get event :confirmed)
                                   (plist-get event :direction)))
                           percent)
                   '((0 1 bullish) (2 3 bearish) (4 5 bullish))))
    (should (= (length atr) 2))
    (should (equal (mapcar (lambda (event) (plist-get event :direction)) atr)
                   '(bullish bearish)))
    (should (equal (mapcar (lambda (event)
                             (list (plist-get event :index)
                                   (plist-get event :confirmed)
                                   (plist-get event :direction)))
                           falling-percent)
                   '((0 1 bearish) (3 4 bullish))))
    (should (equal (mapcar (lambda (event) (plist-get event :direction)) falling-atr)
                   '(bearish bullish)))))

(ert-deftest financial-chart-harness-retracement-window-recomputes-expired-extremes ()
  (let* ((bars [(:high 100 :low 95) (:high 90 :low 80) (:high 95 :low 85)])
         (events (financial-chart-swing--retracements bars 2 '(0 0.5 1))))
    ;; At the last bar, the original high is outside the window and the
    ;; rolling extrema must be recomputed from bars 1 and 2.
    (should (= (length events) 3))
    (should (= (plist-get (car (last events)) :index) 2))
    (should (equal (plist-get (plist-get (car (last events)) :geometry) :from) '(1 . 80)))
    (should (equal (plist-get (plist-get (car (last events)) :geometry) :to) '(2 . 95)))))

(ert-deftest financial-chart-harness-auto-sr-picks-nearest-of-multiple-clusters ()
  (let* ((bars [(:high 100 :low 100) (:high 90 :low 90) (:high 100 :low 100)
                (:high 110 :low 110) (:high 100 :low 100) (:high 105 :low 105)
                (:high 100 :low 100)])
         (events (financial-chart-swing--auto-sr bars '(:left 1 :right 1 :tolerance 0.15)))
         (joined-event (nth 2 events)))
    ;; The 100 trough is within the band of both prior clusters (90 and
    ;; 110), so the detector must compare their distances and choose one.
    (should (= (length events) 4))
    (should (= (plist-get joined-event :index) 4))
    (should (memq (plist-get (plist-get joined-event :evidence) :cluster) '(0 1)))
    (should (= (plist-get (plist-get joined-event :evidence) :pivots) 2))))

(ert-deftest financial-chart-harness-three-methods-checks-both-range-edges ()
  "The middle-bar range checks accept a close inside either first-bar edge."
  (let ((rising
         (vconcat (make-vector 10 '(:open 0 :high 10 :low 0 :close 10))
                  [(:open 0 :high 27 :low 0 :close 25)
                   (:open 24 :high 25 :low 19 :close 20)
                   (:open 28 :high 29 :low 17 :close 18)
                   (:open 23 :high 24 :low 14 :close 15)
                   (:open 16 :high 46 :low 15 :close 36)]))
        (falling
         (vconcat (make-vector 10 '(:open 10 :high 10 :low 0 :close 0))
                  [(:open 25 :high 25 :low -2 :close 0)
                   (:open 1 :high 3 :low 0 :close 2)
                   (:open -3 :high 4 :low -4 :close 3)
                   (:open 4 :high 9 :low 3 :close 8)
                   (:open 6 :high 7 :low -21 :close -20)])))
    (should (equal (financial-chart-candle--three-methods rising 14 t)
                   '(bullish)))
    (should (equal (financial-chart-candle--three-methods falling 14 nil)
                   '(bearish)))))

(ert-deftest financial-chart-harness-detector-api-validates-and-normalizes-edges ()
  (should (= (financial-chart-detector--check-param '(:type integer :min 1 :max 4) 2 "/p") 2))
  (should (= (financial-chart-detector--check-param '(:type number) 2.5 "/p") 2.5))
  (should-not (financial-chart-detector--check-param '(:type boolean) :false "/p"))
  (should (equal (financial-chart-detector--check-param '(:type choice :choices ("a" "b")) "a" "/p") "a"))
  (should (equal (financial-chart-detector--check-param '(:type numbers) [1 2] "/p") [1 2]))
  (should (equal (financial-chart-detector--check-param '(:type numbers) '(1 2) "/p") '(1 2)))
  (dolist (case '(((:type integer) 1.5) ((:type number :min 2) 1)
                  ((:type boolean) "true") ((:type string) 3)
                  ((:type choice :choices ("a" "b")) "c")
                  ((:type numbers) [1 "bad"])))
    (should-error (financial-chart-detector--check-param (car case) (cadr case) "/p")
                  :type 'financial-chart-invalid-detection))
  (should (equal (financial-chart-detector--time [(:time "2026-01-01") (:time 86400000)
                                                   (:time 86401000) nil] 0)
                 "2026-01-01"))
  (should (equal (financial-chart-detector--time [(:time "2026-01-01") (:time 86400000)
                                                   (:time 86401000) nil] 1)
                 "1970-01-02"))
  (should (equal (financial-chart-detector--time [(:time "2026-01-01") (:time 86400000)
                                                   (:time 86401000) nil] 2)
                 "1970-01-02T00:00:01Z"))
  (should (= (financial-chart-detector--time [(:time "2026-01-01") (:time 86400000)
                                               (:time 86401000) nil] 3) 3))
  (should (equal (financial-chart-detector--bars [(:close 1)] '(close)) [(:close 1)]))
  (should-error (financial-chart-detector--bars [(:close "bad")] '(close))
                :type 'financial-chart-invalid-detection)
  (let ((err (should-error (financial-chart-detector--entry "swing.pvot" "/detector")
                           :type 'financial-chart-invalid-detection)))
    (should (string-match-p "did you mean swing.pivot" (cadr err))))
  (should (equal (financial-chart-detector--did-you-mean
                  "swing.pvot" '("swing.zigzag" "swing.pivot" "swing.pivots" "swing.pvo"))
                 '("swing.pivot" "swing.pvo" "swing.pivots")))
  (should-error (financial-chart-detector--entry "not.a.detector" "/detector")
                :type 'financial-chart-invalid-detection)
  (should-error (financial-chart-register-detector "not-a-symbol" #'ignore)
                :type 'financial-chart-invalid-detection)
  (should (equal (plist-get (financial-chart-detector-params "swing.pivot" nil) :left)
                 3))
  (should-error (financial-chart-detector-params "swing.pivot" '(:lef 2))
                :type 'financial-chart-invalid-detection)
  (let ((events (financial-chart-detect 'swing.pivot (financial-chart-harness-test--bars 60)
                                         nil :since "2026-01-01" :limit 1)))
    (should (<= (length events) 1)))
  (let* ((bars [(:time "2026-01-01" :open 1 :high 2 :low 0 :close 1)])
         (event (car (financial-chart-detector--finish
                      'swing.pivot '(:window (1 2)) bars
                      '((:index 0 :confirmed 0 :direction bullish :strength 0.5
                         :geometry (:at 0 :y 1) :evidence nil))))))
    (should (equal (plist-get event :params) '(:window [1 2])))))

(provide 'financial-chart-detectors-harness-test)
;;; financial-chart-detectors-harness-test.el ends here
