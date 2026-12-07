;;; financial-chart-eas-test.el --- financial-chart shapes and indicators on eas -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'financial-chart)

(defun financial-chart-eas-test--eas-error (thunk)
  "Return the error condition THUNK signals under `eas-error'."
  (condition-case err
      (progn (funcall thunk) nil)
    (eas-error err)))

(ert-deftest financial-chart-eas-adapter-macro-accepts-unquoted-shapes ()
  (let ((form (macroexpand
               '(financial-chart-eas--adapter bars "test adapter" (identity input-data)))))
    (should (eq (car form) 'eas-register-adapter))
    (should (equal (cadr form) "bars"))
    (should (equal (plist-get (cddr form) :doc) "test adapter"))))

(ert-deftest financial-chart-eas-lowers-every-shape ()
  (dolist (case '(("series" ((1 40.0) 41.0) [(:x 1 :y 40.0) (:x 1 :y 41.0)])
                  ("payoff" ((90 50) (100 -100)) [(:price 90 :pnl 50) (:price 100 :pnl -100)])
                  ("labeled" (("AAPL" . 1200)) [(:label "AAPL" :value 1200)])
                  ("matrix" (:labels ("A" "B") :rows ((1.0 0.5) (0.5 1.0)))
                   [(:row "A" :column "A" :value 1.0) (:row "A" :column "B" :value 0.5)
                    (:row "B" :column "A" :value 0.5) (:row "B" :column "B" :value 1.0)])
                  ("order-book" (:bids ((100 2.0)) :asks ((101 1.5)))
                   [(:side "bid" :price 100 :size 2.0) (:side "ask" :price 101 :size 1.5)])
                  ("payoff-curves" (("T+0" . ((90 30) (100 -20))))
                   [(:curve "T+0" :price 90 :pnl 30) (:curve "T+0" :price 100 :pnl -20)])
                  ("multi-series" (("SPY" . ((1 100) (2 99))))
                   [(:series "SPY" :x 1 :y 100) (:series "SPY" :x 2 :y 99)])))
    (should (equal (cons (car case) (eas-data-rows (eas-data-from (car case) (nth 1 case))))
                   (cons (car case) (nth 2 case))))))

(ert-deftest financial-chart-eas-shape-failures-carry-index ()
  (let ((failure (eas-data-check "payoff" '((1 2) ("x" 3)))))
    (should (equal (plist-get failure :code) "SHAPE_INVALID"))
    (should (equal (plist-get failure :index) 1))
    (should (equal (plist-get failure :shape) "payoff")))
  (dolist (case '((payoff ((1 2) ("x" 3)))
                  (series ((1 . "x")))))
    (should (equal (plist-get (cddr (financial-chart-eas-test--eas-error
                                    (lambda ()
                                      (financial-chart-eas--validate (car case) (cadr case)))))
                             :shape)
                   (symbol-name (car case))))))

(ert-deftest financial-chart-eas-adapter-examples-validate ()
  (dolist (name '("series" "payoff" "labeled" "matrix" "order-book" "payoff-curves" "multi-series"))
    (should-not (eas-data-check name (plist-get (eas-adapter name) :example)))))

(ert-deftest financial-chart-eas-indicator-transform-wraps-the-api ()
  (let* ((bars (plist-get (alist-get 'ohlc financial-chart-shapes) :example))
         (rows (eas-data-rows (eas-data-from "bar/v1" bars)))
         (out (eas-transform-run [(:x-eas:transform "indicator" :name "sma" :params [3] :as "sma3")]
                                   rows))
         (expected (financial-chart-indicator-evaluate 'sma bars 3)))
    (should (equal (seq-map (lambda (r) (let ((v (plist-get r :sma3))) (if (eq v :null) nil v))) out)
                   (append (plist-get expected :values) nil))))
  (let* ((bars (plist-get (alist-get 'ohlc financial-chart-shapes) :example))
         (row (aref (eas-transform-run [(:x-eas:transform "indicator" :name "macd")]
                                         (eas-data-rows (eas-data-from "bar/v1" bars)))
                    40)))
    (should (cl-some (lambda (k) (string-prefix-p ":macd_" (symbol-name k)))
                     (cl-loop for (k _) on row by #'cddr collect k))))
  (let* ((bars (plist-get (alist-get 'ohlc financial-chart-shapes) :example))
         (rows (eas-data-rows (eas-data-from "bar/v1" bars)))
         (selected (financial-chart-eas--indicator
                    rows '(:name "macd" :single t :output "macd-signal"))))
    (should (numberp (plist-get (nth 40 selected) (eas-key "macd")))))
  (should (equal (plist-get (eas-data-check "plist" []) :code) nil))
  (let ((err (should-error (eas-transform-run [(:x-eas:transform "indicator" :name "nope")]
                                                [(:open 1 :high 1 :low 1 :close 1)])
                           :type 'eas-error)))
    (should (equal (plist-get (eas-error-plist err) :code) "INVALID_INPUT"))))

(ert-deftest financial-chart-eas-transforms-report-invalid-selections-and-values ()
  (let* ((bars (plist-get (alist-get 'ohlc financial-chart-shapes) :example))
         (rows (eas-data-rows (eas-data-from "bar/v1" bars)))
         (missing-output
          (should-error
           (financial-chart-eas--pick-output
            (financial-chart-indicator-evaluate 'macd bars)
            "unknown" 'macd)
           :type 'eas-error))
         (wrong-values
          (should-error
           (financial-chart-eas--values rows '(:values [1] :as "overlay"))
           :type 'eas-error))
         (bad-profile
          (should-error
           (financial-chart-eas--volume-profile rows '(:bins 0))
           :type 'eas-error)))
    (should (equal (plist-get (eas-error-plist missing-output) :code) "INVALID_INPUT"))
    (should (equal (plist-get (eas-error-plist wrong-values) :code) "INVALID_INPUT"))
    (should (equal (plist-get (eas-error-plist bad-profile) :code) "INVALID_INPUT"))))

(ert-deftest financial-chart-eas-values-and-volume-profile-transform-data ()
  (let* ((rows [(:open 10 :high 12 :low 8 :close 11 :volume 10)
                (:open 12 :high 14 :low 10 :close 13 :volume 20)])
         (values (financial-chart-eas--values rows '(:values [1 nil] :as "overlay")))
         (profile (financial-chart-eas--volume-profile rows '(:bins 2))))
    (should (equal (mapcar (lambda (row) (plist-get row :overlay)) (append values nil))
                   '(1 :null)))
    (should (= (length profile) 2))
    (should (= (apply #'+ (mapcar (lambda (row) (plist-get row :volume)) profile)) 30))
    (should (= (cl-count t profile :key (lambda (row) (plist-get row :poc))) 1)))
  (let ((outputs '((:name "macd" :values [1]) (:name "macd-signal" :values [2]))))
    (should (eq (car outputs) (financial-chart-eas--pick-output outputs nil 'macd)))
    (should (eq (cadr outputs) (financial-chart-eas--pick-output outputs "macd-signal" 'macd)))))

(ert-deftest financial-chart-eas-validates-every-shape-example-and-errors-as-eas-data ()
  (dolist (entry financial-chart-shapes)
    (let ((validator (plist-get (cdr entry) :validator))
          (example (plist-get (cdr entry) :example)))
      (when validator
        (let ((result (financial-chart-eas--validate (car entry) example)))
          (should (or (eq result t) (null result) (equal result example)))))))
  (should (null (financial-chart-eas--validate 'series nil)))
  (should (null (financial-chart-eas--validate 'not-a-financial-chart-shape nil)))
  (let ((err (financial-chart-eas-test--eas-error
              (lambda () (financial-chart-eas--validate 'series "invalid")))))
    (should (eq (car err) 'eas-shape-invalid))
    (should (equal (plist-get (cddr err) :code) "SHAPE_INVALID"))))

(ert-deftest financial-chart-eas-describe-lists-the-indicator-schema ()
  (let ((transforms (plist-get (eas-describe 'transforms) :transforms)))
    (should (cl-find "indicator" transforms :key (lambda (x) (plist-get x :name)) :test #'equal))
    (should (plist-get (plist-get (plist-get (cl-find "indicator" transforms
                                                      :key (lambda (x) (plist-get x :name))
                                                      :test #'equal)
                                             :schema)
                                  :name)
                       :required))))

(provide 'financial-chart-eas-test)
;;; financial-chart-eas-test.el ends here
