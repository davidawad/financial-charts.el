;;; financial-chart-risk-contribution-test.el --- Portfolio risk contribution bars -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'financial-chart-test-support)
(require 'financial-chart-risk-contribution)

(defconst financial-chart-risk-contribution-test--data
  '(:portfolio-vol 0.12
    :contributions ((:name "AAPL" :class "equity" :factor "market" :contribution 0.08)
                    (:name "TLT" :class "rates" :factor "duration" :contribution 0.06)
                    (:name "GLD" :class "commodity" :factor "market" :contribution -0.02))))

(ert-deftest financial-chart-risk-contribution-is-discoverable-and-valid ()
  (let ((description (financial-chart-describe-kind 'risk-contribution)))
    (should (eq (plist-get description :shape) 'risk-contributions))
    (should (equal (plist-get description :template) "diverging-bars"))
    (should (plist-get description :template-defined)))
  (should (eq (financial-chart-check 'risk-contribution
                                     financial-chart-risk-contribution-test--data)
              t)))

(ert-deftest financial-chart-risk-contribution-requires-signed-sum-to-match-vol ()
  (let ((bad (copy-tree financial-chart-risk-contribution-test--data)))
    (setf (plist-get (car (plist-get bad :contributions)) :contribution) 0.09)
    (let ((error (financial-chart-check 'risk-contribution bad)))
      (should (equal (plist-get error :code) "contributions_do_not_sum"))
      (should (equal (plist-get error :field) "portfolio-vol")))))

(ert-deftest financial-chart-risk-contribution-requires-finite-total-and-list-rows ()
  (let ((bad-total (copy-tree financial-chart-risk-contribution-test--data))
        (bad-rows (copy-tree financial-chart-risk-contribution-test--data)))
    (setf (plist-get bad-total :portfolio-vol) 1.0e+INF)
    (setf (plist-get bad-rows :contributions) '(row . invalid))
    (should (equal (plist-get (financial-chart-check 'risk-contribution bad-total) :code)
                   "not_a_number"))
    (should (equal (plist-get (financial-chart-check 'risk-contribution bad-rows) :code)
                   "not_a_list"))))

(ert-deftest financial-chart-risk-contribution-groups-through-bars-adapter ()
  (let* ((rows (plist-get (financial-chart-eas-bindings
                           'risk-contribution financial-chart-risk-contribution-test--data
                           '(:by class)) :data))
         (labels (mapcar (lambda (row) (plist-get row :label)) rows))
         (values (mapcar (lambda (row) (plist-get row :value)) rows)))
    (should (equal labels '("equity" "rates" "commodity")))
    (should (equal values '(0.08 0.06 -0.02))))
  (let ((plan (financial-chart-explain 'risk-contribution
                                       financial-chart-risk-contribution-test--data
                                       :by 'factor :backend 'text)))
    (should (eq (plist-get plan :valid) t))
    (should (equal (plist-get plan :template) "diverging-bars"))
    (should (equal (plist-get plan :min) -0.02))
    (should (equal (plist-get plan :max) 0.08))))

(ert-deftest financial-chart-risk-contribution-keeps-zero-sum-group-once ()
  (let* ((data '(:portfolio-vol 0.2
                 :contributions ((:name "A" :class "equity" :factor "market" :contribution 0.1)
                                 (:name "A" :class "equity" :factor "market" :contribution -0.1)
                                 (:name "B" :class "equity" :factor "market" :contribution 0.2))))
         (rows (plist-get (financial-chart-eas-bindings 'risk-contribution data) :data)))
    (should (equal (mapcar (lambda (row) (plist-get row :label)) rows) '("A" "B")))
    (should (equal (mapcar (lambda (row) (plist-get row :value)) rows) '(0.0 0.2)))))

(ert-deftest financial-chart-risk-contribution-renders-text ()
  (let ((chart (financial-chart-plot 'risk-contribution
                                     financial-chart-risk-contribution-test--data
                                     :by 'factor :backend 'text)))
    (should (stringp chart))
    (should (string-match-p "market" chart))
    (should (string-match-p "duration" chart))))

(ert-deftest financial-chart-risk-contribution-validates-rows-and-groups ()
  (should-error (financial-chart-risk-contribution--validate '(:portfolio-vol 0))
                :type 'financial-chart-invalid-data)
  (dolist (bad '((:portfolio-vol 1 :contributions . bad)
                 (:portfolio-vol 1 :contributions (bad))
                 (:portfolio-vol 1 :contributions ((:name 1 :class "x" :factor "y" :contribution 1)))
                 (:portfolio-vol 1 :contributions ((:name "x" :class "x" :factor "y" :contribution nan)))))
    (should-error (financial-chart-risk-contribution--validate bad)
                  :type 'financial-chart-invalid-data))
  (should (financial-chart-risk-contribution--validate
           '(:portfolio-vol 0 :contributions nil)))
  (should-error (financial-chart-risk-contribution--check nil '(:by sector))
                :type 'financial-chart-invalid-data)
  (should (stringp (plist-get (financial-chart-risk-contribution--bindings
                               financial-chart-risk-contribution-test--data '(:by name))
                              :x_title))))

(ert-deftest financial-chart-risk-contribution-validation-accumulates-distinct-totals ()
  (let ((one '(:portfolio-vol 0.08
               :contributions ((:name "A" :class "equity" :factor "market" :contribution 0.08))))
        (two '(:portfolio-vol 0.14
               :contributions ((:name "A" :class "equity" :factor "market" :contribution 0.08)
                               (:name "B" :class "rates" :factor "duration" :contribution 0.06)))))
    (should (financial-chart-risk-contribution--validate one))
    (should (financial-chart-risk-contribution--validate two))))

(provide 'financial-chart-risk-contribution-test)
;;; financial-chart-risk-contribution-test.el ends here
