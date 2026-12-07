;;; financial-chart-indicator-api-test.el --- Provider-neutral indicator API tests -*- lexical-binding: t; -*-

(require 'ert)
(defvar financial-chart-indicator-api-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." financial-chart-indicator-api-test--dir))
(require 'financial-chart)

(ert-deftest financial-chart-indicator-api-normalizes-provider-series ()
  (let ((series
         (financial-chart-normalize-indicator-series
          '(:name "vendor.band.upper"
            :label "Upper band" :values [nil 12.5 13]
            :timestamps [1000 2000 3000] :unit :price
            :panel :overlay :source :vendor))))
    (should (eq (plist-get series :schema) 'indicator-series/v1))
    (should (equal (plist-get series :values) '(nil 12.5 13)))
    (should (equal (financial-chart-indicator-series-data series)
                   '((1000 nil) (2000 12.5) (3000 13))))
    (should (eq (plist-get series :source) :vendor))))

(ert-deftest financial-chart-indicator-api-rejects-misaligned-timestamps ()
  (let ((caught
         (condition-case err
             (financial-chart-normalize-indicator-series
              '(:name bad :values (1 2) :timestamps (1000)))
           (financial-chart-invalid-indicator err))))
    (should (eq (car-safe caught) 'financial-chart-invalid-indicator))))

(ert-deftest financial-chart-indicator-api-rejects-nonnumeric-values ()
  (let ((caught
         (condition-case err
             (financial-chart-normalize-indicator-series
              '(:name bad :values (1 "2")))
           (financial-chart-invalid-indicator err))))
    (should (eq (car-safe caught) 'financial-chart-invalid-indicator))))

(ert-deftest financial-chart-indicator-api-evaluates-provider-neutral-builtins ()
  (let* ((bars '((:close 10 :time 1000)
                 (:close 12 :time 2000)
                 (:close 14 :time 3000)))
         (series (financial-chart-indicator-evaluate 'sma bars 2)))
    (should (equal (plist-get series :values) '(nil 11.0 13.0)))
    (should (equal (plist-get series :timestamps) '(1000 2000 3000)))
    (should (eq (plist-get series :panel) :overlay))
    (should (equal (plist-get series :params) '(2)))))

(ert-deftest financial-chart-indicator-api-builds-renderable-spec ()
  (let ((spec (financial-chart-indicator-chart-spec
               '(:name rsi :label "RSI" :values (nil 45 60) :unit :percent))))
    (should (eq (plist-get spec :kind) 'line))
    (should (equal (plist-get spec :title) "RSI"))
    (should (equal (plist-get spec :data) '((0 . nil) (1 . 45) (2 . 60))))
    (should (stringp (financial-chart-plot-spec spec)))))

(ert-deftest financial-chart-indicator-api-plots-multiple-output-series ()
  (let* ((series (financial-chart-indicator-evaluate
                  'macd
                  '((:close 10) (:close 11) (:close 12) (:close 13))
                  1 2 1))
         (spec (financial-chart-indicator-chart-spec series "MACD")))
    (should (= (length series) 3))
    (should (eq (plist-get spec :kind) 'multi))
    (should (= (length (plist-get spec :data)) 3))
    (should (stringp (financial-chart-plot-spec spec)))))

(ert-deftest financial-chart-indicator-api-registration-validates-and-lists-metadata ()
  (let ((financial-chart-indicator-registry nil))
    (dolist (arguments '((bad 3) ("bad" identity)))
      (let ((caught
             (condition-case err
                 (apply #'financial-chart-register-indicator arguments)
               (financial-chart-invalid-indicator err))))
        (should (eq (car-safe caught) 'financial-chart-invalid-indicator))))
    (let ((entry (financial-chart-register-indicator
                  'sample #'identity :label "Sample" :unit "USD")))
      (should (eq (car entry) 'sample))
      (should (eq (plist-get (cdr (car financial-chart-indicator-registry)) :fn)
                  #'identity))
      (should (equal (financial-chart-list-indicators)
                     '((:name sample :label "Sample" :unit "USD"))))
      (financial-chart-register-indicator 'sample #'number-to-string
                                          :panel 'lower :scale 'linear)
      (should (= (length financial-chart-indicator-registry) 1))
      (should (equal (financial-chart-list-indicators)
                     '((:name sample :panel lower :scale linear))))
      (financial-chart-register-indicator 'another #'identity
                                          :panel 'upper :scale 'log)
      (should (equal (financial-chart-list-indicators)
                     '((:name sample :panel lower :scale linear)
                       (:name another :panel upper :scale log)))))))

(ert-deftest financial-chart-indicator-api-validates-shapes-and-timestamps ()
  (dolist (series '(nil (:name 12 :values (1))
                    (:name ok :values "12")
                    (:name ok :values (1 "bad"))))
    (let ((caught
           (condition-case err
               (financial-chart-normalize-indicator-series series)
             (financial-chart-invalid-indicator err))))
      (should (eq (car-safe caught) 'financial-chart-invalid-indicator))))
  (dolist (series '((:name ok :values [1 2] :timestamps "12")
                    (:name ok :values [1 2] :timestamps [1000 "bad"])))
    (let ((caught
           (condition-case err
               (financial-chart-normalize-indicator-series series)
             (financial-chart-invalid-indicator err))))
      (should (eq (car-safe caught) 'financial-chart-invalid-indicator))))
  (should (equal (financial-chart-normalize-indicator-series
                  '(:name ok :values [1 2] :timestamps [1000 nil]))
                 '(:name ok :values (1 2) :timestamps (1000 nil)
                   :schema indicator-series/v1))))

(ert-deftest financial-chart-indicator-api-chart-spec-keeps-valid-presentation-metadata ()
  (let* ((single (financial-chart-indicator-chart-spec
                  '(:name price :label "Close" :values [1 2]
                    :timestamps [10 20] :color "red" :face warning
                    :unit "USD") "Prices"))
         (multiple (financial-chart-indicator-chart-spec
                    '((:name a :label "A" :values (1) :color "blue" :face bold)
                      (:name b :values (2) :color 12 :face nil))))
         (unnamed (financial-chart-indicator-chart-spec
                   '(:name unnamed :values (4))))
         (mixed-times '(:name mixed :values (4 5) :timestamps (10 nil))))
    (should (eq (plist-get single :kind) 'line))
    (should (equal (plist-get single :title) "Prices"))
    (should (equal (plist-get single :data) '((10 1) (20 2))))
    (should (equal (plist-get single :color) "red"))
    (should (eq (plist-get single :face) 'warning))
    (should (equal (plist-get single :unit) "USD"))
    (should (equal (plist-get unnamed :title) "unnamed"))
    (should (eq (plist-get multiple :kind) 'multi))
    (should (equal (plist-get multiple :series-colors) '("blue" 12)))
    (should (equal (plist-get multiple :series-faces) '(bold nil)))
    (should (equal (financial-chart-indicator-series-data mixed-times)
                   '((0 . 4) (1 . 5))))))

(ert-deftest financial-chart-indicator-api-evaluation-rejects-unknown-and-misaligned-output ()
  (let ((financial-chart-indicator-registry nil))
    (let ((unknown
           (condition-case err
               (financial-chart-indicator-evaluate 'missing nil)
             (financial-chart-invalid-indicator err))))
      (should (eq (car-safe unknown) 'financial-chart-invalid-indicator)))
    (financial-chart-register-indicator
     'short (lambda (_bars) '(1 2)))
    (let ((misaligned
           (condition-case err
               (financial-chart-indicator-evaluate 'short '((:time 1)))
             (financial-chart-invalid-indicator err))))
      (should (eq (car-safe misaligned) 'financial-chart-invalid-indicator)))
    (financial-chart-register-indicator
     'multi (lambda (bars)
              (list '(:name first :label "First" :values (1))
                    (list :values (list (length bars)) :color "green")))
     :label "Shared" :unit "count")
    (let ((result (financial-chart-indicator-evaluate 'multi '((:time 5)))))
      (should (= (length result) 2))
      (should (equal (mapcar (lambda (series) (plist-get series :timestamps))
                             result)
                     '((5) (5))))
      (should (equal (mapcar (lambda (series) (plist-get series :label)) result)
                     '("First" "Shared")))
      (should (equal (plist-get (cadr result) :color) "green")))))

(provide 'financial-chart-indicator-api-test)
;;; financial-chart-indicator-api-test.el ends here
