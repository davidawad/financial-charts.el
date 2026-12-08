;;; financial-chart-example-scripts-test.el --- batch chart script tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'financial-chart)

(defconst financial-chart-example-scripts-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(ert-deftest financial-chart-example-scripts-zz-refuse-interactive-runs ()
  (let ((noninteractive nil))
    (should-error
     (financial-chart-render-indicator-examples--require-batch "render-indicator-examples.el")
     :type 'user-error)
    (should-error
     (financial-chart-render-tsmc-chart--require-batch "render-tsmc-chart.el")
     :type 'user-error)))

(ert-deftest financial-chart-example-scripts-render-the-tsmc-indicator-set ()
  (let ((exports nil)
        (conversions nil)
        (script (expand-file-name "render-indicator-examples.el"
                                  financial-chart-example-scripts-test--directory))
        (old-coverage (getenv "FINANCIAL_CHART_BRANCH_COVERAGE")))
    (unwind-protect
        (progn
          (setenv "FINANCIAL_CHART_BRANCH_COVERAGE" nil)
          (cl-letf (((symbol-function 'financial-chart-export-png)
                     (lambda (bars file title width height)
                       (dolist (entry financial-chart-indicators)
                         (funcall (plist-get entry :fn) bars))
                       (dolist (entry financial-chart-oscillators)
                         (funcall (plist-get entry :fn) bars))
                       (push (list bars file title width height) exports)))
                    ((symbol-function 'financial-chart-plot-spec)
                     (lambda (spec)
                       (push spec conversions)
                       "<svg/>"))
                    ((symbol-function 'financial-chart--resolve-png-converter)
                     (lambda ()
                       (lambda (svg png)
                         (should (file-exists-p svg))
                         (push png conversions)))))
            (load-file script))
          (should (= (length exports) 4))
          (should (= (length conversions) 8))
          (should (seq-every-p (lambda (entry) (= (length (car entry)) 30)) exports))
          (should (equal (mapcar (lambda (entry) (file-name-nondirectory (cadr entry))) exports)
                         '("trend-strength.png" "oscillators.png"
                           "bollinger-bands.png" "trend-overlays.png")))
          (should (memq 'multi (mapcar (lambda (spec) (plist-get spec :kind)) conversions))))
      (setenv "FINANCIAL_CHART_BRANCH_COVERAGE" old-coverage))))

(ert-deftest financial-chart-example-scripts-render-the-tsmc-price-chart ()
  (let ((exports nil)
        (script (expand-file-name "render-tsmc-chart.el"
                                  financial-chart-example-scripts-test--directory))
        (old-coverage (getenv "FINANCIAL_CHART_BRANCH_COVERAGE")))
    (unwind-protect
        (progn
          (setenv "FINANCIAL_CHART_BRANCH_COVERAGE" nil)
          (cl-letf (((symbol-function 'financial-chart-export-png)
                     (lambda (bars file title width height)
                       (push (list bars file title width height) exports))))
            (load-file script))
          (should (= (length exports) 1))
          (let ((entry (car exports)))
            (should (= (length (car entry)) 30))
            (should (equal (file-name-nondirectory (cadr entry)) "tsmc-candlestick.png"))
            (should (equal (nth 2 entry) "TSMC (NYSE: TSM) — Daily candles"))
            (should (equal (nth 3 entry) 1280))
            (should (equal (nth 4 entry) 760))))
      (setenv "FINANCIAL_CHART_BRANCH_COVERAGE" old-coverage))))

(provide 'financial-chart-example-scripts-test)
;;; financial-chart-example-scripts-test.el ends here
