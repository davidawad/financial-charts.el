;;; financial-chart-series-test.el --- Tests for series helpers -*- lexical-binding: t; -*-

(require 'ert)
(require 'financial-chart-series)

(ert-deftest financial-chart-series-normalizes-points-and-coordinates ()
  (should (equal (financial-chart-series-values '(1 (2 3) (4 . 5) nil (6 nil)))
                 '(1 3 5)))
  (should (equal (financial-chart-series-xs '(1 (2 3) (4 . 5) (6 nil)))
                 '(nil 2 4)))
  (should (equal (financial-chart-series-xs '((a 1) (b 2))) '(a b)))
  (should (equal (mapcar #'financial-chart-series--point-x '(nil (a) (b)))
                 '(nil a b)))
  (should (equal (financial-chart-series-values []) nil))
  (should (equal (financial-chart-series-xs []) nil)))

(ert-deftest financial-chart-series-formats-numbers-to-one-decimal ()
  (should (equal (financial-chart-fmt 89.3333) "89.3"))
  (should (equal (financial-chart-fmt 12) "12"))
  (should (equal (financial-chart-fmt -2.44) "-2.4")))

(ert-deftest financial-chart-series-payoff-breakevens-cover-crossings-and-zeros ()
  (should (equal (financial-chart-payoff-breakevens
                  '((0 -2) (10 2) (20 0) (30 -4) (40 0)))
                 '(5.0 20 40)))
  (should (equal (financial-chart-payoff-breakevens
                  '((0 2) (10 -2) (20 2)))
                 '(5.0 15.0)))
  (should (equal (financial-chart-payoff-breakevens '((0 1) (10 3))) nil))
  (should (equal (financial-chart-payoff-breakevens nil) nil)))

(ert-deftest financial-chart-series-ohlc-closes-preserve-time-and-order ()
  (should (equal (financial-chart-ohlc-closes
                  '((:time day-1 :close 10) (:time day-2 :close 12)))
                 '((day-1 10) (day-2 12))))
  (should (equal (financial-chart-ohlc-closes nil) nil)))

(ert-deftest financial-chart-volume-profile-empty-and-flat-bars ()
  (should (null (financial-chart-volume-profile nil 4)))
  (let ((profile (financial-chart-volume-profile
                  '((:low 100 :high 100 :close 100 :volume 5)) 2)))
    (should (= (plist-get profile :low) 99.5))
    (should (= (plist-get profile :high) 100.5))
    (should (= (plist-get profile :step) 0.5))
    (should (equal (plist-get profile :volumes) '(0.0 5.0)))
    (should (= (plist-get profile :poc) 1))
    (should (= (plist-get profile :last-close) 100))))

(ert-deftest financial-chart-volume-profile-spreads-and-clamps-volume ()
  (let ((profile (financial-chart-volume-profile
                  '((:low 0 :high 2 :close 1 :volume 4)
                    (:low 1 :high 2 :close 2 :volume 2)
                    (:low 2 :high 2 :close 2 :volume 0))
                  2)))
    (should (= (plist-get profile :low) 0))
    (should (= (plist-get profile :high) 2))
    (should (equal (plist-get profile :volumes) '(2.0 4.0)))
    (should (= (plist-get profile :poc) 1))
    (should (= (plist-get profile :last-close) 2)))
  (let ((profile (financial-chart-volume-profile
                  '((:low 10 :high 11 :close 11)) 2)))
    (should (equal (plist-get profile :volumes) '(0.0 0.0)))
    (should (null (plist-get profile :poc)))))

(ert-deftest financial-chart-volume-profile-rejects-invalid-bin-and-volume-data ()
  (should-error (financial-chart-volume-profile nil 0)
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-volume-profile nil 513)
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-volume-profile
                 '((:low 0 :high 1 :close 0 :volume -1)) 2)
                :type 'financial-chart-invalid-data))

(provide 'financial-chart-series-test)
;;; financial-chart-series-test.el ends here
