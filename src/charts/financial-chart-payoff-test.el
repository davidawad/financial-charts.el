;;; financial-chart-payoff-test.el --- payoff renderer tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'financial-chart)

(defconst financial-chart-payoff-test--payoff
  '((90 50) (95 0) (100 -100) (105 0) (110 50)))

(defconst financial-chart-payoff-test--curves
  '(("T+0" . ((90 30) (100 -20) (110 30)))
    ("T+15" . ((90 20) (100 -5) (110 40)))
    ("T+30" . ((90 10) (100 10) (110 20)))))

(ert-deftest financial-chart-payoff-test-curves-reject-different-price-grids ()
  (let ((err (should-error
              (financial-chart-validate
               'payoff-curves
               '(("T+0" . ((90 1) (100 2)))
                 ("T+15" . ((90 1) (105 2)))))
              :type 'financial-chart-invalid-data)))
    (should (= (plist-get (cddr err) :index) 1))
    (should (equal (plist-get (cddr err) :code) "grid_mismatch"))))

(ert-deftest financial-chart-payoff-test-curves-locate-bad-inner-points ()
  (let ((err (should-error
              (financial-chart-validate
               'payoff-curves '(("T+0" . ((90 1) (100 2))) ("T+15" . ((90 1) (100 "x")))))
              :type 'financial-chart-invalid-data)))
    (should (= (plist-get (cddr err) :index) 1))
    (should (equal (plist-get (cddr err) :field) "payoff[1].y"))
    (should (equal (plist-get (cddr err) :code) "not_a_number")))
  (let ((err (should-error
              (financial-chart-payoff-curves--validate
               '(("T+0" . ((90 1) (100 "x")))))
              :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :field) "payoff[1].y"))
    (should (equal (plist-get (cddr err) :code) "not_a_number")))
  (let ((err (should-error
              (financial-chart-payoff-curves--validate
               '(("T+0" . (("bad" 1)))))
              :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :field) "payoff[0].price")))
  (let ((err (should-error
              (financial-chart-payoff-curves--validate
               '(("T+0" . ((100 1) (90 2)))))
              :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "price_not_ascending")))
  (let ((err (should-error
              (financial-chart-payoff-curves--validate '(("T+0" . (bad))))
              :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "invalid_point"))))

(ert-deftest financial-chart-payoff-test-curves-check-container-label-and-json-shape ()
  (let ((err (should-error (financial-chart-payoff-curves--validate 7)
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "not_a_list")))
  (let ((err (should-error (financial-chart-payoff-curves--validate
                            '((7 . ((90 1) (100 2)))))
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "invalid_label")))
  (should (equal (financial-chart-payoff-curves--from-json
                  '(("T+0" (90 1) (100 2)) ("T+15" (90 3) (100 4))))
                 '(("T+0" (90 1) (100 2)) ("T+15" (90 3) (100 4)))))
  (should-not (financial-chart-payoff-curves--validate
               '(("T+0" . ((90 1) (100 2))) ("T+15" . ((90 3) (100 4))))))
  (should-error (financial-chart-payoff-curves--validate
                 '(("T+0" . ((90 1) (100 2))) ("T+15" . ((90 3) (105 4)))))
                :type 'financial-chart-invalid-data)
  (should (equal (financial-chart-payoff-curves--values
                  '(("T+0" . ((90 1) (100 2))) ("T+15" . ((90 3) (100 4)))) nil)
                 '(1 2 3 4)))
  (let ((example (financial-chart-payoff-curves--example)))
    (should (= (length example) 3))
    (should (equal (mapcar (lambda (curve) (cadr (nth 10 (cdr curve)))) example)
                   '(-8 -6 -5)))
    (should (equal (mapcar (lambda (curve) (cadr (car (last (cdr curve))))) example)
                   '(12 14 -5)))))

(provide 'financial-chart-payoff-test)
;;; financial-chart-payoff-test.el ends here
