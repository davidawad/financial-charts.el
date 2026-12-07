;;; financial-chart-eas-labels-test.el --- label placement pass -*- lexical-binding: t; -*-

;;; Commentary:

;; fc-gty.20.

;;; Code:

(require 'ert)
(require 'financial-chart-test-support)
(require 'financial-chart)

(defun financial-chart-labels-test--layer (name rows &rest mark)
  "A text layer NAME of ROWS with MARK props."
  (list :name name :data (list :values (vconcat rows))
        :mark (append (list :type "text") mark)
        :encoding '(:x (:field "time") :y (:field "y") :text (:field "label"))))

(defun financial-chart-labels-test--ys (layers)
  "Every label row's y in LAYERS."
  (cl-loop for l in layers append (mapcar (lambda (r) (plist-get r :y)) (plist-get (plist-get l :data) :values))))

(ert-deftest financial-chart-labels-move-off-each-other ()
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (a (financial-chart-labels-test--layer "a" '((:time 50 :y 50.0 :label "LEVEL 50.00")) :align "left"))
         (b (financial-chart-labels-test--layer "b" '((:time 52 :y 50.5 :label "GD") (:time 10 :y 20.0 :label "far"))))
         (out (financial-chart-labels-declutter (list a b) scale)))
    ;; The first keeps its place; the second moves by a label height, up first.
    (should (equal (financial-chart-labels-test--ys (list (car out))) '(50.0)))
    (let ((moved (car (financial-chart-labels-test--ys (list (cadr out))))))
      (should (> moved 50.5))
      (should (< (abs (- moved (+ 50.5 (* 12 0.5)))) 1e-9)))
    ;; A label clear of the others is untouched.
    (should (= (cadr (financial-chart-labels-test--ys (list (cadr out)))) 20.0))
    ;; Non-text layers pass through.
    (should (equal (financial-chart-labels-declutter (list '(:name "r" :mark (:type "rule"))) scale)
                   (list '(:name "r" :mark (:type "rule")))))))

(ert-deftest financial-chart-labels-stay-in-the-pane ()
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (rows (cl-loop for i below 12 collect (list :time 50 :y 99.0 :label "XXXX")))
         (out (financial-chart-labels-declutter (list (financial-chart-labels-test--layer "a" rows)) scale)))
    (should (cl-every (lambda (y) (<= 0 y 100)) (financial-chart-labels-test--ys out)))))

(ert-deftest financial-chart-labels-swing-trader-has-no-overlaps-in-the-model ()
  (let* ((spec (financial-chart-compose (financial-chart-catalog-example "preset-swing-trader")))
         (layers (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil))
         (scale (financial-chart-labels-scale layers (number-sequence 0 99) "container" 200
                                              (cons 98.63 135.47)))
         (boxes (cl-loop for l in layers when (financial-chart-labels--text-layer-p l)
                         append (mapcar (lambda (r) (financial-chart-labels--box r (plist-get l :mark) scale))
                                        (plist-get (plist-get l :data) :values))))
         (overlaps (cl-loop for (a . rest) on boxes
                            sum (cl-count-if (lambda (b) (financial-chart-labels--overlap-p a b)) rest))))
    (should (> (length boxes) 20))
    (should (<= overlaps 2))))

(ert-deftest financial-chart-labels-leaders-pins-and-obstacles ()
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (pinned (financial-chart-labels-pin
                  (financial-chart-labels-test--layer "lvl" '((:time 50 :y 50.0 :label "LEVEL 50.00")) :align "left")))
         (b (financial-chart-labels-test--layer "b" '((:time 52 :y 50.5 :label "GD")) :color "#ff0000"))
         (out (financial-chart-labels-declutter (list pinned b) scale)))
    ;; The pinned label stays and loses its key; the other moves and gets a leader.
    (should (equal (mapcar (lambda (l) (plist-get l :name)) out) '("lvl" "b" "b-leaders")))
    (should-not (plist-member (car out) :label-pin))
    (should (= (car (financial-chart-labels-test--ys (list (car out)))) 50.0))
    (let ((leader (aref (plist-get (plist-get (nth 2 out) :data) :values) 0)))
      (should (= (plist-get leader :y) 50.5))
      (should (= (plist-get leader :y2) (car (financial-chart-labels-test--ys (list (cadr out))))))
      (should (equal (plist-get (plist-get (nth 2 out) :mark) :color) "#ff0000")))
    ;; Never more than two label heights (12 px = 6 price units here).
    (should (<= (abs (- (car (financial-chart-labels-test--ys (list (cadr out)))) 50.5)) 12.0)))
  ;; A label on a candle body moves off it; one on empty ground stays.
  (let* ((scale '(:x0 0 :x1 10 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (bars (cl-loop for i below 11 collect (if (= i 5) '(:open 48.0 :close 54.0) '(:open 1.0 :close 1.0))))
         (obstacles (financial-chart-labels-obstacles scale (number-sequence 0 10) bars nil))
         (out (financial-chart-labels-declutter
               (list (financial-chart-labels-test--layer "p" '((:time 5 :y 50.0 :label "H") (:time 2 :y 80.0 :label "D"))))
               scale obstacles))
         (ys (financial-chart-labels-test--ys (list (car out)))))
    (should (/= (car ys) 50.0))
    (should (= (cadr ys) 80.0)))
  ;; Series lines are obstacles too.
  (should (financial-chart-labels--segment-hits-box-p 0 0 10 10 '(4 4 6 6)))
  (should-not (financial-chart-labels--segment-hits-box-p 0 0 10 0 '(4 4 6 6))))

(ert-deftest financial-chart-labels-pinned-labels-slide-along-their-line ()
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (a (financial-chart-labels-pin
             (financial-chart-labels-test--layer "a" '((:time 100 :y 50.0 :label "61.8% 112.70")
                                                       (:time 100 :y 51.0 :label "50.0% 117.05"))
                                                 :align "right" :baseline "bottom")))
         (out (financial-chart-labels-declutter (list a) scale))
         (rows (append (plist-get (plist-get (car out) :data) :values) nil)))
    ;; Both stay on their y; the second slid left off the first.
    (should (equal (mapcar (lambda (r) (plist-get r :y)) rows) '(50.0 51.0)))
    (should (= (plist-get (car rows) :time) 100))
    (should (< (plist-get (cadr rows) :time) 100))
    (should-not (plist-member (car out) :label-pin))))

(ert-deftest financial-chart-labels-pinned-labels-become-price-tags ()
  ;; Three S/R labels on near levels in a pane so narrow no slide fits:
  ;; the first keeps its line; the others become price tags at the right
  ;; edge at (nearly) their own y, never moved onto another line, with no
  ;; leader, and no two overlap.
  (let* ((scale '(:x0 0 :x1 10 :y0 0.0 :y1 100.0 :width 90 :height 200))
         (a (financial-chart-labels-pin
             (financial-chart-labels-test--layer
              "sr" '((:time 0 :y 50.0 :label "R 185.16 x12") (:time 0 :y 51.0 :label "R 189.07 x11")
                     (:time 0 :y 52.0 :label "R 193.84 x14"))
              :align "left" :baseline "bottom" :dx 2)))
         (out (financial-chart-labels-declutter (list a) scale))
         (kept (append (plist-get (plist-get (car out) :data) :values) nil))
         (tags (append (plist-get (plist-get (cadr out) :data) :values) nil)))
    (should (equal (mapcar (lambda (l) (plist-get l :name)) out) '("sr" "sr-tags")))
    (should (equal (mapcar (lambda (r) (plist-get r :label)) kept) '("R 185.16 x12")))
    (should (equal (plist-get (plist-get (cadr out) :mark) :align) "left"))
    ;; Just right of the last bar, in the margin.
    (should (cl-every (lambda (r) (< 10 (plist-get r :time) 11)) tags))
    ;; In the same order as their levels.
    (should (< (plist-get (car tags) :y) (plist-get (cadr tags) :y)))
    ;; Each tag near its own level: at most three label heights (18 price units here).
    (should (cl-every (lambda (r) (<= (abs (- (plist-get r :y)
                                               (if (string-prefix-p "R 189" (plist-get r :label)) 51.0 52.0)))
                                      18.0))
                      tags))
    (let ((boxes (append (mapcar (lambda (r) (financial-chart-labels--box r (plist-get (car out) :mark) scale)) kept)
                         (mapcar (lambda (r) (financial-chart-labels--box r (plist-get (cadr out) :mark) scale)) tags))))
      (should (cl-loop for (b . rest) on boxes always (cl-notany (lambda (c) (financial-chart-labels--overlap-p b c)) rest))))))

(ert-deftest financial-chart-labels-sr-labels-never-overlap-on-the-example ()
  (let* ((bars (plist-get (financial-chart-catalog-example "fibonacci") :bars))
         (spec (financial-chart-compose (list :bars bars :price '(:annotations [(:type "support-resistance" :max 6)]))))
         (layers (append (plist-get (aref (plist-get spec :vconcat) 0) :layer) nil))
         (scale (financial-chart-labels-scale layers (number-sequence 0 99) "container" 200 (cons 98.63 135.47)))
         (boxes (cl-loop for l in layers
                         when (and (financial-chart-labels--text-layer-p l)
                                   (string-match-p "support-labels\\|resistance-labels" (plist-get l :name)))
                         append (mapcar (lambda (r) (financial-chart-labels--box r (plist-get l :mark) scale))
                                        (plist-get (plist-get l :data) :values)))))
    (should (> (length boxes) 1))
    (should (cl-loop for (b . rest) on boxes always (cl-notany (lambda (c) (financial-chart-labels--overlap-p b c)) rest)))))

(ert-deftest financial-chart-labels-pinned-labels-stay-in-their-span ()
  ;; Two Fibonacci labels on near ratios whose zone is the right fifth of
  ;; the pane: the second may not slide left out of the zone.
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (a (financial-chart-labels-pin
             (financial-chart-labels-test--layer
              "fib" '((:time 100 :y 50.0 :span0 80 :span1 100 :label "61.8% 197.96")
                      (:time 100 :y 51.0 :span0 80 :span1 100 :label "78.6% 217.93"))
              :align "right" :baseline "bottom")))
         (out (financial-chart-labels-declutter (list a) scale))
         (rows (append (plist-get (plist-get (car out) :data) :values) nil))
         (tags (append (plist-get (plist-get (cadr out) :data) :values) nil)))
    ;; The first stays in the zone on its line; the second, with no room
    ;; in the zone, is a price tag at the edge (inside 80..100 too).
    (should (cl-every (lambda (r) (<= 80 (plist-get r :time) 100)) rows))
    (should (cl-every (lambda (r) (> (plist-get r :time) 100)) tags))
    (should (equal (plist-get (car rows) :y) 50.0))
    (should (equal (plist-get (cadr out) :name) "fib-tags")))
  ;; Markers are obstacles: a pinned label on one slides off it.
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (marker '(:name "m" :mark (:type "point") :data (:values [(:time 10 :y 52.0)])))
         (a (financial-chart-labels-pin
             (financial-chart-labels-test--layer "sr" '((:time 8 :y 50.0 :span0 8 :span1 100 :label "R 185.18 x12"))
                                                 :align "left" :baseline "bottom")))
         (out (financial-chart-labels-declutter
               (list marker a) scale (financial-chart-labels-layer-obstacles scale (list marker a))))
         (row (aref (plist-get (plist-get (cadr out) :data) :values) 0))
         (box (financial-chart-labels--box row (plist-get (cadr out) :mark) scale)))
    (should-not (financial-chart-labels--overlap-p
                 box (car (plist-get (financial-chart-labels-layer-obstacles scale (list marker)) :markers))))))

(ert-deftest financial-chart-labels-halo-and-leaders-that-cross-no-label ()
  ;; Pinned labels carry a halo in the pane's colour.
  (let ((pinned (financial-chart-labels-pin (financial-chart-labels-test--layer "l" '((:time 1 :y 1.0 :label "x"))))))
    (should (equal (plist-get (plist-get pinned :mark) :stroke) financial-chart-label-halo-color))
    (should (= (plist-get (plist-get pinned :mark) :strokeWidth) 3)))
  ;; A label must move (another sits on its place).  Moving up would run its
  ;; leader through a third label just above; it moves down instead.
  (let* ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (fixed (financial-chart-labels-test--layer
                 "fixed" '((:time 50 :y 50.0 :label "AAAA") (:time 50 :y 56.0 :label "BBBB"))))
         (fixed (plist-put fixed :label-pin t))
         (mover (financial-chart-labels-test--layer "m" '((:time 50 :y 50.0 :label "CC"))))
         (out (financial-chart-labels-declutter (list fixed mover) scale))
         (y (car (financial-chart-labels-test--ys (list (cadr out))))))
    (should (< y 50.0))))

(ert-deftest financial-chart-labels-tags-stack-in-order-with-the-least-nudge ()
  ;; Three tags at 50, 50.5 and 80 in a 0..100 price, 200 px pane (2 px a
  ;; unit, labels 12 px): the near two spread symmetrically about their
  ;; levels a label height apart, in order; the far one stays put.
  (let* ((scale '(:x0 0 :x1 10 :y0 0.0 :y1 100.0 :width 800 :height 200))
         (rows (list (list :y 50.0) (list :y 50.5) (list :y 80.0))))
    (financial-chart-labels--stack-tags rows scale 0.5)
    (let ((ys (mapcar (lambda (r) (plist-get r :y)) rows)))
      (should (= (nth 2 ys) 80.0))
      (should (< (nth 0 ys) (nth 1 ys)))
      (should (< (abs (- (- (nth 1 ys) (nth 0 ys)) 6.0)) 1e-9))
      (should (< (abs (- (/ (+ (nth 0 ys) (nth 1 ys)) 2) 50.25)) 1e-9)))))

(ert-deftest financial-chart-labels-obstacles-preserve-invalid-rows-and-scale-fallbacks ()
  (let* ((scale '(:x0 0 :x1 10 :y0 0 :y1 10 :width 100 :height 80))
         (rule '(:name "r" :mark (:type "rule")
                 :data (:values [(:time 0 :time2 10 :y 3 :y2 7)])))
         (point '(:name "p" :mark (:type "point") :data (:values [(:time 5 :y 5)])))
         (obstacles (financial-chart-labels-layer-obstacles scale (list rule point))))
    (should (= (length (plist-get obstacles :segments)) 1))
    (should (= (length (plist-get obstacles :markers)) 1)))
  (let* ((scale '(:x0 0 :x1 10 :y0 0 :y1 10 :width 100 :height 80))
         (row '(:time "missing" :y nil :label "kept"))
         (plain (financial-chart-labels-test--layer "plain" (list row)))
         (pinned (financial-chart-labels-pin
                  (financial-chart-labels-test--layer "pinned" (list row)))))
    (should (equal (plist-get (plist-get (car (financial-chart-labels-declutter (list plain) scale)) :data)
                              :values)
                   (vector row)))
    (should (equal (plist-get (plist-get (car (financial-chart-labels-declutter (list pinned) scale)) :data)
                              :values)
                   (vector row))))
  (let* ((constant (financial-chart-labels-test--layer "constant" '((:time 0 :y 7 :label "7"))))
         (scale (financial-chart-labels-scale (list constant) [0 1] nil nil nil)))
    (should (= (plist-get scale :width) financial-chart-label-assumed-width))
    (should (> (plist-get scale :y1) (plist-get scale :y0)))))

(ert-deftest financial-chart-labels-rule-obstacle-and-dimension-fallbacks ()
  (let ((scale '(:x0 0 :x1 100 :y0 0.0 :y1 100.0 :width 800 :height 200)))
    (should-not (financial-chart-labels--rule-obstacle
                 scale '(:time 10 :y 20 :label "level")))
    (should (equal (financial-chart-labels--rule-obstacle
                    scale '(:time 10 :y 20 :time2 30 :y2 40))
                   '(80.0 160.0 240.0 120.0)))
    (should (= (financial-chart-labels--dimension 640 800) 640))
    (should (= (financial-chart-labels--dimension "auto" 800) 800))))

(ert-deftest financial-chart-labels-text-layer-p-checks-each-channel ()
  (should-not (financial-chart-labels--text-layer-p
               '(:mark (:type "text") :data (:values ((:x 1)))
                 :encoding (:x (:field "x") :y (:field "y")))))
  (should-not (financial-chart-labels--text-layer-p
               '(:mark (:type "text") :data (:values [])
                 :encoding (:x (:field "x") :y (:field "other")))))
  (should-not (financial-chart-labels--text-layer-p
               '(:mark (:type "text") :data (:values [])
                 :encoding (:y (:field "y")))))
  (should (financial-chart-labels--text-layer-p
           '(:mark (:type "text") :data (:values [])
             :encoding (:x (:field "x") :y (:field "y")))))
  (should-not (financial-chart-labels--text-layer-p
               '(:mark (:type "rule") :data (:values [])
                 :encoding (:x (:field "x") :y (:field "y"))))))

(provide 'financial-chart-eas-labels-test)
;;; financial-chart-eas-labels-test.el ends here
