;;; financial-chart-plot-test.el --- ERT tests for financial-chart-plot -*- lexical-binding: t; -*-

;; Pure data -> chart tests: no network, no windows.  Every kind draws
;; through its eas template; the template text goldens live in
;; test/golden/eas-templates/ (financial-chart-templates-test.el).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'financial-chart)

(defconst financial-chart-plot-test--payoff
  (cl-loop for p from 90 to 110 collect (list p (- (* 10 (max 0 (- p 100))) 25)))
  "Long call, strike 100, premium 25 (per 10 contracts-ish).")

(defconst financial-chart-plot-test--straddle
  '((90 50) (95 0) (100 -100) (105 0) (110 50)))

(defun financial-chart-plot-test--example (kind)
  "The example data of KIND's shape."
  (plist-get (alist-get (plist-get (financial-chart--kind kind) :shape) financial-chart-shapes)
             :example))

(ert-deftest financial-chart-plot-test-generated-examples-and-kind-registration ()
  (should (equal (financial-chart--example-series 100 3 [1 -2])
                 '((1 101.0) (2 99.0) (3 100.0))))
  (should (= (length (financial-chart--example-series 100)) 48))
  (should-not (financial-chart--example-series 100 0))
  (should (= (length (financial-chart--example-payoff)) 21))
  (let ((bars (financial-chart--example-ohlc)))
    (should (= (length bars) 48))
    (should (eq t (financial-chart-validate 'ohlc bars))))
  (let ((shapes (financial-chart--shape-registry)))
    (should (equal (mapcar #'car shapes) '(series payoff labeled ohlc)))
    (should (seq-every-p (lambda (shape) (plist-get (cdr shape) :example)) shapes)))
  (let ((financial-chart-kinds (copy-tree financial-chart-kinds)))
    (should (eq (financial-chart-register-kind 'test-coverage
                                               :shape 'series :template "line"
                                               :doc "temporary test kind")
                'test-coverage))
    (should (equal (plist-get (financial-chart--kind 'test-coverage) :template) "line"))
    (should-error (financial-chart-register-kind 'test-bad :shape 'absent :template "line")
                  :type 'financial-chart-error)
    (should-error (financial-chart-register-kind 'test-missing :shape 'series)
                  :type 'financial-chart-error)))

(ert-deftest financial-chart-plot-test-register-kind-error-lists-vary-with-registry ()
  (dolist (extra '((first :doc "first") (second :doc "second")))
    (let* ((financial-chart-shapes (append financial-chart-shapes (list extra)))
           (err (should-error (financial-chart-register-kind 'test-unknown
                                                              :shape 'absent :template "line")
                              :type 'financial-chart-error)))
      (should (string-match-p
               (symbol-name (car extra)) (error-message-string err))))))

(ert-deftest financial-chart-plot-test-describe-kind-reflects-current-catalog ()
  (let* ((line (financial-chart-describe-kind 'line))
         (payoff (financial-chart-describe-kind 'payoff))
         (financial-chart-kinds
          (append financial-chart-kinds
                  '((unregistered-template :shape series :template "missing-template"
                                           :doc "temporary kind"))))
         (missing (financial-chart-describe-kind 'unregistered-template)))
    (should (eq (plist-get line :shape) 'series))
    (should (eq (plist-get payoff :shape) 'payoff))
    (should (eq (plist-get line :template-defined) t))
    (should (eq (plist-get payoff :template-defined) t))
    (should-not (plist-get missing :template-defined))
    (should-not (equal (plist-get line :example) (plist-get payoff :example)))
    (should (equal (plist-get missing :shape-doc)
                   (plist-get (alist-get 'series financial-chart-shapes) :doc)))
    (let (template-results)
      (cl-letf (((symbol-function 'eas-template-names)
                 (lambda () (list (plist-get line :template)))))
        (push (plist-get (financial-chart-describe-kind 'line) :template-defined)
              template-results))
      (cl-letf (((symbol-function 'eas-template-names)
                 (lambda () '("not-the-current-template"))))
        (push (plist-get (financial-chart-describe-kind 'line) :template-defined)
              template-results))
      (should (equal (nreverse template-results) '(t nil))))))

;; --- pure helpers ---------------------------------------------------------------

(ert-deftest financial-chart-plot-test-series-values-accepts-every-shape ()
  (should (equal (financial-chart-series-values '(1 2 3)) '(1 2 3)))
  (should (equal (financial-chart-series-values '((a 1) (b 2))) '(1 2)))
  (should (equal (financial-chart-series-values '((a . 1) (b . 2))) '(1 2)))
  (should (equal (financial-chart-series-values [4 5]) '(4 5)))
  (should (equal (financial-chart-series-values '((a 1) (b nil) (c 3))) '(1 3)))
  (should (equal (financial-chart-series-xs '((a 1) (b nil) (c 3))) '(a c))))

(ert-deftest financial-chart-plot-test-fmt ()
  (should (equal (financial-chart-fmt 89.3333) "89.3"))
  (should (equal (financial-chart-fmt 89.0) "89"))
  (should (equal (financial-chart-fmt 0.25) "0.2")))

(ert-deftest financial-chart-plot-test-breakevens ()
  (should (equal (financial-chart-payoff-breakevens financial-chart-plot-test--payoff) '(102.5)))
  (should (equal (financial-chart-payoff-breakevens financial-chart-plot-test--straddle) '(95 105)))
  (should (equal (financial-chart-payoff-breakevens '((1 -5) (2 5))) '(1.5)))
  (should (null (financial-chart-payoff-breakevens '((1 1) (2 2))))))

(ert-deftest financial-chart-plot-test-ohlc-closes ()
  (should (equal (financial-chart-ohlc-closes '((:open 1 :high 2 :low 0 :close 1.5 :time 10)))
                 '((10 1.5)))))

;; --- every kind through eas ----------------------------------------------------

(ert-deftest financial-chart-plot-test-every-kind-is-an-eas-template ()
  (dolist (entry financial-chart-kinds)
    (let* ((kind (car entry))
           (data (financial-chart-plot-test--example kind))
           (text (financial-chart-plot kind data :backend 'text :width 50 :height 10))
           (svg (financial-chart-plot kind data :backend 'svg)))
      (should (eas-template-get (plist-get (cdr entry) :template)))
      (should (equal text (financial-chart-eas-render kind data 'text :width 50 :height 10)))
      ;; eas text keeps the datum behind each cell
      (should (text-property-not-all 0 (length text) 'eas-datum nil text))
      (should (string-prefix-p "<svg" svg))
      (should (string-match-p (format "<desc>financial-chart %s: " kind) svg)))))

(ert-deftest financial-chart-plot-test-render-dispatches-by-backend ()
  (should-not (string-prefix-p "<svg" (financial-chart-plot 'area '(1 2 3) :backend 'text)))
  (should (string-match-p "width=\"320\""
                          (financial-chart-plot 'area '(1 2 3) :backend 'svg :pixel-width 320)))
  (should-error (financial-chart-plot 'pie '(1 2)) :type 'financial-chart-unknown-kind))

(ert-deftest financial-chart-plot-test-svg-capabilities-and-empty-data ()
  (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
            ((symbol-function 'image-type-available-p) (lambda (type) (eq type 'svg))))
    (should (equal (financial-chart--backend-decision nil)
                   '(svg . "auto: this frame displays SVG images"))))
  (should-not (financial-chart-plot 'area nil :backend 'text))
  (should-not (financial-chart-plot 'area [] :backend 'text))
  (should (equal "" (financial-chart-plot 'sparkline nil :backend 'text)))
  (should (equal "not an svg"
                 (financial-chart--svg-provenance "not an svg" 'area '(1 2) nil))))

(ert-deftest financial-chart-plot-test-fit-props-and-empty-visible-window ()
  (with-temp-buffer
    (let ((window-width 90))
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'fake-window))
                ((symbol-function 'window-body-width)
                 (lambda (_window &optional pixelwise) (if pixelwise (* window-width 10) window-width)))
                ((symbol-function 'window-body-height) (lambda (&rest _) 20)))
        (let ((props (financial-chart-plot--fit-props '(:width 33))))
          (should (= 33 (plist-get props :width)))
          (should (= 14 (plist-get props :height)))
          (should (= 900 (plist-get props :pixel-width))))
        (let* ((financial-chart-plot-width 47)
               (props (financial-chart-plot--fit-props nil)))
          (should (= 47 (plist-get props :width)))
          (should (= 14 (plist-get props :height)))
          (should (= 900 (plist-get props :pixel-width)))
          (should (= 777 (plist-get (financial-chart-plot--fit-props '(:pixel-width 777))
                                    :pixel-width))))
        (setq window-width 120)
        (let ((props (financial-chart-plot--fit-props nil)))
          (should (= 110 (plist-get props :width)))
          (should (= 14 (plist-get props :height)))
          (should (= 1200 (plist-get props :pixel-width))))))
    (should (equal '(0 . 0) (financial-chart-plot--visible-window 0)))))

(ert-deftest financial-chart-plot-test-index-at-point-maps-visible-row-and-empty-point ()
  (with-temp-buffer
    (insert "a b")
    (setq financial-chart-plot--spec '(area ((0 10) (1 20) (2 30)) nil)
          financial-chart-plot--base-index 7)
    (put-text-property 1 2 'eas-datum 0)
    (put-text-property 3 4 'eas-datum 2)
    (goto-char 1)
    (should (= (financial-chart-plot--index-at-point) 7))
    (goto-char 3)
    (should (= (financial-chart-plot--index-at-point) 9))
    (goto-char 2)
    (should-not (financial-chart-plot--index-at-point))
    (goto-char (point-max))
    (should-not (financial-chart-plot--index-at-point))))

(ert-deftest financial-chart-plot-test-index-at-point-tracks-replaced-series-data ()
  (with-temp-buffer
    (insert "x")
    (put-text-property 1 2 'eas-datum 0)
    (goto-char (point-min))
    (setq financial-chart-plot--base-index 4)
    (setq financial-chart-plot--spec '(area ((0 10)) nil))
    (should (= (financial-chart-plot--index-at-point) 4))
    (setq financial-chart-plot--spec '(area ((0 10) (1 20) (2 30)) nil)
          financial-chart-plot--base-index 9)
    (should (= (financial-chart-plot--index-at-point) 9))
    (setq financial-chart-plot--spec '(line ((0 10) (1 20)) nil)
          financial-chart-plot--base-index 12)
    (should (= (financial-chart-plot--index-at-point) 12))
    (goto-char (point-max))
    (should-not (financial-chart-plot--index-at-point))
    (put-text-property 1 2 'eas-datum 'invalid)
    (goto-char (point-min))
    (should-not (financial-chart-plot--index-at-point))))

(ert-deftest financial-chart-plot-test-render-returns-the-accessible-point-min ()
  (with-temp-buffer
    (insert "outside")
    (narrow-to-region 3 6)
    (setq financial-chart-plot--spec '(area (1 2 3) (:backend text :title "x")))
    (should (= (financial-chart-plot--render) 1))
    (widen)
    (should-not (string-prefix-p "outside" (buffer-string)))
    (should (string-match-p "1" (buffer-string)))))

(ert-deftest financial-chart-plot-test-inspection-clears-and-svg-image-inserts ()
  (with-temp-buffer
    (financial-chart-plot-mode)
    (setq financial-chart-plot--last-inspected-point "previous tip")
    (financial-chart-plot--inspect-point)
    (should-not financial-chart-plot--last-inspected-point))
  (let (inserted)
    (with-temp-buffer
      (cl-letf (((symbol-function 'image-type-available-p) (lambda (type) (eq type 'svg)))
                ((symbol-function 'create-image)
                 (lambda (data type &rest _) (list :data data :type type)))
                ((symbol-function 'insert-image)
                 (lambda (image &optional alt)
                   (setq inserted image)
                   (insert (or alt "")))))
        (financial-chart-plot-insert 'area '(1 2 3) :backend 'svg)
        (should (equal "[chart]" (buffer-string)))
        (should (eq (plist-get inserted :type) 'svg))))))

(ert-deftest financial-chart-plot-test-inspection-handles-new-repeated-and-cleared-tips ()
  (with-temp-buffer
    (insert "chart")
    (put-text-property (point-min) (point-max) 'help-echo "first point")
    (goto-char (point-min))
    (setq financial-chart-plot--last-inspected-point nil)
    (financial-chart-plot--inspect-point)
    (should (equal financial-chart-plot--last-inspected-point "first point"))
    (financial-chart-plot--inspect-point)
    (should (equal financial-chart-plot--last-inspected-point "first point"))
    (remove-text-properties (point-min) (point-max) '(help-echo nil))
    (financial-chart-plot--inspect-point)
    (should-not financial-chart-plot--last-inspected-point)))

(ert-deftest financial-chart-plot-test-view-falls-back-to-text-without-svg-support ()
  (cl-letf (((symbol-function 'image-type-available-p) (lambda (_) nil)))
    (let ((buffer (financial-chart-plot-view
                   'area '(1 2 3) :backend 'svg :buffer "*financial-chart-no-svg-view*")))
      (unwind-protect
          (with-current-buffer buffer
            (should (string-prefix-p "(this Emacs cannot display SVG" (buffer-string))))
        (kill-buffer buffer)))))

(ert-deftest financial-chart-plot-test-view-presents-svg-in-batch ()
  (let ((noninteractive nil)
        shown image)
    (cl-letf (((symbol-function 'image-type-available-p) (lambda (type) (eq type 'svg)))
              ((symbol-function 'create-image)
               (lambda (data type &rest _) (list :data data :type type)))
              ((symbol-function 'insert-image)
               (lambda (object &optional alt)
                 (setq image object)
                 (insert (or alt ""))))
              ((symbol-function 'pop-to-buffer)
               (lambda (buffer &rest _) (setq shown buffer))))
      (let ((buffer (financial-chart-plot-view
                     'area '(1 2 3) :backend 'svg :buffer "*financial-chart-svg-view*")))
        (unwind-protect
            (progn
              (should (eq shown buffer))
              (should (eq (plist-get image :type) 'svg))
              (with-current-buffer buffer (should (string-match-p "\\[chart\\]" (buffer-string)))))
          (kill-buffer buffer))))))

(ert-deftest financial-chart-plot-test-interactive-view-ignores-pop-result ()
  (let ((noninteractive nil)
        (results '(first-result second-result))
        first second)
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (&rest _) (pop results))))
      (setq first (financial-chart-plot-view
                   'area '(1 2) :backend 'text :buffer "*financial-chart-pop-first*")
            second (financial-chart-plot-view
                    'line '(2 3) :backend 'text :buffer "*financial-chart-pop-second*")))
    (unwind-protect
        (progn
          (should (buffer-live-p first))
          (should (buffer-live-p second))
          (should-not (eq first second)))
      (when (buffer-live-p first) (kill-buffer first))
      (when (buffer-live-p second) (kill-buffer second)))))

(ert-deftest financial-chart-plot-test-empty-view-and-non-series-controls ()
  (let ((buffer (financial-chart-plot-view
                 'area nil :backend 'text :buffer "*financial-chart-empty-view*")))
    (unwind-protect
        (with-current-buffer buffer
          (should (string-match-p (regexp-quote financial-chart-empty-text) (buffer-string))))
      (kill-buffer buffer)))
  (let ((buffer (financial-chart-plot-view
                 'sparkline nil :backend 'text :buffer "*financial-chart-empty-sparkline*")))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (substring-no-properties (buffer-string))
                         financial-chart-empty-text)))
      (kill-buffer buffer)))
  (with-temp-buffer
    (setq financial-chart-plot--spec '(payoff ((90 1) (100 -1)) nil))
    (financial-chart-plot-zoom-in)
    (should-not financial-chart-plot--zoom-window)
    (financial-chart-plot-zoom-reset)
    (should-not financial-chart-plot--zoom-window)
    (financial-chart-plot-toggle-refresh)
    (should-not financial-chart-plot--refresh-enabled)))

(ert-deftest financial-chart-plot-test-svg-is-well-formed ()
  (when (fboundp 'libxml-parse-xml-region)
    (dolist (kind '(area payoff bars ohlc))
      (with-temp-buffer
        (insert (financial-chart-plot kind (financial-chart-plot-test--example kind) :backend 'svg
                                      :title "a <b> & c"))
        (should (eq 'svg (car (libxml-parse-xml-region (point-min) (point-max)))))))))

(ert-deftest financial-chart-plot-test-props-become-slots ()
  (let ((bindings (financial-chart-eas-bindings 'area '((1700000000000 1) (1700086400000 2))
                                                '(:unit "$" :scale log :title "t"))))
    (should (equal (plist-get bindings :x_type) "temporal"))
    (should (equal (plist-get bindings :y_title) "$"))
    (should (equal (plist-get bindings :scale) "log"))
    (should (equal (plist-get bindings :title) "t")))
  (should (equal (plist-get (financial-chart-eas-bindings 'area '(1 2)
                                                     '(:title "title" :description "detail"))
                            :description)
                 "detail"))
  (should (equal "symbol-value" (financial-chart-eas--json-value 'symbol-value)))
  (should (eq :keyword (financial-chart-eas--json-value :keyword)))
  (should (eq t (financial-chart-eas--json-value t)))
  (should (equal (plist-get (financial-chart-eas-bindings 'multi '(("A" . (1 2))) '(:normalize 100))
                            :normalize)
                 100))
  (should (string-match-p "font-family=\"Hack\""
                          (financial-chart-plot 'area '(1 2 3) :backend 'svg :font "Hack"))))

(ert-deftest financial-chart-plot-test-log-scale-needs-positive-values ()
  (should (stringp (financial-chart-plot 'line '(1 10 100) :backend 'text :scale 'log)))
  (let ((err (should-error (financial-chart-plot 'area '(1 0 3) :backend 'text :scale 'log)
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "nonpositive_log"))
    (should (= (plist-get (cddr err) :index) 1)))
  (should-error (financial-chart-validate 'area '(1 2) :scale 'cubic)
                :type 'financial-chart-invalid-data))

(ert-deftest financial-chart-plot-test-sparkline ()
  (let ((spark (financial-chart-sparkline '(1 5 3 8 2 9) :width 12)))
    (should (stringp spark))
    (should (<= (apply #'max (mapcar #'string-width (split-string spark "\n"))) 12)))
  (should (equal (financial-chart-sparkline nil) "")))

;; --- candlestick entry points ---------------------------------------------------

(ert-deftest financial-chart-plot-test-candlestick-entry-points-are-the-ohlc-kind ()
  (let ((bars (financial-chart-plot-test--example 'ohlc))
        (file (make-temp-file "financial-chart-test" nil ".svg")))
    (unwind-protect
        (progn
          (should (equal (financial-chart-render bars 12 60)
                         (financial-chart-plot 'ohlc bars :backend 'text :height 12 :width 60)))
          (should (equal (financial-chart-render-svg bars "TSM")
                         (financial-chart-plot 'ohlc bars :backend 'svg :title "TSM")))
          (should (string-match-p "font-family=\"Hack\""
                                  (financial-chart-render-svg bars "TSM" "Hack")))
          (should (equal (financial-chart-export-svg bars file "TSM") file))
          (should (string-match-p "<title>TSM</title>"
                                  (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (delete-file file))
    (let ((buf (financial-chart-view bars "TSM" 12)))
      (unwind-protect
          (with-current-buffer buf
            (should (eq (car financial-chart-plot--spec) 'ohlc))
            (should (string-prefix-p "TSM\n\n" (buffer-string))))
        (kill-buffer buf)))))

(ert-deftest financial-chart-plot-test-view-defaults-and-doctor-error-row ()
  (let* ((bars (financial-chart-plot-test--example 'ohlc))
         (buffer (financial-chart-view bars)))
    (unwind-protect
        (with-current-buffer buffer
          (should (eq (car financial-chart-plot--spec) 'ohlc))
          (should (null (plist-get (nth 2 financial-chart-plot--spec) :title))))
      (kill-buffer buffer)))
  (let* ((financial-chart-kinds '((unknown :shape series :template "missing" :doc "broken")))
         (rows (financial-chart-plot-doctor-checks))
         (render-row (car rows)))
    (should (eq (plist-get render-row :status) 'fail))
    (should (stringp (plist-get render-row :detail)))
    (should (stringp (plist-get render-row :remediation)))
    (let* ((financial-chart-kinds
            '((unknown :shape series :template "missing-a" :doc "broken-a")
              (other-unknown :shape series :template "missing-b" :doc "broken-b")))
           (errors (mapcar (lambda (row) (plist-get row :detail))
                           (financial-chart-plot-doctor-checks))))
      (should (= (length errors) 3))
      (should-not (equal (car errors) (cadr errors))))))

(ert-deftest financial-chart-plot-test-export-png-uses-the-converter ()
  (let* ((bars (financial-chart-plot-test--example 'ohlc))
         (png (make-temp-file "financial-chart-test" nil ".png"))
         seen
         (financial-chart-png-converter
          (lambda (svg-file png-file)
            (setq seen (with-temp-buffer (insert-file-contents svg-file) (buffer-string)))
            (with-temp-file png-file (insert "png")))))
    (unwind-protect
        (progn
          (should (equal (financial-chart-export-png bars png "TSM") png))
          (should (string-match-p "<title>TSM</title>" seen)))
      (delete-file png))))

;; --- insert and the plot buffer ---------------------------------------------------

(ert-deftest financial-chart-plot-test-insert-auto-is-text-without-images ()
  (unless (display-images-p)
    (with-temp-buffer
      (financial-chart-plot-insert 'area '(1 2 3) :width 20 :height 6)
      (should (text-property-not-all (point-min) (point-max) 'eas-datum nil)))
    (with-temp-buffer
      (financial-chart-plot-insert 'area nil)
      (should (equal (buffer-string) "no data")))))

(ert-deftest financial-chart-plot-test-insert-svg-falls-back-without-svg-support ()
  "An Emacs built without SVG images gets the text chart plus a note."
  (cl-letf (((symbol-function 'image-type-available-p) (lambda (_) nil)))
    (with-temp-buffer
      (financial-chart-plot-insert 'area '(1 2 3) :backend 'svg :width 20 :height 6)
      (should (string-prefix-p "(this Emacs cannot display SVG" (buffer-string)))
      (should (text-property-not-all (point-min) (point-max) 'eas-datum nil)))))

(ert-deftest financial-chart-plot-test-view-and-toggle ()
  (let ((buf (financial-chart-plot-view 'payoff financial-chart-plot-test--straddle
                                        :title "straddle" :buffer "*financial-chart-test*"
                                        :width 40 :height 8 :backend 'text)))
    (unwind-protect
        (with-current-buffer buf
          (should (derived-mode-p 'financial-chart-plot-mode))
          (should (string-prefix-p "straddle\n\n" (buffer-string)))
          (let ((pos (text-property-not-all (point-min) (point-max) 'help-echo nil)))
            (goto-char pos)
            (financial-chart-plot--inspect-point)
            (should (equal financial-chart-plot--last-inspected-point
                           (get-text-property pos 'help-echo))))
          (financial-chart-plot-toggle-backend)
          (should (eq (plist-get (nth 2 financial-chart-plot--spec) :backend) 'svg))
          (financial-chart-plot-toggle-backend)
          (should (eq (plist-get (nth 2 financial-chart-plot--spec) :backend) 'text)))
      (kill-buffer buf))))

(ert-deftest financial-chart-plot-test-zoom-slices-series-and-resets ()
  (let* ((series (cl-loop for i from 0 below 20 collect (list i i)))
         (buffer (financial-chart-plot-view 'area series :backend 'text :width 40 :height 8
                                            :buffer "*financial-chart-zoom*")))
    (unwind-protect
        (with-current-buffer buffer
          (financial-chart-plot-zoom-in)
          (should (= (cdr financial-chart-plot--zoom-window) (length series)))
          (financial-chart-plot-zoom-reset)
          (should-not financial-chart-plot--zoom-window)
          ;; zoom anchors on the datum at point
          (goto-char (point-min))
          (let (anchor)
            (while (and (not anchor) (< (point) (point-max)))
              (let ((row (get-text-property (point) 'eas-datum)))
                (if (and (integerp row) (<= 5 row 9)) (setq anchor row) (forward-char 1))))
            (should anchor)
            (should (= (financial-chart-plot--index-at-point) anchor))
            (financial-chart-plot-zoom-in)
            (let ((window financial-chart-plot--zoom-window))
              (should (< (- (cdr window) (car window)) (length series)))
              (should (<= (car window) anchor (1- (cdr window))))
              (should (= (length (nth 1 financial-chart-plot--spec)) (length series)))
              (financial-chart-plot-zoom-out)
              (should (> (- (cdr financial-chart-plot--zoom-window)
                            (car financial-chart-plot--zoom-window))
                         (- (cdr window) (car window))))))
          (financial-chart-plot-zoom-reset)
          (should (equal (car (financial-chart-plot--visible-data 'area series)) series)))
      (kill-buffer buffer))))

(ert-deftest financial-chart-plot-test-zoom-math-scales-with-series-size ()
  (dolist (length '(3 9 24))
    (let ((buffer (financial-chart-plot-view
                   'area (cl-loop for i below length collect (list i i))
                   :backend 'text :width 30 :height 6
                   :buffer (format "*financial-chart-zoom-size-%d*" length))))
      (unwind-protect
          (with-current-buffer buffer
            (financial-chart-plot-zoom-in)
            (should (< (- (cdr financial-chart-plot--zoom-window)
                          (car financial-chart-plot--zoom-window))
                       length))
            (financial-chart-plot-zoom-out)
            (should (= (- (cdr financial-chart-plot--zoom-window)
                          (car financial-chart-plot--zoom-window))
                       length)))
        (kill-buffer buffer)))))

(ert-deftest financial-chart-plot-test-refresh-is-direct-and-timer-is-gated ()
  (let ((calls 0)
        (fresh '((0 10) (1 20) (2 30)))
        buffer timer)
    (setq buffer
          (financial-chart-plot-view
           'area '((0 1) (1 2))
           :backend 'text :width 30 :height 6
           :buffer "*financial-chart-refresh*"
           :refresh-fn (lambda () (setq calls (1+ calls)) fresh)
           :refresh-interval 3600))
    (unwind-protect
        (with-current-buffer buffer
          (setq timer financial-chart-plot--refresh-timer)
          (should (timerp timer))
          (should (= calls 0))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil)))
            (financial-chart-plot--timer-refresh buffer))
          (should (= calls 0))
          (setq financial-chart-plot--refresh-enabled t)
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'visible-window))
                    ((symbol-function 'window-body-width) (lambda (&rest _) 80))
                    ((symbol-function 'window-body-height) (lambda (&rest _) 24)))
            (financial-chart-plot--timer-refresh buffer))
          (should (= calls 1))
          (should (equal (nth 1 financial-chart-plot--spec) fresh))
          (should (equal (financial-chart-plot-refresh-data) fresh))
          (should (= calls 2))
          (should (equal (nth 1 financial-chart-plot--spec) fresh))
          (financial-chart-plot-toggle-refresh)
          (should-not financial-chart-plot--refresh-enabled)
          (financial-chart-plot-toggle-refresh)
          (should financial-chart-plot--refresh-enabled)
          (setq timer financial-chart-plot--refresh-timer))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (should-not (memq timer timer-list))))

(ert-deftest financial-chart-plot-test-refresh-data-returns-each-new-snapshot ()
  (let ((snapshots '(((0 10) (1 20)) ((0 15) (1 25) (2 35))))
        buffer)
    (setq buffer (financial-chart-plot-view
                  'area '((0 1)) :backend 'text :width 30 :height 6
                  :buffer "*financial-chart-refresh-snapshots*"
                  :refresh-interval 3600
                  :refresh-fn (lambda () (pop snapshots))))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (financial-chart-plot-refresh-data) '((0 10) (1 20))))
          (should (equal (nth 1 financial-chart-plot--spec) '((0 10) (1 20))))
          (should (equal (financial-chart-plot-refresh-data) '((0 15) (1 25) (2 35))))
          (should (equal (nth 1 financial-chart-plot--spec) '((0 15) (1 25) (2 35)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest financial-chart-plot-test-refresh-data-without-function-is-nil ()
  (with-temp-buffer
    (setq financial-chart-plot--spec '(area ((0 1)) nil))
    (should-not (financial-chart-plot-refresh-data))
    (setq financial-chart-plot--spec
          (list 'line '((0 1)) (list :refresh-fn (lambda () '((0 10))))))
    (should (equal (financial-chart-plot-refresh-data) '((0 10))))))

(ert-deftest financial-chart-plot-test-timer-refresh-returns-current-snapshot ()
  (let ((snapshots '(((0 10)) ((0 10) (1 20))))
        buffer first second)
    (setq buffer (financial-chart-plot-view
                  'area '((0 1)) :backend 'text :width 30 :height 6
                  :buffer "*financial-chart-timer-snapshots*"
                  :refresh-interval 3600 :refresh-fn (lambda () (pop snapshots))))
    (unwind-protect
        (with-current-buffer buffer
          (setq financial-chart-plot--refresh-enabled nil)
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'visible-window)))
            (should-not (financial-chart-plot--timer-refresh buffer)))
          (setq financial-chart-plot--refresh-enabled t)
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'visible-window))
                    ((symbol-function 'window-body-width) (lambda (&rest _) 80))
                    ((symbol-function 'window-body-height) (lambda (&rest _) 24)))
            (setq first (financial-chart-plot--timer-refresh buffer)
                  second (financial-chart-plot--timer-refresh buffer)))
          (should (equal first '((0 10))))
          (should (equal second '((0 10) (1 20))))
          (should-not (equal first second)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest financial-chart-plot-test-dead-refresh-buffer-is-ignored-and-check-status-varies ()
  (let ((calls 0)
        (buffer (generate-new-buffer " *financial-chart-dead-refresh*")))
    (kill-buffer buffer)
    (financial-chart-plot--timer-refresh buffer)
    (should (= calls 0)))
  (should (equal (plist-get (financial-chart--check 'probe t "ready") :remediation) nil))
  (should (equal (plist-get (financial-chart--check 'probe nil "broken" "retry") :remediation)
                 "retry")))

(ert-deftest financial-chart-plot-test-refresh-options-are-paired ()
  (should-error (financial-chart-plot-view 'area '(1 2) :refresh-interval 10)
                :type 'financial-chart-error)
  (should-error (financial-chart-plot-view 'area '(1 2) :refresh-fn #'identity)
                :type 'financial-chart-error))

(ert-deftest financial-chart-plot-test-toggle-refresh-rejects-each-invalid-combination ()
  (with-temp-buffer
    (setq financial-chart-plot--spec '(area (1 2) (:refresh-fn not-a-function
                                                      :refresh-interval 10)))
    (should (equal (financial-chart-plot-toggle-refresh)
                   "No live refresh function and positive interval configured"))
    (should-not financial-chart-plot--refresh-enabled)
    (setq financial-chart-plot--spec '(area (1 2) (:refresh-fn ignore
                                                      :refresh-interval 0)))
    (should (equal (financial-chart-plot-toggle-refresh)
                   "No live refresh function and positive interval configured"))
    (should-not financial-chart-plot--refresh-enabled)
    (setq financial-chart-plot--spec '(area (1 2) (:refresh-fn ignore
                                                      :refresh-interval "ten")))
    (should (equal (financial-chart-plot-toggle-refresh)
                   "No live refresh function and positive interval configured"))))

(ert-deftest financial-chart-plot-test-demo-renders-every-kind ()
  (let ((noninteractive nil) shown
        (buf nil))
    (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq shown buffer))))
      (setq buf (financial-chart-demo)))
    (unwind-protect
        (progn
          (should (eq shown buf))
          (with-current-buffer buf
            (dolist (k '("area" "line" "payoff" "bars" "sparkline"))
              (should (string-match-p k (buffer-string))))))
      (kill-buffer buf))))

(ert-deftest financial-chart-plot-test-doctor-checks-pass ()
  (dolist (c (financial-chart-plot-doctor-checks))
    (should (stringp (plist-get c :name)))
    (should (memq (plist-get c :status) '(pass skip)))))

(ert-deftest financial-chart-plot-test-png-converter-command-and-cleanup-paths ()
  (let ((financial-chart-png-converter nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (and (member name '("rsvg-convert" "convert")) name)))
              ((symbol-function 'financial-chart-export-svg)
               (lambda (_bars file &rest _) (with-temp-file file (insert "<svg/>")) file)))
      (should (eq (financial-chart--resolve-png-converter) 'rsvg-convert))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name) (and (equal name "convert") "convert"))))
        (should (eq (financial-chart--resolve-png-converter) 'convert)))
      (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
        (let ((err (should-error (financial-chart--resolve-png-converter)
                                 :type 'financial-chart-error)))
          (should (equal (plist-get (cddr err) :code) "no_png_converter"))))
      (let (invocations)
        (cl-letf (((symbol-function 'call-process)
                   (lambda (program _in _out _display &rest args)
                     (push (cons program args) invocations)
                     0)))
          (should-not (financial-chart--run-png-converter
                       'rsvg-convert "chart.svg" "chart.png" 400 200))
          (should-not (financial-chart--run-png-converter
                       'rsvg-convert "chart.svg" "chart.png" nil nil))
          (should-not (financial-chart--run-png-converter
                       'convert "chart.svg" "chart.png" 400 200))
          (should-not (financial-chart--run-png-converter
                       'magick "chart.svg" "chart.png" nil nil))
          (let ((financial-chart-png-converter 'convert)
                (output (make-temp-file "financial-chart-test" nil ".png")))
            (unwind-protect
                (should (equal (financial-chart-export-png nil output) output))
              (delete-file output)))
          (setq invocations (nreverse invocations))
          (should (equal (seq-take invocations 4)
                         '(("rsvg-convert" "-o" "chart.png" "-w" "400" "-h" "200" "chart.svg")
                           ("rsvg-convert" "-o" "chart.png" "chart.svg")
                           ("convert" "chart.svg" "chart.png")
                           ("magick" "chart.svg" "chart.png"))))
          (should (= (length invocations) 5))
          (should (equal (caar (last invocations)) "convert"))
          (should (string-suffix-p ".svg" (car (cdar (last invocations)))))))
      (let ((financial-chart-png-converter 'magick)
            (svg-file nil))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_program _in _out _display &rest args)
                     (setq svg-file (car (last args)))
                     9)))
          (let ((err (should-error (financial-chart-export-png nil "chart.png")
                                   :type 'financial-chart-error)))
            (should (equal (plist-get (cddr err) :code) "png_converter_failed"))
            (should-not (file-exists-p svg-file))))))))

(ert-deftest financial-chart-plot-test-png-error-status-is-reported ()
  (dolist (status '(3 9))
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) status)))
      (let ((err (should-error (financial-chart--run-png-converter
                                'convert "chart.svg" "chart.png" nil nil)
                               :type 'financial-chart-error)))
        (should (string-match-p (number-to-string status) (error-message-string err)))))))

(ert-deftest financial-chart-plot-test-png-rsvg-arguments-vary-by-request ()
  (let (calls)
    (cl-letf (((symbol-function 'call-process)
               (lambda (program _in _out _display &rest args)
                 (push (cons program args) calls)
                 0)))
      (should-not (financial-chart--run-png-converter
                   'rsvg-convert "small.svg" "small.png" 320 180))
      (should-not (financial-chart--run-png-converter
                   'rsvg-convert "wide.svg" "wide.png" 960 540))
      (should (equal (nreverse calls)
                     '(("rsvg-convert" "-o" "small.png" "-w" "320" "-h" "180" "small.svg")
                       ("rsvg-convert" "-o" "wide.png" "-w" "960" "-h" "540" "wide.svg")))))))

(provide 'financial-chart-plot-test)
;;; financial-chart-plot-test.el ends here
