;;; financial-chart-video-test.el --- Tests for the video frame generator -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; This file is not part of GNU Emacs.

;;; Code:

(require 'ert)
(require 'financial-chart-video)

(defun financial-chart-video-test--feed (frames)
  "The snapshot and FRAMES delta batches of a fresh seeded feed."
  (let ((feed (financial-chart-video-feed-make 7)))
    (cons (financial-chart-video-feed-snapshot feed)
          (cl-loop repeat frames collect (financial-chart-video-feed-step feed)))))

(ert-deftest financial-chart-video-feed-is-deterministic ()
  (should (equal (financial-chart-video-test--feed 60) (financial-chart-video-test--feed 60))))

(ert-deftest financial-chart-video-feed-keeps-a-valid-book ()
  "Every batch applies cleanly, prices sit on the 0.01 tick and the book never crosses."
  (let* ((feed (financial-chart-video-test--feed 600))
         (book (financial-chart-book-make (car feed)))
         (ops (make-hash-table :test 'equal)))
    (dolist (batch (cdr feed))
      (seq-doseq (d batch)
        (puthash (plist-get d :op) t ops)
        (should (< (abs (- (* 100 (plist-get d :price)) (round (* 100 (plist-get d :price))))) 1e-6)))
      (financial-chart-book-apply book batch 0)
      (let ((s (financial-chart-book-summary book)))
        (should (< (plist-get s :best-bid) (plist-get s :best-ask)))
        (should (>= (plist-get s :bids) financial-chart-video-levels))
        (should (>= (plist-get s :asks) financial-chart-video-levels))))
    (should (gethash "insert" ops))
    (should (gethash "delete" ops))
    (should (gethash "update" ops))))

(ert-deftest financial-chart-video-text-svg-keeps-colors-and-escapes ()
  (let ((svg (financial-chart-video-text-svg
              (concat (propertize "a<b" 'face '(:foreground "#26a69a")) " &\n"
                      (propertize "x" 'face 'eas-title))
              :cols 10 :rows 2 :width 200 :height 60)))
    (should (string-prefix-p "<svg" svg))
    (should (string-match-p "width=\"200\" height=\"60\"" svg))
    (should (string-match-p "fill=\"#26a69a\"[^>]*>&lt;<" svg))
    (should (string-match-p "&amp;" svg))
    (should (string-match-p "font-weight=\"bold\"[^>]*>x<" svg))))

(ert-deftest financial-chart-video-book-frames-flash-and-render ()
  "Book frames are SVG strings; a pushed level flashes in the frame's rows."
  (let ((frames nil))
    (financial-chart-video-book-frames
     "ladder" 3 (lambda (i svg view)
                  (push (list i (string-prefix-p "<svg" svg)
                              (financial-chart-book-inspect view))
                        frames))
     :seed 7 :width 640 :height 360)
    (should (equal (mapcar #'car (reverse frames)) '(0 1 2)))
    (should (cl-every #'cadr frames))
    (should (= (plist-get (plist-get (nth 2 (car frames)) :stream) :frames) 3))))

(ert-deftest financial-chart-video-candle-frames-grow-the-last-bar ()
  (let (frames)
    (financial-chart-video-candle-frames
     4 (lambda (i out) (push (cons i out) frames))
     :backend 'text :width 80 :height 24 :frames-per-bar 2)
    (should (= (length frames) 4))
    (should (cl-every (lambda (f) (stringp (cdr f))) frames))
    (should-not (equal (cdr (nth 0 frames)) (cdr (nth 3 frames))))))

(ert-deftest financial-chart-video-feed-events-cover-book-changes ()
  (let ((seen (make-hash-table :test 'equal))
        (financial-chart-video-levels 2)
        (financial-chart-video--depth 2))
    (cl-labels ((feed (seed bid-count size)
                  (let ((bids (make-hash-table)) (asks (make-hash-table)))
                    (dotimes (i bid-count)
                      (puthash (- 9998 i) size bids))
                    (puthash 10002 size asks)
                    (financial-chart-video-feed--make :rng (list seed) :bids bids :asks asks))))
      (dotimes (seed 300)
        (let* ((feed (feed seed 3 100))
             (batch (financial-chart-video--event feed :bids)))
          (dolist (delta batch) (puthash (plist-get delta :op) t seen)))
        (let* ((feed (feed seed 5 100))
               (batch (financial-chart-video--event feed :bids)))
          (when (= (length batch) 2) (puthash "touch" t seen)))
        (when (null (financial-chart-video--event (feed seed 2 1) :bids))
          (puthash "no-op" t seen))))
    (should (gethash "update" seen))
    (should (gethash "insert" seen))
    (should (gethash "delete" seen))
    (should (gethash "touch" seen))
    (should (gethash "no-op" seen))))

(ert-deftest financial-chart-video-batch-writing-dispatches-every-clip ()
  (let ((financial-chart-video-fps 1)
        (financial-chart-video-seconds 1)
        (dir (make-temp-file "financial-chart-video" t)))
    (unwind-protect
        (progn
          (dolist (clip '("ladder" "depth-live" "book-pair" "book-text" "candles" "candles-text"))
            (let ((out (expand-file-name clip dir)))
              (financial-chart-video-write clip out)
              (should (file-exists-p
                       (if (equal clip "book-pair")
                           (expand-file-name "00000.svg" (expand-file-name "left" out))
                         (expand-file-name "00000.svg" out))))))
          (should-error (financial-chart-video-write "unknown" dir) :type 'error))
      (delete-directory dir t))))

(ert-deftest financial-chart-video-main-uses-cli-paths-and-default-clips ()
  (let (calls messages)
    (cl-letf (((symbol-function 'financial-chart-video-write)
               (lambda (clip dir) (push (cons clip dir) calls)))
              ((symbol-function 'message)
               (lambda (format-string &rest args) (push (apply #'format format-string args) messages))))
      (let ((command-line-args-left '("out" "ladder" "candles-text")))
        (financial-chart-video-main)
        (should (equal (reverse calls)
                       (list (cons "ladder" (expand-file-name "out/ladder"))
                             (cons "candles-text" (expand-file-name "out/candles-text")))))
        (should (null command-line-args-left))
        (should (= (length messages) 2)))
      (let ((command-line-args-left nil))
        (should-error (financial-chart-video-main) :type 'error))
      (let ((command-line-args-left '("out")))
        (financial-chart-video-main)
        (should (= (length calls) (+ 2 (length financial-chart-video-clips))))))))

(ert-deftest financial-chart-video-writer-and-face-fallbacks ()
  (let ((dir (make-temp-file "financial-chart-video-writer" t)))
    (unwind-protect
        (progn
          (funcall (financial-chart-video--writer dir) 7 "<svg/>")
          (should (equal (with-temp-buffer
                           (insert-file-contents (expand-file-name "00007.svg" dir))
                           (buffer-string))
                         "<svg/>"))
          (funcall (financial-chart-video--writer dir '(4 2 80 40)) 8 "abc\n")
          (should (string-prefix-p "<svg" (with-temp-buffer
                                            (insert-file-contents (expand-file-name "00008.svg" dir))
                                            (buffer-string)))))
      (delete-directory dir t)))
  (should (equal (financial-chart-video--face-attrs 'eas-axis)
                 (list (plist-get financial-chart-video-text-colors :axis) nil nil)))
  (should (equal (financial-chart-video--face-attrs 'some-face) '(nil nil nil)))
  (let ((attrs (financial-chart-video--face-attrs '(:background "black" :weight bold))))
    (should-not (nth 0 attrs))
    (should (equal (nth 1 attrs) "black"))
    (should (nth 2 attrs))))

(provide 'financial-chart-video-test)
;;; financial-chart-video-test.el ends here
