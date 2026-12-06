;;; elsa-compat-errors.el --- elisp-elsa-compat.el fixture: real Elsa errors -*- lexical-binding: t -*-

;; The fixes must not hide real errors.  lint/elsa-compat-test expects
;; Elsa to report exactly the two below.

;;; Code:

(require 'cl-lib)

(defun elsa-compat-errors-string (n)
  "N, then a string: a number variable assigned a string."
  (let ((m (1+ n))) (setq m "s") m))

(defun elsa-compat-errors-parse (a b)
  "A tuple of A and B where a string is expected."
  (string-to-number (list a b)))

(provide 'elsa-compat-errors)
;;; elsa-compat-errors.el ends here
