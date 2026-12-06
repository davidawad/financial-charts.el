;;; elsa-compat-clean.el --- elisp-elsa-compat.el fixture: no Elsa errors -*- lexical-binding: t -*-

;; Each form below was a false Elsa error before the fix named above it.
;; lint/elsa-compat-test expects Elsa to report none.

;;; Code:

(require 'cl-lib)

;; declare-function: not a call with free variables.
(declare-function elsa-compat-clean-ext "elsa-compat-clean-ext" (view &optional cols rows))

;; cl-loop's several --cl-var-- gensyms stay distinct.
(defun elsa-compat-clean-doubles (n)
  "Twice each integer below N."
  (cl-loop for i from 0 below n collect (* i 2)))

(defun elsa-compat-clean-index (keys)
  "A hash table from each of KEYS to its position."
  (cl-check-type keys list)
  (let ((index (make-hash-table :test #'equal)))
    (cl-loop for k in keys for i from 0 do (puthash k i index))
    index))

;; (funcall F ...) in a macro: no `elsa--form' arity; a local F named
;; like a function, or a computed head, is not checked as that function.
(defun elsa-compat-clean-map (tip rows)
  "TIP of each of ROWS."
  (cl-loop for row in rows collect (funcall tip row)))

(defun elsa-compat-clean-sums (xs)
  "Each of XS added to itself."
  (let ((point (lambda (a b) (+ a b))))
    (mapcar (lambda (x) (funcall point x x)) xs)))

(defun elsa-compat-clean-third (fns x)
  "The third of FNS applied to X."
  (funcall (nth 2 fns) x))

;; setq checks the binding's type, widened.
(defun elsa-compat-clean-three (a b c)
  "A list of C, B and A."
  (let ((verts nil)) (push a verts) (push b verts) (push c verts) verts))

(defun elsa-compat-clean-count (n)
  "N, counted up by a float step."
  (let ((i 0)) (while (< i n) (setq i (+ i 0.5))) i))

(defun elsa-compat-clean-path (o)
  "The car of O, any value."
  (cl-check-type o (or null number symbol string list cons vector hash-table marker
                       buffer process frame window overlay char-table record function))
  (let ((v o)) (setq v (car-safe v)) v))

(defun elsa-compat-clean-rest (xs)
  "XS but the first."
  (cl-loop for x in xs for first = t then nil unless first collect x))

;; Overloads stay open for a mixed argument.
(defun elsa-compat-clean-step (v)
  "V stepped by 0.16."
  (let* ((x (elsa-compat-clean-ext v)) (c 0.16)) (list (- x c) (1+ x))))

;; Assignments inside and/or survive: cl-loop's destructuring `on'.
(defun elsa-compat-clean-gaps (prices)
  "Differences between consecutive PRICES."
  (cl-loop for (a b) on prices while b collect (- b a)))

;; Tuples are lists and sequences; nil is a sequence.
(defun elsa-compat-clean-pair (a b)
  "The length and car of (A B)."
  (list (length (list a b)) (car (list a b))))

(defun elsa-compat-clean-grow (w n)
  "W, N + 1 times."
  (let ((out (list w))) (dotimes (_ n) (push w out)) (nreverse out)))

(defun elsa-compat-clean-vector (xs)
  "A vector of 1 (when XS) and of 1 and XS."
  (vconcat (when xs (list 1)) (cons 1 xs)))

(provide 'elsa-compat-clean)
;;; elsa-compat-clean.el ends here
