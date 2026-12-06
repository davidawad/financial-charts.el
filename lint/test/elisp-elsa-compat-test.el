;;; elisp-elsa-compat-test.el --- Tests of lint/elisp-elsa-compat.el -*- lexical-binding: t -*-

;; Run by lint/elsa-compat-test, with Elsa on the load path:
;;   emacs -Q --batch -l elsa -l lint/elisp-elsa-compat.el \
;;     -l lint/test/elisp-elsa-compat-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'elsa)
(require 'elisp-elsa-compat)

(ert-deftest elisp-elsa-compat-key-arity ()
  "&key allows any number of arguments after the positional ones."
  (should (equal (elsa--arglist-to-arity '(x &key vol days)) '(1 . many)))
  (should (equal (elsa--arglist-to-arity '(&key a b)) '(0 . many)))
  (should (equal (elsa--arglist-to-arity '(x &optional y &key z)) '(1 . many)))
  (should (equal (elsa--arglist-to-arity '(x y &aux z)) '(2 . 2)))
  (should (equal (elsa--arglist-to-arity '(x &optional y)) '(1 . 2))))

(ert-deftest elisp-elsa-compat-intern-gensyms ()
  "Distinct uninterned symbols stay distinct once printed and read."
  (let* ((a (make-symbol "--cl-var--")) (b (make-symbol "--cl-var--"))
         (form (elisp-elsa-compat--intern-gensyms `(let* ((,a 1) (,b nil)) (list ,a ,b x))))
         (read-back (car (read-from-string (format "%S" form)))))
    (should (equal form read-back))
    (should-not (eq (car (nth 0 (nth 1 form))) (car (nth 1 (nth 1 form)))))
    (should (eq (car (nth 0 (nth 1 form))) (nth 1 (nth 2 form))))
    (should (eq (nth 3 (nth 2 form)) 'x))))

(ert-deftest elisp-elsa-compat-widen ()
  "The type a bound variable may be assigned."
  (let ((describe (lambda (sexp) (elsa-type-describe (elisp-elsa-compat--widen (elsa--make-type sexp))))))
    (should (equal (funcall describe 'nil) "mixed"))
    (should (equal (funcall describe '(const 0)) "number"))
    (should (equal (funcall describe 'float) "number"))
    ;; Elsa's bool is a singleton whose description other analyses change.
    (should (elsa-type-bool-p (elisp-elsa-compat--widen (elsa-type-t))))
    (should (equal (funcall describe 'string) "string"))
    (should (equal (funcall describe '(or number symbol string (cons mixed mixed) (vector mixed)
                                          hash-table marker buffer process frame window overlay
                                          char-table record (function (&rest mixed) mixed)))
                   "mixed"))
    (should-not (equal (funcall describe '(or number string)) "mixed"))))

(ert-deftest elisp-elsa-compat-sequences ()
  "`sequence' accepts nil, conses and tuples; lists accept conses of items."
  (let ((seq (elsa--make-type 'sequence)))
    (should (elsa-type-accept seq (elsa-type-nil)))
    (should (elsa-type-accept seq (elsa--make-type '(cons int nil))))
    (should (elsa-type-accept seq (elsa-type-tuple :types (list (elsa-type-int) (elsa-type-int)))))
    (should (elsa-type-accept (elsa--make-type '(cons int mixed))
                              (elsa-type-tuple :types (list (elsa-type-int) (elsa-type-int)))))
    (should (elsa-type-accept (elsa--make-type '(list int)) (elsa--make-type '(cons int (list int)))))
    (should-not (elsa-type-accept (elsa--make-type 'string) (elsa-type-nil)))
    (should-not (elsa-type-accept (elsa--make-type '(list string)) (elsa--make-type '(cons int nil))))))

(provide 'elisp-elsa-compat-test)
;;; elisp-elsa-compat-test.el ends here
