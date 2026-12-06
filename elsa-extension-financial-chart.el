;;; elsa-extension-financial-chart.el --- Elsa support for financial-chart -*- lexical-binding: t; -*-

;; Model `cl-check-type' as a runtime assertion.  The argument annotations
;; remain the static types; expanding every runtime check as a normal form
;; adds no useful information and can make dependency analysis impractical.

(require 'elsa-analyser)
(require 'elsa-types)
(require 'elsa-extension-financial-chart-types)

(put 'plist-get 'elsa-type
     (elsa-make-type (function ((or nil (list mixed)) symbol &rest mixed) mixed)))
(put 'plist-put 'elsa-type
     (elsa-make-type (function ((or nil (list mixed)) symbol mixed) (list mixed))))
(put 'plist-member 'elsa-type
     (elsa-make-type (function ((or nil (list mixed)) symbol) (or nil (list mixed)))))
(put 'alist-get 'elsa-type
     (elsa-make-type (function (mixed (list mixed) &rest mixed) mixed)))
(put 'proper-list-p 'elsa-type
     (elsa-make-type (function (mixed) bool)))
(put 'append 'elsa-type
     (elsa-make-type (function (&rest mixed) mixed)))
(put 'cl-evenp 'elsa-type
     (elsa-make-type (function (int) bool)))

;; `defface' is a macro in Emacs, but Elsa's analyzer resolves it through
;; the ordinary function table when it sees a face declaration in a file.
(put 'defface 'elsa-type
     (elsa-make-type (function (symbol mixed string &rest mixed) mixed)))

(defun financial-chart-elsa--cl-type (type)
  "Translate CL type TYPE to Elsa syntax for `cl-check-type'."
  (cond
   ((eq type 'null) 'nil)
   ((eq type 'integer) 'int)
   ((eq type 'list) '(list mixed))
   ((eq type 'cons) '(cons mixed mixed))
   ((eq type 'vector) '(vector mixed))
   ((eq type 'function) '(function (&rest mixed) mixed))
   ((eq type 'boolean) 'bool)
   ((eq (car-safe type) 'satisfies) 'mixed)
   ((consp type) (mapcar #'financial-chart-elsa--cl-type type))
   (t type)))

(defun elsa--analyse:cl-check-type (form scope _state)
  "Analyze `cl-check-type' FORM as a checked type assertion returning nil."
  (let* ((variable-form (elsa-nth 1 form))
         (type-form (elsa-nth 2 form))
         (variable-name (and (elsa-form-symbol-p variable-form)
                             (elsa-get-name variable-form)))
         ;; A CL type Elsa has no syntax for (`member', `eql', a
         ;; `cl-deftype') narrows nothing rather than aborting the file.
         (type (and type-form
                    (condition-case nil
                        (elsa--make-type
                         (financial-chart-elsa--cl-type
                          (elsa-form-to-lisp type-form)))
                      (error (elsa-type-mixed))))))
    (when (and variable-name type)
      (elsa-scope-narrow-var
       scope (elsa-variable :name variable-name :type type)))
    (oset form type (elsa-type-nil))))

(provide 'elsa-extension-financial-chart)
;;; elsa-extension-financial-chart.el ends here

(require 'elsa-extension-builtin)
(require 'elsa-functions)

(defun financial-chart-elsa--repair-predicate-types ()
  "Clear Elsa's shared boolean predicate refinement.
Elsa 20250717 makes `elsa-type-bool' a singleton while storing each
`(is TYPE)' refinement on that singleton.  The last loaded built-in thus
changes every predicate's return type.  The predicates all return bool;
clear only the shared refinement metadata so their return types stay bool."
  (let ((boolean-type (elsa-type-bool)))
    (when (slot-boundp boolean-type 'predicates)
      (slot-makeunbound boolean-type 'predicates)))
  ;; `1+' preserves integer input; Elsa's generic number signature causes
  ;; false int-to-number assignment errors for `cl-incf' loop counters.
  (put '1+ 'elsa-type
       (elsa-make-type
        (and (function (int) int)
             (function (float) float))))
  ;; Integer arithmetic stays integer, so a `cl-loop' counter (`for i
  ;; from 0', stepped by `+') keeps its int type.
  (dolist (op '(+ - *))
    (put op 'elsa-type
         (elsa-make-type
          (and (function (&rest int) int)
               (function (&rest number) number))))))

(defun financial-chart-elsa--after-require (original form scope state)
  "Call ORIGINAL require analyzer and repair Elsa predicate types."
  (prog1 (funcall original form scope state)
    (financial-chart-elsa--repair-predicate-types)))

(advice-add 'elsa--analyse:require :around
            #'financial-chart-elsa--after-require)
