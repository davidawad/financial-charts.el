;;; financial-chart-risk-contribution.el --- Portfolio risk contribution bars -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;;; Commentary:

;; Signed Euler risk contributions, grouped by position name, asset class
;; or risk factor and drawn with the diverging-bars template.

;;; Code:

(require 'cl-lib)
(require 'financial-chart-plot)
(require 'financial-chart-validate)
(require 'financial-chart-eas)
(require 'eas)

;; (financial-chart-risk-contribution--validate :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-risk-contribution--validate (data)
  "Signal unless DATA is a portfolio total and signed contribution rows."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (1value (unless (and (proper-list-p data) (cl-evenp (length data))
               (keywordp (car data)) (plist-member data :portfolio-vol)
               (plist-member data :contributions))
    (noreturn (financial-chart--invalid nil nil "not_a_risk_contribution"
                                        "expected (:portfolio-vol NUMBER :contributions ROWS)"))))
  (let ((total (plist-get data :portfolio-vol))
        (rows (plist-get data :contributions))
        (sum 0))
    (1value (unless (financial-chart--finite-p total)
      (noreturn (financial-chart--invalid nil "portfolio-vol" "not_a_number"
                                          ":portfolio-vol must be a finite number"))))
    (1value (unless (proper-list-p rows)
      (noreturn (financial-chart--invalid nil "contributions" "not_a_list"
                                          ":contributions must be a list of row plists"))))
    (1value (cl-loop for row in rows for i from 0
             do (1value (unless (and (proper-list-p row) (cl-evenp (length row))
                             (keywordp (car row)))
                  (noreturn (financial-chart--invalid i nil "not_a_plist"
                                                      "each contribution must be a plist with :name, :class, :factor and :contribution"))))
             do (dolist (field '(:name :class :factor))
                  (let ((value (plist-get row field)))
                    (1value (unless (and (plist-member row field)
                                 (or (stringp value) (symbolp value)))
                      (noreturn (financial-chart--invalid i (substring (symbol-name field) 1)
                                                          "invalid_label"
                                                          "%s must be a string or symbol label"
                                                          field))))))
             do (let ((value (plist-get row :contribution)))
                  (1value (unless (and (plist-member row :contribution)
                               (financial-chart--finite-p value))
                    (noreturn (financial-chart--invalid i "contribution" "not_a_number"
                                                        ":contribution must be a finite signed number"))))
                  (1value (setq sum (+ sum value))))))
    (1value (unless (<= (abs (- sum total)) (* 1e-8 (max 1 (abs total))))
      (noreturn (financial-chart--invalid nil "portfolio-vol" "contributions_do_not_sum"
                                          "signed contributions sum to %s, not portfolio volatility %s; correct the rows or total"
                                          sum total)))))
  t)

;; (financial-chart-risk-contribution--values :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-risk-contribution--values (data _props)
  "Every signed contribution in DATA, for explain and SVG provenance."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (mapcar (lambda (row) (plist-get row :contribution))
          (plist-get data :contributions)))

;; (financial-chart-risk-contribution--check :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol)) mixed))
(defun financial-chart-risk-contribution--check (_data props)
  "Check DATA's grouping property in PROPS."
  (cl-check-type props (or null list hash-table vector string symbol))
  (let ((by (or (plist-get props :by) 'name)))
    (1value (unless (memq by '(name class factor))
      (noreturn (financial-chart--invalid nil "by" "invalid_group"
                                          ":by must be name, class or factor, got %S" by))))))

;; (financial-chart-risk-contribution--bindings :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol)) mixed))
(defun financial-chart-risk-contribution--bindings (data props)
  "Aggregate DATA by PROPS' :by and lower it through the labeled adapter."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type props (or null list hash-table vector string symbol))
  (let* ((by (or (plist-get props :by) 'name))
         (field (intern (concat ":" (symbol-name by))))
         (groups (make-hash-table :test #'equal))
         labels)
    (dolist (row (plist-get data :contributions))
      (let* ((label (plist-get row field))
             (key (format "%s" label)))
        (when (eq (gethash key groups :absent) :absent) (push key labels))
        (puthash key (+ (gethash key groups 0) (plist-get row :contribution)) groups)))
    (list :data (eas-data-rows
                 (eas-data-from "labeled"
                                (mapcar (lambda (label)
                                          (cons label (gethash label groups)))
                                        (nreverse labels))))
          :x_title "portfolio volatility contribution")))

(setf (alist-get 'risk-contributions financial-chart-shapes)
      '(:doc "(:portfolio-vol NUMBER :contributions ((:name LABEL :class LABEL :factor LABEL :contribution SIGNED-NUMBER) ...)); the signed contributions sum to portfolio volatility."
        :example (:portfolio-vol 0.12
                  :contributions ((:name "AAPL" :class "equity" :factor "market" :contribution 0.08)
                                  (:name "TLT" :class "rates" :factor "duration" :contribution 0.06)
                                  (:name "GLD" :class "commodity" :factor "market" :contribution -0.02)))
        :validator financial-chart-risk-contribution--validate
        :values financial-chart-risk-contribution--values))

(financial-chart-register-kind
 'risk-contribution :shape 'risk-contributions :template "diverging-bars"
 :bindings #'financial-chart-risk-contribution--bindings
 :check #'financial-chart-risk-contribution--check
 :doc "Signed portfolio volatility contributions grouped by position name, asset class or risk factor.")

(provide 'financial-chart-risk-contribution)
;;; financial-chart-risk-contribution.el ends here
