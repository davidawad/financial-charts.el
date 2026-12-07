;;; financial-chart-indicator-api.el --- Provider-neutral indicator series -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Technical indicators consume normalized bar/v1 data and produce
;; indicator-series/v1 values.  Providers and calculators share this
;; boundary; this file has no broker dependency.

;;; Code:

(require 'cl-lib)

(define-error 'financial-chart-invalid-indicator
  "financial-chart: invalid indicator series" 'financial-chart-error)

;; (financial-chart-indicator-registry :: mixed)
(defvar financial-chart-indicator-registry nil
  "Registered indicators as (NAME :fn FN :label LABEL ...).
Functions receive normalized bars followed by caller parameters.")

;; (financial-chart-register-indicator :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-register-indicator (name function &rest metadata)
  "Register indicator NAME implemented by FUNCTION with METADATA.
Metadata is a plist and may include :label, :unit, :panel, :scale,
:bounds, and :description.  FUNCTION receives BARS and user parameters.
Re-registering NAME replaces its earlier entry.  Return the entry."
  (cl-check-type name (or null string symbol))
  (cl-check-type function (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type metadata (or null list hash-table vector string symbol))
  (1value
   (unless (and (symbolp name) (functionp function) (zerop (% (length metadata) 2)))
     (signal 'financial-chart-invalid-indicator
             (list "register needs a symbol, function, and keyword plist" :name name))))
  (let ((entry (append (list name :fn function) metadata)))
    (setq financial-chart-indicator-registry
          (cons entry (assq-delete-all name financial-chart-indicator-registry)))
    entry))

;; (financial-chart-list-indicators :: (function () mixed))
(defun financial-chart-list-indicators ()
  "Return registered indicator metadata without implementation functions."
  (mapcar #'financial-chart--indicator-public-entry
          (reverse financial-chart-indicator-registry)))

;; (financial-chart--indicator-public-entry :: (function ((or nil (list mixed))) (or nil (list mixed))))
(defun financial-chart--indicator-public-entry (entry)
  "Return public metadata for registered indicator ENTRY."
  (cl-check-type entry (or null list))
  (let ((pairs (cdr entry)) metadata)
    (while pairs
      (let ((key (pop pairs))
            (value (pop pairs)))
        (if (eq key :fn)
            nil
          (setq metadata (append metadata (list key value))))))
    (append (list :name (car entry)) metadata)))

;; (financial-chart-normalize-indicator-series :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-normalize-indicator-series (series)
  "Validate and return an indicator-series/v1 SERIES plist.

Required fields are :name and :values.  :values is an oldest-first list
or vector of numbers and nil warm-up/missing values.  Optional
:timestamps is a same-length list/vector of epoch-millisecond numbers
or nils.  :unit, :panel, :scale, :bounds, :params and :source are
provider-neutral display/provenance metadata; unknown fields are kept.
This function performs shape validation only, not financial semantics."
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((name (plist-get series :name))
         (values (plist-get series :values))
         (timestamps (plist-get series :timestamps)))
    (1value
     (unless (and (listp series) (keywordp (car series))
                  (or (symbolp name) (stringp name))
                  (or (listp values) (vectorp values)))
      (1value (signal 'financial-chart-invalid-indicator
                      (list "series needs :name and a numeric :values list or vector"
                            :code "invalid_series" :index nil :field (if (or (symbolp name) (stringp name)) "values" "name")
                            :name name)))))
    (setq values (append values nil))
    (1value
     (when-let* ((bad (cl-position-if-not (lambda (value) (or (null value) (numberp value))) values)))
       (1value (signal 'financial-chart-invalid-indicator
                       (list (format "series %s value %d must be a number or nil, got %S" name bad (nth bad values))
                             :code "not_a_number" :index bad :field "values" :name name)))))
    (when timestamps
      (1value
       (unless (and (or (listp timestamps) (vectorp timestamps))
                    (= (length timestamps) (length values)))
         (1value (signal 'financial-chart-invalid-indicator
                         (list (format "series %s timestamps must be a list with one entry per value" name)
                               :code "indicator_length" :index nil :field "timestamps" :name name)))))
      (1value
       (when-let* ((bad (cl-position-if-not (lambda (time) (or (null time) (numberp time)))
                                            (append timestamps nil))))
         (1value (signal 'financial-chart-invalid-indicator
                         (list (format "series %s timestamp %d must be epoch milliseconds or nil" name bad)
                               :code "not_a_number" :index bad :field "timestamps" :name name))))))
    (let ((normalized (copy-sequence series)))
      (setq normalized (plist-put normalized :schema 'indicator-series/v1))
      (setq normalized (plist-put normalized :values values))
      (when timestamps
        (setq normalized (plist-put normalized :timestamps
                                    (append timestamps nil))))
      normalized)))

;; (financial-chart-indicator-series-data :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-indicator-series-data (series)
  "Convert normalized SERIES to generic chart data, preserving timestamps."
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((series (financial-chart-normalize-indicator-series series))
         (values (plist-get series :values))
         (timestamps (plist-get series :timestamps)))
    (if (and timestamps (cl-every #'numberp timestamps))
        (cl-mapcar #'list timestamps values)
      (cl-loop for value in values for index from 0
               collect (cons index value)))))

;; (financial-chart-indicator-chart-spec :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string)) mixed))
(defun financial-chart-indicator-chart-spec (series &optional title)
  "Return a renderable chart spec for normalized SERIES and TITLE.
SERIES may be one normalized result or a list of results from a
multi-output indicator.  Semantic :unit values remain metadata; only a
string unit is passed to the renderer as a literal display prefix."
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type title (or null string))
  (let* ((series-list (if (and (listp series) (keywordp (car series)))
                          (list (financial-chart-normalize-indicator-series series))
                        (mapcar #'financial-chart-normalize-indicator-series
                                series)))
         (multiple (cdr series-list))
         (data (if multiple
                 (mapcar (lambda (one)
                             (cons (or (plist-get one :label)
                                       (format "%s" (plist-get one :name)))
                                   (financial-chart-indicator-series-data one)))
                           series-list)
                 (financial-chart-indicator-series-data (car series-list))))
         (first (car series-list))
         (unit (plist-get first :unit))
         (colors (mapcar (lambda (one) (plist-get one :color)) series-list))
         (faces (mapcar (lambda (one) (plist-get one :face)) series-list)))
    (append (list :kind (if multiple 'multi 'line)
                  :data data
                  :title (or title (plist-get first :label)
                             (format "%s" (plist-get first :name))))
            (if multiple
                (append (when (cl-some #'stringp colors)
                          (list :series-colors colors))
                        (when (cl-some (lambda (face) (and face (symbolp face)))
                                       faces)
                          (list :series-faces faces)))
              (append (when (stringp (car colors)) (list :color (car colors)))
                      (when (and (car faces) (symbolp (car faces)))
                        (list :face (car faces)))))
            (when (stringp unit) (list :unit unit)))))

;; (financial-chart--indicator-output-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart--indicator-output-p (value)
  "Non-nil when VALUE is a named output descriptor from an indicator."
  (cl-check-type value (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (listp value) (keywordp (car value)) (plist-member value :values)))

;; (financial-chart--indicator-times :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart--indicator-times (bars)
  "Return timestamps from BARS when every bar has a usable :time."
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((times (mapcar (lambda (bar) (plist-get bar :time)) bars)))
    (and (cl-every #'numberp times) times)))

;; (financial-chart-indicator-evaluate :: (function ((or nil string symbol) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-indicator-evaluate (name bars &rest parameters)
  "Evaluate registered indicator NAME on normalized BARS.

PARAMETERS are passed unchanged to the registered implementation.
Return one normalized series plist, or a list of them for a multi-output
indicator.  Each result stays aligned with BARS; nil denotes warm-up or
missing data.  Computation is local and synchronous."
  (cl-check-type name (or null string symbol))
  (cl-check-type bars (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type parameters (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((entry (assq name financial-chart-indicator-registry))
         (function (plist-get (cdr entry) :fn)))
    (unless entry
      (1value (signal 'financial-chart-invalid-indicator
                      (list (format "unknown indicator `%s'" name) :name name))))
    (let* ((raw (apply function bars parameters))
           (outputs (if (and (listp raw) (financial-chart--indicator-output-p
                                           (car raw)))
                        raw
                      (list (list :values raw))))
           (metadata (cdr entry))
           (times (financial-chart--indicator-times bars)))
      (let ((results
             (mapcar
              (lambda (output)
                (let* ((output-name (or (plist-get output :name) name))
                       (output-label (or (plist-get output :label)
                                         (plist-get metadata :label)
                                         (format "%s" output-name)))
                       (values (plist-get output :values)))
                  (unless (= (length values) (length bars))
                    (1value (signal 'financial-chart-invalid-indicator
                                    (list "computed values must align with input bars"
                                          :name output-name))))
                  (financial-chart-normalize-indicator-series
                   (append (list :name output-name
                                 :label output-label
                                 :values values
                                 :timestamps times
                                 :params parameters)
                           (cl-loop for (key value) on metadata by #'cddr
                                    unless (eq key :fn) append (list key value))
                           (cl-loop for (key value) on output by #'cddr
                                    unless (memq key '(:name :label :values))
                                    append (list key value))))))
              outputs)))
        (if (cdr results) results (car results))))))

(provide 'financial-chart-indicator-api)
;;; financial-chart-indicator-api.el ends here
