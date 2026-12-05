;;; financial-chart-depth.el --- Order-book depth charts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;;; Commentary:

;; Order-book depth: the order-book shape, its validator and cumulative
;; levels, and the depth kind drawn by eas's depth template.

;;; Code:

(require 'cl-lib)
(require 'financial-chart-plot)
(require 'financial-chart-validate)

;; (financial-chart-depth--invalid-level :: (function ((or nil symbol string) (or nil number) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string) (or nil string) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-depth--invalid-level (side index field code fmt &rest args)
  "Signal invalid order-book level INDEX on SIDE (\"bids\" or \"asks\").
FIELD names the level's field (price or size, or nil), CODE the reason
and FMT/ARGS the message.  The error's :field is SIDE.FIELD."
  (cl-check-type side (or null symbol string))
  (cl-check-type index (or null number))
  (cl-check-type field (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type code (or null string))
  (cl-check-type fmt (or null string))
  (cl-check-type args (or null list vector hash-table record))
  (1value
   (financial-chart--invalid index (if field (format "%s.%s" side field) side) code
                             "%s level: %s" side (apply #'format fmt args))))

;; (financial-chart-depth--has-sides-p :: (function ((or nil number (list mixed) (vector mixed) record)) mixed))
(defun financial-chart-depth--has-sides-p (book)
  "Whether BOOK has both order-book side keys."
  (cl-check-type book (or null number list vector record))
  (and (plist-member book :bids) (plist-member book :asks)))

;; (financial-chart-depth--validate-order-book :: (function ((or nil number (list mixed) (vector mixed) record)) mixed))
(defun financial-chart-depth--validate-order-book (book)
  "Signal unless BOOK has positive levels and a non-crossed best bid/ask."
  (cl-check-type book (or null number list vector record))
  (unless (and (listp book) (proper-list-p book)
               (cl-evenp (length book))
               (financial-chart-depth--has-sides-p book))
    (financial-chart--invalid nil nil "not_an_order_book"
                              "order book must be a plist with :bids and :asks lists"))
  (dolist (side '(:bids :asks))
    (let ((levels (plist-get book side)))
      (unless (and (listp levels) (proper-list-p levels))
        (financial-chart--invalid nil (substring (symbol-name side) 1) "not_a_list"
                                  "%s must be a list of (PRICE SIZE) pairs"
                                  (substring (symbol-name side) 1)))
      (let ((index-cell (vector 0)))
        (mapc (lambda (level)
                (let ((index (aref index-cell 0)))
                  (unless (and (listp level) (proper-list-p level)
                               (= (length level) 2))
                    (financial-chart-depth--invalid-level
                     (substring (symbol-name side) 1) index nil "invalid_level"
                     "expected (PRICE SIZE), got %S" level))
                  (let ((price (car level))
                        (size (cadr level)))
                    (unless (and (numberp price) (> price 0))
                      (financial-chart-depth--invalid-level
                       (substring (symbol-name side) 1) index "price" "not_positive"
                       "price must be a positive number, got %S" price))
                    (unless (and (numberp size) (> size 0))
                      (financial-chart-depth--invalid-level
                       (substring (symbol-name side) 1) index "size" "not_positive"
                       "size must be a positive number, got %S" size)))
                  (aset index-cell 0 (1+ index))))
              levels)
        nil)))
  (let* ((bids (plist-get book :bids))
         (best-bid (car (financial-chart-depth--sorted-levels book :bids 1)))
         (best-ask (car (financial-chart-depth--sorted-levels book :asks 1))))
    (when (and best-bid best-ask (> (car best-bid) (car best-ask)))
      (financial-chart-depth--invalid-level
       "bids" (cl-position best-bid bids :test #'eq) "price" "crossed_book"
       "best bid %s exceeds best ask %s; correct the crossed order-book prices"
       (car best-bid) (car best-ask)))
    t))

;; (financial-chart-depth--sorted-levels :: (function ((or nil number (list mixed) (vector mixed) record) (or nil symbol string) (or nil int)) mixed))
(defun financial-chart-depth--sorted-levels (book side &optional limit)
  "Nearest levels on SIDE from BOOK, capped at LIMIT when non-nil."
  (cl-check-type book (or null number list vector record))
  (cl-check-type side (or null symbol string))
  (cl-check-type limit (or null integer))
  (let* ((descending (eq side :bids))
         (levels (sort (copy-sequence (plist-get book side))
                       (lambda (a b)
                         (if descending (> (car a) (car b))
                           (< (car a) (car b)))))))
    (if limit
        (cl-subseq levels 0 (min limit (length levels)))
      levels)))

;; (financial-chart-depth--cumulative-levels :: (function ((or nil number (list mixed) (vector mixed) record)) mixed))
(defun financial-chart-depth--cumulative-levels (levels)
  "LEVELS in nearest-first order as (PRICE SIZE CUMULATIVE-SIZE) records."
  (cl-check-type levels (or null number list vector record))
  (let ((total-cell (vector 0)))
    (mapcar (lambda (level)
              (aset total-cell 0 (+ (aref total-cell 0) (cadr level)))
              (list (car level) (cadr level) (aref total-cell 0)))
            levels)))

;; (financial-chart-depth--values :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-depth--values (data _props)
  "Every level price in order-book DATA, for summaries."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (mapcar #'car (append (plist-get data :bids) (plist-get data :asks))))

;; (financial-chart-depth--from-json :: (function ((or nil number (list mixed) (vector mixed) record)) mixed))
(defun financial-chart-depth--from-json (data)
  "JSON-parsed {\"bids\": [[P, S] ...], \"asks\": [...]} as an order-book plist."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (append (when (assq 'bids data) (list :bids (alist-get 'bids data)))
          (when (assq 'asks data) (list :asks (alist-get 'asks data)))))

;; (financial-chart-depth--to-json :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-depth--to-json (data)
  "Order-book DATA as a JSON object {\"bids\": [[P, S] ...], \"asks\": [...]}."
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((levels (lambda (key)
                  (apply #'vector
                         (mapcar (lambda (level) (apply #'vector level))
                                 (plist-get data key))))))
    (list (cons 'bids (funcall levels :bids))
          (cons 'asks (funcall levels :asks)))))

(add-to-list 'financial-chart-shapes
             '(order-book
               :doc "Plist (:bids ((PRICE SIZE) ...) :asks ((PRICE SIZE) ...)); positive levels, with best bid no higher than best ask when both exist.  JSON: {\"bids\": [[price, size], ...], \"asks\": [...]}."
               :example (:bids ((100.9375 2.0) (100.875 4.0) (100.8125 3.0)
                                (100.75 5.0) (100.6875 2.5) (100.625 6.0)
                                (100.5625 3.5) (100.5 7.0))
                        :asks ((101.0625 1.5) (101.125 3.0) (101.1875 2.5)
                               (101.25 4.5) (101.3125 3.0) (101.375 5.5)
                               (101.4375 2.0) (101.5 6.0)))
               :validator financial-chart-depth--validate-order-book
               :values financial-chart-depth--values
               :from-json financial-chart-depth--from-json
               :to-json financial-chart-depth--to-json))

(financial-chart-register-kind
 'depth :shape 'order-book :template "depth" :adapter "order-book"
 :doc "Cumulative bid/ask order-book depth chart.")

(provide 'financial-chart-depth)
;;; financial-chart-depth.el ends here
