;;; financial-chart-eas.el --- financial-chart's shapes and indicators on eas -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The domain half of the eas engine for financial-chart.  It
;; registers, through eas's public registries only:
;;
;;   adapters    series payoff labeled matrix order-book payoff-curves
;;               multi-series and frontier, each validated by financial-chart's own
;;               shape validator and lowered to tidy rows
;;   transforms  "indicator", which evaluates any registered indicator
;;               through `financial-chart-indicator-evaluate' (no copy);
;;               "values", a precomputed column; and "volume-profile",
;;               which bins bars by price through
;;               `financial-chart-volume-profile'
;;   templates   templates/ (ohlc, panes, depth, payoff, payoff-curves,
;;               drawdown, diverging-bars) and templates/financial/
;;               (volume-profile), added to `eas-template-directories';
;;               the generic Vega-Lite ones (line, bars, area, ...) come
;;               from eas.el
;;
;;   readout     the hover readout's components (ohlc-readout,
;;               indicator-values, order-book-level, signed-value,
;;               quantity) that every template's x-eas.readout names
;;               (financial-chart-eas-readout)
;;
;;   compose     `financial-chart-compose' (financial-chart-eas-compose):
;;               a declarative chart (price style, overlays, fills,
;;               oscillator panes) compiled to one plain eas spec
;;
;; eas never refers to financial-chart; dependencies point this way.

;;; Code:

(require 'cl-lib)
(require 'eas)
(require 'financial-chart-core)
(require 'financial-chart-series)
(require 'financial-chart-indicator-api)
(require 'financial-chart-validate)
(require 'financial-chart-plot)
(require 'financial-chart-payoff-curves)
(require 'financial-chart-multi)
(require 'financial-chart-depth)
(require 'financial-chart-matrix)
(require 'financial-chart-greeks)
(require 'financial-chart-risk-profile)
(require 'financial-chart-frontier)
(require 'financial-chart-eas-readout)

(eval-when-compile (defvar financial-chart-eas--data))

;; (financial-chart-eas--validate :: (function ((or nil symbol string (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--validate (shape data)
  "Validate DATA with SHAPE's financial-chart validator, failing as eas data."
  (cl-check-type shape (or null symbol string function))
  (cl-check-type data (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let ((validator (plist-get (alist-get shape (1value financial-chart-shapes)) :validator)))
    (condition-case err
        (when (and data validator) (funcall validator data))
      (financial-chart-error
       (1value
        (noreturn
         (let ((props (cddr err)))
           (eas-signal "SHAPE_INVALID" (format "%s" (cadr err))
                       :index (plist-get props :index) :field (plist-get props :field)
                       :shape (symbol-name shape)))))))))

;; (financial-chart-eas--series-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas--series-rows (series &rest extra)
  "Lower SERIES to rows (:x X :y Y . EXTRA); bare numbers get their index as X."
  (cl-check-type series (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type extra (or null list hash-table vector string symbol))
  (let ((index -1) rows)
    (seq-doseq (point series)
      (setq index (1+ index))
      (when-let* ((y (financial-chart-series--point-y point)))
        (push (append extra (list :x (or (financial-chart-series--point-x point) index) :y y))
              rows)))
    (nreverse rows)))

;; (financial-chart-eas--adapter :: (function ((or nil symbol string (function (&rest mixed) mixed)) (or nil string) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defmacro financial-chart-eas--adapter (shape doc &rest lower)
  "Register eas adapter SHAPE; LOWER refers to `financial-chart-eas--data'."
  (declare (indent 2))
  (setq shape (if (and (consp shape) (eq (car shape) 'quote)) (cadr shape) shape))
  (cl-check-type shape (or null symbol string function))
  (cl-check-type doc (or null string))
  (cl-check-type lower (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  `(eas-register-adapter
    ,(symbol-name shape) :doc ,doc
    :example (plist-get (alist-get ',shape financial-chart-shapes) :example)
    :convert (lambda (input-data)
               (let ((financial-chart-eas--data input-data))
                 (financial-chart-eas--validate ',shape financial-chart-eas--data)
                 (eas-data-make (vconcat (progn ,@lower)))))))

(financial-chart-eas--adapter 'series
    "financial-chart series (numbers, (X Y) or (X . Y)) as rows {x, y}."
  (financial-chart-eas--series-rows financial-chart-eas--data))

(financial-chart-eas--adapter 'payoff
    "financial-chart payoff (PRICE PNL) pairs as rows {price, pnl}."
  (mapcar (lambda (p) (list :price (car p) :pnl (cadr p))) financial-chart-eas--data))

(financial-chart-eas--adapter 'labeled
    "financial-chart (LABEL . VALUE) conses as rows {label, value}."
  (mapcar (lambda (p) (list :label (format "%s" (car p)) :value (cdr p))) financial-chart-eas--data))

(eas-register-adapter
 "greeks-by-strike"
 :doc "Dollar option-book Greeks as rows {expiry, strike, delta, gamma, vega, theta}."
 :example (plist-get (alist-get 'greeks-by-strike financial-chart-shapes) :example)
 :convert (lambda (data)
            (financial-chart-greeks--validate data)
            (eas-data-make
             (vconcat
              (mapcar (lambda (row)
                        (list :expiry (plist-get row :expiry) :strike (plist-get row :strike)
                              :delta (plist-get row :delta) :gamma (plist-get row :gamma)
                              :vega (plist-get row :vega) :theta (plist-get row :theta))) data)))))

(eas-register-adapter
 "risk-profile"
 :doc "A risk-profile position as rows {kind, seg, side, series, price, pnl, label}."
 :example (plist-get (alist-get 'risk-profile financial-chart-shapes) :example)
 :convert (lambda (data)
            (financial-chart-risk-profile--validate data)
            (eas-data-make (vconcat (financial-chart-risk-profile-rows data)))))

(financial-chart-eas--adapter 'matrix
    "financial-chart matrix as long rows {row, column, value}."
  (let* ((columns (or (plist-get financial-chart-eas--data :column-labels) (plist-get financial-chart-eas--data :labels)))
         (labels (plist-get financial-chart-eas--data :labels))
         (rows (plist-get financial-chart-eas--data :rows)))
    (apply #'append
           (cl-mapcar (lambda (label row)
                        (cl-mapcar (lambda (column value)
                                     (list :row (format "%s" label)
                                           :column (format "%s" column) :value value))
                                   columns row))
                      labels rows))))

(financial-chart-eas--adapter 'order-book
    "financial-chart order book as rows {side, price, size}."
  (append (mapcar (lambda (l) (list :side "bid" :price (car l) :size (cadr l)))
                  (plist-get financial-chart-eas--data :bids))
          (mapcar (lambda (l) (list :side "ask" :price (car l) :size (cadr l)))
                  (plist-get financial-chart-eas--data :asks))))

(financial-chart-eas--adapter 'payoff-curves
    "financial-chart labeled payoff curves as rows {curve, price, pnl}."
  (cl-loop for (label . curve) in financial-chart-eas--data
           append (mapcar (lambda (p) (list :curve (format "%s" label) :price (car p) :pnl (cadr p)))
                          curve)))

(financial-chart-eas--adapter 'multi-series
    "financial-chart (LABEL . SERIES) entries as rows {series, x, y}."
  (cl-loop for (label . series) in financial-chart-eas--data
           append (financial-chart-eas--series-rows series :series (format "%s" label))))

(financial-chart-eas--adapter 'frontier
    "Efficient-frontier point plists as rows {kind, risk, return, label}."
  (mapcar (lambda (row)
            (list :kind (substring (symbol-name (plist-get row :kind)) 1)
                  :risk (plist-get row :risk) :return (plist-get row :return)
                  :label (or (plist-get row :label) "")))
          financial-chart-eas--data))

;;; indicator transform

;; (financial-chart-eas--pick-output :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil string symbol)) mixed))
(defun financial-chart-eas--pick-output (outputs output name)
  "The OUTPUTS entry named OUTPUT (else the first) of indicator NAME."
  (cl-check-type outputs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type name (or null string symbol))
  (if (not (and output (not (equal output ""))))
      (car outputs)
    (or (cl-find output outputs :key (lambda (o) (format "%s" (plist-get o :name)))
                 :test #'equal)
        (noreturn
         (eas-signal "INVALID_INPUT"
                     (format "Indicator %s has no output %s; outputs: %s" name output
                             (mapconcat (lambda (o) (format "%s" (plist-get o :name))) outputs ", "))
                     :transform "indicator" :indicator (symbol-name name) :field output)))))

;; (financial-chart-eas--indicator :: (function ((or nil number (list mixed) (vector mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol)) mixed))
(defun financial-chart-eas--indicator (rows params)
  "Add indicator PARAMS's output columns to bar ROWS."
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type params (or null list hash-table vector string symbol))
  (let* ((name (intern (plist-get params :name)))
         (as (or (plist-get params :as) (plist-get params :name)))
         (bars (append rows nil))
         (result (condition-case err
                     (apply #'financial-chart-indicator-evaluate name bars
                            (append (plist-get params :params) nil))
                   (financial-chart-error
                    (noreturn (eas-signal "INVALID_INPUT" (format "Indicator %s: %s" name (cadr err))
                                          :transform "indicator" :indicator (plist-get params :name))))))
         (outputs (if (and (consp result) (keywordp (car result))) (list result) result))
         (outputs (if (eas-true-p (plist-get params :single))
                      (list (financial-chart-eas--pick-output outputs (plist-get params :output)
                                                              name))
                    outputs))
         (columns (mapcar (lambda (out)
                            (cons (eas-key (if (cdr outputs)
                                                 (format "%s_%s" as (plist-get out :name))
                                               as))
                                  (vconcat (plist-get out :values))))
                          outputs)))
    (seq-map-indexed
     (lambda (row i)
       (append row (cl-loop for (key . values) in columns
                            append (list key (or (aref values i) :null)))))
     rows)))

(eas-register-transform
 "indicator"
 :doc "Any financial-chart indicator over bar/v1 rows; multi-output indicators add AS_OUTPUT columns."
 :schema '(:name (:type "string" :required t :doc "indicator name, e.g. rsi (see describe)")
           :params (:type "array" :default [] :doc "positional indicator parameters")
           :as (:type "string" :doc "output column (default: the indicator name)")
           :single (:type "boolean" :doc "keep one output (OUTPUT, else the first) as column AS")
           :output (:type "string" :doc "with single: the output to keep, e.g. upper"))
 :fn #'financial-chart-eas--indicator)

;;; values transform

;; (financial-chart-eas--values :: (function ((or nil number (list mixed) (vector mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol)) mixed))
(defun financial-chart-eas--values (rows params)
  "Add PARAMS's :values, one per row, to ROWS as column :as."
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type params (or null list hash-table vector string symbol))
  (let ((values (plist-get params :values))
        (key (eas-key (plist-get params :as))))
    (unless (= (length values) (length rows))
      (noreturn
       (eas-signal "INVALID_INPUT"
                   (format "values has %d entries for %d rows; give one per row (null for none)"
                           (length values) (length rows))
                   :transform "values" :field (plist-get params :as))))
    (seq-map-indexed (lambda (row i) (append row (list key (or (aref values i) :null)))) rows)))

(eas-register-transform
 "values"
 :doc "A precomputed series as a new column, one value per row (null for none), e.g. an overlay computed elsewhere."
 :schema '(:values (:type "array" :required t :doc "one value per row")
           :as (:type "string" :required t :doc "the new column"))
 :fn #'financial-chart-eas--values)

;;; volume-profile transform

;; (financial-chart-eas--volume-profile :: (function ((or nil number (list mixed) (vector mixed)) (or nil (list mixed) hash-table (vector mixed) string symbol)) mixed))
(defun financial-chart-eas--volume-profile (rows params)
  "Replace bar ROWS by one row per price level of PARAMS's :bins.
Each row is {bin, low, high, volume, poc, last_close}; poc marks the
level with the most volume."
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type params (or null list hash-table vector string symbol))
  (let ((profile (condition-case err
                     (financial-chart-volume-profile (append rows nil) (plist-get params :bins))
                   (financial-chart-error
                    (noreturn (eas-signal "INVALID_INPUT" (format "volume-profile: %s" (cadr err))
                                          :transform "volume-profile" :field "bins"))))))
    (when profile
      (let ((volumes (plist-get profile :volumes))
            (base (plist-get profile :low))
            (step (plist-get profile :step))
            (poc (plist-get profile :poc))
            (last-close (plist-get profile :last-close))
            rows)
        (dotimes (i (length volumes))
          (let ((low (+ base (* i step))))
            (push (list :bin i :low low :high (+ low step)
                        :volume (elt volumes i)
                        :poc (if (eql i poc) t :false)
                        :last_close last-close)
                  rows)))
        (nreverse rows)))))

(eas-register-transform
 "volume-profile"
 :doc "OHLCV bar/v1 rows to one row per price level {bin, low, high, volume, poc, last_close}; each bar's volume spread over its low-high range."
 :schema '(:bins (:type "integer" :default 24 :doc "price levels"))
 :fn #'financial-chart-eas--volume-profile)

;;; templates

;; (financial-chart-eas-templates-root :: mixed)
(defconst financial-chart-eas-templates-root
  (expand-file-name "templates" financial-chart-root)
  "financial-chart's templates directory (ohlc, panes, depth, payoff, ...).
The generic ones (line, bars, area, ...) ship with eas.el itself.")

;; (financial-chart-eas-template-directory :: mixed)
(defconst financial-chart-eas-template-directory
  (expand-file-name "financial" financial-chart-eas-templates-root)
  "Templates that need financial-chart's domain transforms.")

(dolist (dir (list financial-chart-eas-templates-root financial-chart-eas-template-directory))
  (add-to-list 'eas-template-directories dir t))
(eas-template-reload)

;; The composition DSL: a chart description compiled to one eas spec.
(require 'financial-chart-eas-compose)

;; The valuation stadium: valuation.stadium/1 as a football field.
(require 'financial-chart-eas-valuation)

(provide 'financial-chart-eas)
;;; financial-chart-eas.el ends here
