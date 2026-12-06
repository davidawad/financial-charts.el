;;; financial-chart-eas-shift.el --- shifted series and bars past the last one -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A series of a composed chart may be shifted: "shift": 26 draws each
;; value 26 bars after the bar it was computed on (Ichimoku's senkou
;; spans, a displaced moving average), -26 draws it 26 bars earlier
;; (chikou).  A forward shift runs past the last bar, so the chart grows
;; future x positions: the bar spacing continued (weekdays only when the
;; bars are daily and skip weekends).  Shifted values beyond the last
;; bar have no row of their own; their layer carries its own data.
;;
;; Pure: series and x positions in, series and x positions out.

;;; Code:

(require 'cl-lib)
(require 'seq)

;; (financial-chart-shift-values :: (function (vector int int) mixed))
(defun financial-chart-shift-values (values shift length)
  "VALUES (a vector) moved SHIFT places later in a vector of LENGTH.
Positions with no source value are nil."
  (cl-check-type values vector)
  (cl-check-type shift integer)
  (cl-check-type length integer)
  (let ((out (make-vector length nil)))
    (dotimes (i (length values))
      (let* ((v (aref values i)) (j (+ i shift)))
        (when (and v (>= j 0) (< j length))
          (aset out (truncate j) v))))
    out))

;; (financial-chart-shift-extent :: (function (list) mixed))
(defun financial-chart-shift-extent (series)
  "Bars past the last bar that SERIES (finished series plists) need."
  (cl-check-type series list)
  (cl-reduce #'max series :key (lambda (s) (max 0 (or (plist-get s :shift) 0))) :initial-value 0))

;; (financial-chart-shift-series :: (function (list int) mixed))
(defun financial-chart-shift-series (series n)
  "SERIES with each :shift applied over N bars.
Every series' :values grows to N plus `financial-chart-shift-extent';
a series with a value past bar N is marked :extended."
  (cl-check-type series list)
  (cl-check-type n integer)
  (let ((length (+ n (financial-chart-shift-extent series))))
    (mapcar (lambda (s)
              (let* ((values (financial-chart-shift-values
                              (plist-get s :values) (or (plist-get s :shift) 0) length))
                     (extended (seq-some #'identity (seq-subseq values n length))))
                (append (list :values values :extended extended) s)))
            series)))

;; (financial-chart-shift--median-gap :: (function (vector) mixed))
(defun financial-chart-shift--median-gap (xs)
  "The median gap between consecutive XS (a vector), or 1."
  (cl-check-type xs vector)
  (let* ((gap-count (max 0 (1- (length xs))))
         (gaps (make-vector gap-count 0)))
    (dotimes (i gap-count)
      (aset gaps i (- (aref xs (1+ i)) (aref xs i))))
    (if (> gap-count 0)
        (aref (seq-sort #'< gaps) (/ gap-count 2))
      1)))

;; (financial-chart-shift--weekend-p :: (function (number) mixed))
(defun financial-chart-shift--weekend-p (ms)
  "Non-nil when epoch MS falls on a Saturday or Sunday (UTC)."
  (cl-check-type ms number)
  (memq (decoded-time-weekday (decode-time (floor ms 1000) t)) '(0 6)))

;; (financial-chart-shift-future-xs :: (function (vector string int) mixed))
(defun financial-chart-shift-future-xs (xs x-type count)
  "COUNT x positions after XS (a vector) on an X-TYPE axis.
They continue the median bar spacing.  Daily temporal bars that never
fall on a weekend continue on weekdays only."
  (cl-check-type xs vector)
  (cl-check-type x-type string)
  (cl-check-type count integer)
  (when (> count 0)
    (let* ((gap (financial-chart-shift--median-gap xs))
           (last (if (> (length xs) 0) (aref xs (1- (length xs))) -1))
           (weekdays (and (equal x-type "temporal") (= gap 86400000)
                          (not (seq-some #'financial-chart-shift--weekend-p xs))))
           out)
      (while (< (length out) count)
        (setq last (+ last gap))
        (unless (and weekdays (financial-chart-shift--weekend-p last))
          (push last out)))
      (nreverse out))))

;; (financial-chart-shift-gutter :: mixed)
(defvar financial-chart-shift-gutter 0
  "Empty bar slots added after the last bar: the margin for price tags.
`financial-chart-compose' sets it when a pane's labels need one.")

;; (financial-chart-shift-context :: (function (list list) mixed))
(defun financial-chart-shift-context (ctx series)
  "CTX with :xs-ext, its x positions grown as far as SERIES draw.
SERIES come from `financial-chart-shift-series'; only values past the
last bar count, so a span too short to reach past it adds nothing."
  (cl-check-type ctx list)
  (cl-check-type series list)
  (let* ((xs (plist-get ctx :xs))
         (n (length xs))
         (count (and series
                     (apply #'max
                            (mapcar (lambda (s)
                                      (let* ((values (plist-get s :values))
                                             (limit (length values))
                                             (extent 0))
                                        (dotimes (offset (max 0 (- limit n)))
                                          (when (aref values (+ n offset))
                                            (setq extent (1+ offset))))
                                        extent))
                                    series)))))
    (append (list :xs-ext (vconcat xs (financial-chart-shift-future-xs
                                       xs (plist-get ctx :x-type)
                                       (+ (or count 0) financial-chart-shift-gutter))))
            ctx)))

;; (financial-chart-shift-xs :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-shift-xs (ctx)
  "CTX's x positions, grown past the last bar when a series is shifted."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (or (plist-get ctx :xs-ext) (plist-get ctx :xs)))

;; (financial-chart-shift-draw-xs :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-shift-draw-xs (ctx)
  "CTX's x positions annotations draw across: `financial-chart-shift-xs'
without the empty margin of `financial-chart-shift-gutter', so lines end
at the last bar (or shifted series) and the margin stays for price tags."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((xs (financial-chart-shift-xs ctx)))
    (if (and (> financial-chart-shift-gutter 0) (plist-get ctx :xs-ext)
             (> (length xs) financial-chart-shift-gutter))
        (seq-subseq xs 0 (- (length xs) financial-chart-shift-gutter))
      xs)))

;; (financial-chart-shift-layer-data :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-shift-layer-data (ctx s)
  "The own :data of series S in CTX when it runs past the last bar, else nil."
  (cl-check-type ctx (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type s (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (when (plist-get s :extended)
    (let ((field (intern (concat ":" (plist-get s :column)))))
      (list :data (list :values (vconcat (cl-loop for x across (financial-chart-shift-xs ctx)
                                                  for v across (plist-get s :values)
                                                  when v collect (list :time x field v))))))))

(provide 'financial-chart-eas-shift)
;;; financial-chart-eas-shift.el ends here
