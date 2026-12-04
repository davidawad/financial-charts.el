;;; financial-chart-3d-options.el --- Options surfaces in 3D: greeks, position P/L, probability of profit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;; Author: David Awad <me@davidaw.ad>
;; URL: https://github.com/davidawad/financial-charts.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Options surfaces, each a 2D template in templates/financial/
;; (the fallback without graphics.el) and its 3D variant in templates3d/
;; (scripts/templates3d_options.py writes them):
;;
;;   greeks-surface        one greek (slot `greek': delta, gamma, vega,
;;                         theta, vanna or charm) over spot and days to
;;                         expiry; a trace sweeps it toward expiry
;;   position-pnl-surface  a multi-leg position's P/L over spot and days
;;                         to expiry, the expiry payoff its front edge;
;;                         a trace sweeps it day by day, theta decay visible
;;   pop-surface           probability of profit (slot `metric': pop or
;;                         prob_touch) over strike and expiry, on an
;;                         absolute 0..1 scale with the even-odds level
;;   density-surface       risk-neutral density over price and expiry,
;;                         with forward and quantile traces
;;
;; Each takes the rows an invest-metrics grid metric emits
;; (opt.greeks_grid, opt.payoff_grid, opt.pop_grid; docs/3d-options.md
;; is their data contract and the request for those metrics);
;; `financial-chart-3d-options-bindings' turns a metric run's JSON into
;; bindings, and `financial-chart-3d-options-show' draws them in 3D, or
;; in 2D when graphics.el is absent.
;;
;; financial-chart-3d.el loads this file; its marks register with
;; graphics.el when graphics.el loads:
;;
;;   fc-greeks3d  a heightfield of the `y' field over x (spot) and z
;;                (days to expiry, furthest at the back), a cool to warm
;;                gradient, the zero level framed when the greek changes
;;                sign and the slice at the current spot traced
;;   fc-pnl3d     the same over P/L, red to green, the expiry payoff
;;                drawn dim at the front from the first frame so the
;;                surface decays toward it
;;   fc-pop3d     the same over a probability, coloured red at 0 to
;;                green at 1 whatever the rows' range, the 0.5 level
;;                framed

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'financial-chart)

(declare-function graphics-eas-define-mark "graphics-eas-marks" (mark function))
(declare-function graphics-eas-show "graphics-eas" (view &optional cols rows window))
(declare-function eas-show "eas-mode" (view &optional target))
(declare-function financial-chart-3d-available-p "financial-chart-3d" ())
(declare-function financial-chart-3d-open "financial-chart-3d" (name &rest args))
(declare-function financial-chart-3d--opt "financial-chart-3d" (graphics name &optional default))
(declare-function financial-chart-3d--field "financial-chart-3d" (graphics channel default))
(declare-function financial-chart-3d--value "financial-chart-3d" (row key))
(declare-function financial-chart-3d--categories "financial-chart-3d" (values))
(declare-function financial-chart-3d--r3 "financial-chart-3d" (v))
(declare-function financial-chart-3d--domain "financial-chart-3d" (rows))
(declare-function financial-chart-3d--phase "financial-chart-3d" (graphics))
(declare-function financial-chart-3d--axes "financial-chart-3d" (id x0 x1 y1 z0 z1 &optional color))
(declare-function financial-chart-3d-tip "financial-chart-3d" (&rest lines))
(declare-function financial-chart-3d-num "financial-chart-3d" (v &optional digits))

;; (financial-chart-3d-options-templates :: mixed)
(defconst financial-chart-3d-options-templates
  '("greeks-surface" "position-pnl-surface" "pop-surface" "density-surface")
  "The options surface templates (2D in templates/financial/, 3D in templates3d/).")

;; (financial-chart-3d-options-greeks :: mixed)
(defconst financial-chart-3d-options-greeks '("delta" "gamma" "vega" "theta" "vanna" "charm")
  "The greeks a greeks-surface row carries and its `greek' slot selects.")

;;; The surface every mark draws

;; (financial-chart-3d-options--at :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options--at (xs heights v)
  "The height at V of the row HEIGHTS over sorted numbers XS, or nil.
Linear between columns; nil outside them."
  (cl-check-type xs (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type heights (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type v (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((n (length xs)))
    (cl-loop for i from 0 below (1- n)
             for a = (nth i xs) for b = (nth (1+ i) xs)
             when (<= a v b)
             return (cons (+ i (if (= a b) 0 (/ (- v a) (float (- b a)))))
                          (let ((ha (aref heights i)) (hb (aref heights (1+ i))))
                            (+ ha (* (if (= a b) 0 (/ (- v a) (float (- b a)))) (- hb ha))))))))

;; (financial-chart-3d-options--surface :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(cl-defun financial-chart-3d-options--surface (graphics rows &key x z y level ghost low high colors)
  "Primitives of an options surface: GRAPHICS over ROWS as a heightfield.
X, Z and Y are the default fields of the x (columns), z (rows, numbers
furthest first, so the nearest is the front edge) and y (height)
channels.  The height spans the rows' range.  LEVEL, when inside it,
is framed (zero P/L, even odds); with GHOST the z row nearest expiry is
drawn dim from the first frame.  LOW and HIGH are the gradient's
colours over COLORS (default the rows' range).  Each z row is a strip
of the heightfield, the `seam' fraction (0.4) of the gap behind it left
open, so the rows read apart even without colour.  Under a time
encoding the grid and scale span every row
\(`graphics-eas-domain-rows'), the rows present so far are drawn in
place.  A bright trace sweeps the rows from the furthest to the
nearest over GRAPHICS's replay (`financial-chart-3d--phase'): all
of them, so the surface stays whole; the nearest without a replay.
Option `spot' traces the slice at that x across the shown rows,
dropped to the floor at the front."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (cl-check-type x (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type z (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type y (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type level (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type ghost (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type low (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type high (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type colors (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((xk (financial-chart-3d--field graphics "x" x))
         (zk (financial-chart-3d--field graphics "z" z))
         (yk (financial-chart-3d--field graphics "y" y))
         (dom (financial-chart-3d--domain rows))
         (num (lambda (r k) (let ((v (financial-chart-3d--value r k))) (and (numberp v) v))))
         (xs (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r xk)) dom)))
         (zs (reverse (financial-chart-3d--categories (mapcar (lambda (r) (funcall num r zk)) dom))))
         (ys (delq nil (mapcar (lambda (r) (let ((v (funcall num r yk))) (and v (float v)))) dom)))
         (lo (if ys (apply #'min ys) 0.0))
         (hi (if ys (apply #'max ys) 1.0))
         (hi (if (> hi lo) hi (1+ lo)))
         (height (float (financial-chart-3d--opt graphics "height" 4)))
         (scale (/ height (- hi lo)))
         (base (financial-chart-3d--r3 (- (* lo scale))))
         (extent (financial-chart-3d--opt graphics "extent" [12 7]))
         (w (/ (float (elt extent 0)) 2)) (d (/ (float (elt extent 1)) 2))
         (spot (financial-chart-3d--opt graphics "spot"))
         (cells (make-hash-table :test #'equal))
         (present nil))
    ;; Cells from every row (the ghost reads ahead), shown rows from ROWS.
    (dolist (r dom)
      (let ((xv (funcall num r xk)) (zv (funcall num r zk)) (yv (funcall num r yk)))
        (when (and xv zv yv)
          (puthash (cons xv zv) (float yv) cells))))
    (dolist (r rows)
      (when (and (funcall num r xk) (funcall num r yk))
        (push (funcall num r zk) present)))
    (let* ((shown (seq-filter (lambda (zv) (memql zv present)) zs))
           (nx (length xs)) (nz (length zs)) (k (length shown))
           (x-at (lambda (i) (financial-chart-3d--r3 (if (> nx 1) (- (* 2 w (/ i (float (1- nx)))) w) 0))))
           (z-at (lambda (j) (financial-chart-3d--r3 (if (> nz 1) (- (* 2 d (/ j (float (1- nz)))) d) 0))))
           (y-at (lambda (v) (financial-chart-3d--r3 (+ base (* scale (max lo (min hi v)))))))
           (heights (lambda (zv) (vconcat (mapcar (lambda (xv) (financial-chart-3d--r3 (gethash (cons xv zv) cells lo)))
                                                  xs))))
           (trace (lambda (zv j)
                    (let ((hs (funcall heights zv)) (zz (funcall z-at j)))
                      (vconcat (cl-loop for i from 0 below (1- nx)
                                        collect (vector (funcall x-at i) (funcall y-at (aref hs i)) zz
                                                        (funcall x-at (1+ i)) (funcall y-at (aref hs (1+ i))) zz))))))
           (tip (lambda (xv zv)
                  (let ((v (gethash (cons xv zv) cells)))
                    (financial-chart-3d-tip
                     (format "%s %s  %s %s" (substring (symbol-name xk) 1) (financial-chart-3d-num xv)
                             (substring (symbol-name zk) 1) (financial-chart-3d-num zv))
                     (format "%s %s" (substring (symbol-name yk) 1) (if v (financial-chart-3d-num v 4) "no value"))))))
           (ghost-z (and ghost (car (last zs))))
           (level (and level (< lo level hi) (funcall y-at level)))
           (slice (and (numberp spot) (> nx 1) (<= (car xs) spot (car (last xs)))
                       (cl-loop for zv in shown for j from 0
                                collect (let ((at (financial-chart-3d-options--at xs (funcall heights zv) spot)))
                                          (list (financial-chart-3d--r3 (- (* 2 w (/ (car at) (1- nx))) w))
                                                (funcall y-at (cdr at)) (funcall z-at j)))))))
      (vconcat
       (list (financial-chart-3d--axes "axes" (- w) w height (- d) d))
       (if (and (>= nx 2) (>= k 2))
                 (let ((rows (vconcat (mapcar heights shown))) (seam (financial-chart-3d--opt graphics "seam" 0.4)))
                   (vconcat
                    (cl-loop for j from 0 below (1- k)
                             collect (let* ((a (aref rows j)) (b (aref rows (1+ j)))
                                            (z0 (funcall z-at j)) (z1 (funcall z-at (1+ j))))
                                       (list :id (format "surface-%d" j) :type "heightfield" :x (vector (- w) w)
                                             :z (vector (financial-chart-3d--r3 (+ z0 (* seam (- z1 z0)))) z1)
                                             :base base :y_scale (financial-chart-3d--r3 scale)
                                             :heights (vector (vconcat (cl-mapcar (lambda (p q) (financial-chart-3d--r3 (+ p (* seam (- q p)))))
                                                                                  a b))
                                                              b)
                                             :low_color (financial-chart-3d--opt graphics "low_color" low)
                                             :high_color (financial-chart-3d--opt graphics "high_color" high)
                                             :color_range (or colors (vector lo hi))
                                             ;; The strip reads as its nearer row: both of its
                                             ;; sample rows tip that row's cells.
                                             :tooltips (let ((tips (mapcar (lambda (xv) (funcall tip xv (nth (1+ j) shown))) xs)))
                                                         (vconcat tips tips)))))))
         (list (list :id "surface-0" :type "segments" :segments [])))
       (list
       (list :id "ghost" :type "segments" :color "#8a94a6"
             :segments (if (and ghost-z (not (eql ghost-z (car (last shown))))) (funcall trace ghost-z (1- nz)) []))
       (list :id "front" :type "segments" :color "#ffffff"
             :segments (if shown
                           (let ((j (round (* (financial-chart-3d--phase graphics) (1- k)))))
                             (funcall trace (nth j shown) j))
                         []))
       (list :id "spot" :type "segments" :color "#ffb74d"
             :segments (if slice
                           (vconcat (cl-loop for (a b) on slice while b
                                             collect (vector (nth 0 a) (nth 1 a) (nth 2 a) (nth 0 b) (nth 1 b) (nth 2 b)))
                                    (let ((f (car (last slice))))
                                      (list (vector (nth 0 f) (nth 1 f) (nth 2 f) (nth 0 f) 0 (nth 2 f)))))
                         []))
       (list :id "level" :type "segments" :color "#8a94a6"
             :segments (if level
                           (vector (vector (- w) level (- d) w level (- d)) (vector w level (- d) w level d)
                                   (vector w level d (- w) level d) (vector (- w) level d (- w) level (- d)))
                         [])))))))

;;; The marks

;; (financial-chart-3d-options--greeks-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-options--greeks-mark (graphics rows)
  "Primitives of the fc-greeks3d mark: GRAPHICS over greeks-grid ROWS.
Channels x (spot), z (dte) and y (the greek, default gamma)."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (financial-chart-3d-options--surface graphics rows :x "spot" :z "dte" :y "gamma" :level 0
                                       :low "#3b6fb6" :high "#f2a541"))

;; (financial-chart-3d-options--pnl-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-options--pnl-mark (graphics rows)
  "Primitives of the fc-pnl3d mark: GRAPHICS over payoff-grid ROWS.
Channels x (spot), z (dte) and y (pnl); the expiry row is the front
edge, drawn dim until the replay reaches it."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (financial-chart-3d-options--surface graphics rows :x "spot" :z "dte" :y "pnl" :level 0 :ghost t
                                       :low "#ef5350" :high "#26a69a"))

;; (financial-chart-3d-options--pop-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-options--pop-mark (graphics rows)
  "Primitives of the fc-pop3d mark: GRAPHICS over pop-grid ROWS.
Channels x (strike), z (dte) and y (pop); coloured on the absolute
scale, red at 0 to green at 1, the even-odds level framed."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (financial-chart-3d-options--surface graphics rows :x "strike" :z "dte" :y "pop" :level 0.5
                                       :low "#ef5350" :high "#26a69a" :colors [0 1]))

;; (financial-chart-3d-options--density-trace :: (function ((or nil (list mixed) (vector mixed) hash-table record) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil symbol string (list mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options--density-trace (prices dtes matrix summaries key w d y-at)
  "A trace at KEY's price quantile over the expiry grid."
  (cl-check-type prices (or null list vector hash-table record))
  (cl-check-type dtes (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type matrix (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type summaries (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type key (or null symbol string list))
  (cl-check-type w (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type d (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type y-at (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((samples nil) (nx (length prices)) (nz (length dtes)))
    (cl-loop for dte in dtes for j from 0
             for value = (plist-get (gethash dte summaries) key)
             for at = (and (numberp value)
                           (financial-chart-3d-options--at prices (aref matrix j) value))
             when at do (push (list (car at) (cdr at) j) samples))
    (setq samples (nreverse samples))
    (vconcat
     (cl-loop for (a b) on samples while b
              collect (vector (financial-chart-3d--r3 (- (* 2 w (/ (car a) (float (max 1 (1- nx))))) w))
                              (funcall y-at (cadr a))
                              (financial-chart-3d--r3 (- (* 2 d (/ (nth 2 a) (float (max 1 (1- nz))))) d))
                              (financial-chart-3d--r3 (- (* 2 w (/ (car b) (float (max 1 (1- nx))))) w))
                              (funcall y-at (cadr b))
                              (financial-chart-3d--r3 (- (* 2 d (/ (nth 2 b) (float (max 1 (1- nz))))) d)))))))

;; (financial-chart-3d-options--density-mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-3d-options--density-mark (graphics points)
  "Primitives of fc-density3d from flattened density POINTS."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type points (or null list vector hash-table record))
  (let* ((prices (financial-chart-3d--categories (mapcar (lambda (r) (plist-get r :price)) points)))
         (dtes (reverse (financial-chart-3d--categories (mapcar (lambda (r) (plist-get r :dte)) points))))
         (cells (make-hash-table :test #'equal))
         (summaries (make-hash-table :test #'equal))
         (spot (financial-chart-3d--opt graphics "spot"))
         (w (/ (float (elt (financial-chart-3d--opt graphics "extent" [12 7]) 0)) 2))
         (d (/ (float (elt (financial-chart-3d--opt graphics "extent" [12 7]) 1)) 2))
         (height (float (financial-chart-3d--opt graphics "height" 4)))
         (max-y (max 1e-12 (apply #'max 1e-12 (mapcar (lambda (p) (or (plist-get p :density) 0)) points)))))
    (dolist (p points)
      (puthash (cons (plist-get p :dte) (plist-get p :price)) p cells)
      (unless (gethash (plist-get p :dte) summaries)
        (puthash (plist-get p :dte) p summaries)))
    (let* ((matrix (vconcat
                    (mapcar (lambda (dte)
                              (vconcat (mapcar (lambda (price)
                                                 (or (plist-get (gethash (cons dte price) cells) :density) 0)) prices)))
                            dtes)))
           (y-at (lambda (v) (financial-chart-3d--r3 (+ height (* height (/ v max-y))))))
           (tooltips (vconcat (mapcar (lambda (p)
                                        (format "%s  %s DTE\nPrice %.4f  Density %.7g\nCumulative %.1f%%  Forward %.3f\n%s  Below spot %.1f%%"
                                                (plist-get p :expiry) (plist-get p :dte) (plist-get p :price)
                                                (plist-get p :density) (* 100 (plist-get p :cumulative))
                                                (or (plist-get p :forward) 0) (plist-get p :quantile_band)
                                                (* 100 (or (plist-get p :prob_below_spot) 0)))) points))))
      (vconcat
       (list (financial-chart-3d--axes "axes" (- w) w (* 2 height) (- d) d))
       (list (list :id "density" :type "heightfield" :x (vector (- w) w) :z (vector (- d) d)
                   :base (financial-chart-3d--r3 (- height))
                   :y_scale (financial-chart-3d--r3 (/ height max-y)) :heights matrix
                   :low_color "#3b528b" :high_color "#fde725" :color_range (vector 0 max-y)
                   :tooltips tooltips :data (vconcat points)))
       (list (list :id "forward" :type "segments" :color "#ffffff"
                   :segments (financial-chart-3d-options--density-trace prices dtes matrix summaries :forward w d y-at))
             (list :id "spot" :type "segments" :color "#ffb74d"
                   :segments (if (numberp spot)
                                 (let ((spot-summaries (make-hash-table :test #'equal)))
                                   (dolist (dte dtes)
                                     (puthash dte (list :spot spot) spot-summaries))
                                   (financial-chart-3d-options--density-trace prices dtes matrix spot-summaries :spot w d y-at)) []))
             (list :id "quantile-p05" :type "segments" :color "#42a5f5"
                   :segments (financial-chart-3d-options--density-trace prices dtes matrix summaries :p05 w d y-at))
             (list :id "quantile-p95" :type "segments" :color "#42a5f5"
                   :segments (financial-chart-3d-options--density-trace prices dtes matrix summaries :p95 w d y-at))
             (list :id "quantile-p25" :type "segments" :color "#ab47bc"
                   :segments (financial-chart-3d-options--density-trace prices dtes matrix summaries :p25 w d y-at))
             (list :id "quantile-p75" :type "segments" :color "#ab47bc"
                   :segments (financial-chart-3d-options--density-trace prices dtes matrix summaries :p75 w d y-at)))))))

;; (financial-chart-3d-options-marks :: mixed)
(defconst financial-chart-3d-options-marks
  '(("fc-greeks3d" . financial-chart-3d-options--greeks-mark)
    ("fc-pnl3d" . financial-chart-3d-options--pnl-mark)
    ("fc-pop3d" . financial-chart-3d-options--pop-mark)
    ("fc-density3d" . financial-chart-3d-options--density-mark))
  "The options surface marks this file adds to graphics.el: (MARK . FUNCTION).")

;; (financial-chart-3d-options--register-marks :: (function () mixed))
(defun financial-chart-3d-options--register-marks ()
  "Register `financial-chart-3d-options-marks' with graphics.el."
  (dolist (m financial-chart-3d-options-marks)
    (graphics-eas-define-mark (car m) (cdr m))))

;; Now when graphics.el is loaded, else when it loads.
(with-eval-after-load 'graphics-eas-marks
  (financial-chart-3d-options--register-marks))

;;; From an invest metric run to bindings

;; (financial-chart-3d-options-with-day :: (function ((or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-options-with-day (rows)
  "ROWS (plists with :dte) each with :day, days from the furthest dte.
The 3D replay steps through :day; rows that carry one keep it."
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((rows (append rows nil))
         (dtes (delq nil (mapcar (lambda (r) (let ((v (plist-get r :dte))) (and (numberp v) v))) rows)))
         (furthest (and dtes (apply #'max dtes))))
    (vconcat (mapcar (lambda (r)
                       (if (or (plist-get r :day) (not (numberp (plist-get r :dte)))) r
                         (append r (list :day (- furthest (plist-get r :dte))))))
                     rows))))

;; (financial-chart-3d-options-bindings :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options-bindings (template output &rest slots)
  "Bindings for options TEMPLATE from invest metric run OUTPUT.
OUTPUT is the metric's JSON as a plist (docs/3d-options.md): its :rows
become `data' (with :day added where missing,
`financial-chart-3d-options-with-day'), :params :spot becomes `spot'
\(null without one)
and :title `title'.  SLOTS (a plist such as (:greek \"vega\")) are
added last and win."
  (cl-check-type template (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type slots (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (unless (member template financial-chart-3d-options-templates)
    (signal 'financial-chart-invalid-data
            (list (format "No options surface template %S; templates: %s" template
                          (string-join financial-chart-3d-options-templates ", "))
                  :code "unknown_template" :index nil :field "template")))
  (let* ((rows (plist-get output :rows))
         (params (plist-get output :params))
         (spot (plist-get params :spot))
         (bindings (list :data (financial-chart-3d-options-with-day rows))))
    (unless (and rows (> (length rows) 0))
      (signal 'financial-chart-invalid-data
              (list (format "%s needs the metric's rows" template) :code "empty_grid" :index nil :field "rows")))
    ;; No spot is null: the templates' spot rule then draws nothing.
    (setq bindings (plist-put bindings :spot (if (numberp spot) spot :null)))
    (when (stringp (plist-get output :title)) (setq bindings (plist-put bindings :title (plist-get output :title))))
    (cl-loop for (k v) on slots by #'cddr do (setq bindings (plist-put bindings k v)))
    bindings))

(declare-function financial-chart-3d-metric-entries "financial-chart-3d" (output))

;; (financial-chart-3d-options-metric-adapters :: mixed)
(defconst financial-chart-3d-options-metric-adapters
  '(("opt.greeks_grid" "greeks-surface" financial-chart-3d-options--from-grid)
    ("opt.payoff_grid" "position-pnl-surface" financial-chart-3d-options--from-grid)
    ("opt.pop_grid" "pop-surface" financial-chart-3d-options--from-grid)
    ("opt.risk_neutral_density" "density-surface" financial-chart-3d-options--from-density)
    ("opt.implied_forward" "density-surface" financial-chart-3d-options--from-forward))
  "The options surfaces' metric adapters, (METRIC-ID TEMPLATE FUNCTION):
`financial-chart-3d-bindings-from-metric' calls them.")

;; (financial-chart-3d-options-grid-fields :: mixed)
(defconst financial-chart-3d-options-grid-fields
  '(("greeks-surface" :spot :dte) ("position-pnl-surface" :spot :dte) ("pop-surface" :strike :dte))
  "The grid coordinates every row of each template's metric carries, numbers.")

;; (financial-chart-3d-options--from-grid :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options--from-grid (template output _args)
  "TEMPLATE's bindings from its grid metric's OUTPUT, the envelope as is.
OUTPUT is {metric, title, as_of, params, rows} (docs/3d-options.md);
of a series of entries {as_of, output}, the newest (last) is drawn: a
grid is a snapshot, and its replay runs toward expiry.  Checks the
envelope is the template's metric and every row has its grid fields,
then `financial-chart-3d-options-bindings'; ARGS's slots (:greek,
:metric, :spot, :title) are added last."
  (cl-check-type template (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((metric (car (seq-find (lambda (a) (equal (nth 1 a) template))
                                financial-chart-3d-options-metric-adapters)))
         (entries (financial-chart-3d-metric-entries output))
         (index (1- (length entries)))
         (output (plist-get (car (last entries)) :output))
         (named (plist-get output :metric))
         (fields (cdr (assoc template financial-chart-3d-options-grid-fields))))
    (unless (keywordp (car-safe output))
      (financial-chart--invalid index "output" "not_an_envelope" "%s output must be {params, rows}" metric))
    (when (and (stringp named) (not (equal named metric)))
      (financial-chart--invalid index "metric" "wrong_metric" "%s draws %s output, not %s" template metric named))
    (seq-do-indexed
     (lambda (row i)
       (dolist (f fields)
         (unless (numberp (plist-get row f))
           (financial-chart--invalid i (substring (symbol-name f) 1) "missing_field"
                                     "every %s row needs a number %s" metric (substring (symbol-name f) 1)))))
     (or (plist-get output :rows) []))
    (financial-chart-3d-options-bindings template output)))

;; (financial-chart-3d-options--density-points :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options--density-points (output)
  "Flatten opt.risk_neutral_density OUTPUT to price cells with tooltips."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((prices (append (plist-get output :price_grid) nil))
         (spot (plist-get output :spot))
         (all-rows (append (plist-get output :rows) nil))
         (valid (seq-sort (lambda (a b) (> (plist-get a :dte) (plist-get b :dte)))
                          (seq-filter (lambda (r) (memq (plist-get r :reason) '(nil :null))) all-rows)))
         points)
    (dolist (row valid)
      (let* ((density (append (plist-get row :density) nil))
             (q (plist-get row :quantiles)) (cum 0.0) (prev 0.0) (first t) row-points)
        (unless (= (length prices) (length density))
          (financial-chart--invalid nil "density" "grid_length_mismatch"
                                    "density length must match price_grid for %s" (plist-get row :expiry)))
        (cl-loop for price in prices for value in density for i from 0 do
                 (if first (setq first nil)
                   (setq cum (+ cum (* 0.5 (+ prev value) (- price (nth (1- i) prices))))))
                 (setq prev value)
                 (push (list :expiry (plist-get row :expiry) :dte (plist-get row :dte)
                             :price price :density value :cumulative cum :forward (plist-get row :forward)
                             :spot spot
                             :prob_below_spot (plist-get row :prob_below_spot)
                             :p05 (plist-get q :p05) :p10 (plist-get q :p10) :p25 (plist-get q :p25)
                             :p50 (plist-get q :p50) :p75 (plist-get q :p75) :p90 (plist-get q :p90)
                             :p95 (plist-get q :p95)
                             :quantile_band (cond ((<= price (plist-get q :p05)) "below p05")
                                                  ((<= price (plist-get q :p25)) "p05-p25")
                                                  ((<= price (plist-get q :p75)) "p25-p75")
                                                  ((<= price (plist-get q :p95)) "p75-p95")
                                                  (t "above p95"))) row-points))
        (setq points (nconc points (nreverse row-points)))))
    (list :data (vconcat points) :price_grid (vconcat prices) :spot (or spot :null)
          :subtitle (let ((empty (seq-remove (lambda (r) (memq (plist-get r :reason) '(nil :null))) all-rows)))
                      (if empty (concat "Skipped empty expiries: "
                                        (string-join (mapcar (lambda (r) (format "%s (%s)" (plist-get r :expiry)
                                                                                  (plist-get r :reason))) empty) ", ")) ""))
          )))

;; (financial-chart-3d-options--from-density :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-3d-options--from-density (_template output args)
  "Bindings from opt.risk_neutral_density OUTPUT."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type args (or null list vector hash-table record))
  (let* ((entries (financial-chart-3d-metric-entries output))
         (out (plist-get (car (last entries)) :output))
         (bindings (financial-chart-3d-options--density-points out)))
    (when (stringp (plist-get args :title))
      (setq bindings (plist-put bindings :title (plist-get args :title))))
    bindings))

;; (financial-chart-3d-options--from-forward :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options--from-forward (_template output _args)
  "Bindings for the implied forward curve from opt.implied_forward OUTPUT."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let* ((entries (financial-chart-3d-metric-entries output))
         (out (plist-get (car (last entries)) :output))
         (rows (seq-filter (lambda (r) (memq (plist-get r :reason) '(nil :null)))
                           (append (plist-get out :rows) nil))))
    (list :data (vconcat (mapcar (lambda (r) (list :expiry (plist-get r :expiry) :dte (plist-get r :dte)
                                                  :price (plist-get r :forward) :density 0.0 :cumulative 0.0
                                                  :forward (plist-get r :forward) :quantile_band "forward")) rows))
          :price_grid [] :spot (or (plist-get out :spot) :null)
          :subtitle "Implied forward curve")))

;;;###autoload
;; (financial-chart-3d-options-show :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-options-show (template bindings)
  "Show options TEMPLATE with BINDINGS: in 3D, else in 2D.
With graphics.el the 3D variant (\"fc3d/TEMPLATE\") opens in a
graphics.el buffer; without it the 2D template opens in an eas buffer.
Returns the view."
  (cl-check-type template (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type bindings (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if (and (fboundp 'financial-chart-3d-available-p) (financial-chart-3d-available-p))
      (financial-chart-3d-open template :bindings bindings :show t)
    (require 'eas-mode)
    (let ((view (eas-view-open template :bindings bindings :id (concat "fc/" template))))
      (eas-show view)
      view)))

(provide 'financial-chart-3d-options)
;;; financial-chart-3d-options.el ends here
