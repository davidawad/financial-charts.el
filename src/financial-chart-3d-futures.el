;;; financial-chart-3d-futures.el --- futures curves in 3D -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad

;;; Commentary:

;; Adapter and graphics mark for invest-metrics fut.term_structure.
;; A frame has one contract per point; a sequence of metric outputs is
;; replayed across contract tenor (x) and snapshot time (z).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(eval-and-compile
  (eval '(progn
           (declare-function financial-chart-3d--opt "financial-chart-3d" (graphics name &optional default))
           (declare-function financial-chart-3d--field "financial-chart-3d" (graphics channel default))
           (declare-function financial-chart-3d--value "financial-chart-3d" (row key))
           (declare-function financial-chart-3d--domain "financial-chart-3d" (rows))
           (declare-function financial-chart--invalid "financial-chart" (index field code format-string &rest args))
           (declare-function financial-chart-3d--replay "financial-chart-3d" (graphics rows field mark))
           (declare-function financial-chart-3d-metric-entries "financial-chart-3d" (output))
           (declare-function financial-chart-3d-metric-stamp "financial-chart-3d" (entry args keys &optional default))
           (declare-function financial-chart-3d-metric-get "financial-chart-3d" (object &rest keys))
           (declare-function financial-chart-3d-metric-list "financial-chart-3d" (v))
           (declare-function eas-register-adapter "eas-data" (name &rest properties))
           (declare-function eas-data-make "eas-data" (rows &optional schema))
           (declare-function eas-template-get "eas-template" (name)))))

;; (financial-chart-3d-futures--get :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) &rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--get (object &rest keys)
  "First non-nil field among KEYS in OBJECT."
  (cl-check-type object (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type keys (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (seq-some (lambda (key) (financial-chart-3d-metric-get object key)) keys))

;; (financial-chart-3d-futures--shape-price :: (function (number) number))
(defun financial-chart-3d-futures--shape-price (price)
  "Return PRICE unchanged for exact numeric shape comparisons."
  (cl-check-type price number)
  (+ price 0))

;; (financial-chart-3d-futures--shape :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--shape (contracts)
  "Infer the curve shape from tenor-sorted CONTRACTS."
  (cl-check-type contracts (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let (;; (moves :: (list number))
        (moves nil))
    (dotimes (i (1- (length contracts)))
      (let ((a (nth i contracts))
            (b (nth (1+ i) contracts)))
        (push (- (financial-chart-3d-futures--shape-price (plist-get b :price))
                 (financial-chart-3d-futures--shape-price (plist-get a :price)))
              moves)))
    (cond ((= (length contracts) 1) "single")
          ((seq-every-p (lambda (v) (> v 1e-9)) moves) "contango")
          ((seq-every-p (lambda (v) (< v -1e-9)) moves) "backwardation")
          ((seq-every-p (lambda (v) (<= (abs v) 1e-9)) moves) "flat")
          (t "mixed"))))

;; (financial-chart-3d-futures--years :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--years (expiry as-of)
  "Calendar years from AS-OF to EXPIRY, or nil when either is not a date."
  (cl-check-type expiry (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type as-of (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (when (and (stringp expiry) (stringp as-of)
             (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)" expiry))
    (let* ((year (string-to-number (match-string 1 expiry)))
           (month (string-to-number (match-string 2 expiry)))
           (day (string-to-number (match-string 3 expiry))))
      (when (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)" as-of)
        (let ((expiry-time (encode-time 0 0 12 day month year t))
              (as-of-time (encode-time 0 0 12
                                       (string-to-number (match-string 3 as-of))
                                       (string-to-number (match-string 2 as-of))
                                       (string-to-number (match-string 1 as-of)) t)))
          ;; invest-metrics uses ACT/365 for expiry-derived tenor.
          (/ (- (float-time expiry-time) (float-time as-of-time)) (* 365.0 86400.0)))))))

;; (financial-chart-3d-futures--row-p :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--row-p (row)
  "Non-nil when ROW is a futures-curve row: a plist with a :kind."
  (cl-check-type row (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (and (keywordp (car-safe row)) (stringp (plist-get row :kind))))

;; (financial-chart-3d-futures--normalized :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--normalized (value)
  "VALUE's futures-curve rows as a list when it already holds rows, else nil.
VALUE is rows in any shape eas hands an adapter: a list or vector of
row plists, data/v1 {schema, rows} or Vega-Lite inline {values}."
  (cl-check-type value (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((rows (cond ((and (keywordp (car-safe value)) (plist-member value :rows)
                          (plist-member value :schema))
                     (plist-get value :rows))
                    ((and (keywordp (car-safe value)) (plist-member value :values))
                     (plist-get value :values))
                    ((financial-chart-3d-futures--row-p value) nil)
                    (t value))))
    (when (and (sequencep rows) (not (stringp rows)) (> (length rows) 0)
               (seq-every-p #'financial-chart-3d-futures--row-p rows))
      (append rows nil))))

;; (financial-chart-3d-futures-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures-rows (output &optional as-of)
  "Rows for OUTPUT of fut.term_structure, optionally stamped at AS-OF.
OUTPUT is one metric result or a sequence of {time, output} snapshots.
The metric result has {spot?, rate?, as_of?, contracts}; contracts have
{expiry|years, price, ...}.  Consecutive contracts also receive spread
and annualized_roll, calculated from their prices and tenor gap when
those fields are absent.  OUTPUT that is already these rows (a list,
vector, data/v1 or {values}) comes back as they are, a vector."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type as-of (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (if-let* ((normalized (financial-chart-3d-futures--normalized output)))
      (vconcat normalized)
    (financial-chart-3d-futures--metric-rows output as-of)))

;; (financial-chart-3d-futures--metric-rows :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--metric-rows (output as-of)
  "Rows for fut.term_structure OUTPUT stamped at AS-OF.
See `financial-chart-3d-futures-rows'."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type as-of (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((entries (financial-chart-3d-metric-entries output))
        ;; (rows :: (list mixed))
        (rows nil))
    (unless (listp entries)
      (signal 'wrong-type-argument (list 'listp entries)))
    (dotimes (si (length entries))
      (let* ((entry (nth si entries))
             (result (plist-get entry :output))
             (date (or (financial-chart-3d-metric-stamp entry nil '(:time :as_of :date))
                       (financial-chart-3d-metric-get result :as_of) as-of "snapshot"))
             (spot (financial-chart-3d-metric-get result :spot))
             (rate (financial-chart-3d-metric-get result :rate))
             (contracts (financial-chart-3d-metric-list
                         (financial-chart-3d-metric-get result :contracts)))
             (spot-row nil)
             (contract-rows nil))
        (unless contracts
          (financial-chart--invalid si "contracts" "missing_contracts"
                                    "fut.term_structure output needs a non-empty contracts array"))
        (unless (listp contracts)
          (signal 'wrong-type-argument (list 'listp contracts)))
        (let ((prepared nil))
          (dotimes (ci (length contracts))
            (let* ((c (nth ci contracts))
                   (expiry (financial-chart-3d-metric-get c :expiry))
                   (years (or (financial-chart-3d-metric-get c :years)
                              (financial-chart-3d-futures--years expiry date)))
                   (price (financial-chart-3d-futures--get c :price :mark :last)))
              (unless (numberp years)
                (financial-chart--invalid ci "years" "missing_years"
                                          "each futures contract needs years or an expiry date and snapshot date"))
              (unless (> years 0)
                (financial-chart--invalid ci "years" "expired_contract"
                                          "futures contract tenor must be positive"))
              (unless (numberp price)
                (financial-chart--invalid ci "price" "missing_price"
                                          "each futures contract needs a numeric price"))
              (setq prepared
                    (append prepared
                            (list (list :contract c :years years :price price :expiry expiry))))))
          (let* ((ordered (sort prepared (lambda (a b) (< (plist-get a :years) (plist-get b :years)))))
                 (shape (or (financial-chart-3d-metric-get result :shape)
                            (financial-chart-3d-futures--shape ordered)))
                 (pairs (make-hash-table :test 'eq)))
            (dotimes (ci (max 0 (1- (length ordered))))
              (let ((a (nth ci ordered))
                    (b (nth (1+ ci) ordered)))
                (when (= (plist-get a :years) (plist-get b :years))
                  (financial-chart--invalid (1+ ci) "years" "duplicate_expiry"
                                            "futures contracts must have distinct expiries"))))
            (when (and spot (numberp spot))
              (setq spot-row (list :kind "spot" :time date :years 0.0 :price spot :basis 0.0 :spot spot :shape shape)))
            (dotimes (ci (max 0 (1- (length ordered))))
              (let* ((a (nth ci ordered))
                     (b (nth (1+ ci) ordered))
                     (spread (- (plist-get b :price) (plist-get a :price)))
                     (gap (- (plist-get b :years) (plist-get a :years)))
                     ;; Match fut.term_structure's annualized roll: the
                     ;; logarithmic deferred/near ratio, signed positive
                     ;; for backwardation and negative for contango.
                     (roll (if (and (> gap 0) (> (plist-get a :price) 0)
                                    (> (plist-get b :price) 0))
                               (/ (log (/ (float (plist-get a :price))
                                          (plist-get b :price))) gap)
                             0.0)))
                (puthash a (list spread roll) pairs)))
            (dolist (p ordered)
              (let* ((c (plist-get p :contract)) (years (plist-get p :years))
                     (price (plist-get p :price))
                     (basis (or (financial-chart-3d-futures--get c :basis)
                                (and (numberp spot) (- price spot))))
                     (carry (or (financial-chart-3d-futures--get c :carry)
                                (and (numberp spot) (> spot 0) (> price 0) (> years 0)
                                     (/ (log (/ (float price) spot)) years))))
                     (yield (or (financial-chart-3d-futures--get c :implied_yield)
                                (and (numberp rate) (numberp carry) (- rate carry))))
                     (pair (gethash p pairs))
                     (spread (car pair))
                     (roll (cadr pair)))
                (push (list :kind "contract" :time date :shape shape
                            :symbol (or (financial-chart-3d-metric-get c :symbol) (financial-chart-3d-metric-get c :contract) :null)
                            :expiry (or (financial-chart-3d-metric-get c :expiry) :null)
                            :years years :price price :mark (or (financial-chart-3d-futures--get c :mark) price)
                            :bid (or (financial-chart-3d-futures--get c :bid) :null)
                            :ask (or (financial-chart-3d-futures--get c :ask) :null)
                            :oi (or (financial-chart-3d-futures--get c :oi :open_interest) :null)
                            :volume (or (financial-chart-3d-futures--get c :volume) :null)
                            :basis (or basis :null) :carry (or carry :null)
                            :implied_yield (or yield :null)
                            :spread_to_next (or spread :null)
                            :roll_to_next (or roll :null)
                            :annualized_roll (or roll :null)
                            :roll_sign (cond ((and (numberp spread) (> spread 1e-9)) "contango")
                                             ((and (numberp spread) (< spread -1e-9)) "backwardation")
                                             (t "flat"))) contract-rows)))
            (setq rows (append rows
                               (if spot-row (list spot-row) nil)
                               (nreverse contract-rows)))))))
    (vconcat rows)))

;; (financial-chart-3d-futures--tooltip :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--tooltip (r)
  "Tooltip text for contract row R."
  (cl-check-type r (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (let ((g (lambda (k) (or (financial-chart-3d--value r k) "-"))))
    (format "%s %s  %.2fy  price %s basis %s\nbid %s ask %s mark %s  OI %s vol %s\ncarry %s implied yield %s roll to next %s"
            (or (financial-chart-3d--value r :symbol) "contract")
            (or (financial-chart-3d--value r :expiry) "") (plist-get r :years)
            (funcall g :price) (funcall g :basis) (funcall g :bid) (funcall g :ask) (funcall g :mark)
            (funcall g :oi) (funcall g :volume) (funcall g :carry) (funcall g :implied_yield)
            (funcall g :roll_to_next))))

;; (financial-chart-3d-futures--x :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number string)) mixed))
(defun financial-chart-3d-futures--x (x low high width)
  "Map X from LOW..HIGH to the chart's horizontal extent WIDTH."
  (cl-check-type x (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type low (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type high (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type width (or null number string))
  (+ (- width) (* (/ (- x low) (float (- high low))) (* 2 width))))

;; (financial-chart-3d-futures--y :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number string)) mixed))
(defun financial-chart-3d-futures--y (y low high height)
  "Map Y from LOW..HIGH to chart HEIGHT."
  (cl-check-type y (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type low (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type high (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type height (or null number string))
  (* (float height) (/ (- y low) (float (- high low)))))

;; (financial-chart-3d-futures--z :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) number) number))
(defun financial-chart-3d-futures--z (date dates depth)
  "Map DATE in DATES to chart depth DEPTH."
  (cl-check-type date (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type dates (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type depth number)
  (let ((i (or (cl-position date dates :test #'equal) 0)))
    (- depth (* (/ i (float (max 1 (1- (length dates))))) (* 2 depth)))))

;; (financial-chart-3d-futures--primitives :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-futures--primitives (graphics rows)
  "Draw futures ROWS as points and ribbons; GRAPHICS is the x-eas configuration."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (let* ((xk (financial-chart-3d--field graphics "x" "years"))
         (yk (financial-chart-3d--field graphics "y" "price"))
         (zk (financial-chart-3d--field graphics "z" "time"))
         (ck (financial-chart-3d--field graphics "color" "roll_sign"))
         (domain (financial-chart-3d--domain rows))
         (contracts (seq-filter (lambda (r) (equal (plist-get r :kind) "contract")) rows))
         (scale-rows (seq-filter (lambda (r) (and (numberp (plist-get r xk))
                                                  (numberp (plist-get r yk)))) domain))
         (dates (delete-dups (mapcar (lambda (r) (plist-get r zk)) domain)))
         (extent (financial-chart-3d--opt graphics "extent" [12 12]))
         (w (/ (float (aref extent 0)) 2.0))
         (d (/ (float (aref extent 1)) 2.0))
         (xs (mapcar (lambda (r) (plist-get r xk)) scale-rows))
         (ys (mapcar (lambda (r) (plist-get r yk)) scale-rows))
         (xmin (apply #'min 0 xs))
         (xmax (max 1e-9 (apply #'max 0 xs)))
         (ymin (apply #'min ys))
         (ymax (max (+ ymin 1e-9) (apply #'max ys)))
         (height (financial-chart-3d--opt graphics "height" 8))
         (colors (financial-chart-3d--opt graphics "colors"))
         (points nil) (tips nil) (data nil) (point-colors nil)
         (curve nil) (curve-colors nil) (roll nil) (spot-lines nil))
    (dolist (date dates)
      (let ((at (sort (seq-filter (lambda (r) (equal (plist-get r zk) date)) contracts)
                      (lambda (a b) (< (plist-get a xk) (plist-get b xk))))))
        ;; (var at :: (list mixed))
        (progn
        (dolist (r at)
          (push (vector (financial-chart-3d-futures--x (plist-get r xk) xmin xmax w)
                        (financial-chart-3d-futures--y (plist-get r yk) ymin ymax height)
                        (financial-chart-3d-futures--z date dates d))
                points)
          (push (or (plist-get colors (intern (concat ":" (plist-get r ck)))) "#4c78a8") point-colors)
          (push (financial-chart-3d-futures--tooltip r) tips)
          (push r data))
        (dotimes (i (max 0 (1- (length at))))
          (let* ((a (nth i at))
                 (b (nth (1+ i) at))
                 (x0 (financial-chart-3d-futures--x (plist-get a xk) xmin xmax w))
                 (x1 (financial-chart-3d-futures--x (plist-get b xk) xmin xmax w))
                 (y0 (financial-chart-3d-futures--y (plist-get a yk) ymin ymax height))
                 (y1 (financial-chart-3d-futures--y (plist-get b yk) ymin ymax height))
                 (z (financial-chart-3d-futures--z date dates d))
                 (roll-rate (or (plist-get a :annualized_roll) 0)))
            (push (vector x0 y0 z x1 y1 z) curve)
            (push (vector x0 (+ y0 (* 0.7 roll-rate)) z
                          x1 (+ y1 (* 0.7 roll-rate)) z) roll)
            (push (or (plist-get colors (intern (concat ":" (plist-get a ck)))) "#4c78a8")
                  curve-colors))))
        (let ((spot (seq-find (lambda (r) (and (equal (plist-get r :kind) "spot")
                                                (equal (plist-get r zk) date))) rows)))
          (when spot
            (let ((y (financial-chart-3d-futures--y (plist-get spot yk) ymin ymax height))
                  (z (financial-chart-3d-futures--z date dates d)))
              (push (vector (- w) y z w y z) spot-lines))))))
    (list (list :id "contracts" :type "points" :points (vconcat (nreverse points))
                :colors (vconcat (nreverse point-colors)) :size 3
                :tooltips (vconcat (nreverse tips)) :data (vconcat (nreverse data)))
          (list :id "curve" :type "segments" :segments (vconcat (nreverse curve))
                :colors (vconcat (nreverse curve-colors)))
          (list :id "annualized-roll" :type "segments" :segments (vconcat (nreverse roll))
                :color "#eeca3b")
          (list :id "spot-reference" :type "segments" :segments (vconcat (nreverse spot-lines))
                :color "#ffffff"))))

;; (financial-chart-3d-futures--mark :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number (list mixed) (vector mixed))) mixed))
(defun financial-chart-3d-futures--mark (graphics rows)
  "Replay futures ROWS by snapshot time."
  (cl-check-type graphics (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type rows (or null number symbol string list cons vector hash-table marker buffer process frame window overlay char-table record function))
  (financial-chart-3d--replay graphics rows "time" #'financial-chart-3d-futures--primitives))

;; (financial-chart-3d-futures--from-metric :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed)) (or nil (list mixed) (vector mixed) hash-table record)) mixed))
(defun financial-chart-3d-futures--from-metric (_template output args)
  "futures-curve bindings from fut.term_structure OUTPUT and optional ARGS."
  (cl-check-type output (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
  (cl-check-type args (or null list vector hash-table record))
  (let* ((rows (financial-chart-3d-futures-rows output (plist-get args :as_of)))
         (shape (or (and (> (length rows) 0) (plist-get (aref rows 0) :shape)) "single")))
    (append (list :data rows :title (or (plist-get args :title) (format "Futures curve · %s" shape)))
            (and (plist-get args :measure) (list :measure (plist-get args :measure))))))

;; (financial-chart-3d-futures-marks :: mixed)
(defconst financial-chart-3d-futures-marks
  '(("fc-futures-curve3d" . financial-chart-3d-futures--mark))
  "The futures curve's 3D mark.")

;; (financial-chart-3d-futures--register-marks :: (function (&rest (or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-3d-futures--register-marks (&rest _args)
  (when (featurep 'graphics-eas-marks)
    (remove-hook 'after-load-functions #'financial-chart-3d-futures--register-marks)
    (dolist (mark financial-chart-3d-futures-marks)
      (funcall (intern "graphics-eas-define-mark") (car mark) (cdr mark)))
    t))
(unless (financial-chart-3d-futures--register-marks)
  (add-hook 'after-load-functions #'financial-chart-3d-futures--register-marks))

;; (financial-chart-3d-futures-metric-adapters :: mixed)
(defconst financial-chart-3d-futures-metric-adapters
  '(("fut.term_structure" "futures-curve" financial-chart-3d-futures--from-metric))
  "Adapter for invest-metrics fut.term_structure.")

(eas-register-adapter
 "invest/futures-curve"
 :doc "fut.term_structure output or its normalized futures-curve rows."
 :example (plist-get (eas-template-get "futures-curve") :example)
 :convert (lambda (value)
            ;; The open path hands back what it was given: data/v1 as it
            ;; is, rows (list, vector, {values}) as rows; only a metric
            ;; output is adapted.
            (if (and (keywordp (car-safe value)) (plist-member value :schema) (plist-member value :rows))
                value
              (eas-data-make (financial-chart-3d-futures-rows value)))))

(provide 'financial-chart-3d-futures)
;;; financial-chart-3d-futures.el ends here
