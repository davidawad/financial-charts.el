;;; financial-chart-3d-rates-test.el --- 3D rates and credit charts -*- lexical-binding: t; -*-

;;; Commentary:

;; `make test-3d' runs these with financial-chart-3d-test.el.  The
;; fixtures (test/fixtures/3d/rates/, the templates' examples) are
;; invest-metrics output, null inputs left out; the first tests check
;; them against the metrics' own rules, so the adapters are tested on
;; what the metrics emit.  Goldens and the gallery page are checked for
;; every variant, these included, by financial-chart-3d-test.el.

;;; Code:

(require 'ert)
(require 'financial-chart-test-support)
(require 'financial-chart-3d)
(require 'financial-chart-3d-rates)
(require 'graphics-eas)
(financial-chart-3d--ensure)

(defun financial-chart-3d-rates-test--data (name)
  "The data of rates template NAME's example (test/fixtures/3d/rates/)."
  (append (plist-get (eas-json-read-file
                      (expand-file-name (format "test/fixtures/3d/rates/%s.data.json" name)
                                        financial-chart-test-root))
                     :data)
          nil))

(defun financial-chart-3d-rates-test--near (a b &optional eps)
  "Non-nil when A and B are within EPS (default 1e-9 relative)."
  (<= (abs (- a b)) (* (or eps 1e-9) (max 1.0 (abs a) (abs b)))))

(defun financial-chart-3d-rates-test--prim (prims id)
  "The primitive ID among PRIMS."
  (seq-find (lambda (p) (equal (plist-get p :id) id)) prims))

;;; The fixtures are what the metrics emit

(ert-deftest financial-chart-3d-rates-fixtures-follow-the-metrics ()
  ;; fi.nss_fit: the mean rate; fi.curve_regime: -1, 0, 1 by the ends;
  ;; fi.forward_path: the last forward; fi.rolldown_carry: ytm * t bps.
  (dolist (e (financial-chart-3d-rates-test--data "yield-curve"))
    (let* ((nss (plist-get e :nss_fit))
           (rates (append (plist-get (plist-get nss :inputs) :curve_rates) nil)))
      (should (equal (plist-get nss :key) "nss_fit"))
      (should (financial-chart-3d-rates-test--near (plist-get nss :value) (/ (apply #'+ rates) (length rates))))
      (should (equal (cdr (assoc (round (plist-get (plist-get e :curve_regime) :value))
                                 financial-chart-3d-rates-regimes))
                     (financial-chart-3d-rates-regime rates)))
      (when-let* ((fwd (plist-get e :forward_path)))
        (should (= (plist-get fwd :value) (car (last (append (plist-get (plist-get fwd :inputs) :forward_rates) nil))))))
      (seq-doseq (c (plist-get e :rolldown_carry))
        (let ((in (plist-get c :inputs)))
          (should (financial-chart-3d-rates-test--near
                   (plist-get c :value) (* (plist-get in :ytm) (plist-get in :horizon_years) 10000)))))))
  ;; fi.spread_pctile: the share of the history at or below the spread.
  (dolist (mc (financial-chart-3d-rates-test--data "credit-spreads"))
    (let* ((in (plist-get mc :inputs)) (x (plist-get in :spread_bps))
           (h (append (plist-get in :spread_history_bps) nil)))
      (should (financial-chart-3d-rates-test--near
               (plist-get mc :value) (/ (* 100.0 (seq-count (lambda (v) (<= v x)) h)) (length h))))))
  ;; fi.krd: the sum of the key-rate durations; fi.dv01: price * duration / 1e4.
  (dolist (e (financial-chart-3d-rates-test--data "key-rate-durations"))
    (let ((krd (plist-get e :krd)) (dv01 (plist-get e :dv01)))
      (should (financial-chart-3d-rates-test--near
               (plist-get krd :value) (apply #'+ (append (plist-get (plist-get krd :inputs) :key_rate_shocks) nil))))
      (should (financial-chart-3d-rates-test--near
               (plist-get dv01 :value) (* (plist-get (plist-get dv01 :inputs) :price)
                                          (plist-get (plist-get dv01 :inputs) :duration) 1e-4)))))
  ;; credit.cds_isda_implied_hazard_pd: one node per quoted maturity, PD rising.
  (dolist (e (financial-chart-3d-rates-test--data "cds-term-structure"))
    (let ((curve (append (plist-get (plist-get e :output) :curve) nil)))
      (should (equal (mapcar (lambda (n) (plist-get n :maturity)) curve)
                     (mapcar (lambda (s) (plist-get s :maturity)) (plist-get (plist-get e :input) :spreads))))
      (should (equal (plist-get (plist-get e :output) :as_of) (plist-get (plist-get e :input) :as_of)))
      (cl-loop for (a b) on curve while b
               do (should (< (plist-get a :cumulative_default_probability)
                             (plist-get b :cumulative_default_probability)))))))

;;; Adapters

(ert-deftest financial-chart-3d-rates-curve-rows ()
  (let* ((history (financial-chart-3d-rates-test--data "yield-curve"))
         (rows (financial-chart-3d-rates-curve-rows history))
         (spot (seq-filter (lambda (r) (equal (plist-get r :kind) "spot")) rows))
         (forward (seq-filter (lambda (r) (equal (plist-get r :kind) "forward")) rows))
         (at (lambda (date tenor) (seq-find (lambda (r) (and (equal (plist-get r :date) date)
                                                             (= (plist-get r :tenor) tenor)))
                                            spot))))
    (should (= (length spot) (* 16 10)))
    (should (= (length forward) 7))
    (should (equal (plist-get (funcall at "2023-06-30" 0.25) :yield) 5.43))
    (should (equal (plist-get (funcall at "2023-06-30" 0.25) :tenor_label) "3M"))
    (should (equal (plist-get (funcall at "2023-06-30" 10.0) :tenor_label) "10Y"))
    ;; Inverted from 2022's last quarter to 2024's third, as the metric says.
    (should (equal (delete-dups (mapcar (lambda (r) (cons (plist-get r :date) (plist-get r :regime))) spot))
                   (mapcar (lambda (e) (cons (plist-get e :as_of)
                                             (if (member (plist-get e :as_of)
                                                         '("2022-12-30" "2023-03-31" "2023-06-30" "2023-09-29"
                                                           "2023-12-29" "2024-03-28" "2024-06-28" "2024-09-30"))
                                                 "inverted" "normal")))
                           history)))
    ;; Carry only where rolldown_carry was given: the last date.
    (should (equal (delete-dups (mapcar (lambda (r) (plist-get r :date))
                                        (seq-filter (lambda (r) (numberp (plist-get r :carry_bps))) spot)))
                   '("2025-12-31")))
    (should (equal (plist-get (funcall at "2025-12-31" 10.0) :carry_bps) 103.0))
    ;; Flat rows pass through.
    (should (equal (financial-chart-3d-rates-curve-rows rows) rows))))

(ert-deftest financial-chart-3d-rates-curve-rows-read-a-verbatim-output ()
  ;; As `invest metric run fi.nss_fit' prints it: every input, nulls too.
  (let* ((output (eas-json-parse "{\"calculation\":\"fixed-income metric; rates are decimal unless the field is explicitly in bps\",\"inputs\":{\"annual_debt_service\":null,\"benchmark_spread_bps\":null,\"bid_ask_bps\":null,\"bill_days\":null,\"bill_discount_rate\":null,\"bill_price\":null,\"call_price\":null,\"call_years\":null,\"cash\":null,\"cashflows\":null,\"cds_spread_bps\":null,\"convexity\":null,\"coupon_rate\":null,\"current_price\":null,\"curve_rates\":[0.03,0.04],\"curve_years\":[1.0,2.0],\"default_probability\":null,\"duration\":null,\"ebitda\":null,\"face\":null,\"forward_rates\":null,\"forward_years\":null,\"frequency\":null,\"general_collateral_rate\":null,\"horizon_years\":null,\"inflation_rate\":null,\"interest_expense\":null,\"issue_price\":null,\"key_rate_shocks\":null,\"market_depth\":null,\"net_income\":null,\"nominal_yield\":null,\"par_yield\":null,\"price\":null,\"principal\":null,\"psa\":null,\"rating\":null,\"real_yield\":null,\"recovery_rate\":null,\"reinvest_rate\":null,\"repo_rate\":null,\"revenue\":null,\"spread_bps\":null,\"spread_history_bps\":null,\"tax_exempt\":null,\"tax_rate\":null,\"total_debt\":null,\"treasury_yield\":null,\"years\":null,\"years_held\":null,\"yield_pct\":null,\"ytm\":null},\"key\":\"nss_fit\",\"value\":0.035}"))
         (rows (financial-chart-3d-rates-curve-rows (vector (list :as_of "2026-10-16" :nss_fit output)))))
    (should (equal (mapcar (lambda (r) (list (plist-get r :tenor) (plist-get r :yield) (plist-get r :regime)
                                             (plist-get r :kind) (plist-get r :carry_bps)))
                           rows)
                   '((1.0 3.0 "normal" "spot" :null) (2.0 4.0 "normal" "spot" :null)))))
  ;; The metric's own input, without nss_fit, reads the same.
  (should (equal (length (financial-chart-3d-rates-curve-rows
                          '((:date "2026-10-16" :curve_years [1 2 5] :curve_rates [0.05 0.04 0.03]))))
                 3))
  (should (equal (plist-get (car (financial-chart-3d-rates-curve-rows
                                  '((:date "2026-10-16" :curve_years [1 2 5] :curve_rates [0.05 0.04 0.03]))))
                            :regime)
                 "inverted"))
  (let ((err (should-error (financial-chart-3d-rates-curve-rows '((:nss_fit (:value 1)))) :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "missing_date")))
  (let ((err (should-error (financial-chart-3d-rates-curve-rows
                            '((:as_of "2026-01-02" :curve_years [1 2] :curve_rates [0.03])))
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "bad_curve"))
    (should (equal (plist-get (cddr err) :index) 0))))

(ert-deftest financial-chart-3d-rates-spread-rows ()
  (let ((rows (financial-chart-3d-rates-spread-rows (financial-chart-3d-rates-test--data "credit-spreads"))))
    (should (= (length rows) (* 7 8)))
    (should (equal (delete-dups (mapcar (lambda (r) (plist-get r :rating)) rows))
                   '("AAA" "AA" "A" "BBB" "BB" "B" "CCC")))
    (should (equal (seq-take (mapcar (lambda (r) (plist-get r :tenor_label)) rows) 8)
                   '("1Y" "2Y" "3Y" "5Y" "7Y" "10Y" "20Y" "30Y")))
    (let ((ccc1 (seq-find (lambda (r) (and (equal (plist-get r :rating) "CCC") (= (plist-get r :tenor) 1))) rows)))
      (should (equal (plist-get ccc1 :spread_bps) 820.0))
      (should (equal (plist-get ccc1 :notch) 4))
      ;; Distressed names are wider now than through their history.
      (should (= (plist-get ccc1 :pctile) 100.0))))
  ;; spread_suite's value wins over spread_pctile's input; pctile alone is null.
  (should (equal (financial-chart-3d-rates-spread-rows
                  '((:key "spread_pctile" :value 40.0 :inputs (:rating "A" :years 5 :spread_bps 70.0))
                    (:key "spread_suite" :value 72.5 :inputs (:rating "A" :years 5 :spread_bps 72.5))
                    (:key "spread_suite" :value 120.0 :inputs (:rating "BBB" :years 5))))
                 '((:rating "A" :notch 16 :tenor 5.0 :tenor_label "5Y" :spread_bps 72.5 :pctile 40.0)
                   (:rating "BBB" :notch 13 :tenor 5.0 :tenor_label "5Y" :spread_bps 120.0 :pctile :null))))
  (should (= (financial-chart-3d-rates-notch "bbb-") 12))
  (should (= (financial-chart-3d-rates-notch "NR") 0))
  (let ((err (should-error (financial-chart-3d-rates-spread-rows '((:key "oas" :value 1 :inputs (:rating "A" :years 5))))
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "unknown_metric"))))

(ert-deftest financial-chart-3d-rates-cds-rows ()
  (should (= (- (financial-chart-3d-rates--days "2031-12-20") (financial-chart-3d-rates--days "2026-10-20")) 1887))
  (should (= (financial-chart-3d-rates--days "1970-01-01") 0))
  (should (= (financial-chart-3d-rates--days "2000-03-01") 11017))
  (let* ((data (financial-chart-3d-rates-test--data "cds-term-structure"))
         (rows (financial-chart-3d-rates-cds-rows data)))
    (should (= (length rows) 60))
    (should (equal (delete-dups (mapcar (lambda (r) (plist-get r :tenor)) rows)) '(1.0 2.0 3.0 5.0 7.0 10.0)))
    ;; With the inputs, the value is the quoted par spread.
    (let ((peak (seq-find (lambda (r) (and (equal (plist-get r :as_of) "2026-04-20") (= (plist-get r :tenor) 5))) rows)))
      (should (equal (plist-get peak :spread_bp) 235.0))
      (should (equal (plist-get peak :value) 235.0))
      (should (> (plist-get peak :hazard_bps) 300))
      (should (< 0 (plist-get peak :pd_pct) 100)))
    (should (equal (mapcar (lambda (r) (plist-get r :value)) (financial-chart-3d-rates-cds-rows data "pd_pct"))
                   (mapcar (lambda (r) (plist-get r :pd_pct)) rows)))
    ;; Outputs alone: the hazard rate.
    (let ((alone (financial-chart-3d-rates-cds-rows (mapcar (lambda (e) (plist-get e :output)) data))))
      (should (equal (mapcar (lambda (r) (plist-get r :value)) alone)
                     (mapcar (lambda (r) (plist-get r :hazard_bps)) rows)))
      (should (eq (plist-get (car alone) :spread_bp) :null))))
  (should-error (financial-chart-3d-rates-cds-rows nil "nope") :type 'financial-chart-invalid-data)
  (let ((err (should-error (financial-chart-3d-rates-cds-rows '((:as_of "2026-01-02")))
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "bad_cds"))))

(ert-deftest financial-chart-3d-rates-cds-term-structure-measures-and-buckets ()
  (let* ((output '(:as_of "2026-10-30" :basis "cds_implied_model" :recovery 0.4
                   :discount_rate 0.04 :discount_rate_assumed t :shape "upward"
                   :shape_note "widening" :slopes (:s2s5s_bp 12.0 :s5s10s_bp 8.0)
                   :skipped [(:tenor_years 7 :reason "thin")]
                   :notes ["example"]
                   :tenors [(:tenor_years 2 :maturity "2028-10-20" :par_spread_bp 62.0
                             :hazard_rate 0.0103 :survival 0.9796 :cumulative_pd 0.0204
                             :trades_30d 8 :last_trade_date "2026-10-29" :thin nil)]
                   :buckets [(:label "0-2y" :from_years 0 :to_years 2
                              :forward_hazard 0.0103 :conditional_pd 0.0204 :thin t :floored nil)]))
         (rows (financial-chart-3d-rates-cds-term-rows output "auto"))
         (template (eas-json-read-file
                    (expand-file-name "templates/financial/cds-term-structure.json" financial-chart-test-root))))
    (should (equal financial-chart-3d-rates-cds-measures
                   (append (plist-get (plist-get (plist-get (plist-get template :x-eas) :slots) :measure) :enum)
                           nil)))
    (should (equal (financial-chart-3d-rates-cds-measure rows "auto") "value"))
    (dolist (measure financial-chart-3d-rates-cds-measures)
      (let* ((selected (financial-chart-3d-rates-cds-term-rows output measure))
             (field (financial-chart-3d--key measure)))
        (should (equal (mapcar (lambda (row) (plist-get row :value)) selected)
                       (mapcar (lambda (row) (if (numberp (plist-get row field))
                                                 (plist-get row field) :null)) selected)))))
    (should (equal (plist-get (car rows) :shape_note) "widening"))
    (should (equal (plist-get (cadr rows) :label) "0-2y"))
    (let* ((adapted (eas-data-from "invest/cds-term" (vector output)))
           (data-rows (append (plist-get adapted :rows) nil)))
      (should (equal (plist-get (car data-rows) :shape_note) "widening")))
    (should-error
     (financial-chart-3d-rates-cds-term-rows
      (plist-put (copy-sequence output) :buckets
                 [(:label "0-2y" :from_years 0 :to_years 2 :conditional_pd 0.02)])
      "auto")
     :type 'financial-chart-invalid-data)
    (let* ((geometry (financial-chart-3d-rates--cds-term-geometry
                      '(:encoding (:x (:field "tenor") :z (:field "as_of") :y (:field "value")))
                      (append rows '((:row_kind "bucket" :as_of "2026-10-30"
                                                   :from_years 0 :to_years 2 :value 1.0)))))
           (slabs (financial-chart-3d-rates-test--prim geometry "forward-buckets")))
      (should (= (length (plist-get slabs :boxes)) 2)))
    (should (equal financial-chart-3d-rates-cds-ladder-measures
                   '("model_yield" "model_price" "cds_spread_bp" "expected_loss_per_100" "dv01_usd")))))

(ert-deftest financial-chart-3d-rates-cds-nvda-output-fixtures-match-source ()
  (let* ((directory (expand-file-name "test/fixtures/invest-metrics/credit" financial-chart-test-root))
         (term (eas-json-read-file (expand-file-name "term.json" directory)))
         (ladder (eas-json-read-file (expand-file-name "ladder.json" directory)))
         (golden (eas-json-read-file
                  (expand-file-name "test/fixtures/invest-metrics/golden/credit_curve.json"
                                    financial-chart-test-root)))
         (cases (append (plist-get golden :cases) nil))
         (term-case (seq-find (lambda (c) (and (equal (plist-get c :metric) "credit.cds_term_structure")
                                               (string-match-p "NVDA" (plist-get c :name)))) cases))
         (ladder-case (seq-find (lambda (c) (and (equal (plist-get c :metric) "bond_corp.cds_implied_ladder")
                                                 (string-match-p "NVDA" (plist-get c :name)))) cases))
         (term-expect (plist-get term-case :expect))
         (ladder-expect (plist-get ladder-case :expect))
         (term-rows (financial-chart-3d-rates-cds-term-rows term "auto"))
         (term-bindings (financial-chart-3d-rates--from-cds-term nil term nil))
         (term-prims (financial-chart-3d-rates--cds-term-geometry
                      '(:encoding (:x (:field "tenor") :z (:field "as_of") :y (:field "value")))
                      term-rows))
         (bucket-prims (financial-chart-3d-rates-test--prim term-prims "forward-buckets"))
         (ladder-rows (financial-chart-3d-rates-cds-bond-rows ladder "model_yield")))
    (should (equal (plist-get term :shape) "flat"))
    (should (= (length term-rows) 10))
    (should (equal (plist-get (car term-rows) :par_spread_bp) 142.6226149354434))
    (should (equal (plist-get (car term-rows) :shape_note) (plist-get term :shape_note)))
    (should (= (length (plist-get (car term-rows) :skipped)) 1))
    (should (equal (plist-get (car term-rows) :shape)
                   (plist-get term-expect (intern ":/shape"))))
    (should (financial-chart-3d-rates-test--near
             (plist-get (nth 5 term-rows) :forward_hazard)
             (plist-get term-expect (intern ":/buckets/0/forward_hazard"))))
    (should (financial-chart-3d-rates-test--near
             (plist-get (nth 1 term-rows) :survival)
             (plist-get term-expect (intern ":/tenors/1/survival"))))
    (should (= (length (plist-get bucket-prims :boxes)) 5))
    (should (string-match-p "1Y (no_prints)" (plist-get term-bindings :description)))
    (should (= (length ladder-rows) 6))
    (should (equal (plist-get (car ladder-rows) :name) "1.55% Notes Due 2028"))
    (should (equal (plist-get (car ladder-rows) :summary) (plist-get ladder :summary)))
    (should (equal (plist-get (plist-get ladder :summary) :total_principal) 7500000000.0))
    (dolist (field '("/rows/0/model_yield" "/rows/0/model_price" "/rows/0/modified_duration"
                     "/rows/0/dv01_usd" "/rows/0/cumulative_pd" "/rows/0/expected_loss_per_100"
                     "/summary/total_dv01_usd" "/summary/average_model_yield"))
      (let* ((parts (split-string field "/" t))
             (row (if (equal (car parts) "rows")
                      (nth (string-to-number (cadr parts)) ladder-rows)
                    (plist-get (car ladder-rows) :summary)))
             (actual (plist-get row (intern (concat ":" (car (last parts))))))
             (expected (plist-get ladder-expect (intern (concat ":" field)))))
        (should (financial-chart-3d-rates-test--near actual expected))))))

(ert-deftest financial-chart-3d-rates-cds-bond-ladder-adapter-tooltips-and-metrics ()
  (let* ((file (expand-file-name "test/fixtures/3d/rates/cds-bond-ladder.data.json" financial-chart-test-root))
         (output (plist-get (eas-json-read-file file) :data))
         (rows (financial-chart-3d-rates-cds-bond-rows output "model_yield"))
         (template (eas-json-read-file
                    (expand-file-name "templates/financial/cds-bond-ladder.json" financial-chart-test-root)))
         (shape-data (eas-data-from "invest/cds-bond-ladder" (vector output)))
         (bindings (financial-chart-3d-rates--from-cds-ladder nil output '(:measure "dv01_usd")))
         (prims (financial-chart-3d-rates--cds-bond-mark '(:mark "fc-cds-bond-ladder3d") rows))
         (bars (financial-chart-3d-rates-test--prim prims "bars")))
    (should (= (length rows) 6))
    (should (equal financial-chart-3d-rates-cds-ladder-measures
                   (append (plist-get (plist-get (plist-get (plist-get template :x-eas) :slots) :measure) :enum)
                           nil)))
    (should (equal (plist-get (car (append (plist-get shape-data :rows) nil)) :basis)
                   "cds_implied_model, not traded"))
    (should (equal (plist-get (car rows) :name) "1.55% Notes Due 2028"))
    (should (equal (plist-get bindings :measure) "dv01_usd"))
    (should (string-match-p "total expected loss" (downcase (plist-get bindings :description))))
    (should (string-match-p "1.55% Notes Due 2028" (aref (plist-get bars :tooltips) 0)))
    (dolist (measure financial-chart-3d-rates-cds-ladder-measures)
      (should (stringp measure))
      (should (numberp (plist-get (car (financial-chart-3d-rates-cds-bond-rows output measure))
                                  (financial-chart-3d--key measure)))))
    (should (member "cds-term-structure"
                    (cdr (assoc "credit.cds_term_structure" (financial-chart-3d-metric-templates)))))
    (should (member "cds-bond-ladder"
                    (cdr (assoc "bond_corp.cds_implied_ladder" (financial-chart-3d-metric-templates)))))))

(ert-deftest financial-chart-3d-rates-cds-term-geometry-has-slab-and-node-tooltips ()
  (let* ((output '(:as_of "2026-10-30" :basis "cds_implied_model" :recovery 0.4
                   :discount_rate 0.04 :discount_rate_assumed t :shape "upward"
                   :slopes (:s2s5s_bp 12.0 :s5s10s_bp 8.0)
                   :skipped [(:tenor_years 7 :reason "thin")]
                   :tenors [(:tenor_years 2 :maturity "2028-10-20" :par_spread_bp 62.0
                             :hazard_rate 0.0103 :survival 0.9796 :cumulative_pd 0.0204
                             :trades_30d 8 :last_trade_date "2026-10-29" :thin t)]
                   :buckets [(:label "0-2y" :from_years 0 :to_years 2
                              :forward_hazard 0.0103 :conditional_pd 0.0204 :thin t :floored nil)]))
         (rows (financial-chart-3d-rates-cds-term-rows output "auto"))
         (graphics '(:encoding (:x (:field "tenor") :z (:field "as_of") :y (:field "value"))))
         (prims (financial-chart-3d-rates--cds-term-geometry graphics rows))
         (buckets (financial-chart-3d-rates-test--prim prims "forward-buckets"))
         (nodes (financial-chart-3d-rates-test--prim prims "tenor-nodes"))
         (bindings (financial-chart-3d-rates--from-cds-term nil output nil)))
    (should (= (length (plist-get buckets :boxes)) 1))
    (should (string-match-p "0-2y" (aref (plist-get buckets :tooltips) 0)))
    (should (equal (aref (plist-get nodes :tooltips) 0)
                   (concat "2026-10-30  2Y  (2028-10-20)\nspread 62.0 bp  hazard 103.0 bp\nPD 2.04%\n"
                           "source cds_implied_model, last print 2026-10-29, 8 trades/30d, thin")))
    (should (equal (aref (plist-get buckets :tooltips) 0)
                   "2026-10-30  forward 0-2y\nforward hazard 103.0 bp\nconditional PD 2.04%\nthin"))
    (should (string-match-p "Shape upward" (plist-get bindings :description)))
    (should (string-match-p "7Y" (plist-get bindings :description)))))

(ert-deftest financial-chart-3d-rates-cds-term-insufficient-output-is-valid ()
  (let* ((output '(:as_of "2026-10-30" :shape "insufficient"
                   :skipped [(:tenor_years 1 :reason "no_prints")]
                   :tenors [] :buckets []))
         (rows (financial-chart-3d-rates-cds-term-rows output "auto"))
         (bindings (financial-chart-3d-rates--from-cds-term nil output nil))
         (prims (financial-chart-3d-rates--cds-term-geometry
                 '(:encoding (:x (:field "tenor") :z (:field "as_of") :y (:field "value"))) rows)))
    (should-not rows)
    (should (equal (plist-get bindings :measure) "hazard_bps"))
    (should (equal (plist-get (financial-chart-3d-rates-test--prim prims "forward-buckets") :boxes) []))))

(ert-deftest financial-chart-3d-rates-krd-rows ()
  (let ((rows (financial-chart-3d-rates-krd-rows (financial-chart-3d-rates-test--data "key-rate-durations"))))
    (should (= (length rows) (* 7 6)))
    (should (equal (seq-take (mapcar (lambda (r) (plist-get r :tenor_label)) rows) 6)
                   '("6M" "2Y" "5Y" "10Y" "20Y" "30Y")))
    (let ((short (seq-filter (lambda (r) (equal (plist-get r :holding) "Short 10Y futures")) rows)))
      (should (equal (plist-get (nth 3 short) :krd) -5.2))
      (should (equal (plist-get (car short) :duration) -6.45))
      (should (< (plist-get (car short) :dv01) 0))))
  ;; Tenors: the entry's, else the default key rates; a mismatch is an error.
  (should (equal (mapcar (lambda (r) (plist-get r :tenor))
                         (financial-chart-3d-rates-krd-rows
                          '((:holding "X" :tenors [1 3] :krd (:value 2.0 :inputs (:key_rate_shocks [0.5 1.5]))))))
                 '(1.0 3.0)))
  (should (equal (length (financial-chart-3d-rates-krd-rows
                          '((:holding "X" :krd (:value 2.0 :inputs (:key_rate_shocks [0 0 1 1 0 0]))))))
                 6))
  ;; An entry stamped with a tenor is still an entry, not a flat row:
  ;; its krd is the output, drawn as numbers (fc-jyr).
  (should (equal (mapcar (lambda (r) (plist-get r :krd))
                         (financial-chart-3d-rates-krd-rows
                          '((:holding "X" :tenor 30 :krd (:value 6.0 :inputs (:key_rate_shocks [1 2 3]
                                                                               :curve_years [2 5 10]))))))
                 '(1.0 2.0 3.0)))
  (let ((err (should-error (financial-chart-3d-rates-krd-rows
                            '((:holding "X" :krd (:value 2.0 :inputs (:key_rate_shocks [1 1])))))
                           :type 'financial-chart-invalid-data)))
    (should (equal (plist-get (cddr err) :code) "tenor_mismatch"))))

(ert-deftest financial-chart-3d-rates-shapes-take-metric-json ()
  (dolist (case '(("invest/yield-curve" "yield-curve" 167) ("invest/credit-spreads" "credit-spreads" 56)
                  ("invest/cds-term" "cds-term-structure" 60) ("invest/krd" "key-rate-durations" 42)))
    (let ((data (eas-data-from (car case) (vconcat (financial-chart-3d-rates-test--data (cadr case))))))
      (should (= (length (plist-get data :rows)) (nth 2 case)))
      ;; data/v1 passes through.
      (should (eq (eas-data-from (car case) data) data))))
  (let ((failure (eas-data-check "invest/krd" [(:holding "X")])))
    (should (equal (plist-get failure :code) "SHAPE_INVALID"))
    (should (equal (plist-get failure :index) 0))
    (should (equal (plist-get failure :field) "krd")))
  (should-error (eas-data-from "invest/krd" [(:holding "X")])) )

(ert-deftest financial-chart-3d-rates-shape-adapter-converts-invalid-data-errors ()
  (let (convert)
    (cl-letf (((symbol-function 'eas-register-adapter)
               (lambda (_shape &rest props) (setq convert (plist-get props :convert)))))
      (financial-chart-3d-rates--shape
       "invest/test-invalid" "test" (lambda (_value) (financial-chart--invalid 0 "field" "bad" "bad")) nil))
    (should-error (funcall convert :input))))

(ert-deftest financial-chart-3d-rates-entry-preserves-fields-and-varies-output-key ()
  (should (equal (financial-chart-3d-rates--entry '(:as_of "a" :output (:value 1)) :curve)
                 '(:as_of "a" :curve (:value 1))))
  (should (equal (financial-chart-3d-rates--entry '(:as_of "b" :tag 7 :output [2]) "fit")
                 '(:as_of "b" :tag 7 "fit" [2]))))

(ert-deftest financial-chart-3d-rates-metric-adapters-take-their-output-shapes ()
  (let* ((curves (financial-chart-3d-rates-test--data "yield-curve"))
         (nss (mapcar (lambda (entry) (list :as_of (plist-get entry :as_of)
                                           :output (plist-get entry :nss_fit))) curves))
         (regimes (mapcar (lambda (entry) (list :as_of (plist-get entry :as_of)
                                               :output (plist-get entry :curve_regime))) curves))
         (spreads (financial-chart-3d-rates-test--data "credit-spreads"))
         (spread-series (mapcar (lambda (entry) (list :output entry)) spreads))
         (krd-data (financial-chart-3d-rates-test--data "key-rate-durations"))
         (krd (mapcar (lambda (entry) (list :holding (plist-get entry :holding)
                                            :output (plist-get entry :krd))) krd-data))
         (cds (financial-chart-3d-rates-test--data "cds-term-structure"))
         (cds-term (eas-json-read-file
                    (expand-file-name "test/fixtures/3d/rates/term.json" financial-chart-test-root)))
         (ladder (plist-get (eas-json-read-file
                             (expand-file-name "test/fixtures/3d/rates/cds-bond-ladder.data.json" financial-chart-test-root))
                            :data)))
    (should (= (length (plist-get (financial-chart-3d-rates--from-nss-fit nil nss nil) :data)) 160))
    (should (= (length (plist-get (financial-chart-3d-rates--from-curve-regime nil regimes nil) :data)) 160))
    (should (= (length (plist-get (financial-chart-3d-rates--from-spreads nil spread-series nil) :data)) 56))
    (should (= (length (plist-get (financial-chart-3d-rates--from-spreads nil (car spreads) nil) :data)) 1))
    (should (= (length (plist-get (financial-chart-3d-rates--from-spreads nil (vconcat spreads) nil) :data)) 56))
    (should (= (length (plist-get (financial-chart-3d-rates--from-krd nil krd nil) :data)) 42))
    (should (= (length (plist-get (financial-chart-3d-rates--from-cds nil cds nil) :data)) 60))
    (should (= (length (plist-get (financial-chart-3d-rates--from-cds nil (car cds) nil) :data)) 6))
    (should (equal (plist-get (financial-chart-3d-rates--from-cds nil cds '(:measure "value")) :measure) "value"))
    (should (plist-get (financial-chart-3d-rates--from-cds-term nil cds-term nil) :data))
    (should (equal (plist-get (financial-chart-3d-rates--from-cds-term nil cds-term '(:measure "hazard_bps"))
                              :measure) "hazard_bps"))
    (should (plist-get (financial-chart-3d-rates--from-cds-term nil (vector (list :output cds-term)) nil) :data))
    (should (= (length (plist-get (financial-chart-3d-rates--from-cds-ladder nil ladder nil) :data)) 6))
    (should (= (length (plist-get (financial-chart-3d-rates--from-cds-ladder
                                   nil (vector (list :output ladder)) nil) :data)) 6))))

(ert-deftest financial-chart-3d-rates-adapter-errors-and-fallback-fields-are-stable ()
  (should (equal (financial-chart-3d-rates-tenor-label 2.5) "2.5Y"))
  (should (equal (financial-chart-3d-rates-tenor-label 1.0) "1Y"))
  (should-error (financial-chart-3d-rates--dated [(:output (:value 1))] nil :nss_fit)
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-spread-rows
                 '((:key "spread_suite" :value 1 :inputs (:spread_bps 1))))
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-rows
                 '((:output (:as_of "2026-01-01" :curve [(:maturity "2027-01-01" :hazard_rate 0.1)]))))
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-term-rows
                 '(:as_of "2026-01-01" :tenors [(:tenor_years 1 :hazard_rate 0.1)]))
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-term-rows '(:shape "upward"))
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-term-rows
                 '(:as_of "2026-01-01" :tenors [] :buckets [(:from_years 0 :to_years 1)]))
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-bond-rows '(:rows []) "unknown")
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-bond-rows
                 '(:rows [(:name "valid" :years 1)]) "unknown")
                :type 'financial-chart-invalid-data)
  (should-error (financial-chart-3d-rates-cds-bond-rows
                 '(:rows [(:name "unnamed" :years "not a year")]))
                :type 'financial-chart-invalid-data)
  (should (= (length (financial-chart-3d-rates-cds-bond-rows
                      '((:name "flat" :years 1 :model_yield 0.04)))) 1))
  (should (= (length (financial-chart-3d-rates-cds-rows
                      '((:as_of "2026-01-01" :tenor 1 :value 1)))) 1))
  (should-error (financial-chart-3d-rates-krd-rows '((:krd (:inputs (:key_rate_shocks [1])))))
                :type 'financial-chart-invalid-data)
  (let* ((rows (financial-chart-3d-rates-krd-rows
                '((:holding "H" :tenors [1] :krd (:inputs (:key_rate_shocks [2]))))))
         (bars (financial-chart-3d-rates-test--prim
                (financial-chart-3d-rates--krd-mark
                 '(:encoding (:x "tenor" :z "holding" :y "krd"))
                 (append rows '((:holding "H" :tenor 2 :krd 1 :dv01 :null :duration :null))))
                "bars")))
    (should (= (length (plist-get bars :boxes)) 2))
    (should (= (plist-get (car rows) :duration) 2.0))
    (should (eq (plist-get (car rows) :dv01) :null)))
  (let ((tip (financial-chart-3d-rates--curve-tip "2026-01-01"
                                                   '(:tenor 1 :yield 0.02)
                                                   '(:tenor 2 :yield 0.03) :yield)))
    (should (string-match-p "1 to 2" tip))))

;;; Templates: 2D and 3D

(ert-deftest financial-chart-3d-rates-templates-draw-in-2d ()
  (dolist (case '(("yield-curve" "5.4") ("credit-spreads" "820") ("cds-term-structure" "235")
                  ("key-rate-durations" "10.6")))
    (dolist (name (list (car case) (financial-chart-3d--name (car case))))
      (ert-info ((format "template %s" name))
        (let* ((resolved (eas-resolve name (eas-template-example name)))
               (text (substring-no-properties
                      (eas-text-render (eas-compile resolved :target 'text :size '(:cols 72 :rows 20))))))
          (should-not (eas-spec-unsupported resolved))
          ;; The cells carry their values.
          (should (string-search (cadr case) text)))))))

(ert-deftest financial-chart-3d-rates-are-in-the-gallery ()
  (dolist (name financial-chart-3d-rates-templates)
    (should (member name (financial-chart-3d-variants)))
    (should (member (plist-get (financial-chart-3d--describe name) :mark) (graphics-eas-all-marks)))))

(ert-deftest financial-chart-3d-rates-curves-replay-with-a-trail ()
  (dolist (name '("yield-curve" "cds-term-structure"))
    (ert-info (name)
      (let ((view (financial-chart-3d-open name :id (concat "fc3d-rates-test:" name))))
        (unwind-protect
            (let ((timeline (graphics-eas-timeline view)))
              (should (> (plist-get timeline :duration) 0))
              (should (plist-get timeline :loop))
              (graphics-eas-timeline-set view :seconds 0.0 :playing nil)
              (let ((start (graphics-eas-frame view 60 24)))
                (financial-chart-3d-seek-end view)
                (should-not (equal start (graphics-eas-frame view 60 24)))))
          (financial-chart-3d--close view))))))

(ert-deftest financial-chart-3d-rates-yield-mark ()
  (let* ((rows (financial-chart-3d-rates-curve-rows (financial-chart-3d-rates-test--data "yield-curve")))
         (graphics '(:mark "fc-yield-curve3d" :encoding (:x (:field "tenor") :z (:field "date") :y (:field "yield")
                                                         :color (:field "regime"))))
         (dates (delete-dups (mapcar (lambda (r) (plist-get r :date)) rows)))
         (upto (lambda (n) (seq-filter (lambda (r) (member (plist-get r :date) (seq-take dates n))) rows)))
         ;; Five curves so far, scales over all sixteen.
         (prims (let ((graphics-eas-domain-rows rows))
                  (financial-chart-3d-rates--term-surface graphics (funcall upto 5))))
         (trail (financial-chart-3d-rates-test--prim prims "trail"))
         (front (financial-chart-3d-rates-test--prim prims "front")))
    ;; Four earlier curves of nine segments, coloured by regime; the newest bright.
    (should (= (length (plist-get trail :segments)) (* 4 9)))
    (should (equal (delete-dups (append (plist-get trail :colors) nil)) '("#26a69a" "#ef5350")))
    (should (= (length (plist-get front :segments)) 9))
    (should (equal (plist-get front :color) "#ffffff"))
    ;; The fifth curve (2023-03-31) sits at the fifth of sixteen depths.
    (should (= (aref (aref (plist-get front :segments) 0) 2)
               (nth 4 (financial-chart-3d-rates--spread 16 4.5))))
    ;; No forward curve until the last date, then one beside it.
    (should (= (length (plist-get (financial-chart-3d-rates-test--prim prims "forward") :segments)) 0))
    (let ((all (financial-chart-3d-rates--term-surface graphics rows)))
      (should (= (length (plist-get (financial-chart-3d-rates-test--prim all "forward") :segments)) 6)))
    (let* ((uncoloured (financial-chart-3d-rates--term-surface
                        '(:mark "fc-yield-curve3d" :fill t
                          :encoding (:x (:field "tenor") :z (:field "date") :y (:field "yield")))
                        rows))
           (mesh (financial-chart-3d-rates-test--prim uncoloured "surface")))
      (should (equal (plist-get mesh :type) "mesh")))
    (let* ((sparse '((:date "d1" :tenor 1 :yield 1 :row_kind "tenor")
                     (:date "d1" :tenor 2 :yield 2 :row_kind "tenor")
                     (:date "d2" :tenor 1 :yield 1.5 :row_kind "tenor")
                     (:date "d2" :tenor 2 :yield 2.5 :row_kind "tenor")
                     (:date "d3" :tenor 3 :yield 3 :row_kind "tenor")
                     (:date "d3" :tenor 4 :yield 4 :row_kind "tenor")
                     (:date "d4" :tenor 3 :yield 3.5 :row_kind "tenor")
                     (:date "d4" :tenor 4 :yield 4.5 :row_kind "tenor")))
           (geometry (financial-chart-3d-rates--term-surface
                      '(:fill t :encoding (:x (:field "tenor") :z (:field "date") :y (:field "yield")))
                      sparse))
           (mesh (financial-chart-3d-rates-test--prim geometry "surface")))
      (should (> (length (plist-get mesh :triangles)) 0)))
    ;; fill draws the lit surface, its cells coloured by regime too.
    (let ((mesh (financial-chart-3d-rates-test--prim
                 (financial-chart-3d-rates--term-surface (append graphics '(:fill t)) rows) "surface")))
      (should (equal (plist-get mesh :type) "mesh"))
      (should (= (length (plist-get mesh :triangles)) (* 2 9 15)))
      (should (member "#ef5350" (append (plist-get mesh :colors) nil))))))

(ert-deftest financial-chart-3d-rates-surface-handles-unlabelled-numeric-tenors ()
  (let* ((rows '((:tenor 1 :date "a" :yield 1 :row_kind "tenor")
                 (:tenor 2 :date "a" :yield 2 :row_kind "tenor")
                 (:tenor 1 :date "b" :yield 2 :row_kind "tenor")
                 (:tenor 2 :date "b" :yield 3 :row_kind "tenor")
                 (:tenor 1.5 :date "b" :yield 4 :kind "forward")
                 (:tenor 2.5 :date "b" :yield 5 :kind "forward")))
         (graphics '(:mark "fc-yield-curve3d" :encoding (:x "tenor" :z "date" :y "yield")
                     :fill t :ribs t))
         (prims (financial-chart-3d-rates--term-surface
                 graphics rows (lambda (date a b field)
                                 (format "%s:%s-%s:%s" date (plist-get a field) (plist-get b field) field))))
         (surface (financial-chart-3d-rates-test--prim prims "surface"))
         (forward (financial-chart-3d-rates-test--prim prims "forward")))
    (should (equal (plist-get surface :type) "mesh"))
    (should (= (length (plist-get surface :triangles)) 2))
    (should (= (length (plist-get (financial-chart-3d-rates-test--prim prims "ribs") :segments)) 2))
    (should (= (length (plist-get forward :segments)) 1))
    (should (string-match-p "b:2-3::yield" (aref (plist-get (financial-chart-3d-rates-test--prim prims "front") :tooltips) 0)))
    (let* ((flat (financial-chart-3d-rates--term-surface
                  '(:mark "fc-yield-curve3d" :encoding (:x "tenor" :z "date" :y "yield"))
                  (list (car rows))))
           (fallback (financial-chart-3d-rates-test--prim flat "surface")))
      (should (equal (plist-get fallback :type) "segments"))
      (should (= (length (plist-get fallback :segments)) 0)))))

(ert-deftest financial-chart-3d-rates-credit-and-krd-marks ()
  (let* ((rows (financial-chart-3d-rates-spread-rows (financial-chart-3d-rates-test--data "credit-spreads")))
         (prims (financial-chart-3d-rates--credit-mark '(:mark "fc-credit3d") rows))
         (curves (financial-chart-3d-rates-test--prim prims "curves"))
         (front-z (aref (aref (plist-get curves :segments) 0) 2)))
    ;; Seven ratings of seven segments, AAA in front, coloured by percentile.
    (should (= (length (plist-get curves :segments)) 49))
    (should (> front-z 0))
    (should (> (length (delete-dups (append (plist-get curves :colors) nil))) 20))
    (should (= (length (plist-get (financial-chart-3d-rates-test--prim prims "ribs") :segments)) (* 8 6)))
    (let* ((filled (financial-chart-3d-rates--credit-mark '(:mark "fc-credit3d" :fill t) rows))
           (surface (financial-chart-3d-rates-test--prim filled "surface")))
      (should (equal (plist-get surface :type) "mesh"))
      (should (> (length (plist-get surface :triangles)) 0)))
    (let* ((no-percentile (mapcar (lambda (row)
                                    (plist-put (plist-put (copy-sequence row) :pctile nil) :tenor_label nil))
                                  rows))
           (fallback (financial-chart-3d-rates--credit-mark '(:mark "fc-credit3d" :fill t) no-percentile))
           (surface (financial-chart-3d-rates-test--prim fallback "surface"))
           (tip (aref (plist-get (financial-chart-3d-rates-test--prim fallback "curves") :tooltips) 0)))
      (should (equal (plist-get surface :type) "mesh"))
      (should (string-match-p "1" tip)))
    ;; Log height: CCC's 820 is not ten times A's 82.
    (let ((linear (financial-chart-3d-rates--credit-mark '(:mark "fc-credit3d" :scale "linear") rows)))
      (should-not (equal (plist-get (financial-chart-3d-rates-test--prim linear "curves") :segments)
                         (plist-get curves :segments)))))
  (let* ((rows (financial-chart-3d-rates-krd-rows (financial-chart-3d-rates-test--data "key-rate-durations")))
         (bars (financial-chart-3d-rates-test--prim (financial-chart-3d-rates--krd-mark '(:mark "fc-krd3d") rows) "bars"))
         (boxes (append (plist-get bars :boxes) nil)))
    ;; A box per non-zero key-rate duration; the short futures hang below the floor.
    (should (= (length boxes) (seq-count (lambda (r) (/= (plist-get r :krd) 0)) rows)))
    (should (= (seq-count (lambda (b) (< (aref b 1) 0)) boxes) 3))
    (should (= (length (delete-dups (append (plist-get bars :colors) nil))) 7))
    ;; total adds each holding's whole duration.
    (should (= (length (plist-get (financial-chart-3d-rates-test--prim
                                   (financial-chart-3d-rates--krd-mark '(:mark "fc-krd3d" :total t) rows) "bars")
                                  :boxes))
               (+ (length boxes) 7)))))

(ert-deftest financial-chart-3d-rates-show-falls-back-to-2d ()
  (let ((financial-chart-3d-graphics-feature 'financial-chart-3d-rates-test-no-such-feature)
        (data (vconcat (financial-chart-3d-rates-test--data "key-rate-durations"))))
    (let ((view (financial-chart-3d-rates-show "key-rate-durations" data :id "fc3d-rates-test-2d")))
      (unwind-protect
          (progn (should (eas-view-p view))
                 (should-not (graphics-eas-get view))
                 (should (= (length (plist-get (eas-view-data view) :rows)) 42)))
        (when-let* ((buffer (get-buffer (format "*eas %s*" (eas-view-id view))))) (kill-buffer buffer))
        (eas-view-close view))))
  (let ((view (financial-chart-3d-rates-show "key-rate-durations"
                                             (vconcat (financial-chart-3d-rates-test--data "key-rate-durations"))
                                             :id "fc3d-rates-test-3d")))
    (unwind-protect (should (graphics-eas-get view))
      (financial-chart-3d--close view)))
  (should-error (financial-chart-3d-rates-show "nope" nil) :type 'financial-chart-invalid-data))

(ert-deftest financial-chart-3d-rates-show-selects-the-available-renderer ()
  (let ((shown nil))
    (cl-letf (((symbol-function 'financial-chart-3d-available-p) (lambda () t))
              ((symbol-function 'financial-chart-3d-open) (lambda (&rest _) 'native-view)))
      (should (eq (financial-chart-3d-rates-show "yield-curve" nil :title "Native") 'native-view)))
    (cl-letf (((symbol-function 'financial-chart-3d-available-p) (lambda () nil))
              ((symbol-function 'eas-view-open) (lambda (&rest _) 'fallback-view))
              ((symbol-function 'eas-show) (lambda (view) (setq shown view))))
      (should (eq (financial-chart-3d-rates-show "yield-curve" nil :title "Fallback") 'fallback-view))
      (should (eq shown 'fallback-view)))))

(provide 'financial-chart-3d-rates-test)
;;; financial-chart-3d-rates-test.el ends here
