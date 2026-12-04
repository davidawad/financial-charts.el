;;; elsa-extension-financial-chart-types.el --- cached package interfaces -*- lexical-binding: t; -*-

(require 'elsa-declare)

(elsa-declare-defvar financial-chart-dim symbol)

(elsa-declare-defun financial-chart-depth--invalid-level
		    (side index field code fmt &rest args)
		    (function
		     ((or nil symbol string) (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-depth--has-sides-p (book)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-depth--validate-order-book (book)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-depth--sorted-levels
		    (book side &optional limit)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string) (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-depth--cumulative-levels (levels)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-depth--values (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-depth--from-json (data)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-depth--to-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-frontier--invalid
		    (index field code fmt &rest args)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-frontier--row-keys (row)
		    (function ((or nil (list mixed))) mixed))

(elsa-declare-defun financial-chart-frontier--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-frontier--values (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-greeks--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-greeks--values (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-greeks--from-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-greeks--to-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--sequence-p (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--values (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--from-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--to-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-matrix--check-bins (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-multi--prepare (data normalize)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-multi--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-multi--values (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-multi--check (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-multi--from-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-multi--to-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--invalid
		    (index field code fmt &rest args)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--same-grid-p (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--values
		    (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--from-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-curves--example nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-backend mixed)

(elsa-declare-defvar financial-chart-empty-text mixed)

(elsa-declare-defvar financial-chart--example-price-changes mixed)

(elsa-declare-defun financial-chart--example-series
		    (start &optional count changes)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--example-payoff nil
		    (function nil mixed))

(elsa-declare-defun financial-chart--example-ohlc nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-shapes mixed)

(elsa-declare-defvar financial-chart-kinds mixed)

(elsa-declare-defun financial-chart-register-kind (kind &rest spec)
		    (function
		     ((or nil symbol string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--kind (kind)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart--check-scale (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-validate (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-check (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot--plist-drop
		    (plist &rest keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--backend-decision (backend)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart-plot--resolve-backend (backend)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart--renderer-args (backend props)
		    (function
		     ((or nil symbol string)
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas--json-value (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--temporal-p (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--series-bindings (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart--overlay-items (bars specs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--ohlc-bindings (bars _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas-bindings
		    (kind data &optional props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas-resolve
		    (kind data &optional props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas-scene
		    (kind data backend &optional props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas-render
		    (kind data backend &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--data-summary
		    (shape data &optional props)
		    (function
		     ((or nil symbol string
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-explain (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--svg-provenance
		    (svg kind data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-plot (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot-spec (spec)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-list-kinds nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-describe-kind (kind)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart-sparkline (series &rest props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot-insert
		    (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-plot--spec mixed)

(elsa-declare-defvar financial-chart-plot--refresh-timer mixed)

(elsa-declare-defvar financial-chart-plot--refresh-enabled mixed)

(elsa-declare-defvar financial-chart-plot--zoom-window mixed)

(elsa-declare-defvar financial-chart-plot--base-index mixed)

(elsa-declare-defvar financial-chart-plot--last-inspected-point mixed)

(elsa-declare-defun financial-chart-plot--stop-refresh nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot--timer-refresh (buffer)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot--start-refresh nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-plot-mode-map mixed)

(elsa-declare-defun financial-chart-plot--fit-props (props)
		    (function
		     ((or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-plot--visible-window (length)
		    (function ((or nil int)) mixed))

(elsa-declare-defun financial-chart-plot--visible-data (kind data)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot--series-view-p nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot--index-at-point nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot--inspect-point nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot--render nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-refresh nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-refresh-data nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-toggle-refresh nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot--zoom (direction)
		    (function ((or nil number symbol string)) mixed))

(elsa-declare-defun financial-chart-plot-zoom-in nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-zoom-out nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-zoom-reset nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-toggle-backend nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-plot-view (kind data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--require-bars (bars caller)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-render
		    (bars &optional height width)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string) (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-render-svg
		    (bars &optional title font-family)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-view (bars &optional title height)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil number string))
		     mixed))

(elsa-declare-defvar financial-chart-png-converter mixed)

(elsa-declare-defun financial-chart-export-svg
		    (bars file &optional title font-family)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--resolve-png-converter nil
		    (function nil mixed))

(elsa-declare-defun financial-chart--run-png-converter
		    (converter svg-file png-file width height)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string) (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-export-png
		    (bars file &optional title width height
			  font-family)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string)
		      (or nil number string) (or nil number string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-demo nil (function nil mixed))

(elsa-declare-defun financial-chart--check
		    (name ok detail &optional remediation)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-plot-doctor-checks nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-returns-default-bins mixed)

(elsa-declare-defun financial-chart-returns--invalid
		    (index code fmt &rest args)
		    (function
		     ((or nil number) (or nil string) (or nil string)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-returns--points (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-returns--drawdown-records (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-drawdowns (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-returns (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-histogram-bins
		    (returns &optional bins)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-returns--statistics (returns)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-risk-contribution--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-contribution--values
		    (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-contribution--check
		    (_data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-risk-contribution--bindings
		    (data props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defvar financial-chart-risk-profile-multiplier mixed)

(elsa-declare-defun financial-chart-risk-profile--days (date)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--years (from to)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-risk-profile--sqrt-2pi mixed)

(elsa-declare-defun financial-chart-risk-profile--horner (x coeffs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-norm-cdf (x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-intrinsic
		    (kind s k &optional r q tt)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-bs-price
		    (kind s k r q v tt)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-implied-vol
		    (kind price s k r q tt)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--option-p (leg)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--r (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--q (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-leg-units (leg)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--iv (pos leg)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--entry (pos leg)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-leg-pnl
		    (pos leg spot date)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-expiry-date (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-pnl-at
		    (pos spot date)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-expiry-pnl (pos spot)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-range (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-nodes (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-expiry-points (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--crossing (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-breakevens (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-extremes (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--with-crossings (pts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-regions (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-curve
		    (pos date &optional steps)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-curve-label
		    (pos date)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-valuation-dates (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-strike-label (leg)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-risk-profile-colors mixed)

(elsa-declare-defun financial-chart-risk-profile--color (key)
		    (function ((or nil symbol string (list mixed)))
			      mixed))

(elsa-declare-defun financial-chart-risk-profile--curve-ink (i)
		    (function ((or nil number)) mixed))

(elsa-declare-defun financial-chart-risk-profile-rows (pos)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile-bindings (pos _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--invalid
		    (index field code fmt &rest args)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--check-date
		    (date field index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--check-leg (leg i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--values (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--sym (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--from-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-risk-profile--to-json (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-scenario-heatmap--fields mixed)

(elsa-declare-defun financial-chart-scenario-heatmap--validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-scenario-heatmap--values
		    (data _props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-scenario-heatmap--example mixed)

(elsa-declare-defvar financial-chart-root mixed)

(elsa-declare-defun financial-chart--invalid
		    (index field code fmt &rest args)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-error-data (err)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-height int)

(elsa-declare-defvar financial-chart-max-bars (or nil int))

(elsa-declare-defvar financial-chart-show-volume mixed)

(elsa-declare-defvar financial-chart-indicators mixed)

(elsa-declare-defvar financial-chart-oscillators mixed)

(elsa-declare-defun financial-chart--window-bars (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-plot-height mixed)

(elsa-declare-defvar financial-chart-plot-width mixed)

(elsa-declare-defun financial-chart-series--point-x (p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series--point-y (p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series-values (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series-xs (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-fmt (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-payoff-breakevens (payoff)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-ohlc-closes (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-volume-profile-max-bins mixed)

(elsa-declare-defun financial-chart-volume-profile (bars bins)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart--finite-p (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-series (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-payoff (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-labeled (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-bar (bar i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart--time-ms (time)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-ohlc (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--validate-scale (series scale)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-validate-indicator-series
		    (series bars &optional name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defvar financial-chart-detector-registry mixed)

(elsa-declare-defvar financial-chart-detector--generation mixed)

(elsa-declare-defvar financial-chart-detect-memo mixed)

(elsa-declare-defvar financial-chart-detect-memo-size mixed)

(elsa-declare-defvar financial-chart-detect--memo mixed)

(elsa-declare-defvar financial-chart-detect--memo-order mixed)

(elsa-declare-defvar financial-chart-detect--last-cached mixed)

(elsa-declare-defvar financial-chart-detector-param-types mixed)

(elsa-declare-defun financial-chart-detection-fail
		    (path code format-string &rest args)
		    (function
		     ((or nil string) (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-register-detector
		    (name fn &rest metadata)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detector (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-detector-names nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-detector--did-you-mean
		    (name names)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detector--entry (name path)
		    (function ((or nil string symbol) (or nil string))
			      mixed))

(elsa-declare-defun financial-chart-detector--check-param
		    (spec value path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-detector-params
		    (name params &optional path)
		    (function
		     ((or nil string symbol)
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-detector--time (bars i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-detector--point (bars point)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detector--geometry (bars g)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detector--finish
		    (name params bars raw)
		    (function
		     ((or nil string symbol)
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detector--bars (bars needs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-bars-id (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-check-bars (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-check-bars-verb (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detect
		    (name bars &optional params &key since limit)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detect-verb
		    (name bars &optional params since limit)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-detector-describe (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-detector-describe-with-verdict
		    (name) (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-detectors-describe nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-detector-lint (&optional root)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--o (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--h (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--l (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--c (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--body (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--upper (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--lower (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--white (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--range-of (v i kind)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number) (or nil symbol string))
		     mixed))

(elsa-declare-defvar financial-chart-candle-settings mixed)

(elsa-declare-defun financial-chart-candle--avg (v setting i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--scale (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defvar financial-chart-candle--evidence mixed)

(elsa-declare-defvar financial-chart-candle--unit mixed)

(elsa-declare-defun financial-chart-candle--test (name lhs op rhs)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--prior-slope (v first k)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--detect
		    (v params bars-back lookback trend shape)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-candle--trend-param mixed)

(elsa-declare-defun financial-chart-define-candle (name &rest spec)
		    (function
		     ((or nil string symbol) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-candle--trend-deviation mixed)

(elsa-declare-defun financial-chart-candle--body-gap (v i up)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--doji-p (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-candle--marubozu (v i white)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--harami (v i white-first)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--star (v i morning)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle--three-methods (v i rising)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups--average (v kind period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-setups--crosses (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups--profile-bins
		    (v start end bins lo hi)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups--value-area (vols fraction)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups-volume-profile
		    (bars start end bins fraction)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups--profiles (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing--h (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-swing--l (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-swing--c (v i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-swing--range (v from to)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing--atr (v i &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number) (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-swing--clamp (x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing--pivots (v left right)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-swing--pivot-params mixed)

(elsa-declare-defun financial-chart-swing--zigzag (v deviation atr)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-swing--zigzag-params mixed)

(elsa-declare-defun financial-chart-swing--zigzag-of (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing--abc (v p &optional ratios)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-fibonacci-extension-ratios mixed)

(elsa-declare-defvar financial-chart-fibonacci-ratios mixed)

(elsa-declare-defun financial-chart-swing--retracements
		    (v window ratios)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-level-touches (v y band from to)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-level-band (v p y i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-swing--auto-sr (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing--trend-lines (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-tools--f (v i k)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-tools--channel (v start end)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-tools--channels (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-tools--anchored-crosses (v p)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-evidence-directory mixed)

(elsa-declare-defvar financial-chart-evaluate-references mixed)

(elsa-declare-defun financial-chart-evaluate--entries
		    (events bars horizon costs)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--ret (bars entry exit)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--mean (xs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--sd (xs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--draw-means
		    (sets dirs horizon costs draws rng)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--rng (seed)
		    (function ((or nil int)) mixed))

(elsa-declare-defun financial-chart-evaluate--code-version (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-evaluate--split-index
		    (bars in-sample-end)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate
		    (detectors universe &key params
			       (horizons '(1 5 20)) (costs-bps 5)
			       (draws 1000) (in-sample-end 0.7)
			       (seed 20261126) (mean-block 10) actions
			       directory)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evidence-write (record directory)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evidence-records
		    (name &optional directory)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evidence-verdict
		    (name &optional directory)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate-verb
		    (detectors universe &rest options)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--before-p (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-adjust-bars (bars actions)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-stationary-bootstrap-indices
		    (n mean-block draws rng)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--means (f draws)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-reality-check (series draws)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-spa (series draws)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-evaluate--period-series
		    (events bars from horizon costs)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-video-fps mixed)

(elsa-declare-defvar financial-chart-video-seconds mixed)

(elsa-declare-defvar financial-chart-video-levels mixed)

(elsa-declare-defun financial-chart-video--rand (state)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--below (state n)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defvar financial-chart-video--depth mixed)

(elsa-declare-defun financial-chart-video--price (tick)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--size (rng)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video-feed-make (&optional seed)
		    (function ((or nil int)) mixed))

(elsa-declare-defun financial-chart-video--levels (table side)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-video-feed-snapshot (feed)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--delta
		    (op side tick &optional size)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--event (feed side)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-video-feed-step (feed)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--time (i)
		    (function ((or nil number)) mixed))

(elsa-declare-defun financial-chart-video-book-frames
		    (template frames sink &key (seed 20261007)
			      (backend 'svg) width height
			      (levels financial-chart-video-levels))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) (or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--bars (n)
		    (function ((or nil number)) mixed))

(elsa-declare-defun financial-chart-video--forming (bar progress)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--chart (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video-candle-frames
		    (frames sink &key (backend 'svg) width height
			    (frames-per-bar 15) (window 60)
			    (history 60))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-video-text-colors mixed)

(elsa-declare-defun financial-chart-video--face-attrs (face)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--xml (s)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video-text-svg
		    (text &key cols rows width height
			  (font "Source Code Pro"))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video--writer
		    (dir &optional text-size)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-video-clips mixed)

(elsa-declare-defun financial-chart-video-write (clip dir)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-video-main nil
		    (function nil mixed))

(elsa-declare-defun render-compose-examples--bars (n)
		    (function ((or nil number)) mixed))

(elsa-declare-defvar render-compose-examples--charts mixed)

(elsa-declare-defun render-indicator-catalog--bars (n)
		    (function ((or nil number)) mixed))

(elsa-declare-defvar render-indicator-catalog--charts mixed)

(elsa-declare-defvar financial-chart-indicator-registry mixed)

(elsa-declare-defun financial-chart-register-indicator
		    (name function &rest metadata)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-list-indicators nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-normalize-indicator-series
		    (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-indicator-series-data (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-indicator-chart-spec
		    (series &optional title)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart--indicator-output-p (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--indicator-times (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-indicator-evaluate
		    (name bars &rest parameters)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--oscillator-period
		    (value default name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart--oscillator-window-extreme
		    (bars index window field mode)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart--oscillator-sma-at
		    (values index window)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-stochastic
		    (bars &optional k-period d-period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-williams-r (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-ultimate-oscillator
		    (bars &optional short-period medium-period
			  long-period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--compute-series (bars specs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-sma (bars &optional window field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-ema (bars &optional window field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-rsi (bars &optional period field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-vwap (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-indicator-catalog-function mixed)

(elsa-declare-defvar financial-chart-indicator-cohorts mixed)

(elsa-declare-defun financial-chart--cohort-directories nil
		    (function nil mixed))

(elsa-declare-defun financial-chart--preset-members (preset)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--cohorts nil (function nil mixed))

(elsa-declare-defvar financial-chart-recipe-evaluators mixed)

(elsa-declare-defvar financial-chart--oscillator-fns mixed)

(elsa-declare-defun financial-chart--cohort (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart--cohort-overlay-spec
		    (member fn args &optional oscillator)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--resolve-member (member)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-resolve-cohort (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-list-cohorts nil
		    (function nil mixed))

(elsa-declare-defun financial-chart--catalog-value-oscillator-p
		    (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--probe-catalog-member (id)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--describe-member (member)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-describe-cohort (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-cohort-doctor-checks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart--momentum-period (period name)
		    (function
		     ((or nil int string symbol)
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart--momentum-field-values
		    (bars field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-momentum
		    (bars &optional period field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-rate-of-change
		    (bars &optional period field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-commodity-channel-index
		    (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart--momentum-ema (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-macd
		    (bars &optional fast-period slow-period
			  signal-period field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-overlay--fail
		    (format-string &rest args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-overlay--period
		    (value default name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-overlay--positive
		    (value default name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-overlay--midpoints (bars period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-ichimoku
		    (bars &optional tenkan kijun senkou displacement)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-envelopes
		    (bars &optional period percent)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-vwap-bands
		    (bars &rest multipliers)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-pivot-methods mixed)

(elsa-declare-defun financial-chart-pivot-levels
		    (method high low close)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-pivot--auto-period (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-pivot--key (period time index)
		    (function
		     ((or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-pivot-points
		    (bars &optional method period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-supertrend
		    (bars &optional period multiplier)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-patterns--detect
		    (name bars params)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-patterns--point (e)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-swing-points
		    (bars &optional left right)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-zigzag (bars &optional deviation)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-support-resistance
		    (bars &key left right tolerance atr (max 4)
			  (min-touches 1))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-candle-pattern-list nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-candle-pattern-names nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-candle-patterns
		    (bars &optional names params)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-anchored-vwap (bars anchor)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-setups--period
		    (value default name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-setups--positive
		    (value default name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-setups--closes (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-wilder-rsi (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-force-index
		    (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-range-52w (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-setups--linreg-end (ys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-ttm-squeeze
		    (bars &optional period bb-multiplier kc-multiplier)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-elder-impulse
		    (bars &optional ema-period fast slow signal)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trend--closes (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trend--positive-period
		    (period default name)
		    (function
		     ((or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend--wma-values (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend--ema-values (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend-wma (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend-dema (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend-tema (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend-hma (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-trend-kama
		    (bars &optional period fast slow)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--trend-number (bar field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-dmi (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-aroon (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-parabolic-sar
		    (bars &optional acceleration maximum)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-check-window (window)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-contiguous-window
		    (values end window)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-mean (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart--volatility-extreme
		    (bars field window predicate)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-true-ranges (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-wilder-average
		    (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-atr (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-bollinger-bands
		    (bars &optional period deviations field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volatility-ema (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-keltner-channels
		    (bars &optional period atr-period multiplier)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-donchian-channels
		    (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart--volume-number
		    (bar key &optional nonnegative)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart--volume-bar-fields (bar)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-obv (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-accumulation-distribution (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-money-flow-index
		    (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-chaikin-money-flow
		    (bars &optional period)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart--volume-ema (values period)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil int string symbol))
		     mixed))

(elsa-declare-defun financial-chart-chaikin-oscillator
		    (bars &optional fast slow)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-annotation-types mixed)

(elsa-declare-defvar financial-chart-annotation-handlers mixed)

(elsa-declare-defun financial-chart-annotation-register (type fn)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-annotation-color mixed)

(elsa-declare-defun financial-chart-annotation--x (ctx at path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--bar (ctx at path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--when (ctx i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-annotation--point (ctx point path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--number
		    (a key path &optional default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--range (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--x-enc
		    (ctx &optional field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--rule
		    (ctx name rows colour dash width &rest encoding)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--encoding
		    (ctx encoding)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--text
		    (ctx name rows colour &rest mark)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--price-pane-p (path)
		    (function ((or nil string)) mixed))

(elsa-declare-defun financial-chart-annotation--marker
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--level
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--trendline
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--event
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--label
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation--box (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-fibonacci-swing
		    (bars xs &optional window)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-fibonacci-levels (from to ratios)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-annotation--fibonacci
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-annotation-layers
		    (ctx pane name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-book-bench-snapshot (levels)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book-bench--deltas
		    (levels count seed)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil int) (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-book-bench--size (backend levels)
		    (function
		     ((or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book-bench-one
		    (levels backend template &key (frames 20)
			    (deltas 10))
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-bench
		    (&key (levels '(50 100 200))
			  (backends '(svg text))
			  (templates financial-chart-book-templates)
			  (frames 20) (deltas 10))
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-bench-soak
		    (levels backend template &key (seconds 3.0)
			    (hz 50) (deltas 5))
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-bench-soak-report nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-book-bench-report nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-book-levels mixed)

(elsa-declare-defvar financial-chart-book-flash mixed)

(elsa-declare-defvar financial-chart-book-max-fps mixed)

(elsa-declare-defun financial-chart-book-default-fps (levels)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-book-templates mixed)

(elsa-declare-defun financial-chart-book--fail
		    (code path index format-string &rest args)
		    (function
		     ((or nil string) (or nil string) (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--side-key (side)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart-book--table (book side)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-book--price (price)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--level (level)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--fill-side (book side levels)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book--tick-option (tick)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-make (&optional snapshot)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--best (table side)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-book--check-crossed (book index)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-book--delta (delta index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-book--check-op
		    (op side price old index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-book-apply
		    (book deltas &optional now)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-book--max-decimals mixed)

(elsa-declare-defun financial-chart-book--decimals (number)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--fmt (number decimals)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--round (number decimals)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-tick (book)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book--mid-decimals (mid decimals)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--sorted (book side levels)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book--decimal (x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-summary (book)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record))
		     mixed))

(elsa-declare-defun financial-chart-book--mid-row (summary)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--side-rows
		    (book side levels mid decimals flash now)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-rows
		    (book &key levels
			  (flash financial-chart-book-flash) now)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-book--views mixed)

(elsa-declare-defun financial-chart-book--live (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-open
		    (snapshot &key (template "ladder") levels tick
			      (flash financial-chart-book-flash)
			      max-fps title subject size target show)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--queued-p (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--offer (live &optional now)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--schedule-unflash (live)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-push
		    (view deltas &optional now)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-reset (view snapshot)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-get (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-inspect (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book-close (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-book--after-frame
		    (view event &rest _)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-catalog-zone-color mixed)

(elsa-declare-defun financial-chart-catalog--names (place)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-catalog--entry (item path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--check-params
		    (entry params bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--supplied
		    (fragment values id bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--array (object key path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--study
		    (item place bars colours path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--zones (pane path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog--pane
		    (pane place bars colours path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-catalog-expand (chart bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-catalog-examples-directory mixed)

(elsa-declare-defun financial-chart-catalog-examples nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-catalog-example (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-catalog-describe nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-colours-min-distance mixed)

(elsa-declare-defun financial-chart-colours--rgb (hex)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours-near-p (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours--distance (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours-pick (used)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours--group (s)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours-distinct (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours-remap-fill
		    (fill pane series remaps)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-colours-legend (layers legend)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-compose-pane-height mixed)

(elsa-declare-defvar financial-chart-compose-price-height mixed)

(elsa-declare-defun financial-chart-compose--bars (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--rows
		    (bars xs columns &optional dates)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--y-domain (layers domain)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--series-layer
		    (ctx s legend)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--rule (rule)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--hit (ctx name series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--crosshair-rule (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--pane (ctx pane spec)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--volume-layer (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--pane-domain (pane series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-compose-examples-directory mixed)

(elsa-declare-defun financial-chart-compose-read (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--pane-series
		    (pane bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-compose--context
		    (chart bars xs x-type)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--pane-context (ctx p n)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-compose--check-panes (panes)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-compose-tag-margin mixed)

(elsa-declare-defun financial-chart-compose--tags-p (spec)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-compose--theme mixed)

(elsa-declare-defun financial-chart-compose (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--once (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--readout
		    (ctx price panes entries series &optional markups)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--params (hits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose-render
		    (chart &key (backend 'text) width height)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose--text-group (scene chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose-example (&optional style)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose-describe nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-compose-failure (err)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-compose-main nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-label-char-width mixed)

(elsa-declare-defvar financial-chart-label-height mixed)

(elsa-declare-defvar financial-chart-label-max-steps mixed)

(elsa-declare-defvar financial-chart-label-assumed-width mixed)

(elsa-declare-defun financial-chart-labels--text-layer-p (layer)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--box (row mark scale)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--overlap-p (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--shift (box dy)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--segment-hits-box-p
		    (x1 y1 x2 y2 box)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--px (scale x y)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels-obstacles
		    (scale xs bars series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels-layer-obstacles
		    (scale layers)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--merge-obstacles (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--cost
		    (box placed obstacles k)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--leader-cost
		    (scale row k box placed leader-segs price-per-px)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--leaders (layer rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-label-halo-color mixed)

(elsa-declare-defun financial-chart-labels-pin (layer)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-label-max-slides mixed)

(elsa-declare-defun financial-chart-labels--shift-x (box dx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--unpin (layer)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels--stack-tags
		    (rows scale price-per-px)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels-declutter
		    (layers scale &optional obstacles)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-labels-scale
		    (layers xs width height y-range &optional x-last)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string) (or nil number string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-eas-link-demo-second mixed)

(elsa-declare-defun financial-chart-eas-link-demo-open (&optional bus)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas-link-demo nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-live-markups (chart xs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-markups-p (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live--events-at
		    (events x &optional markers)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-live--markups mixed)

(elsa-declare-defvar financial-chart-live--charts mixed)

(elsa-declare-defun financial-chart-live--remember (view source)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-view-chart (id)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live--view-events (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-markups-verb (pos _opts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-focus-event
		    (view id &optional bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-focus-verb (pos opts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-live-register-verbs nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-markups-doctor-checks nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-fibonacci-time-zones mixed)

(elsa-declare-defun financial-chart-markup--key (key)
		    (function ((or nil symbol string (list mixed)))
			      mixed))

(elsa-declare-defun financial-chart-markup--int
		    (a key path default &optional minimum)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--positive
		    (a key path default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--choice
		    (a key path choices)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--ratios (a path default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--colour (a)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--bar-x (ctx i)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-markup--end (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--points
		    (ctx a key path n auto)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string) (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--last-pivots (ctx a path n)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-markup--line (p1 p2 x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--segment-row (x1 y1 x2 y2)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--segments
		    (ctx name rows colour dash width)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-markup--labels
		    (ctx name rows colour &rest mark)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--level-layers
		    (ctx a name start levels colour)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--format-ratio (r)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--support-resistance
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--patterns (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--zigzag (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--extend (ctx p1 p2 extend)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--auto-trendlines
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--fib-extension
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--fib-timezones
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--clip-row (row lo hi)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--clip-rows (ctx a rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--channel (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--pitchfork
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--anchored-vwap
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--change-label (ctx from to)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--measure (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--measured-move
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-markup--events
		    (ctx a path detector keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--index-table (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-markup--event-point
		    (ctx table point)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-markup-detectors mixed)

(elsa-declare-defun financial-chart-markup--constant-event
		    (bars a path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-chart-events (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-detect-main nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-check-chart (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-markup-types mixed)

(elsa-declare-defvar financial-chart-palette mixed)

(elsa-declare-defvar financial-chart-palette-up mixed)

(elsa-declare-defvar financial-chart-palette-down mixed)

(elsa-declare-defvar financial-chart-palette-price mixed)

(elsa-declare-defvar financial-chart-palette-homes mixed)

(elsa-declare-defun financial-chart-palette-home (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-palette-assign (entries)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-eas-parity-checks mixed)

(elsa-declare-defun financial-chart-eas--frontier-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--rows (scene mark)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--column (scene mark field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--same-p (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--series-parity
		    (data props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--payoff-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--bars-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--multi-parity
		    (data props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--payoff-curves-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--drawdown-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--histogram-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--heatmap-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--scenario-heatmap-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--depth-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--risk-contribution-parity
		    (data props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--volume-profile-parity
		    (data props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--greeks-by-strike-parity
		    (data _props _scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--risk-profile-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--ohlc-parity
		    (data _props scene)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas-parity
		    (kind &optional data &rest props)
		    (function
		     ((or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas-parity-doctor-checks nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-presets-directory mixed)

(elsa-declare-defvar financial-chart-preset-directories mixed)

(elsa-declare-defvar financial-chart-presets--list-keys mixed)

(elsa-declare-defvar financial-chart-presets--meta-keys mixed)

(elsa-declare-defun financial-chart-presets--directories nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-presets-list nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-preset-file (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-preset-get (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-presets--object-p (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--names (value path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-presets--strip (entry)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--entry-id (key entry)
		    (function
		     ((or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--append (key base over)
		    (function
		     ((or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--merge (base over)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--tag (fragment origin)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-presets--resolve
		    (name path inline seen tag)
		    (function
		     ((or nil string symbol) (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets--apply (chart tag)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets-apply (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-expand (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-expand-verb (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-presets-describe nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-presets-lint nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-readout-line-styles mixed)

(elsa-declare-defvar financial-chart-readout-ohlc-fields mixed)

(elsa-declare-defun financial-chart-readout--fixed (n decimals)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--whole-p (n)
		    (function ((or nil number)) mixed))

(elsa-declare-defun financial-chart-readout--spaced
		    (atoms &optional sep)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--get (datum field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--number (datum field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout-color (ctx key prop)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout-abbreviate
		    (n &optional decimals)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--fmt (n kind decimals)
		    (function
		     ((or nil number) (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--atom
		    (label value style &rest keys)
		    (function
		     ((or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--fallback (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout-pane (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--bold (style on)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--bar (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--previous-close
		    (ctx bar date-field close-field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--ohlc-atoms (props ctx)
		    (function
		     ((or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--scene-series (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--indicator-atoms
		    (props ctx)
		    (function
		     ((or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-readout--book-atoms (props ctx)
		    (function
		     ((or nil (list mixed) hash-table (vector mixed)
			  string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-readout-components mixed)

(elsa-declare-defvar financial-chart-series-styles mixed)

(elsa-declare-defvar financial-chart-series-bar-fields mixed)

(elsa-declare-defvar financial-chart-series-max-shift mixed)

(elsa-declare-defun financial-chart-series-get (object key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series-fail
		    (path code format-string &rest args)
		    (function
		     ((or nil string) (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series-array (object key path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series--number-list (seq)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series--slug (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series--indicator (item bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series--values (item bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series--field (item bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series-resolve (item bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series-finish (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-series-ref (ref series bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-series-fill
		    (fill series bars path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-setups-annotation--ma-cross
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-setups-annotation--volume-profile
		    (ctx a name path)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-setups-annotation--levels
		    (ctx name x0 side levels colour)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-values (values shift length)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-shift-extent (series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-series (series n)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-shift--median-gap (xs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift--weekend-p (ms)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-future-xs (xs x-type count)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defvar financial-chart-shift-gutter mixed)

(elsa-declare-defun financial-chart-shift-context (ctx series)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-xs (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-draw-xs (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-shift-layer-data (ctx s)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-studies-ribbon-colors mixed)

(elsa-declare-defvar financial-chart-studies-rule-color mixed)

(elsa-declare-defun financial-chart-studies--colour (i)
		    (function ((or nil number)) mixed))

(elsa-declare-defun financial-chart-studies--mix (from to f)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--line
		    (ctx output suffix &rest props)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--id (ctx suffix)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--channel
		    (ctx outputs colour)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-ichimoku (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-vwap-bands (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-pivots (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-supertrend (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-psar (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-ribbon (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-range-52w (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-studies-squeeze-colors mixed)

(elsa-declare-defun financial-chart-studies-squeeze (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-elder-impulse (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--bands
		    (ctx line hi lo mid colour)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--levels (ctx hi lo)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--oscillator
		    (output hi lo &optional mid)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-stochastic (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-macd (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-adx (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies-aroon (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--zero-line
		    (output &optional shade)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-studies--plain (output)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-studies mixed)

(elsa-declare-defvar financial-chart-styles mixed)

(elsa-declare-defun financial-chart-styles-x (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-y (field &optional title)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-styles-up-down (ctx open close)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-line-mark
		    (type color width dash &rest more)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-heikin-ashi (bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-styles-aggregate mixed)

(elsa-declare-defun financial-chart-styles-aggregate-rows (ctx k)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--aggregated (ctx layers)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--candles
		    (ctx o h l c &optional hollow)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--candles-1
		    (ctx o h l c &optional hollow)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--tick-width (xs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--ohlc (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--price-line
		    (ctx price type &rest more)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-rule-layer
		    (y color dash width &optional name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string) (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-styles-price (ctx price)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--baseline (ctx price)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles--cross (x0 a0 b0 x1 a1 b1)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-fill-rows (xs as bs)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-styles-fill-layers
		    (ctx rows fill &optional name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defvar financial-chart-series-reference-levels mixed)

(elsa-declare-defvar financial-chart-series-state-functions mixed)

(elsa-declare-defvar financial-chart-evidence-verdict-function mixed)

(elsa-declare-defun financial-chart-summarize--adx-state
		    (values _bars)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--slope-state
		    (values bars)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--state
		    (indicator values bars)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--annotations
		    (chart type)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--round (x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--source (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize
		    (chart &key (since 20) (max-events 8))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--text
		    (close levels fib recent states evidence)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize-verb
		    (chart &optional since)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-summarize--agent-verb (pos opts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-themes mixed)

(elsa-declare-defvar financial-chart-theme-keys mixed)

(elsa-declare-defvar financial-chart-image-theme mixed)

(elsa-declare-defvar financial-chart-text-theme mixed)

(elsa-declare-defvar financial-chart-theme-backend mixed)

(elsa-declare-defun financial-chart-theme-names nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-theme--object (theme path seen)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme-resolve
		    (theme &optional backend)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-theme--ansi (colour)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme--colours (theme)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme-halo (theme)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme-config (theme)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme-call (theme fn)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-theme-describe nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-trading-max-ticks mixed)

(elsa-declare-defvar financial-chart-trading-scales mixed)

(elsa-declare-defun financial-chart-trading-options (chart)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading--decode (ms)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading--day (ms)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading--month (ms)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-trading-units mixed)

(elsa-declare-defun financial-chart-trading--boundaries (times key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading--median-gap (times)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading--label (ms prev unit)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-trading-ticks
		    (times &optional max)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading-axis (ticks)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading-context (ctx)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-trading-index (times ms)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-valuation-contract mixed)

(elsa-declare-defvar financial-chart-valuation-approaches mixed)

(elsa-declare-defvar financial-chart-valuation-statuses mixed)

(elsa-declare-defvar financial-chart-valuation-roles mixed)

(elsa-declare-defun financial-chart-valuation--get (plist key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--items (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--stadium (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--number
		    (value index field)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--validate-detail
		    (detail index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-valuation-validate (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--validate-row
		    (row index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-valuation--format (value unit)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-valuation--group (digits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--approach-label
		    (approach)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--weights-text (weights)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--row-unit-label (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--row-weights (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--missing-note (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--note (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--unit-label (unit)
		    (function ((or nil symbol string)) mixed))

(elsa-declare-defun financial-chart-valuation--title (stadium)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--caption (stadium)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--row-name (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--rank (rows key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation-rows (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--source-text (source)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--scalar (value unit)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-valuation--lookup (valuation name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-valuation--stars (depth)
		    (function ((or nil int)) mixed))

(elsa-declare-defun financial-chart-valuation--lookup-scoped
		    (scope name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-valuation--tree-lines
		    (valuation depth head &optional outer)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--find-row
		    (stadium method)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-valuation-trace (data method)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string))
		     mixed))

(elsa-declare-defvar financial-chart-valuation--method mixed)

(elsa-declare-defun financial-chart-valuation-drill
		    (data method &optional show)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--drill-action
		    (target view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-valuation--lower (data)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--validate (shape data)
		    (function
		     ((or nil symbol string
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--series-rows
		    (series &rest extra)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--adapter
		    (shape doc &rest lower)
		    (function
		     ((or nil symbol string
			  (function (&rest mixed) mixed))
		      (or nil string) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-eas--pick-output
		    (outputs output name)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas--indicator (rows params)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas--values (rows params)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defun financial-chart-eas--volume-profile (rows params)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil (list mixed) hash-table (vector mixed)
			  string symbol))
		     mixed))

(elsa-declare-defvar financial-chart-eas-templates-root mixed)

(elsa-declare-defvar financial-chart-eas-template-directory mixed)

(elsa-declare-defun financial-chart-3d-futures--get
		    (object &rest keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--shape (contracts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--years (expiry as-of)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--row-p (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--normalized (value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures-rows
		    (output &optional as-of)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--metric-rows
		    (output as-of)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--tooltip (r)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--x (x low high width)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--y (y low high height)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--z (date dates depth)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--primitives
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-futures--from-metric
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-futures-marks mixed)

(elsa-declare-defun financial-chart-3d-futures--register-marks
		    (&rest _args)
		    (function
		     (&rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-futures-metric-adapters mixed)

(elsa-declare-defvar financial-chart-3d-market-colors mixed)

(elsa-declare-defun financial-chart-3d-market--round (v places)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--keys (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--index (keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--colors (graphics keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--spread
		    (rows key centre)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--seg (x0 y0 z0 x1 y1 z1)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--rect (y x0 z0 x1 z1)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--mean (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rrg-rows
		    (closes benchmark &key dates (ratio 10)
			    (momentum 5))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--rrg-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--surface
		    (graphics surface &optional across)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--breadth-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--tick-grid (prices)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--liquidity-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--session-of (bar)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-session-profile
		    (bars &key (bins 24) session)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--session-profile-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--mix (a b u)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--breadth-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--liquidity-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--session-profile-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-market-marks mixed)

(elsa-declare-defun financial-chart-3d-market--register-marks
		    (&rest _)
		    (function
		     (&rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--from-rel-strength
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--from-breadth
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-market-metric-adapters mixed)

(elsa-declare-defvar financial-chart-3d-market--liquidity mixed)

(elsa-declare-defun financial-chart-3d-liquidity-rows
		    (book levels step)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--live-spec
		    (bindings history)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-liquidity-open
		    (snapshot &key levels (history 60) id show)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--liquidity-live (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-liquidity-push
		    (view deltas &optional now)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-liquidity-close (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market--dates
		    (start count &optional step weekdays)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-market-sectors mixed)

(elsa-declare-defun financial-chart-3d-market-rrg-example
		    (&key (weeks 40) (seed 11))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market-breadth-example
		    (&key (days 63) (seed 5))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-market-walls mixed)

(elsa-declare-defun financial-chart-3d-market-liquidity-snapshots
		    (&key (steps 48) (levels 16) (seed 3))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market-snapshot-deltas
		    (from to)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market-liquidity-example
		    (&key (steps 48) (levels 16))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  record)
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-market-session-bars
		    (&key (sessions 8) (seed 9))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-market-fixtures-directory
		     mixed)

(elsa-declare-defun financial-chart-3d-market-write-fixtures
		    (&optional directory)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-demo-liquidity
		    (&optional interval)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-options-templates mixed)

(elsa-declare-defvar financial-chart-3d-options-greeks mixed)

(elsa-declare-defun financial-chart-3d-options--at (xs heights v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--surface
		    (graphics rows &key x z y level ghost low high
			      colors)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--greeks-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--pnl-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--pop-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--density-trace
		    (prices dtes matrix summaries key w d y-at)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--density-mark
		    (graphics points)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-options-marks mixed)

(elsa-declare-defun financial-chart-3d-options--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-options-with-day (rows)
		    (function
		     ((or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options-bindings
		    (template output &rest slots)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-options-metric-adapters mixed)

(elsa-declare-defvar financial-chart-3d-options-grid-fields mixed)

(elsa-declare-defun financial-chart-3d-options--from-grid
		    (template output _args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--density-points
		    (output)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--from-density
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-options--from-forward
		    (_template output _args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-options-show
		    (template bindings)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-positioning-call-color mixed)

(elsa-declare-defvar financial-chart-3d-positioning-put-color mixed)

(elsa-declare-defvar financial-chart-3d-positioning-spot-color mixed)

(elsa-declare-defvar financial-chart-3d-positioning-flip-color mixed)

(elsa-declare-defvar financial-chart-3d-positioning-max-pain-color
		     mixed)

(elsa-declare-defvar financial-chart-3d-positioning-grid-color mixed)

(elsa-declare-defun financial-chart-3d-positioning--number (row key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--numbers (rows key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning-max-pain
		    (rows &optional strike-key expiry-key call-key
			  put-key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning-net-by-strike
		    (rows &optional strike-key up-key down-key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning-gamma-flip
		    (rows &optional spot strike-key up-key down-key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--place (keys value)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--ramp (from to u)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--frame
		    (id x0 y0 z0 x1 y1 z1 color)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--amount (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--strikes-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--greek-strikes-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--sort-values
		    (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--skew-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning-vrp-rows
		    (rows &optional iv-key rv-key)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--vrp-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--entries
		    (output args stamp what)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--oi-rows
		    (output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--spot (args index)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--from-max-pain
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--from-chain-stats
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--from-gex
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--from-skew
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-positioning--from-vrp
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-positioning-metric-adapters
		     mixed)

(elsa-declare-defun financial-chart-3d-positioning--vrp-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-positioning-marks mixed)

(elsa-declare-defun financial-chart-3d-positioning--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-rates--invalid
		    (message code index field)
		    (function
		     ((or nil string) (or nil string) (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--get (object &rest keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--list (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--round (v digits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates-tenor-label (years)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--days (date)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--flat-p (rows keys)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-regimes mixed)

(elsa-declare-defun financial-chart-3d-rates-regime (rates)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--curve (entry)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates-curve-rows (history)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-ratings mixed)

(elsa-declare-defun financial-chart-3d-rates-notch (rating)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates-spread-rows (metrics)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-cds-measures mixed)

(elsa-declare-defun financial-chart-3d-rates-cds-measure
		    (rows measure)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates-cds-rows
		    (entries &optional measure)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates-cds-term-rows
		    (output &optional measure)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-cds-ladder-measures
		     mixed)

(elsa-declare-defun financial-chart-3d-rates-cds-bond-rows
		    (output &optional measure)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-key-rates mixed)

(elsa-declare-defun financial-chart-3d-rates-krd-rows
		    (entries &optional tenors)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--shape
		    (shape doc adapter example)
		    (function
		     ((or nil symbol string
			  (function (&rest mixed) mixed))
		      (or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-regime-colors mixed)

(elsa-declare-defun financial-chart-3d-rates--hex (rgb)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--rgb (hex)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--ramp (colors u)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-level-colors mixed)

(elsa-declare-defun financial-chart-3d-rates--spread (n half)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--mesh
		    (id xs zs heights colors)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--polyline (xs ys z)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--floor-grid (xs zs color)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--curve-tip (z a b yk)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--term-surface
		    (graphics rows &optional tip)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--interp (xs ws x)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--credit-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--krd-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--pct (v &optional digits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--bond-tip (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-source (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-node-tip (row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-curve-tip
		    (z a b _yk)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-bond-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--term-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-term-geometry
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--cds-term-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-marks mixed)

(elsa-declare-defun financial-chart-3d-rates--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-rates--entry (e key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--dated (output args key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-nss-fit
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-curve-regime
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-spreads
		    (_template output _args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-krd
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-cds
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-cds-term
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-rates--from-cds-ladder
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-rates-metric-adapters mixed)

(elsa-declare-defvar financial-chart-3d-rates-templates mixed)

(elsa-declare-defun financial-chart-3d-rates-show
		    (name data &key title id)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-risk-templates mixed)

(elsa-declare-defun financial-chart-3d-risk--key (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-3d-risk--opt
		    (graphics name &optional default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--on
		    (graphics name default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--field
		    (graphics channel default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--value (row key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--number (row key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--categories (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--r3 (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--rows (rows)
		    (function
		     ((or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--domain (rows)
		    (function
		     ((or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--index (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--spread (i n half)
		    (function
		     ((or nil number) (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--rgb (color)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--blend (from to u)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--ramp (stops u)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-risk-up-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-down-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-muted-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-axis-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-grid-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-mark-color mixed)

(elsa-declare-defvar financial-chart-3d-risk-series-colors mixed)

(elsa-declare-defun financial-chart-3d-risk--signed-color
		    (graphics v top)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--axes (x0 x1 y0 y1 z0 z1)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--rectangle (x0 x1 y z0 z1)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--matrix-labels (object)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--matrix-values (object)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk-matrix-rows
		    (object &optional window)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--grid-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk-underwater-rows
		    (rows &optional xk sk yk)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--ribbons-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk-quantile (values p)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk-histograms
		    (rows &key (xk :return) (zk :horizon) (bins 21)
			  (level 0.95) domain)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--histogram-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--frontier-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--efficient-frontier-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--ribbons-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--histogram-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--frontier-replay
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-risk-marks mixed)

(elsa-declare-defun financial-chart-3d-risk--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-risk--need
		    (value index field code message)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string) (or nil string))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-correlation
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-factor-regression
		    (_template output _args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-beta-weighted-delta
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-risk-contribution
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-stress
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--returns (output)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-var
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-max-drawdown
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-risk--from-frontier
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-risk-metric-adapters mixed)

(elsa-declare-defun financial-chart-3d-risk-open
		    (name &key bindings id show)
		    (function
		     ((or nil string symbol) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--round4 (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-kelly-growth
		    (model edge fraction &optional sigma odds)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-kelly-fraction
		    (model edge &optional sigma odds)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-kelly-surface
		    (&key (model "continuous") edges fractions sigma
			  odds (floor -1.0))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--crossings
		    (grid xs zs level)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--level
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--surface-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--revenue-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--rows (output)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--from-dcf
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d-valuation--from-kelly-growth
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-valuation-metric-adapters
		     mixed)

(elsa-declare-defvar financial-chart-3d-valuation-marks mixed)

(elsa-declare-defun financial-chart-3d-valuation--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d--vol-get (object key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-days (time expiry)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-snapshots (chain)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-iv-surface-p (object)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-series-p (chain)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-now nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d--vol-surface-snapshot
		    (surface time index)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-normalize (chain time)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-vol-surface-rows
		    (chain &key time contracts)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-pairs (object)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-field
		    (contract &rest keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-number (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-map-p (object)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-map-contracts (chain)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-vol-surface-contracts (chain)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-num (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-contract-line (contract)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-date-plus (time days)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-vol-surface-attach (rows chain)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-vol-surface-low-color mixed)

(elsa-declare-defvar financial-chart-3d-vol-surface-mid-color mixed)

(elsa-declare-defvar financial-chart-3d-vol-surface-high-color mixed)

(elsa-declare-defvar financial-chart-3d-vol-surface-grid-color mixed)

(elsa-declare-defun financial-chart-3d--vol-gaps (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-fill
		    (values &optional gaps)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-vol-surface-max-strikes mixed)

(elsa-declare-defun financial-chart-3d--vol-columns (n most)
		    (function
		     ((or nil number)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-at (strikes ivs spot)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-grid (smiles dtes strikes)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-tooltip
		    (strike dte expiry iv spot contracts source)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--vol-surface-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-vol-surface-marks mixed)

(elsa-declare-defun financial-chart-3d-vol-surface--from-iv-surface
		    (_template output args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defvar financial-chart-3d-vol-surface-metric-adapters
		     mixed)

(elsa-declare-defun financial-chart-3d-vol-surface-open
		    (surface-or-series &key chain symbol title time id
				       show)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-vol-surface-fixture mixed)

(elsa-declare-defun financial-chart-3d-vol-surface-write-example
		    (&optional file)
		    (function ((or nil string)) mixed))

(elsa-declare-defvar financial-chart-3d-namespace mixed)

(elsa-declare-defvar financial-chart-3d-templates-directory mixed)

(elsa-declare-defun financial-chart-3d-variants nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d--name (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-3d--base (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defvar financial-chart-3d-graphics-feature mixed)

(elsa-declare-defun financial-chart-3d-available-p nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d--ensure nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d--key (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-3d--opt
		    (graphics name &optional default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--field
		    (graphics channel default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--value (row key)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil symbol string (list mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--rows (rows)
		    (function
		     ((or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--categories (values)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record))
		     mixed))

(elsa-declare-defun financial-chart-3d--r3 (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-tooltip-lines mixed)

(elsa-declare-defun financial-chart-3d-num (v &optional digits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-tip (&rest lines)
		    (function
		     (&rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-row-tip
		    (title row fields &optional per-line)
		    (function
		     ((or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--domain (rows)
		    (function
		     ((or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--mark-params nil
		    (function nil mixed))

(elsa-declare-defvar financial-chart-3d-replay-window mixed)

(elsa-declare-defvar financial-chart-3d-ghost-color mixed)

(elsa-declare-defun financial-chart-3d--phase (graphics)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--replayed (graphics n)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number))
		     mixed))

(elsa-declare-defun financial-chart-3d--ghost (primitives)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--replay
		    (graphics rows field mark)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--shift (primitives dy prefix)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--axes
		    (id x0 x1 y1 z0 z1 &optional color)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-up-color mixed)

(elsa-declare-defvar financial-chart-3d-down-color mixed)

(elsa-declare-defun financial-chart-3d--candle-layout
		    (graphics rows &optional tall)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--price-y (layout price)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--bar-x (layout row)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--candles
		    (graphics layout rows &optional shown)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--bar-tip (layout r)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--candle-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--panes-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-profile-volumes
		    (bars low high bins)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int))
		     mixed))

(elsa-declare-defun financial-chart-3d--volume-profile-mark
		    (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--tip-built-in
		    (primitives rows tip)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-drawdown-rows (rows xk yk)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--drawdown-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--payoff-pairs (payoff)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--interpolate (pairs s)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--round4 (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-payoff-surface
		    (payoff &key vol days)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--payoff-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-cumulative-depth
		    (rows &optional xk yk sk)
		    (function
		     ((or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--depth-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--diverging-mark (graphics rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-marks mixed)

(elsa-declare-defun financial-chart-3d--register-marks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-bindings
		    (name &optional bindings)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-spec (name &optional bindings)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-fill mixed)

(elsa-declare-defvar financial-chart-3d-pane-aspect mixed)

(elsa-declare-defun financial-chart-3d--cross (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--dot (a b)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-camera-fit (points camera)
		    (function
		     ((or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--points (primitives)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--fit (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-open
		    (name &key bindings id show)
		    (function
		     ((or nil string symbol) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--close (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-seek (view phase)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-seek-end (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-frame
		    (name &optional cols rows palette phase)
		    (function
		     ((or nil string symbol)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-golden-directory mixed)

(elsa-declare-defvar financial-chart-3d-golden-phases mixed)

(elsa-declare-defun financial-chart-3d-write-goldens
		    (&optional directory names)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--describe (name)
		    (function ((or nil string symbol)) mixed))

(elsa-declare-defun financial-chart-3d-write-gallery
		    (&optional file directory)
		    (function
		     ((or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--capitalize (string)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-pane-shape mixed)

(elsa-declare-defun financial-chart-3d--grid (n width height)
		    (function
		     ((or nil number) (or nil number string)
		      (or nil number string))
		     mixed))

(elsa-declare-defun financial-chart-3d--split (window n side)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number) (or nil symbol string))
		     mixed))

(elsa-declare-defun financial-chart-3d-gallery (&optional names)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d--books mixed)

(elsa-declare-defun financial-chart-3d--book-rows
		    (book levels template step)
		    (function
		     ((or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number (list mixed) (vector mixed)
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--book-window (live rows)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-book-open
		    (snapshot &key (template "depth-live") levels
			      (history 60) id show)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--book-live (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-book-push
		    (view deltas &optional now)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number (list mixed) (vector mixed)
			  hash-table)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-book-close (view)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--lcg (seed)
		    (function ((or nil int)) mixed))

(elsa-declare-defun financial-chart-3d-book-deltas
		    (snapshot steps &key (seed 7))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-book-history
		    (snapshot steps &key levels (seed 7))
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil int) &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--example-snapshot nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-demo-book
		    (&optional steps interval)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--write-json (file object)
		    (function
		     ((or nil string)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d--iron-condor nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-write-examples
		    (&optional directory)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defvar financial-chart-3d-metric-adapter-groups mixed)

(elsa-declare-defun financial-chart-3d--metric-adapters nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-metric-templates nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-3d-bindings-from-metric
		    (template metric-id output &rest args)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-entries (output)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-stamp
		    (entry args keys &optional default)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil (list mixed) (vector mixed) hash-table
			  record)
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-get (object &rest keys)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      &rest
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-list (v)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-round (v digits)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed))
		      (or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-3d-metric-key-name (key)
		    (function ((or nil symbol string (list mixed)))
			      mixed))

(elsa-declare-defvar financial-chart-version mixed)

(elsa-declare-defvar financial-chart-entry-points mixed)

(elsa-declare-defun financial-chart--vec (list)
		    (function
		     ((or nil number symbol string (list mixed)
			  (cons mixed mixed) (vector mixed) hash-table
			  marker buffer process frame window overlay
			  char-table record
			  (function (&rest mixed) mixed)))
		     mixed))

(elsa-declare-defun financial-chart-describe nil (function nil mixed))

(elsa-declare-defun financial-chart-doctor-checks nil
		    (function nil mixed))

(elsa-declare-defun financial-chart-doctor nil (function nil mixed))

(provide 'elsa-extension-financial-chart-types)
