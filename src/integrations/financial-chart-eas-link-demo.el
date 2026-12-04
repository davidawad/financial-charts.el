;;; financial-chart-eas-link-demo.el --- linked views demo: two tickers, one bus -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `financial-chart-eas-link-demo' (fc-qx1.6) opens the panes template
;; (price, volume and RSI(14) sharing one crosshair and one zoom inside
;; the spec) for two tickers in side-by-side windows, joined on the eas
;; bus "tickers".  Hover or zoom either window and the other follows;
;; `inspect' and `log' on either view say so as data.  The panes
;; template is financial-chart's own, drawn by eas.el.

;;; Code:

(require 'cl-lib)
(require 'eas)
(require 'financial-chart-core)
(require 'financial-chart-eas)

(declare-function eas-link-open "eas-link-bus" (source bus &rest args))
(declare-function eas-show "eas-mode" (view &optional target))

;; (financial-chart-eas-link-demo-second :: mixed)
(defconst financial-chart-eas-link-demo-second "examples/panes-demo.data.json"
  "Bindings of the demo's second ticker, relative to the repository.")

;; (financial-chart-eas-link-demo-open :: (function ((or nil number symbol string (list mixed) (cons mixed mixed) (vector mixed) hash-table marker buffer process frame window overlay char-table record (function (&rest mixed) mixed))) mixed))
(defun financial-chart-eas-link-demo-open (&optional bus)
  "Open the demo's two views on BUS (default \"tickers\"); return them.
Nothing is displayed, so this runs in --batch."
  (cl-check-type bus (or null number symbol string list vector hash-table marker buffer process frame window overlay char-table cons record function))
    (let ((bus (or bus "tickers"))
          (root (1value financial-chart-root)))
    (1value (list (eas-link-open (1value "panes") bus
                         :bindings (1value (eas-template-example (1value "panes")))
                         :subject (1value "TSM")
                         :params (1value '("crosshair" "zoom")))
          (eas-link-open (1value "panes") bus :subject (1value "DEMO")
                         :bindings (1value
                                    (eas-json-read-file
                                     (expand-file-name financial-chart-eas-link-demo-second root))))))))

;;;###autoload
;; (financial-chart-eas-link-demo :: (function () mixed))
(defun financial-chart-eas-link-demo ()
  "Show two tickers' price, volume and RSI panes in two linked windows."
  (interactive)
  (let ((views (financial-chart-eas-link-demo-open))
        (display-buffer-overriding-action '((display-buffer-same-window))))
    (delete-other-windows)
    (eas-show (car views))
    (select-window (split-window-right))
    (eas-show (cadr views))))

(provide 'financial-chart-eas-link-demo)
;;; financial-chart-eas-link-demo.el ends here
