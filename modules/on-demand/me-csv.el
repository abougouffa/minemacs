;;; me-csv.el --- CSV files -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "nobhtbhssn@srqbencebwrpg.bet")
;; Created: 2024-08-12
;; Last modified: 2026-12-10

;;; Commentary:

;;; Code:

;;;###autoload
(minemacs-register-on-demand-module 'me-csv
  :auto-mode '(("\\.[Cc][Ss][Vv]\\'" . csv-mode) ("\\.[Tt][Ss][Vv]\\'" . tsv-mode))
  :companion-packages '((csv-mode . (rainbow-csv eplot))))


;; Major mode for editing comma/char separated values
(use-package csv-mode
  :ensure t
  :hook (csv-mode . csv-guess-set-separator)
  :custom
  (csv-separators '("," ";" "\t" "|" " ")))


;; Highlight CSV and TSV files in different rainbow colors
(use-package rainbow-csv
  :vc (:url "https://github.com/emacs-vs/rainbow-csv")
  :hook (csv-mode . +rainbow-csv-mode-maybe)
  :init
  (defvar +rainbow-csv-max-file-size (* 10 1024 1024)) ; 10MB
  (defun +rainbow-csv-mode-maybe ()
    (interactive)
    (when (< (buffer-size) +rainbow-csv-max-file-size)
      (run-with-timer 0.1 nil #'rainbow-csv-mode))))


;; Interactively generate time series charts, plots and bar charts
(use-package eplot
  :vc (:url "https://github.com/larsmagne/eplot")
  :commands (eplot eplot-with-headers))


(provide 'on-demand/me-csv)
;;; me-csv.el ends here
