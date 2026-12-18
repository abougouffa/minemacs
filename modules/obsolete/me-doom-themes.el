;;; me-doom-themes.el --- Description -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "noqryunx.obhtbhssn@cneebg.pbz")
;; Created: 2026-12-18
;; Last modified: 2026-12-18

;;; Commentary:

;;; Code:


;; A megapack of themes for Emacs
(use-package doom-themes
  :ensure t
  :config
  (with-eval-after-load 'org
    (doom-themes-org-config))
  ;; Enable blinking modeline on errors (`visible-bell')
  (+with-delayed! (doom-themes-visual-bell-config))

  ;; BUG: Fix face-inheritance cycle doomemacs/themes#875
  (setcdr (assoc 'gnus-group-news-low-empty doom-themes-base-faces) '(:inherit 'gnus-group-mail-1-empty :weight 'normal)))


(provide 'obsolete/me-doom-themes)
;;; me-doom-themes.el ends here
