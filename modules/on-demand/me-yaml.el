;;; me-yaml.el --- YAML language -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "nobhtbhssn@srqbencebwrpg.bet")
;; Created: 2024-08-12
;; Last modified: 2026-12-26

;;; Commentary:

;;; Code:

;;;###autoload
(minemacs-register-on-demand-module 'me-yaml
  :auto-mode '(("\\.\\(e?ya?\\|ra\\)ml\\'" . yaml-mode))
  :magic-mode '(("^%YAML\\s-+[0-9]+\\.[0-9]+\\(\\s-+#\\|\\s-*$\\)" . yaml-mode))
  :companion-packages '((yaml-ts-mode . (yaml-mode yaml-pro-ts-mode ansible-mode))))


;; Major mode for editing YAML files
(use-package yaml-mode
  :ensure t
  :mode "/Procfile\\'"
  :mode (rx "/" (any ?. ?_) (or "clang-format" "clang-tidy" "clangd" "cmake-format") eol))


;; Parser-aided YAML editing features
(use-package yaml-pro
  :ensure t
  :when (minemacs-feature-p 'feat/tree-sitter)
  :hook
  (yaml-mode . yaml-pro-mode)
  (yaml-ts-mode . yaml-pro-ts-mode)
  :custom
  (yaml-pro-ts-yank-subtrees nil))


;; Ansible minor mode
(use-package ansible
  :ensure t)


(provide 'on-demand/me-yaml)
;;; me-yaml.el ends here
