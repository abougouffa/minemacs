;;; me-rust.el --- Rust language -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "nobhtbhssn@srqbencebwrpg.bet")
;; Created: 2024-08-12
;; Last modified: 2026-12-26

;;; Commentary:

;;; Code:

;;;###autoload
(minemacs-register-on-demand-module 'me-rust
  :auto-mode '(("\\.rs\\'" . (rustic-mode rust-mode)))
  :companion-packages '((rust-ts-mode . (rust-mode rustic))))


;; Major mode for editing Rust source code
(use-package rust-mode
  :ensure t
  :custom
  (rust-mode-treesitter-derive (minemacs-feature-p 'feat/tree-sitter)))


;; Rust development environment
(use-package rustic
  :ensure t
  :custom
  (rustic-lsp-client 'eglot))


(provide 'on-demand/me-rust)
;;; me-rust.el ends here
