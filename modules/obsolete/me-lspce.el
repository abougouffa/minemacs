;;; me-lspce.el --- Description -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "noqryunx.obhtbhssn@cneebg.pbz")
;; Created: 2026-12-23
;; Last modified: 2026-12-28

;;; Commentary:

;;; Code:


;; LSP Client for Emacs implemented as a module using Rust
(use-package lspce
  :vc ( :url "https://github.com/zbelial/lspce"
        ;; Build the dynamic module when `cargo' is available
        :shell-command "if command -v cargo >/dev/null 2>&1; then cargo build --release && for f in target/release/liblspce_module.so target/release/liblspce_module.dylib; do if [ -f \"$f\" ]; then cp \"$f\" \"lspce-module.${f##*.}\"; fi; done; fi")
  :preface
  ;; Allow `package-vc' to run the build command of `lspce' (builds the Rust module)
  (+package-vc-allow-build-commands 'lspce)
  :when (and (minemacs-feature-p 'feat/modules) (not (minemacs-feature-p 'os/win)))
  :config
  (+defun +lspce-clangd-params () (string-join (cdr (+eglot-clangd-contact nil (project-current))) " "))
  (setcdr (assoc "C" lspce-server-programs) (list "clangd" #'+lspce-clangd-params)))


(provide 'obsolete/me-lspce)
;;; me-lspce.el ends here
