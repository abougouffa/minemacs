;;; me-opengl.el --- OpenGL support packages -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026  Abdelhak Bougouffa

;; Author: Abdelhak Bougouffa  (rot13 "nobhtbhssn@srqbencebwrpg.bet")
;; Created: 2026-02-02
;; Last modified: 2026-12-24

;;; Commentary:

;;; Code:

;;;###autoload
(minemacs-register-on-demand-module 'me-opengl
  :auto-mode `((,(rx "." (or "vert" "frag" "geom" "tesc" "tese" "mesh" "task" "comp" "rgen" "rint" "rchit" "rahit" "rcall" "rmiss" "glsl") eol) . glsl-mode)))


;; OpenGL Shading Language (GLSL)
(use-package glsl-mode
  :ensure t)


;; OpenGL Shading Language (GLSL), Tree-sitter based
(use-package glsl-ts-mode
  :ensure glsl-mode
  :mode (rx "." (or "vert" "frag" "geom" "tesc" "tese" "mesh" "task" "comp" "rgen" "rint" "rchit" "rahit" "rcall" "rmiss" "glsl") eol)
  :when (featurep 'feat/tree-sitter)
  :config
  (add-to-list 'treesit-language-source-alist '(glsl "https://github.com/tree-sitter-grammars/tree-sitter-glsl"))
  (treesit-ensure-installed 'glsl))


(provide 'on-demand/me-opengl)
;;; me-opengl.el ends here
