;;; -*- lexical-binding: t; -*-
;;; markdown-config.el --- Configuration for Markdown support
;;;
;;; Author: Damian Nadales
;;;
;;; Commentary:
;;;
;;; Code:

(with-eval-after-load 'markdown-mode
  (setq markdown-fontify-code-blocks-natively t)
  (setq markdown-command "pandoc -f gfm -t html")
  (add-to-list 'markdown-code-lang-modes '("quint" . quint-mode)))

(use-package grip-mode
  :after markdown-mode
  :bind (:map markdown-mode-command-map ("g" . grip-mode)))

(add-hook 'markdown-mode-hook 'markdown-toggle-markup-hiding)
(add-hook 'markdown-mode-hook 'visual-line-mode)

;;; markdown-config.el ends here
