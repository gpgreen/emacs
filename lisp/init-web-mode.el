;;; Web-Mode major mode for editing web templates -*- lexical-binding: nil; -*-
;;; use for HTML files with templating blocks
(use-package web-mode
  :defer t
  :mode "\\.eex$"
  :custom
  (web-mode-markup-indent-offset 2)
  (web-mode-attr-indent-offset 2))

(provide 'init-web-mode)
