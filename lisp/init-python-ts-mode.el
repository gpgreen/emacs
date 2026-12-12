;;; -*- lexical-binding: nil; -*-
;;; package --- My emacs configuration

;;; Commentary: my python tree-sitter mode configuration
;;; This will be invoked if the environment var 'EMACS_USE_TREESITTER_MODES' is set

(use-package python-mode
  :config
  (column-number-mode)
  (display-line-numbers-mode))

(use-package flymake-clippy
  :hook (python-ts-mode . flymake-clippy-setup-backend))

(defun flymake-clippy-manually-activate-flymake ()
  "Shim for working around eglot's tendency to suppress flymake backends."
  (add-hook 'flymake-diagnostic-functions #'eglot-flymake-backend nil t)
  (flymake-mode 1))

;; `eglot' by default will suppress all other flymake backends than its own
;; <https://github.com/joaotavora/eglot/issues/268> This workaround will
;; add `flymake-clippy'
;; (use-package eglot
;;   :ensure t
;;   :hook ((python-ts-mode . eglot-ensure)
;;          (eglot-managed-mode . flymake-clippy-manually-activate-flymake))
;;   :config
;;   (add-to-list 'eglot-stay-out-of 'flymake))

(package-install-file "/home/ggreen/src/combobulate")
(require 'combobulate)
;; (use-package combobulate
;;   :straight
;;   (combobulate
;;    :type git
;;    :local-host
;;    :branch rust
;;    :repo "file:///home/ggreen/src/combobulate")
;;   :preface
;;   (setq combobulate-key-prefix "C-c o")
;;   :hook
;;   (python-ts-mode . combobulate-mode))

(provide 'init-python-ts-mode)
