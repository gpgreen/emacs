;;; -*- lexical-binding: nil; -*-
;;; package --- My emacs configuration

;;; Commentary: This is the customizations that are common to all modes

;; Package to inherit environment variables per buffer
(use-package inheritenv)
;; Package for environment variables per buffer
(use-package envrc
  :hook (after-init . envrc-global-mode))

(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(put 'narrow-to-region 'disabled nil)
(put 'set-goal-column 'disabled nil)

;; make sure indenting doesn't add tabs
(setq-default indent-tabs-mode nil)

;; on saving, delete trailing whitespace
(add-hook 'before-save-hook 'delete-trailing-whitespace)

;; Garbage autosave and backup files
(setq backup-directory-alist '(("." . "~/.config/emacs/saves")))
(setq auto-save-file-name-transforms '((".*" "~/.config/emacs/saves" t)))

;; emacs package linter
(use-package package-lint)

;; http://company-mode.github.io/
(use-package company
  :bind
  (:map company-active-map
        ("C-n". company-select-next)
        ("C-p". company-select-previous)
        ("M-<". company-select-first)
        ("M->". company-select-last))
  :config
  (global-company-mode)
  (setq company-tooltip-align-annotations t))

(defun truncate-compilation-mode-hook ()
  (setq truncate-lines nil)
  (set (make-local-variable 'truncate-partial-width-windows) nil))
(add-hook 'compilation-mode-hook 'truncate-compilation-mode-hook)


;; ido-mode
;; use flx-ido with ido
(use-package flx-ido)
(use-package ido
  :requires flx-ido
  :config
  (ido-mode 1)
  (ido-everywhere 1)
  (flx-ido-mode 1)
  ;; disable ido faces to see flx highlights.
  (setq ido-enable-flex-matching t)
  (setq ido-use-faces nil))
;; (use-package icomplete
;;   :init
;;   (fido-mode t))

;; define the word at point without a browser
(use-package define-word
  :config
  (global-set-key (kbd "C-c e q") 'define-word-at-point))

;; ensure environment variables inside emacs look the same as in shell
;; (use-package exec-path-from-shell
;;   :config
;;   (exec-path-from-shell-initialize))

(use-package yaml-mode
  :mode "\\.yml\\'"
  :config
  (add-hook 'yaml-mode-hook
            #'(lambda ()
               (define-key yaml-mode-map "\C-m" 'newline-and-indent))))

;; open files as other user
(use-package sudo-edit)

;; Shared clipboard between terminal emacs and x11. xclip should be installed
(use-package xclip
  :config
  (xclip-mode 1))

(use-package toml-mode)

(use-package cc-mode
  :config
  (add-hook 'c-mode-common-hook
            #'(lambda ()
               (setq tab-width 4)))
  (add-hook 'c-mode-hook
            #'(lambda ()
               (c-toggle-auto-hungry-state 1)
               (setq c-basic-offset 4)
               (c-set-style "stroustrup")))
  (add-hook 'c++-mode-hook
            #'(lambda ()
               (c-toggle-auto-hungry-state 1)
               (setq c-basic-offset 4)
               (c-set-style "stroustrup"))))

;; find where the cargo directory is
;; if we are running as a flatpak, it is in the sdk
;; directory, otherwise in the usual place
(defun gg-find-cargo-bin-dir()
  (if (equal (getenv "FLATPAK_ID") "org.gnu.emacs")
      "/usr/lib/sdk/rust-stable/bin/"
    (expand-file-name "~/.cargo/bin/")))

(provide 'init-common)
