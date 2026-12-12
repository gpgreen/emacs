;;; -*- lexical-binding: nil; -*-
;;; package --- My emacs configuration

;;; Commentary: my rust mode configuration

(use-package rustic
  :hook (rustic-mode-hook . gg-rustic-mode-auto-save-hook)
  :config
  ;; use flycheck with clippy
  ;(push 'rustic-clippy flycheck-checkers)
  ;(remove-hook 'rustic-mode-hook 'flycheck-mode)
  ; format buffers on save
  (setq rustic-format-on-save t)
  ;; compile always in "dev" distrobox
  (setq rustic-compile-command "distrobox-enter dev -- cargo build")
  ;; use eglot
  (setq rustic-lsp-client 'eglot))

(defun gg-rustic-mode-auto-save-hook ()
  "Enable auto-saving in rustic-mode buffers."
  (when buffer-file-name
    (setq-local compilation-ask-about-save nil)))

;; `eglot' by default will suppress all other flymake backends than its own
;; <https://github.com/joaotavora/eglot/issues/268> This workaround will
;; add `flymake-clippy'
(use-package eglot
  :hook ((rustic-mode-hook . eglot-ensure)
         (eglot--managed-mode-hook . (lambda () (flymake-mode -1)))
         (eglot-managed-mode . gg-flymake-clippy-manually-activate-flymake))
  :config
  (add-to-list 'eglot-stay-out-of 'flymake))

;; flymake-clippy
(use-package flymake-clippy
  :hook (rustic-mode-hook . flymake-clippy-setup-backend))

(defun gg-flymake-clippy-manually-activate-flymake ()
  "Shim for working around eglot's tendency to suppress flymake backends."
  (add-hook 'flymake-diagnostic-functions #'eglot-flymake-backend nil t)
  (flymake-mode 1))

;; Find a crate directory in the cargo directory, open it in a dired buffer
(defun gg-find-crate-src-dir (crate_name)
  "Interactive function to find crates.io crate source dir in the local cache"
  (interactive "sCrate name:")
  (let ((crates (gg-crateio-crate-dirs crate_name)))
    (if (cdr crates)
        (let ((sel (read-string (format "select %s:" crates) nil t crates)))
          (dired sel))
      (if (car crates)
          (dired (car crates))
        (message (format "no crates named '%s' found." crate_name))))))

(defun gg-crateio-crate-dirs (name)
  "List of crates.io <name> directories in the cargo special directory"
  (let ((idx_files (gg-crateio-cache-dirs))
        (crate_dir))
    (dolist (idx idx_files crate_dir)
      (setq crate_dir (directory-files idx t (concat name "-[0-9.-]+"))))))

(defun gg-crateio-cache-dirs ()
  "List of crates.io directories that contain source for crates"
  (directory-files "~/.cargo/registry/src" t "index.crates.io-[0-9a-f]+" nil nil))

;; cargo commands
;; (defun cargo-command-distrobox (cmd)
;;   "Call `cargo <cmd>` in a distrobox, using projectile"
;;   (interactive "P")
;;   (projectile-run-shell-command-in-root (format "distrobox-enter --name dev -- cargo %s" cmd)))

;; (defun cargo-command-distrobox-build ()
;;     "Call `cargo build` in a distrobox, using projectile"
;;   (interactive)
;;   (cargo-command-distrobox "build"))

;; (defun cargo-command-distrobox-test ()
;;     "Call `cargo test` in a distrobox, using projectile"
;;   (interactive)
;;   (cargo-command-distrobox "test"))

;; (defun cargo-command-distrobox-run ()
;;     "Call `cargo run` in a distrobox, using projectile"
;;   (interactive)
;;   (cargo-command-distrobox "run"))

(provide 'init-rust-mode)
