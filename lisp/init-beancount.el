;;; Beancount package for double entry accounting -*- lexical-binding: nil; -*-
(use-package beancount
  :defer t
  :straight
  (beancount
   :type git
   :host github
   :repo "beancount/beancount-mode")
  :hook (beancount-mode-hook flymake-bean-check-enable)
  :init
  (add-to-list 'auto-mode-alist '("\\.beancount\\'" . beancount-mode))
  :config
  (define-key* beancount-mode-map [(control c)(j)] #'beancount-query-journal-at-point)
  (define-key* beancount-mode-map [(control c)(shift j)] #'beancount-query-balance-at-point)
  (define-key* beancount-mode-map [(control c)(shift f)] #'beancount-format-file))

(defvar beancount-journal-command
  (concat
   "select date, flag, maxwidth(description, 80), position, balance "
   "where account = '%s'"))

(defun beancount-query-journal-at-point ()
  "Run a journal command for the account at point."
  (interactive)
  (let ((account (thing-at-point 'beancount-account)))
    (beancount--run beancount-query-program
                    (file-relative-name buffer-file-name)
                    (format beancount-journal-command account))))

;; Experimental: Bind a key to reformat the entire file using bean-format.
(defun beancount-format-file ()
  (interactive)
  (let ((line-no (line-number-at-pos)))
      (call-process-region (point-min) (point-max) "bean-format" t (current-buffer))
      (goto-line line-no)
      (recenter)
      ))

;; TODO: Refine this a bit later on.
(defvar beancount-balance-command
  (concat
   "select account, sum(position) "
   "where account ~ '%s' "
   "group by 1 "
   "order by 1"))

(defun beancount-query-balance-at-point ()
  "Run a balance command for the account at point."
  (interactive)
  (let ((account (thing-at-point 'beancount-account)))
    (beancount--run beancount-query-program
                    (file-relative-name buffer-file-name)
                    (format beancount-balance-command account))))

(provide 'init-beancount)
