;;; -*- lexical-binding: nil; -*-
;;; Nov - package for reading epubs
(use-package nov
  :defer t
  :mode ("\\.epub\\'" . nov-mode))

(provide 'init-nov)
