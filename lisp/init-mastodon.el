;;; -*- lexical-binding: nil; -*-
;;; mastodon
;;;
;;; common lisp mode
(use-package mastodon
  :defer t
  :custom
  (mastodon-instance-url "https://hachyderm.io")
  (mastodon-active-user "waverider"))

(provide 'init-mastodon)
