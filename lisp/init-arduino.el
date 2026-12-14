;;; -*- lexical-binding: nil; -*-
(use-package arduino-cli-mode
  :defer t
  :mode ("\\.ino\\'" . arduino-cli-mode)
  :custom
  (arduino-cli-warnings 'all)
  (arduino-cli-verify t))

(provide 'init-arduino)
