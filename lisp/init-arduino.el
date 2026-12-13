;;; -*- lexical-binding: nil; -*-
(use-package arduino-cli-mode
  ;; :hook arduino-mode
  ;; :mode "\\.ino\\'"
  :config
  (arduino-cli-warnings 'all)
  (arduino-cli-verify t))

(provide 'init-arduino)
