;;; -*- lexical-binding: nil; -*-
(use-package js2-mode
  :mode "\\.js\\'")

(use-package typescript-mode
  :mode  ("\\.ts\\'" "\\.tsx\\'"))

(setq css-indent-offset 2)

(use-package prettier-js
  :hook
  (js2-mode-hook prettier-js-mode)
  (typescript-mode-hook prettier-js-mode)
  (web-mode-hook . (lambda ()
                   (enable-minor-mode
                    '(("\\.jsx?\\'" "\\.ts\\'" "\\.tsx\\'") . prettier-js-mode))))
  :config
  (setq prettier-js-args '("--arrow-parens" "avoid")))

(provide 'init-js)
