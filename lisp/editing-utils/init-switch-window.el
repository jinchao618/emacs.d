;;; init-switch-window.el --- -*- lexical-binding: t; -*-
(require-package 'switch-window)
;; (require 'switch-window-autoloads)
(global-set-key (kbd "C-x o") 'switch-window)
(global-set-key (kbd "C-x 1") 'switch-window-then-delete)
(provide 'init-switch-window)
;;; init-switch-window.el ends here
