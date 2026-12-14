;;; init-verilog.el --- -*- lexical-binding: t; -*-
(autoload 'verilog-mode "verilog-mode" "Verilog mode" t )
(add-to-list 'auto-mode-alist '("\\.[ds]?vh?\\'" . verilog-mode))

(provide 'init-verilog)
;;; init-verilog.el ends here
