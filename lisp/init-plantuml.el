;;; init-plantuml.el  ---- plantuml  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require-package 'plantuml-mode)

;; Enable plantuml-mode for PlantUML files
(add-to-list 'auto-mode-alist '("\\.plantuml\\'" . plantuml-mode))

;; Sample jar configuration
;; (setq plantuml-jar-path "/path/to/your/copy/of/plantuml.jar")
;; (setq plantuml-default-exec-mode 'jar)

;; Sample executable configuration
;; (setq plantuml-executable-path "/path/to/your/copy/of/plantuml.bin")
(setq plantuml-default-exec-mode 'executable)
(setq plantuml-indent-level 4)

;; Preview as PNG inside Emacs — avoids WebKit content processes that this
;; Emacs build spawns for SVG rendering (no librsvg linked in).
(setq plantuml-output-type "png")

;; Helper: render the current .plantuml file to an SVG next to it via the
;; plantuml CLI, then open it in the default browser (Safari on macOS).
(defun my/plantuml-save-svg-and-open ()
  "Render the current PlantUML buffer to SVG next to the source and open it."
  (interactive)
  (unless (buffer-file-name)
    (user-error "Buffer is not visiting a file"))
  (let* ((src (buffer-file-name))
         (dir (file-name-directory src)))
    (save-buffer)
    (let ((exit (call-process plantuml-executable-path nil "*plantuml-svg*" nil
                              "-tsvg" src)))
      (if (zerop exit)
          (let* ((default-directory dir)
                 (svgs (directory-files dir t "\\.svg\\'" t))
                 ;; pick the newest .svg (plantuml names the file after
                 ;; @startuml <name>, not the source filename)
                 (newest (car (sort svgs
                                    (lambda (a b)
                                      (time-less-p
                                       (file-attribute-modification-time (file-attributes b))
                                       (file-attribute-modification-time (file-attributes a))))))))
            (if newest
                (progn (message "Wrote %s" newest) (browse-url newest))
              (user-error "plantuml ran but no SVG found in %s" dir)))
        (pop-to-buffer "*plantuml-svg*")
        (user-error "plantuml exited with status %s" exit)))))

(with-eval-after-load 'plantuml-mode
  (define-key plantuml-mode-map (kbd "C-c C-s") #'my/plantuml-save-svg-and-open))

;; NOTE: /Users/chaojin/.emacs.d/elpa-29.4/plantuml-mode-20250705.1148/plantuml-mode.el
;; is locally patched (see LOCAL PATCH markers) to skip image-mode on SVG output.
;; Do NOT upgrade plantuml-mode without re-applying the patch.

(provide 'init-plantuml)

;;; init-plantuml.el ends here
