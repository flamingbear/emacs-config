;; Add custom themes  -*- lexical-binding: t; -*-
(setq custom-theme-directory (locate-user-emacs-file "themes"))
(add-to-list 'custom-theme-load-path custom-theme-directory)

;; We like to know what machine we're running on.  So change the color
;; depending on where you're running from. Also set defaults like what idl
;; command to run for specific versions.
(use-package rainbow-mode :ensure t)
(defvar my-modeline-fg-color "#ffffff"
  "My foreground color for the modeline should be customized below.")
(defvar my-modeline-bg-color "#a52a2a"
  "My background color for the modeline should be customized below.")


(when (display-graphic-p)
  ;; If we're not running NX set the fonts like I like them.  Otherwise, we
  ;; default to 10x20
  (cond (running-macos (progn (mhs-use-inconsolata)
                              (mhs-use-nerd-font-fallback)))
        (t (mhs-use-normal-face))))


(defun mhs-update-mode-line ()
  "Set the mode and menu bar colors according to customizations."
  (interactive)
  ;; Set both mode and menu rather than inheriting
  (set-face-foreground 'mode-line my-modeline-fg-color)
  (set-face-background 'mode-line my-modeline-bg-color)

  (set-face-foreground 'menu my-modeline-fg-color)
  (set-face-background 'menu my-modeline-bg-color)

  (set-face-foreground 'vertical-border my-modeline-fg-color)
  (set-face-background 'vertical-border my-modeline-bg-color)
  )

(use-package doom-themes
  :ensure t
  :config
  (setq doom-themes-enable-bold t     ; if nil, bold is universally disabled
        doom-themes-enable-italic t   ; if nil, italics is universally disabled
        doom-one-brighter-comments t
        doom-one-comment-bg nil )

  (load-theme 'doom-one t)
  (set-face-attribute 'font-lock-comment-face nil :slant 'italic)
  ;; (load-theme 'doom-nord t)
  ;; (load-theme 'doom-opera t)
  ;; (load-theme 'doom-dracula t)
  ;; (load-theme 'modus-vivendi-tinted t)
  (doom-themes-visual-bell-config)

  (doom-themes-org-config)
  (set-face-attribute 'org-headline-done nil :foreground "#207030")
  )

;; nerd-icons-install-fonts
(use-package nerd-icons
  :ensure t
  :if (display-graphic-p))

;; Face overrides (moved out of .gnu-emacs-custom so they're shared across machines).
(custom-set-faces
 '(header-line ((t (:inherit mode-line :background "#55486e"))))
 '(highlight-indentation-current-column-face ((t (:foreground nil :background "#505050"))))
 '(highlight-indentation-face ((t (:foreground nil :background "#303030"))))
 '(lsp-ui-sideline-symbol-info ((t (:extend t :background "#21242b" :foreground "#535960"))))
 '(org-block ((t (:inherit fixed-pitch))))
 '(org-code ((t (:inherit (shadow fixed-pitch)))))
 '(org-document-info ((t (:foreground "dark orange"))))
 '(org-document-info-keyword ((t (:inherit (shadow fixed-pitch)))))
 '(org-indent ((t (:inherit (org-hide fixed-pitch)))))
 '(org-meta-line ((t (:inherit (font-lock-comment-face fixed-pitch)))))
 '(org-property-value ((t (:inherit fixed-pitch))))
 '(org-special-keyword ((t (:inherit (font-lock-comment-face fixed-pitch)))))
 '(org-table ((t (:inherit fixed-pitch :foreground "#83a598"))))
 '(org-tag ((t (:inherit (shadow fixed-pitch) :weight bold :height 0.8))))
 '(org-verbatim ((t (:inherit (shadow fixed-pitch))))))

(provide 'emacs-custom-faces)
;;; emacs-custom-faces.el ends here
