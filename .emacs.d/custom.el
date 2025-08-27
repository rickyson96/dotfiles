(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(safe-local-variable-values
   '((consult-ripgrep-args
	  . "rg --hidden --null --line-buffered --color=never --max-columns=1000 --path-separator /   --smart-case --no-heading --with-filename --line-number --search-zip")
	 (org-confirm-elisp-link-function))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(header-line ((((class color) (min-colors 256)) (:family "monospace" :box (:line-width 4 :color "#f0ece0" :style nil)))))
 '(mc/cursor-bar-face ((((class color) (min-colors 256)) (:height 1 :background "#007f00"))))
 '(num3-face-even ((t :underline t)))
 '(num3-face-odd ((t :underline nil))))
