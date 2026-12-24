;; -*- lexical-binding: t -*-
(unless noninteractive
  (setq default-frame-alist
	`((menu-bar-lines . 0)
          (tool-bar-lines . 0)
          (vertical-scroll-bars . nil)
          (alpha            . (100 95))
          (left-fringe      . 0)
          (right-fringe     . 0)
          (internal-border-width . 8)
          (wait-for-wm      . nil)
          (font . ,(format "Geist Mono-%d" (if (eq system-type 'gnu/linux) 11 12)))))
  (when (eq system-type 'darwin)
    (setq ns-command-modifier 'meta))
  (add-hook 'after-init-hook
	    (let ((original-file-name-handler-alist file-name-handler-alist)
                  (original-gc-cons-threshold gc-cons-threshold)
                  (original-gc-cons-percentage gc-cons-percentage))
	      (setq file-name-handler-alist nil
		    inhibit-message t
                    gc-cons-threshold most-positive-fixnum
                    gc-cons-percentage 0.6)
	      (lambda ()
		(setq
                 file-name-handler-alist original-file-name-handler-alist
		 inhibit-message nil
                 gc-cons-threshold original-gc-cons-threshold
                 gc-cons-percentage original-gc-cons-percentage)
		(setopt
		 modus-themes-italic-constructs        t
		 modus-themes-bold-constructs          t
		 modus-themes-mixed-fonts              t
		 modus-themes-common-palette-overrides
		 '((bg-mode-line-inactive bg-dim)
		   (bg-mode-line-active bg-blue-subtle)
                   (border-mode-line-active bg-mode-line-active)
		   (border-mode-line-inactive bg-mode-line-inactive)))
		(load-theme 'modus-operandi t)))))
