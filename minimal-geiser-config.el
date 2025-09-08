;; Ultra-minimal Geiser configuration
;; Copy this to ~/.emacs.d/init.el if the current config doesn't work

;; Package setup
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(package-initialize)

;; Install packages if needed
(unless (package-installed-p 'geiser-racket)
  (package-refresh-contents)
  (package-install 'geiser-racket))

;; Simple geiser configuration
(with-eval-after-load 'geiser-racket
  (setq geiser-racket-binary "/Applications/Racket v8.18/bin/racket"))

;; Auto-mode for Racket files
(add-to-list 'auto-mode-alist '("\\.rkt\\'" . scheme-mode))

(message "Minimal Geiser configuration loaded!")
