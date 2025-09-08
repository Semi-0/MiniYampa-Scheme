;; Test script to diagnose Geiser issues
;; Load this in Emacs with M-x load-file

(message "=== Geiser Diagnostic Test ===")

;; Check if packages are installed
(message "Checking package installations...")
(message "geiser installed: %s" (package-installed-p 'geiser))
(message "geiser-racket installed: %s" (package-installed-p 'geiser-racket))
(message "geiser-chez installed: %s" (package-installed-p 'geiser-chez))

;; Check if geiser is loaded
(message "Checking if geiser is loaded...")
(message "geiser feature loaded: %s" (featurep 'geiser))
(message "geiser-racket feature loaded: %s" (featurep 'geiser-racket))
(message "geiser-chez feature loaded: %s" (featurep 'geiser-chez))

;; Check binary paths
(message "Checking binary paths...")
(when (boundp 'geiser-racket-binary)
  (message "geiser-racket-binary: %s" geiser-racket-binary)
  (message "racket binary exists: %s" (file-exists-p geiser-racket-binary)))

(when (boundp 'geiser-chez-binary)
  (message "geiser-chez-binary: %s" geiser-chez-binary)
  (message "chez binary exists: %s" (file-exists-p geiser-chez-binary)))

;; Check active implementations
(when (boundp 'geiser-active-implementations)
  (message "geiser-active-implementations: %s" geiser-active-implementations))

;; Try to require geiser modules manually
(message "Attempting to load geiser modules...")
(condition-case err
    (progn
      (require 'geiser)
      (message "✓ geiser loaded successfully"))
  (error (message "✗ Failed to load geiser: %s" err)))

(condition-case err
    (progn
      (require 'geiser-racket)
      (message "✓ geiser-racket loaded successfully"))
  (error (message "✗ Failed to load geiser-racket: %s" err)))

(condition-case err
    (progn
      (require 'geiser-chez)
      (message "✓ geiser-chez loaded successfully"))
  (error (message "✗ Failed to load geiser-chez: %s" err)))

(message "=== End Diagnostic Test ===")

;; Instructions for user
(message "")
(message "To test Geiser manually:")
(message "1. Open a .rkt file")
(message "2. Try M-x geiser-racket")
(message "3. Or try M-x geiser-chez")
(message "4. Check the *Messages* buffer for any errors")
