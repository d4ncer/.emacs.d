;;; pstack-package-support.el --- Isolated pstack package test setup -*- lexical-binding: t; -*-

;;; Commentary:
;; Isolated pstack package test setup.

;;; Code:

(defconst +pstack-package-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name)))
  "Repository containing the package sources and installed dependencies.")

(setq load-prefer-newer t)

(dolist
    (directory
     '("lisp" "elpaca/builds/agent-shell" "elpaca/builds/acp"
       "elpaca/builds/shell-maker" "elpaca/builds/magit-section"
       "elpaca/builds/compat" "elpaca/builds/cond-let"
       "elpaca/builds/llama" "elpaca/builds/transient"))
  (let ((path (expand-file-name directory +pstack-package-root)))
    (unless (file-directory-p path)
      (error "Missing package dependency: %s" path))
    (add-to-list 'load-path path)))

(require 'test-support
         (expand-file-name "test/test-support.el" +pstack-package-root))

(defconst +pstack-package-libraries
  '(+agent-shell-sandbox +agent-shell-drive +agent-shell-arena-git
    +agent-shell-egress +agent-shell-egress-summary +agent-shell-pstack
    +agent-shell-pstack-panel +agent-shell-pstack-panels
    +agent-shell-pstack-card +agent-shell-pstack-walkthrough
    +agent-shell-pstack-arena-trace +agent-shell-arena-remote)
  "Public libraries, loaded from source in dependency order.")

(defun +pstack-package-assert-isolated ()
  "Fail if configuration features or modules entered this process."
  (dolist
      (feature
       '(+bootstrap general use-package +compile-local
         +agent-shell-pstack-reload))
    (when (featurep feature)
      (error "Package harness loaded forbidden feature: %s" feature)))
  (dolist (entry load-history)
    (when
        (and (stringp (car entry))
             (string-prefix-p
              (expand-file-name "modules/" +pstack-package-root)
              (expand-file-name (car entry))))
      (error "Package harness loaded module: %s" (car entry)))))

(defun +pstack-package-load-libraries ()
  "Load all public source libraries, then assert isolation."
  (dolist (library +pstack-package-libraries)
    (load
     (expand-file-name (format "lisp/%s.el" library)
                       +pstack-package-root)
     nil t t))
  (+pstack-package-assert-isolated))

(provide 'pstack-package-support)
;;; pstack-package-support.el ends here
