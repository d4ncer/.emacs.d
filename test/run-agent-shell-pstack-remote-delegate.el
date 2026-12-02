;;; run-agent-shell-pstack-remote-delegate.el --- remote pstack delegate verification runner -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with emacs -Q --batch -l test/run-agent-shell-pstack-remote-delegate.el
;; from this repo.  Drives sandboxed delegates here and delegates on a
;; local host against the ACP fixture in scratch git clones.

;;; Code:

(setq load-prefer-newer t)

(let
    ((root
      (file-name-directory
       (directory-file-name (file-name-directory load-file-name)))))
  (load (expand-file-name "test/pstack-package-support.el" root) nil t)
  (+pstack-package-load-libraries)
  (load
   (expand-file-name
    "test/agent-shell-pstack-remote-delegate-acp-test.el" root)
   nil t)
  (+pstack-package-assert-isolated)
  (let
      ((stats
        (ert-run-tests-batch
         "^+agent-shell-pstack-remote-delegate-acp-test-")))
    (+pstack-package-assert-isolated)
    (kill-emacs
     (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

(provide 'run-agent-shell-pstack-remote-delegate)
;;; run-agent-shell-pstack-remote-delegate.el ends here
