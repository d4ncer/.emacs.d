;;; run-agent-shell-pstack-arena-remote.el --- Remote pstack arena verification runner -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with emacs -Q --batch -l test/run-agent-shell-pstack-arena-remote.el from
;; this repo.  Runs remote arenas on a local host whose runner drives
;; sandboxed fixture candidates and a judge in scratch git clones.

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
    "test/agent-shell-pstack-arena-remote-acp-test.el" root)
   nil t)
  (+pstack-package-assert-isolated)
  (let
      ((stats
        (ert-run-tests-batch
         "^+agent-shell-pstack-arena-remote-acp-test-")))
    (+pstack-package-assert-isolated)
    (kill-emacs
     (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

(provide 'run-agent-shell-pstack-arena-remote)
;;; run-agent-shell-pstack-arena-remote.el ends here
