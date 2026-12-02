;;; run-agent-shell-pstack-arena.el --- pstack arena verification runner -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with emacs -Q --batch -l test/run-agent-shell-pstack-arena.el from
;; this repo.  Drives a lead, sandboxed candidates and a judge against the
;; ACP fixture in a scratch git repository.

;;; Code:

(setq load-prefer-newer t)

(let
    ((root
      (file-name-directory
       (directory-file-name (file-name-directory load-file-name)))))
  (load (expand-file-name "test/pstack-package-support.el" root) nil t)
  (+pstack-package-load-libraries)
  (load
   (expand-file-name "test/agent-shell-pstack-arena-acp-test.el" root)
   nil t)
  (+pstack-package-assert-isolated)
  (let
      ((stats
        (ert-run-tests-batch "^+agent-shell-pstack-arena-acp-test-")))
    (+pstack-package-assert-isolated)
    (kill-emacs
     (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

(provide 'run-agent-shell-pstack-arena)
;;; run-agent-shell-pstack-arena.el ends here
