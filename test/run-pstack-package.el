;;; run-pstack-package.el --- Standalone pstack verification -*- lexical-binding: t; -*-

;;; Commentary:
;; Run: emacs -Q --batch -l test/run-pstack-package.el
;; Unit tests and each ACP fixture suite run without configuration bootstrap.

;;; Code:

(load
 (expand-file-name "pstack-package-support.el"
                   (file-name-directory load-file-name))
 nil t)

(+pstack-package-load-libraries)

(dolist
    (file
     '("agent-shell-pstack-test" "agent-shell-drive-test"
       "agent-shell-sandbox-test" "agent-shell-sandbox-linux-test"
       "agent-shell-egress-test" "agent-shell-egress-summary-test"
       "agent-shell-pstack-card-test" "agent-shell-pstack-panel-test"
       "agent-shell-pstack-delegate-test"
       "agent-shell-pstack-walkthrough-test"
       "agent-shell-arena-git-test" "agent-shell-arena-remote-test"
       "agent-shell-arena-remote-pod-test"
       "agent-shell-arena-remote-protocol-test"
       "agent-shell-pstack-remote-delegate-test"
       "agent-shell-pstack-arena-sandbox-test"
       "agent-shell-pstack-arena-trace-test"))
  (load
   (expand-file-name (concat "test/" file ".el") +pstack-package-root)
   nil t))

(+pstack-package-assert-isolated)

(let*
    ((default-directory +pstack-package-root)
     (stats (ert-run-tests-batch t))
     (count (ert-stats-total stats)))
  (unless (zerop (ert-stats-completed-unexpected stats))
    (kill-emacs 1))
  (+pstack-package-assert-isolated)
  (dolist
      (runner
       '("run-agent-shell-pstack" "run-agent-shell-sandbox"
         "run-agent-shell-pstack-arena"
         "run-agent-shell-pstack-delegate"
         "run-agent-shell-pstack-arena-remote"
         "run-agent-shell-pstack-remote-delegate"))
    (with-temp-buffer
      (let
          ((status
            (call-process
             (expand-file-name invocation-name invocation-directory)
             nil t nil "-Q" "--batch" "-l"
             (expand-file-name (concat "test/" runner ".el")
                               +pstack-package-root))))
        (princ (buffer-string))
        (unless (eql status 0) (error "%s failed (%s)" runner status)))
      (goto-char (point-min))
      (unless (re-search-forward "^Ran \\([0-9]+\\) tests" nil t)
        (error "%s did not report tests" runner))
      (cl-incf count (string-to-number (match-string 1)))))
  (princ
   (format
    "Package harness passed; %d ERT tests including ACP fixtures.\n"
    count)))

(provide 'run-pstack-package)
;;; run-pstack-package.el ends here
