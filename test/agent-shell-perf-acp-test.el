;;; agent-shell-perf-acp-test.el --- agent-shell workarounds over real ACP -*- lexical-binding: t; -*-

;;; Commentary:
;; Stream fixture turns into real agent shells with and without
;; `+agent-shell-perf-mode' and compare what the user sees.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require '+agent-shell-drive)
(require '+agent-shell-perf)

(defvar +agent-shell-perf-acp-test--fixture
  (expand-file-name "fixtures/fake-acp-agent.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun +agent-shell-perf-acp-test--wait-for (predicate &optional seconds)
  "Wait up to SECONDS (default 20) for PREDICATE, then assert it."
  (let ((deadline (+ (float-time) (or seconds 20))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should (funcall predicate)))

(defmacro +agent-shell-perf-acp-test--with-env (&rest body)
  "Run BODY with fixture agent config `fixture' and a scratch `cwd'.
Restores `+agent-shell-perf-mode' and kills the shells in `shells'."
  (declare (indent 0))
  `(let* ((cwd (file-name-as-directory
                (file-truename (make-temp-file "agent-shell-perf-" t))))
          (perf-mode +agent-shell-perf-mode)
          (agent-shell-show-welcome-message nil)
          (shell-maker-prompt-before-killing-buffer nil)
          (agent-shell-show-config-icons nil)
          (agent-shell-prefer-viewport-interaction nil)
          (agent-shell-mcp-servers nil)
          (agent-shell-chat-mode-enabled t)
          (agent-shell-transcript-file-path-function nil)
          (agent-shell-agent-configs
           (list (agent-shell-make-agent-config
                  :identifier 'fixture :mode-line-name "fixture"
                  :buffer-name "Perf fixture" :shell-prompt "Fixture> "
                  :shell-prompt-regexp "Fixture> "
                  :client-maker
                  (lambda (buffer)
                    (acp-make-client
                     :context-buffer buffer
                     :command (executable-find "python3")
                     :command-params
                     (list +agent-shell-perf-acp-test--fixture))))))
          (shells nil))
     (unwind-protect
         (save-window-excursion ,@body)
       (mapc #'+agent-shell-drive-kill shells)
       (+agent-shell-perf-mode (if perf-mode 1 -1))
       (delete-directory cwd t))))

(defun +agent-shell-perf-acp-test--start (cwd)
  "Start a ready fixture shell in CWD."
  (let ((shell (+agent-shell-drive-start :config 'fixture :directory cwd)))
    (+agent-shell-perf-acp-test--wait-for
     (lambda () (and (agent-shell-session-id :shell-buffer shell)
                     (eq (agent-shell-status :shell-buffer shell) 'ready))))
    shell))

(defun +agent-shell-perf-acp-test--turn (shell spec)
  "Stream fixture SPEC into SHELL and wait for the turn to end."
  (let* (complete
         (done (agent-shell-subscribe-to
                :shell-buffer shell :event 'turn-complete
                :on-event (lambda (_) (setq complete (float-time))))))
    (unwind-protect
        (progn
          (should (+agent-shell-drive-send
                   shell (concat "BENCH-STREAM " (json-encode spec))))
          (+agent-shell-perf-acp-test--wait-for (lambda () complete) 60)
          (accept-process-output nil 0.05))
      (with-current-buffer shell
        (agent-shell-unsubscribe :subscription done)))))

(defconst +agent-shell-perf-acp-test--spec
  '(:chunks 80 :delay_ms 25 :tools 2 :tool_bytes 800 :thoughts 2
    :tag "perf" :seed 7)
  "A turn streaming for about two seconds.")

(defun +agent-shell-perf-acp-test--transcript-body (file)
  "Return FILE's text after its header, with timestamps blanked."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (search-forward "\n---\n")
    (replace-regexp-in-string "[0-9-]\\{10\\} [0-9:]\\{8\\}" "TIME"
                              (buffer-substring (point) (point-max)))))

(ert-deftest +agent-shell-perf-acp-test-transcript-matches-upstream ()
  "The workarounds write the same transcript as upstream."
  (+agent-shell-perf-acp-test--with-env
    (let* ((transcript nil)
           (agent-shell-transcript-file-path-function (lambda () transcript))
           bodies)
      (dolist (mode '(-1 1))
        (+agent-shell-perf-mode mode)
        (setq transcript (expand-file-name (format "%s.md" mode) cwd))
        (let ((shell (+agent-shell-perf-acp-test--start cwd)))
          (push shell shells)
          (+agent-shell-perf-acp-test--turn
           shell +agent-shell-perf-acp-test--spec)
          (push (+agent-shell-perf-acp-test--transcript-body transcript)
                bodies)))
      (should (string-search "BENCH-END-perf" (car bodies)))
      (should (equal (car bodies) (cadr bodies))))))

(ert-deftest +agent-shell-perf-acp-test-transcript-recreated-after-deletion ()
  "A transcript deleted between turns comes back with its header."
  (+agent-shell-perf-acp-test--with-env
    (let* ((transcript (expand-file-name "deleted.md" cwd))
           (agent-shell-transcript-file-path-function (lambda () transcript)))
      (+agent-shell-perf-mode 1)
      (let ((shell (car (push (+agent-shell-perf-acp-test--start cwd)
                              shells))))
        (+agent-shell-perf-acp-test--turn shell '(:chunks 10 :tag "first"))
        (delete-file transcript)
        (+agent-shell-perf-acp-test--turn shell '(:chunks 10 :tag "second"))
        (with-temp-buffer
          (insert-file-contents transcript)
          (should (string-match-p
                   "\\`\\(?:---\n\\(?:.*\n\\)*?---\n\n\\)?# Agent Shell Transcript"
                   (buffer-string)))
          (should (string-search "BENCH-END-second" (buffer-string)))
          (should-not (string-search "BENCH-END-first" (buffer-string))))))))

(provide 'agent-shell-perf-acp-test)
;;; agent-shell-perf-acp-test.el ends here
