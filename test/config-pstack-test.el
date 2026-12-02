;;; config-pstack-test.el --- Configuration wiring for pstack -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration wiring for pstack.

;;; Code:

(require 'config-test-support)

(require 'agent-shell-pstack-panel-test)

(require 'agent-shell-pstack-card-test)

(require '+agent-shell-pstack-reload)

(require 'agent-shell-notify)

(require '+agent-shell-plans)

(require '+agent-shell-plans-view)

(ert-deftest +agent-shell-pstack-panel-test-display-and-notify ()
  "Keep the lead in-panel through delivery and notify on its answer only."
  (+agent-shell-pstack-panel-test--with
    (let ((agent-shell-notify--states (make-hash-table :test #'eq))
          (completion '((:event . turn-complete)
                        (:data . ((:stop-reason . "end_turn")))))
          ready-timer alerts)
      (cl-letf* ((schedule (symbol-function 'run-at-time))
                 ((symbol-function 'run-at-time)
                  (lambda (delay repeat function &rest args)
                    (if (equal delay 0.25)
                        (setq ready-timer (lambda () (apply function args)))
                      (apply schedule delay repeat function args))))
                 ((symbol-function 'cancel-timer)
                  (let ((cancel (symbol-function 'cancel-timer)))
                    (lambda (timer) (when (timerp timer) (funcall cancel timer)))))
                 ((symbol-function 'shell-maker-busy) (lambda () nil))
                 ((symbol-function 'agent-shell-notify--title) (lambda (_) "Lead"))
                 ((symbol-function 'agent-shell-notify-send)
                  (lambda (_title body &rest _) (push body alerts))))
        (should (eq 'ready (+agent-shell-pstack-panel-display-status lead)))
        ;; Notify may subscribe before the panel's request handler.
        (agent-shell-notify--handle lead completion)
        (lead-event :kind 'turn-complete :session "s1"
                    :text (+agent-shell-pstack-panel-test--message
                           +agent-shell-pstack-panel-test--how))
        (funcall ready-timer)
        (should-not alerts)
        (let* ((panel (car (+agent-shell-pstack-panel-list)))
               (status (+agent-shell-pstack-panel-display-status lead)))
          (should (eq 'ready (agent-shell-status :shell-buffer lead)))
          (+agent-shell-pstack-panel-test--displays lead status)
          (member-event "data-flow" :kind 'init-finished)
          (member-event "data-flow" :kind 'turn-complete :text "A")
          (member-event "risks" :kind 'init-finished)
          (member-event "risks" :kind 'turn-complete :text "B")
          (should (+agent-shell-pstack-panel-delivered panel))
          (should (equal "panel (0/2)" status))
          (setq status (+agent-shell-pstack-panel-display-status lead))
          (should (equal "panel (2/2)" status))
          (+agent-shell-pstack-panel-test--displays lead status)
          ;; One delivered before delivery times were kept has started.
          (let ((at (+agent-shell-pstack-panel-delivered-at panel)))
            (setf (+agent-shell-pstack-panel-delivered-at panel) nil)
            (should (eq 'ready (+agent-shell-pstack-panel-display-status lead)))
            (setf (+agent-shell-pstack-panel-delivered-at panel) at))
          (lead-event :kind 'input-submitted)
          (agent-shell-notify--handle lead '((:event . input-submitted)))
          (should (eq 'ready (+agent-shell-pstack-panel-display-status lead)))
          (should (eq 'ready (agent-shell-status :shell-buffer lead)))
          (lead-event :kind 'turn-complete :session "s1" :text "Answer")
          (agent-shell-notify--handle lead completion)
          (funcall ready-timer)
          (should (equal '("Ready for input") alerts))
          (should-not (buffer-local-value
                       '+agent-shell-pstack-panel--mode-line lead)))))))

(ert-deftest +agent-shell-pstack-panel-test-no-panel-display ()
  "Ordinary leads retain their status and ready alerts."
  (+agent-shell-pstack-panel-test--with
    (let ((agent-shell-notify--states (make-hash-table :test #'eq)) alerts pending)
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function &rest args)
                   (setq pending (lambda () (apply function args)))))
                ((symbol-function 'agent-shell-notify--title) (lambda (_) "Lead"))
                ((symbol-function 'agent-shell-notify-send)
                 (lambda (_title body &rest _) (push body alerts))))
        (lead-event :kind 'turn-complete :session "s1" :text "Done")
        (should (eq 'ready (+agent-shell-pstack-panel-display-status lead)))
        (should-not (+agent-shell-pstack-panel--mode-line-text lead))
        (should (eq 'unchanged
                    (+agent-shell-pstack-panel--read-shell-buffer
                     (lambda (&rest _) 'unchanged) :buffers (list lead))))
        (should (equal "activity"
                       (with-current-buffer lead
                         (+agent-shell-pstack-panel--busy-display "activity"))))
        (agent-shell-notify--handle
         lead '((:event . turn-complete) (:data . ((:stop-reason . "end_turn")))))
        (funcall pending)
        (should (equal '("Ready for input") alerts))))))

(ert-deftest +agent-shell-pstack-panel-test-schema-guard-carrying ()
  "Leave every panel alone while `+agent-shell-pstack-reload' loads."
  (+agent-shell-pstack-panel-test--with
    (puthash "old" (record '+agent-shell-pstack-panel "old" 'how "b" 900)
             +agent-shell-pstack-panel--panels)
    (let ((+agent-shell-pstack-reload--carrying t)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (load (locate-library "+agent-shell-pstack-panel.el") nil t t))
      (should-not messages)
      (should (gethash "old" +agent-shell-pstack-panel--panels))
      (remhash "old" +agent-shell-pstack-panel--panels))))

(ert-deftest +agent-shell-pstack-panel-test-view-member-plan ()
  "Show a member's plan progress, and open its card on RET."
  (require '+agent-shell-plans)
  (+agent-shell-pstack-panel-test--with
    (save-window-excursion
      (lead-event :kind 'turn-complete :session "s1"
                  :text (+agent-shell-pstack-panel-test--message
                         +agent-shell-pstack-panel-test--how))
      (let ((codex (nth 1 (nth 0 started))))
        (unwind-protect
            (progn
              ;; Real members are agent shells, which the plans view lists.
              (with-current-buffer codex (setq major-mode 'agent-shell-mode))
              (+agent-shell-plans--note-notification
               :state (list (cons :buffer codex))
               :acp-notification
               '((params . ((update . ((sessionUpdate . "plan")
                                       (entries . [((content . "Read")
                                                    (status . "completed"))
                                                   ((step . "Trace the drive")
                                                    (status . "in_progress"))])))))))
              (+agent-shell-pstack-panels)
              (goto-char (point-min))
              (should (search-forward
                       "      Plan       1/2 · Trace the drive\n" nil t))
              (forward-line -1)
              (+agent-shell-pstack-panels-visit)
              (should (equal "*agent plans*" (buffer-name)))
              (should (eq codex (+agent-shell-plans--shell))))
          (remhash codex +agent-shell-plans--plans)
          (when (get-buffer "*agent plans*")
            (kill-buffer "*agent plans*")))))))

(ert-deftest +config-pstack-test-card-wiring ()
  (let ((agent-shell-markdown-render-functions nil)
        (+agent-shell-pstack-panel-change-hook nil)
        (+agent-shell-pstack-card-mode nil))
    (unwind-protect
        (progn
          (eval (+config-test-declaration "modules/mod-ai.el"
                                          '+agent-shell-pstack-card) t)
          (should (memq #'+agent-shell-pstack-card--render-hook
                        agent-shell-markdown-render-functions))
          (should (memq #'+agent-shell-pstack-card--update-buffers
                        +agent-shell-pstack-panel-change-hook))
          (should (eq #'+agent-shell-pstack-card-toggle-source
                      (lookup-key +agent-shell-pstack-card-map (kbd "RET"))))
          (should (eq #'+agent-shell-pstack-card-toggle-source
                      (lookup-key +agent-shell-pstack-card-map [mouse-1])))
          (should (eq #'+agent-shell-pstack-card-toggle-brief
                      (lookup-key +agent-shell-pstack-card-map (kbd "TAB"))))
          (+agent-shell-pstack-card-test--with
            (with-temp-buffer
              (insert (agent-shell-markdown-convert
                       (+agent-shell-pstack-card-test--source "how")))
              (+agent-shell-pstack-card-mode -1)
              (should-not (get-text-property (point-min) 'display))
              (should-not (get-text-property (point-min) 'keymap))
              (+agent-shell-pstack-card-mode 1)
              (+agent-shell-pstack-card-refresh)
              (should (get-text-property (point-min) 'display)))))
      (+agent-shell-pstack-card-mode -1))
    (should-not agent-shell-markdown-render-functions)
    (should-not +agent-shell-pstack-panel-change-hook)))

(provide 'config-pstack-test)
;;; config-pstack-test.el ends here
