;;; +agent-shell-pstack-panels.el --- The pstack panels view -*- lexical-binding: t; -*-

;;; Commentary:
;; `+agent-shell-pstack-panels' lists every pstack panel as a card, the
;; most urgent first, under a line counting them by status and the one
;; Actions block that names the view's keys; ? lists those acting at point.
;; Each card is a magit section that folds into its members, its workspace
;; and its follow-up, and below the panels come the branch-mode delegate
;; records no live panel holds.  docs/UI-GUIDELINES.md governs the layout.
;; A refresh keeps each window on the section and column it was on, and
;; keeps what was folded.  This library loads magit-section, so it
;; loads only when the view opens; `+agent-shell-pstack-panel' holds the
;; panels themselves.

;;; Code:

(require 'magit-section)
(require '+agent-shell-pstack-panel)
(require '+agent-shell-pstack-walkthrough)

(declare-function +agent-shell-plans "+agent-shell-plans")
(declare-function +agent-shell-plans-progress "+agent-shell-plans")
(declare-function +agent-shell-arena-remote-transcript-buffer
                  "+agent-shell-arena-remote")
(declare-function +agent-shell-arena-remote-arena "+agent-shell-arena-remote")
(declare-function +agent-shell-arena-remote-polled "+agent-shell-arena-remote")
(declare-function +agent-shell-arena-remote-phase "+agent-shell-arena-remote")
(declare-function +agent-shell-arena-remote-runner-phase
                  "+agent-shell-arena-remote")
(declare-function +agent-shell-arena-remote-describe
                  "+agent-shell-arena-remote")

;;;; Faces

(defface +agent-shell-pstack-panels-input '((t :inherit warning :weight bold))
  "Face for a panel whose delivered follow-up you have not read."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-error '((t :inherit error))
  "Face for a panel or member that ended in an error."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-host '((t :inherit font-lock-constant-face))
  "Face for a panel waiting on its host."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-judging '((t :inherit font-lock-type-face))
  "Face for an arena whose judge is scoring."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-running
  '((t :inherit font-lock-keyword-face))
  "Face for a running panel or member."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-queued '((t :inherit font-lock-doc-face))
  "Face for a panel or member waiting for its turn."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-cancelled '((t :inherit shadow))
  "Face for a cancelled panel."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-done '((t :inherit success))
  "Face for a finished panel or member."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-dim '((t :inherit shadow))
  "Face for detail labels, notes, effects and the rules between panels."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-key '((t :inherit help-key-binding))
  "Face for a key in the Actions block."
  :group '+agent-shell-pstack-panel)

(defface +agent-shell-pstack-panels-review '((t :inherit warning))
  "Face for a checkout switched to a walkthrough result."
  :group '+agent-shell-pstack-panel)

;;;; Status

(defconst +agent-shell-pstack-panels--statuses
  '((input "◆" "unread" +agent-shell-pstack-panels-input)
    (error "✗" "failed" +agent-shell-pstack-panels-error)
    (host "●" "on host" +agent-shell-pstack-panels-host)
    (judging "●" "judging" +agent-shell-pstack-panels-judging)
    (running "●" "running" +agent-shell-pstack-panels-running)
    (queued "◌" "finishing" +agent-shell-pstack-panels-queued)
    (cancelled "–" "cancelled" +agent-shell-pstack-panels-cancelled)
    (done "✓" "done" +agent-shell-pstack-panels-done))
  "Panel statuses, most urgent first, each (STATUS GLYPH LABEL FACE).
A finishing panel has ended but its follow-up has not reached its lead,
and an unread one delivered a follow-up you have not read.")

(defconst +agent-shell-pstack-panels--phases
  '((preparing . "preparing")
    (interrupting . "stopping the lead's turn")
    (candidates . "candidates working")
    (capturing . "capturing results"))
  "Words for a running panel's phase.  A phase not listed goes unnamed.")

(defun +agent-shell-pstack-panels--dim (text)
  "Return TEXT in the dim face."
  (propertize text 'font-lock-face '+agent-shell-pstack-panels-dim))

(defun +agent-shell-pstack-panels--finished-p (panel)
  "Return whether PANEL has ended, including as a rejected request."
  (or (+agent-shell-pstack-panel-rejection panel)
      (eq (+agent-shell-pstack-panel-phase panel) 'finished)))

(defun +agent-shell-pstack-panels--member-error (member)
  "Return the kind of error MEMBER ended with, as a string, or nil."
  (pcase (+agent-shell-pstack-panel-member-state member)
    ('timeout "timeout")
    ('error (if-let* ((kind (plist-get (+agent-shell-pstack-panel-member-failure
                                        member)
                                       :kind)))
                (format "%s" kind)
              "error"))
    (_ (when (eq (+agent-shell-pstack-panel-member-capture member) 'failed)
         "capture failed"))))

(defun +agent-shell-pstack-panels--error (panel)
  "Return the kind of error PANEL ended with, as a string, or nil."
  (if (+agent-shell-pstack-panel-rejection panel)
      "rejected"
    (seq-some #'+agent-shell-pstack-panels--member-error
              (+agent-shell-pstack-panel-members panel))))

(defun +agent-shell-pstack-panels--status (panel)
  "Return PANEL's status, a key of `+agent-shell-pstack-panels--statuses'."
  (cond ((+agent-shell-pstack-panel-rejection panel) 'error)
        ((not (+agent-shell-pstack-panels--finished-p panel))
         (pcase (+agent-shell-pstack-panel-phase panel)
           ((or 'submitting 'remote 'fetching) 'host)
           ('judging 'judging)
           (_ 'running)))
        ((+agent-shell-pstack-panel-cancelled panel) 'cancelled)
        ((not (+agent-shell-pstack-panel-delivered panel)) 'queued)
        ((+agent-shell-pstack-panel-unread-p panel) 'input)
        ((+agent-shell-pstack-panels--error panel) 'error)
        (t 'done)))

(defun +agent-shell-pstack-panels--badge (panel)
  "Return PANEL's glyph and status in its face, then any detail, dim."
  (pcase-let* ((status (+agent-shell-pstack-panels--status panel))
               (`(,glyph ,label ,face)
                (alist-get status +agent-shell-pstack-panels--statuses))
               (detail
                (pcase status
                  ('error (+agent-shell-pstack-panels--error panel))
                  ('running (alist-get (+agent-shell-pstack-panel-phase panel)
                                       +agent-shell-pstack-panels--phases))
                  ('host (when-let* ((remote (+agent-shell-pstack-panel-remote
                                              panel))
                                     (there (+agent-shell-arena-remote-runner-phase
                                             remote)))
                           (format "%s" there))))))
    (concat (propertize (format "%s %s" glyph (upcase label))
                        'font-lock-face face)
            (if detail (+agent-shell-pstack-panels--dim (concat " · " detail))
              ""))))

(defun +agent-shell-pstack-panels--member-badge (member)
  "Return MEMBER's glyph and state in its face."
  (let* ((state (+agent-shell-pstack-panel-member-state member))
         (label (pcase state
                  ('error (let ((kind (+agent-shell-pstack-panels--member-error
                                       member)))
                            (if (equal kind "error") "error"
                              (format "error: %s" kind))))
                  ('running (if (timerp (+agent-shell-pstack-panel-member-retry
                                         member))
                                "retrying"
                              "running"))
                  (_ (symbol-name state)))))
    (pcase-let ((`(,glyph ,face)
                 (pcase state
                   ((or 'error 'timeout) '("✗" +agent-shell-pstack-panels-error))
                   ('running '("●" +agent-shell-pstack-panels-running))
                   ('done '("✓" +agent-shell-pstack-panels-done))
                   (_ '("◌" +agent-shell-pstack-panels-queued)))))
      (propertize (concat glyph " " label) 'font-lock-face face))))

(defun +agent-shell-pstack-panels--age (time)
  "Return how long ago TIME was, briefly."
  (let ((seconds (max 0 (round (- (float-time) time)))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun +agent-shell-pstack-panels--sorted ()
  "Return every panel, the most urgent status first, then oldest first."
  (let ((rank (lambda (panel)
                (seq-position (mapcar #'car +agent-shell-pstack-panels--statuses)
                              (+agent-shell-pstack-panels--status panel)))))
    (sort (+agent-shell-pstack-panel-list)
          :key (lambda (panel)
                 (cons (funcall rank panel)
                       (+agent-shell-pstack-panel-created panel)))
          :lessp (lambda (a b)
                   (or (< (car a) (car b))
                       (and (= (car a) (car b)) (< (cdr a) (cdr b))))))))

(defun +agent-shell-pstack-panels--summary (panels)
  "Return the line counting PANELS by status."
  (concat
   (propertize "pstack panels" 'font-lock-face 'magit-section-heading)
   (+agent-shell-pstack-panels--dim " · ")
   (if panels
       (mapconcat
        #'identity
        (seq-keep (pcase-lambda (`(,status ,_glyph ,label ,face))
                    (let ((count (seq-count
                                  (lambda (panel)
                                    (eq status (+agent-shell-pstack-panels--status
                                                panel)))
                                  panels)))
                      (when (> count 0)
                        (propertize (format "%d %s" count label)
                                    'font-lock-face face))))
                  +agent-shell-pstack-panels--statuses)
        ", ")
     "none")
   "\n"))

;;;; Mode

(defvar-keymap +agent-shell-pstack-panels-mode-map
  :doc "Keymap for `+agent-shell-pstack-panels-mode'."
  :parent magit-section-mode-map
  "RET" #'+agent-shell-pstack-panels-visit
  "x" #'+agent-shell-pstack-panels-clean
  "c" #'+agent-shell-pstack-panels-cancel
  "D" #'+agent-shell-pstack-panels-clear-delivered
  "R" #'+agent-shell-pstack-panels-return
  "l" #'+agent-shell-pstack-panel-log
  "TAB" #'magit-section-cycle
  "C-n" #'magit-section-forward
  "C-p" #'magit-section-backward
  "^" #'magit-section-up
  "g r" #'revert-buffer
  "?" #'+agent-shell-pstack-panels-keys)

(define-derived-mode +agent-shell-pstack-panels-mode magit-section-mode
  "pstack panels"
  "List pstack panels, their members, workspaces and follow-ups.
The Actions block names the view's keys, and
\\<+agent-shell-pstack-panels-mode-map>\\[+agent-shell-pstack-panels-keys] \
lists those acting at point.

\\{+agent-shell-pstack-panels-mode-map}"
  (setq-local revert-buffer-function
              (lambda (&rest _) (+agent-shell-pstack-panels--render)))
  ;; Shown again, it redraws, since what you have read may have changed.
  (add-hook 'window-buffer-change-functions
            #'+agent-shell-pstack-panels--shown nil t))

(defun +agent-shell-pstack-panels--shown (window)
  "Redraw the panels view WINDOW now shows."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p '+agent-shell-pstack-panels-mode)
      (+agent-shell-pstack-panels--render))))

;;;; Sections

(defun +agent-shell-pstack-panels--up (section type)
  "Return SECTION or its nearest ancestor of TYPE, or nil."
  (while (and section (not (eq (oref section type) type)))
    (setq section (oref section parent)))
  section)

(defun +agent-shell-pstack-panels--panel (&optional section)
  "Return the panel SECTION, by default the one at point, belongs to."
  (when-let* ((section (+agent-shell-pstack-panels--up
                        (or section (magit-current-section)) 'pstack-panel)))
    (+agent-shell-pstack-panel--find (oref section value))))

(defun +agent-shell-pstack-panels--record (&optional section)
  "Return the manifest of the record SECTION, by default point's, shows."
  (when-let* ((section (+agent-shell-pstack-panels--up
                        (or section (magit-current-section)) 'pstack-record)))
    (seq-find (lambda (manifest)
                (equal (oref section value)
                       (+agent-shell-arena-git-manifest-id manifest)))
              (+agent-shell-pstack-panel--interrupted))))

(defun +agent-shell-pstack-panels--lead ()
  "Return the lead of the request or panel at point, or nil."
  (if-let* ((section (+agent-shell-pstack-panels--up (magit-current-section)
                                                     'pstack-request)))
      (oref section value)
    (when-let* ((panel (+agent-shell-pstack-panels--panel)))
      (+agent-shell-pstack-panel-lead panel))))

(defun +agent-shell-pstack-panels--member (section)
  "Return the member SECTION shows, or nil."
  (when (eq (oref section type) 'pstack-member)
    (+agent-shell-pstack-panel--member (+agent-shell-pstack-panels--panel section)
                                       (oref section value))))

(defun +agent-shell-pstack-panels--target (section)
  "Return (WHAT . TARGET), what RET on SECTION visits, or nil.
TARGET is as `+agent-shell-pstack-panels--visit-target' takes it."
  (pcase (oref section type)
    ('pstack-request
     (when (buffer-live-p (oref section value))
       (cons "lead" (oref section value))))
    ('pstack-panel
     (let ((panel (+agent-shell-pstack-panels--panel section)))
       (when (buffer-live-p (+agent-shell-pstack-panel-lead panel))
         (cons "lead" (cons 'pstack-lead panel)))))
    ('pstack-member
     (let* ((panel (+agent-shell-pstack-panels--panel section))
            (member (+agent-shell-pstack-panels--member section))
            (shell (+agent-shell-pstack-panel-member-shell member))
            (report (+agent-shell-pstack-panel-member-report member)))
       (cond ((and (eq 'delegate (+agent-shell-pstack-panel-member-kind member))
                   (+agent-shell-pstack-panel-remote panel))
              (cons "transcript" (cons 'pstack-transcript
                                       (+agent-shell-pstack-panel-remote
                                        panel))))
             ((and (buffer-live-p shell)
                   (not (+agent-shell-pstack-panel--settled-p member)))
              (cons "shell" shell))
             (report (cons "report" report))
             ((buffer-live-p shell) (cons "shell" shell)))))
    ('pstack-workspace
     (when-let* ((panel (+agent-shell-pstack-panels--panel section))
                 (manifest (+agent-shell-pstack-panel-arena panel))
                 (directory (+agent-shell-arena-git-manifest-directory manifest))
                 ((file-exists-p directory))
                 (folder (if (eq 'branch (+agent-shell-pstack-panel--isolation
                                          panel))
                             (+agent-shell-arena-git-manifest-toplevel manifest)
                           directory))
                 ((file-directory-p folder)))
       (cons "folder" folder)))
    ('pstack-followup
     (cons "follow-up" (cons 'pstack-followup
                             (+agent-shell-pstack-panels--panel section))))
    ('pstack-record
     (when-let* ((manifest (+agent-shell-pstack-panels--record section)))
       (cons "checkout" (+agent-shell-arena-git-manifest-toplevel manifest))))
    ('pstack-review
     (when (file-directory-p (oref section value))
       (cons "checkout" (oref section value))))))

(defun +agent-shell-pstack-panels--cleanable-p (panel)
  "Return whether x cleans finished PANEL's workspace now."
  (when-let* (((eq (+agent-shell-pstack-panel-phase panel) 'finished))
              (manifest (+agent-shell-pstack-panel-arena panel))
              (directory (+agent-shell-arena-git-manifest-directory manifest)))
    (file-exists-p directory)))

(defun +agent-shell-pstack-panels--reviews-only-p (panel)
  "Return whether finished PANEL holds review refs but no workspace."
  (and panel
       (eq (+agent-shell-pstack-panel-phase panel) 'finished)
       (not (+agent-shell-pstack-panels--cleanable-p panel))
       (+agent-shell-pstack-walkthrough-reviews-p
        (+agent-shell-pstack-panel-id panel))))

(defun +agent-shell-pstack-panels--actions (section &optional all)
  "Return the keys that act on SECTION, each (KEY . WHAT), most useful first.
A panel's keys act anywhere in it, but only its own section and its
workspace's list them, unless ALL."
  (let* ((type (oref section type))
         (panel (and (or all (memq type '(pstack-panel pstack-workspace)))
                     (+agent-shell-pstack-panels--panel section))))
    (append
     (when-let* ((target (+agent-shell-pstack-panels--target section)))
       (list (cons "RET" (concat "visit " (car target)))))
     (when panel
       (append
        (unless (or (+agent-shell-pstack-panels--finished-p panel)
                    (eq type 'pstack-workspace))
          (list (cons "c" "cancel the panel")))
        (cond ((+agent-shell-pstack-panels--cleanable-p panel)
               (list (cons "x" "clean up its workspace")))
              ((+agent-shell-pstack-panels--reviews-only-p panel)
               (list (cons "x" "remove its review refs"))))))
     (when (eq type 'pstack-record)
       (list (cons "x" (if (memq (+agent-shell-arena-git-delegate-restore
                                  (+agent-shell-arena-git-manifest-delegate
                                   (+agent-shell-pstack-panels--record
                                    section)))
                                 '(restored unneeded))
                           "forget its record"
                         "switch the checkout back"))))
     (when (or (eq type 'pstack-request)
               (and (eq type 'pstack-panel) panel))
       (list (cons "l" "request log")))
     (when (eq type 'pstack-review)
       (list (cons "R" (format "switch it back to %s"
                               (+agent-shell-pstack-walkthrough-place-name
                                (plist-get (+agent-shell-pstack-walkthrough--review
                                            (oref section value))
                                           :origin))))))
     (when (eq type 'pstack-panels)
       (list (cons "gr" "refresh") (cons "D" "clear delivered panels"))))))

(defconst +agent-shell-pstack-panels--general-keys
  '(("TAB" . "cycle the section: folded, children, everything")
    ("n p C-n C-p" . "next or previous section")
    ("M-n M-p" . "next or previous section at the same level")
    ("^" . "parent section")
    ("gr" . "refresh")
    ("D" . "clear delivered panels")
    ("R" . "return a checkout switched to a result")
    ("l" . "request log of the lead here")
    ("q" . "quit"))
  "Keys that work anywhere in the panels view.")

;;;; Rendering

(defconst +agent-shell-pstack-panels--action-groups
  '(("Act"
     ("RET" "Visit" "the item at point")
     ("c" "Cancel" "the running panel at point")
     ("x" "Clean up" "the finished panel's workspace, or the record at point")
     ("l" "Request log" "the lead of the item at point"))
    ("Navigate"
     ("n / p" "Next / previous" "item")
     ("TAB" "Cycle" "folded, children, everything"))
    ("Manage"
     ("gr" "Refresh" "the whole view")
     ("D" "Clear delivered" "every delivered panel"
      "Asks before removing a workspace, checkout or branch it still holds.")
     ("R" "Return checkout" "the checkout switched to a result"
      "Switches it back to where it was before the first switch.")))
  "The Actions block, each (GROUP (KEY LABEL WHAT [EFFECT])...).")

(defconst +agent-shell-pstack-panels--rule (make-string 60 ?─)
  "The rule between panels.")

(defun +agent-shell-pstack-panels--insert-actions ()
  "Insert the Actions block, the one place the view lists its keys."
  (magit-insert-section (pstack-actions)
    (magit-insert-heading (propertize "Actions" 'font-lock-face 'bold))
    (pcase-dolist (`(,group . ,rows) +agent-shell-pstack-panels--action-groups)
      (insert group "\n")
      (pcase-dolist (`(,key ,label ,what ,effect) rows)
        (insert "  " (propertize (format "%-6s" key)
                                 'font-lock-face '+agent-shell-pstack-panels-key)
                " " (format "%-17s" label)
                (+agent-shell-pstack-panels--dim what) "\n")
        (when effect
          (insert (make-string 26 ?\s)
                  (+agent-shell-pstack-panels--dim effect) "\n"))))
    (insert (propertize "?" 'font-lock-face '+agent-shell-pstack-panels-key)
            (+agent-shell-pstack-panels--dim " keys here · ")
            (propertize "q" 'font-lock-face '+agent-shell-pstack-panels-key)
            (+agent-shell-pstack-panels--dim " quit") "\n")))

(defun +agent-shell-pstack-panels--line (indent target &rest parts)
  "Insert PARTS as one line indented by INDENT, visiting TARGET when non-nil."
  (let ((text (concat (make-string indent ?\s) (apply #'concat parts) "\n")))
    (insert (if target
                (propertize text '+agent-shell-pstack-panels-target target)
              text))))

(defun +agent-shell-pstack-panels--detail (indent label target &rest parts)
  "Insert PARTS after LABEL in a dim column, indented by INDENT.
The line visits TARGET when it is non-nil."
  (apply #'+agent-shell-pstack-panels--line indent target
         (+agent-shell-pstack-panels--dim (format "%-10s " label)) parts))

(defun +agent-shell-pstack-panels--lines (indent text &optional face)
  "Insert each line of TEXT indented by INDENT, in FACE."
  (dolist (line (split-string (string-trim-right text) "\n"))
    (insert (make-string indent ?\s)
            (if face (propertize line 'font-lock-face face) line)
            "\n")))

(defun +agent-shell-pstack-panels--return (manifest)
  "Describe returning the checkout branch-mode MANIFEST's delegate took."
  (let* ((delegate (+agent-shell-arena-git-manifest-delegate manifest))
         (name (+agent-shell-arena-git-origin-name
                (+agent-shell-arena-git-delegate-origin delegate))))
    (if (memq (+agent-shell-arena-git-delegate-restore delegate)
              '(restored unneeded))
        (format "back on %s" name)
      (let ((note (+agent-shell-arena-git-delegate-note delegate)))
        (concat (if note (concat (string-trim-right note "\\.") "; ") "")
                (format "not back on %s yet" name))))))

(defun +agent-shell-pstack-panels--last-request (lead)
  "Return LEAD's latest turn if it had a block but started no panel."
  (when-let* ((log (gethash lead +agent-shell-pstack-panel--logs))
              (entry (seq-find (lambda (entry)
                                 (eq (plist-get entry :kind) 'turn-complete))
                               (ring-elements log)))
              ((plist-get entry :block))
              ((not (memq (plist-get entry :outcome) '(started interrupted)))))
    entry))

(defun +agent-shell-pstack-panels--member-note (panel member)
  "Return the note after MEMBER of PANEL's state, or nil."
  (let ((capture (+agent-shell-pstack-panel-member-capture member))
        (result (+agent-shell-pstack-panel-member-result member)))
    (cond ((and (eq 'delegate (+agent-shell-pstack-panel-member-kind member))
                (+agent-shell-pstack-panel-remote panel))
           (let ((remote (+agent-shell-pstack-panel-remote panel)))
             (if-let* ((polled (+agent-shell-arena-remote-polled remote)))
                 (format "transcript updated %s ago"
                         (+agent-shell-pstack-panels--age polled))
               (format "transcript %s" (+agent-shell-arena-remote-phase remote)))))
          (capture
           (string-join (delq nil (list (symbol-name capture)
                                        (plist-get result :commit)
                                        (plist-get result :error)))
                        " ")))))

(defun +agent-shell-pstack-panels--insert-member (panel member widths)
  "Insert the section of MEMBER of PANEL, padding its role and agent to WIDTHS."
  (let* ((role (+agent-shell-pstack-panel-member-role member))
         (shell (+agent-shell-pstack-panel-member-shell member))
         (report (+agent-shell-pstack-panel-member-report member))
         (result (+agent-shell-pstack-panel-member-result member))
         (error (+agent-shell-pstack-panel-member-error member))
         (state (+agent-shell-pstack-panel-member-state member))
         (manifest (+agent-shell-pstack-panel-arena panel))
         (note (+agent-shell-pstack-panels--member-note panel member)))
    (magit-insert-section (pstack-member role)
      (magit-insert-heading
        (format "    %s  %s  " (string-pad role (car widths))
                (string-pad (format "%s" (+agent-shell-pstack-panel-member-agent
                                          member))
                            (cdr widths)))
        (+agent-shell-pstack-panels--member-badge member)
        (if note (+agent-shell-pstack-panels--dim (concat "  " note)) ""))
      (when (and manifest
                 (eq 'delegate (+agent-shell-pstack-panel-member-kind member)))
        (let ((commits (+agent-shell-arena-git-delegate-commits
                        (+agent-shell-arena-git-manifest-delegate manifest))))
          (+agent-shell-pstack-panels--detail
           6 "Branch" nil (+agent-shell-arena-git-delegate-branch manifest)
           (if commits
               (+agent-shell-pstack-panels--dim
                (format ", %d commit%s" (length commits)
                        (if (cdr commits) "s" "")))
             ""))))
      (when-let* (((fboundp '+agent-shell-plans-progress))
                  ((buffer-live-p shell))
                  (progress (+agent-shell-plans-progress shell)))
        (+agent-shell-pstack-panels--detail
         6 "Plan" (cons 'pstack-plan shell) progress))
      (when-let* ((checkout (plist-get result :checkout)))
        (+agent-shell-pstack-panels--detail
         6 "Checkout" checkout (abbreviate-file-name checkout)))
      ;; Otherwise the heading already visits the report.
      (when (and report (or (+agent-shell-pstack-panel-member-capture member)
                            (+agent-shell-pstack-panel-remote panel)))
        (+agent-shell-pstack-panels--detail
         6 "Report" report (abbreviate-file-name report)))
      ;; Otherwise the heading already visits the shell.
      (when (and (buffer-live-p shell)
                 (or report error (plist-get result :checkout)))
        (+agent-shell-pstack-panels--detail 6 "Shell" shell (buffer-name shell)))
      (when (and (eq state 'running)
                 (plist-get (+agent-shell-pstack-panel-member-background member)
                            :asked))
        (+agent-shell-pstack-panels--line
         6 nil (+agent-shell-pstack-panels--dim
                "Asked to wait for the commands it left running")))
      (when-let* ((survivors (plist-get result :survivors)))
        (+agent-shell-pstack-panels--line
         6 nil (format "%d process%s outlived its stop: %s"
                       (length survivors) (if (cdr survivors) "es" "")
                       (mapconcat #'number-to-string survivors " "))))
      (when error
        (+agent-shell-pstack-panels--lines
         6 error (unless (eq state 'done) '+agent-shell-pstack-panels-error))))))

(defun +agent-shell-pstack-panels--insert-workspace (panel)
  "Insert the section of PANEL's workspace, arena or checkout, if it has one."
  (when-let* ((manifest (+agent-shell-pstack-panel-arena panel)))
    (let ((directory (+agent-shell-arena-git-manifest-directory manifest))
          (finished (eq (+agent-shell-pstack-panel-phase panel) 'finished))
          (remote (+agent-shell-pstack-panel-remote panel))
          (isolation (+agent-shell-pstack-panel--isolation panel)))
      (magit-insert-section (pstack-workspace)
        (magit-insert-heading
          "    "
          (pcase-let
              ((`(,label ,value)
                (pcase (cond ((and directory (not (file-exists-p directory)))
                              'gone)
                             ((and remote
                                   (+agent-shell-pstack-panel--delegate-p panel))
                              'remote)
                             (t isolation))
                  ('gone
                   (list (if isolation "Workspace" "Arena")
                         (concat (abbreviate-file-name directory)
                                 (+agent-shell-pstack-panels--dim " (gone)"))))
                  ('remote
                   (list "On host"
                         (if-let* ((arena (+agent-shell-arena-remote-arena
                                           remote)))
                             (format ".../arenas/%s/%s" arena
                                     (+agent-shell-pstack-panel-member-role
                                      (car (+agent-shell-pstack-panel-members
                                            panel))))
                           "not made yet")))
                  ('branch
                   (list "Isolation"
                         (if finished
                             (+agent-shell-pstack-panels--return manifest)
                           (propertize "your checkout, on the delegate's \
branch; do not edit or commit there until this finishes"
                                       'font-lock-face
                                       '+agent-shell-pstack-panels-input))))
                  (_
                   (list (if isolation "Workspace" "Arena")
                         (if directory (abbreviate-file-name directory)
                           "not made yet"))))))
            (concat (+agent-shell-pstack-panels--dim (format "%-10s " label))
                    value)))
        (when remote
          (+agent-shell-pstack-panels--detail
           6 "Host" nil (+agent-shell-arena-remote-describe remote t)))))))

(defun +agent-shell-pstack-panels--insert-followup (panel)
  "Insert the folded section of PANEL's follow-up, once it has one."
  (when-let* ((followup (+agent-shell-pstack-panel-followup panel)))
    (magit-insert-section (pstack-followup nil t)
      (magit-insert-heading
        "    " (+agent-shell-pstack-panels--dim (format "%-10s " "Follow-up"))
        (if-let* ((at (+agent-shell-pstack-panel-delivered-at panel)))
            (format "delivered %s ago%s"
                    (+agent-shell-pstack-panels--age at)
                    (if (+agent-shell-pstack-panel-unread-p panel)
                        (propertize ", unread" 'font-lock-face
                                    '+agent-shell-pstack-panels-input)
                      ""))
          (if (+agent-shell-pstack-panel-delivered panel) "delivered"
            "waiting for the lead")))
      (let ((lines (split-string (string-trim-right followup) "\n")))
        (+agent-shell-pstack-panels--lines
         6 (string-join (seq-take lines 2) "\n"))
        (when (nthcdr 2 lines)
          (+agent-shell-pstack-panels--line
           6 nil (+agent-shell-pstack-panels--dim
                  (format "… %d more lines" (- (length lines) 2)))))))))

(defun +agent-shell-pstack-panels--insert-panel (panel)
  "Insert PANEL's card after a rule."
  (insert (+agent-shell-pstack-panels--dim +agent-shell-pstack-panels--rule)
          "\n")
  (magit-insert-section (pstack-panel (+agent-shell-pstack-panel-id panel))
    (magit-insert-heading
      (+agent-shell-pstack-panels--badge panel)
      "  " (propertize (format "%s" (or (+agent-shell-pstack-panel-shape panel)
                                        "request"))
                       'font-lock-face 'bold)
      " · " (+agent-shell-pstack-panels--name
             (+agent-shell-pstack-panel-lead panel))
      (+agent-shell-pstack-panels--dim
       (concat " · " (+agent-shell-pstack-panels--age
                      (+agent-shell-pstack-panel-created panel)))))
    (when-let* ((rejection (+agent-shell-pstack-panel-rejection panel)))
      (+agent-shell-pstack-panels--lines 4 rejection
                                         '+agent-shell-pstack-panels-error))
    (when-let* ((reason (+agent-shell-pstack-panel-cancelled panel)))
      (+agent-shell-pstack-panels--detail 4 "Cancelled" nil reason))
    (let* ((members (+agent-shell-pstack-panel-members panel))
           (width (lambda (slot)
                    (apply #'max 0 (mapcar (lambda (member)
                                             (length (format "%s" (funcall slot
                                                                           member))))
                                           members))))
           (widths (cons (funcall width #'+agent-shell-pstack-panel-member-role)
                         (funcall width
                                  #'+agent-shell-pstack-panel-member-agent))))
      (dolist (member members)
        (+agent-shell-pstack-panels--insert-member panel member widths)))
    (+agent-shell-pstack-panels--insert-workspace panel)
    (+agent-shell-pstack-panels--insert-followup panel)))

(defun +agent-shell-pstack-panels--insert-reviews ()
  "Insert a line per checkout switched to a walkthrough result."
  (dolist (review (+agent-shell-pstack-walkthrough-reviews))
    (let ((checkout (plist-get review :checkout))
          (what (+agent-shell-pstack-walkthrough-describe review))
          (place (plist-get review :place)))
      (magit-insert-section (pstack-review checkout)
        (magit-insert-heading
          (propertize "◆ REVIEWING" 'font-lock-face
                      '+agent-shell-pstack-panels-review)
          "  " (abbreviate-file-name checkout)
          (cond ((null place) " is gone")
                ((equal (plist-get review :head) (plist-get review :commit))
                 (concat " shows " what))
                (t (format " is on %s, not %s"
                           (+agent-shell-pstack-walkthrough-place-name place)
                           what)))
          (+agent-shell-pstack-panels--dim
           (if place
               (format " · R returns it to %s"
                       (+agent-shell-pstack-walkthrough-place-name
                        (plist-get review :origin)))
             " · R forgets it")))))))

(defun +agent-shell-pstack-panels--insert-records ()
  "Insert the section of branch-mode delegate records no panel holds."
  (when-let* ((manifests (+agent-shell-pstack-panel--interrupted)))
    (insert (+agent-shell-pstack-panels--dim +agent-shell-pstack-panels--rule)
            "\n")
    (magit-insert-section (pstack-records)
      (magit-insert-heading
        (propertize "Delegate records with no live panel" 'font-lock-face 'bold))
      (dolist (manifest manifests)
        (magit-insert-section
            (pstack-record (+agent-shell-arena-git-manifest-id manifest))
          (magit-insert-heading
            "    "
            (propertize "✗ " 'font-lock-face '+agent-shell-pstack-panels-error)
            (abbreviate-file-name
             (+agent-shell-arena-git-manifest-toplevel manifest))
            (+agent-shell-pstack-panels--dim
             (if (+agent-shell-arena-git-delegate-restore
                  (+agent-shell-arena-git-manifest-delegate manifest))
                 " · delegate not returned"
               " · delegate interrupted")))
          (+agent-shell-pstack-panels--detail
           6 "Branch" nil (+agent-shell-arena-git-delegate-branch manifest))
          (+agent-shell-pstack-panels--detail
           6 "Checkout" nil (+agent-shell-pstack-panels--return manifest)))))))

(defun +agent-shell-pstack-panels--insert-requests ()
  "Insert a section per lead whose latest block started no panel."
  (maphash
   (lambda (lead _log)
     (when-let* ((entry (+agent-shell-pstack-panels--last-request lead)))
       (insert (+agent-shell-pstack-panels--dim +agent-shell-pstack-panels--rule)
               "\n")
       (magit-insert-section (pstack-request lead)
         (magit-insert-heading
           (propertize "✗ NOT STARTED" 'font-lock-face
                       '+agent-shell-pstack-panels-error)
           "  " (+agent-shell-pstack-panels--name lead)
           (+agent-shell-pstack-panels--dim
            (concat " · " (+agent-shell-pstack-panel--log-outcome-text
                           entry)))))))
   +agent-shell-pstack-panel--logs))

;;;; Stable point

(defun +agent-shell-pstack-panels--position (position)
  "Return (SECTION LINE CHAR) locating POSITION by its section, or nil."
  (when magit-root-section
    (save-excursion
      (goto-char position)
      (when-let* ((section (magit-current-section)))
        (cons section (magit-section-get-relative-position section))))))

(defun +agent-shell-pstack-panels--go (position)
  "Move to where POSITION was, or near it, and return point."
  (pcase-let ((`(,section ,line ,char) position))
    (unless (and section (magit-section-goto-successor section line char))
      (goto-char (point-min))))
  (point))

(defun +agent-shell-pstack-panels--positions ()
  "Return where point and each window on this buffer are, by section."
  (cons (+agent-shell-pstack-panels--position (point))
        (mapcar (lambda (window)
                  (list window
                        (+agent-shell-pstack-panels--position
                         (window-point window))
                        (+agent-shell-pstack-panels--position
                         (window-start window))))
                (get-buffer-window-list nil nil t))))

(defun +agent-shell-pstack-panels--restore (positions)
  "Put point and each window back where POSITIONS say they were."
  (pcase-let ((`(,here . ,windows) positions))
    (pcase-dolist (`(,window ,point ,start) windows)
      (when (window-live-p window)
        (let ((point (save-excursion (+agent-shell-pstack-panels--go point)))
              (start (save-excursion (+agent-shell-pstack-panels--go start)
                                     (line-beginning-position))))
          (set-window-start window start t)
          (set-window-point window point))))
    (+agent-shell-pstack-panels--go here)))

(defun +agent-shell-pstack-panels--render ()
  "Redraw the current panels buffer, keeping point's section and folds."
  (let ((inhibit-read-only t)
        (positions (+agent-shell-pstack-panels--positions))
        (panels (+agent-shell-pstack-panels--sorted)))
    (unless (derived-mode-p '+agent-shell-pstack-panels-mode)
      (error "Not in the panels view: %s" (buffer-name)))
    (erase-buffer)
    (magit-insert-section (pstack-panels)
      (insert (+agent-shell-pstack-panels--summary panels))
      (+agent-shell-pstack-panels--insert-reviews)
      (insert "\n")
      (+agent-shell-pstack-panels--insert-actions)
      (insert "\n")
      (unless panels
        (insert "No panels yet.  A pstack lead requests one by ending its \
message with a pstack-panel block.\n"))
      (+agent-shell-pstack-panels--insert-requests)
      (mapc #'+agent-shell-pstack-panels--insert-panel panels)
      (+agent-shell-pstack-panels--insert-records))
    (+agent-shell-pstack-panels--restore positions)))

;;;; Commands

;;;###autoload
(defun +agent-shell-pstack-panels ()
  "Show pstack panels, their members and reports."
  (interactive)
  (let ((buffer (get-buffer-create +agent-shell-pstack-panels--buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p '+agent-shell-pstack-panels-mode)
        (+agent-shell-pstack-panels-mode))
      (+agent-shell-pstack-panels--render))
    (pop-to-buffer buffer)))

(defun +agent-shell-pstack-panels--followup-buffer (panel)
  "Return a read-only buffer showing PANEL's follow-up."
  (let ((buffer (get-buffer-create
                 (format "*pstack follow-up %s*"
                         (+agent-shell-pstack-panel-id panel)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (+agent-shell-pstack-panel-followup panel)))
      (special-mode)
      (goto-char (point-min)))
    buffer))

(defun +agent-shell-pstack-panels--visit-target (target)
  "Visit TARGET: a file or folder, a buffer, or a tagged panel or record.
A result report gets its walkthrough links; see
`+agent-shell-pstack-walkthrough-mode'."
  (pcase target
    ((pred stringp)
     (find-file-other-window target)
     (+agent-shell-pstack-walkthrough-maybe-enable))
    (`(pstack-plan . ,shell) (+agent-shell-plans shell))
    (`(pstack-transcript . ,remote)
     (pop-to-buffer (+agent-shell-arena-remote-transcript-buffer remote)))
    (`(pstack-lead . ,panel)
     (setf (+agent-shell-pstack-panel-seen panel) t)
     (pop-to-buffer (+agent-shell-pstack-panel-lead panel)))
    (`(pstack-followup . ,panel)
     (setf (+agent-shell-pstack-panel-seen panel)
           (+agent-shell-pstack-panel-delivered panel))
     (pop-to-buffer (+agent-shell-pstack-panels--followup-buffer panel)))
    ((pred buffer-live-p) (pop-to-buffer target))
    (_ (user-error "Nothing to visit here"))))

(defun +agent-shell-pstack-panels-visit ()
  "Visit what the line or section at point is about.
A line naming a report, checkout, shell or plan visits that.  Otherwise a
panel visits its lead, a member its live shell, transcript or report, a
workspace its folder, a follow-up its full text, and a record the
checkout it left."
  (interactive)
  (let* ((section (magit-current-section))
         (target (or (get-text-property (point)
                                        '+agent-shell-pstack-panels-target)
                     (cdr (and section
                               (+agent-shell-pstack-panels--target section))))))
    (+agent-shell-pstack-panels--visit-target target)
    (+agent-shell-pstack-panels--refresh)))

(defun +agent-shell-pstack-panels-keys ()
  "Show every key that acts on the section at point, and the view's others."
  (interactive)
  (let ((actions (+agent-shell-pstack-panels--actions (magit-current-section)
                                                      t)))
    (with-help-window "*pstack panels keys*"
      (with-current-buffer standard-output
        (insert "Here:\n")
        (if actions
            (pcase-dolist (`(,key . ,what) actions)
              (insert (format "  %-8s %s\n" key what)))
          (insert "  nothing acts on this section alone\n"))
        (insert "\nAnywhere:\n")
        (pcase-dolist (`(,key . ,what) +agent-shell-pstack-panels--general-keys)
          (insert (format "  %-8s %s\n" key what)))))))

(defun +agent-shell-pstack-panels-cancel ()
  "Cancel the unfinished panel at point, after confirmation.
An arena captures what its candidates made and skips its judge."
  (interactive)
  (let ((panel (+agent-shell-pstack-panels--panel)))
    (cond
     ((null panel) (user-error "No panel here"))
     ((+agent-shell-pstack-panel-followup panel)
      (user-error "Panel %s has finished" (+agent-shell-pstack-panel-id panel)))
     ((yes-or-no-p (format "Cancel panel %s? "
                           (+agent-shell-pstack-panel-id panel)))
      (+agent-shell-pstack-panel-cancel panel "You cancelled the panel.")))))

(defun +agent-shell-pstack-panels-clean ()
  "Clean up the finished arena or delegate at point, or the record there.
A finished panel with no workspace left loses its review refs.
Ask for confirmation first."
  (interactive)
  (let ((panel (+agent-shell-pstack-panels--panel))
        (manifest (+agent-shell-pstack-panels--record)))
    (cond
     (manifest (+agent-shell-pstack-arena--clean manifest))
     ((+agent-shell-pstack-panels--reviews-only-p panel)
      (when (yes-or-no-p (format "Remove panel %s's review refs? "
                                 (+agent-shell-pstack-panel-id panel)))
        (+agent-shell-pstack-panels--clean-reviews panel)))
     ((not (and panel (+agent-shell-pstack-panel-arena panel)))
      (user-error "No arena here"))
     ((not (eq (+agent-shell-pstack-panel-phase panel) 'finished))
      (user-error "Arena %s is still %s" (+agent-shell-pstack-panel-id panel)
                  (+agent-shell-pstack-panel-phase panel)))
     ((not (+agent-shell-pstack-panels--cleanable-p panel))
      (user-error "Panel %s left nothing to clean up"
                  (+agent-shell-pstack-panel-id panel)))
     (t (+agent-shell-pstack-arena--clean
         (+agent-shell-pstack-panel-arena panel))))))

(defun +agent-shell-pstack-panels-return ()
  "Switch a checkout under walkthrough review back to where it was.
On a review line, that checkout; otherwise the only one, or one you
choose.  See `+agent-shell-pstack-walkthrough-return'."
  (interactive)
  (let ((section (magit-current-section))
        (reviews (+agent-shell-pstack-walkthrough--reviews)))
    (+agent-shell-pstack-walkthrough-return
     (cond ((and section (eq (oref section type) 'pstack-review))
            (oref section value))
           ((null (cdr reviews)) (plist-get (car reviews) :checkout))
           (t (+agent-shell-pstack-walkthrough--choose))))))

(defun +agent-shell-pstack-panels--clean-reviews (panel)
  "Remove PANEL's review refs, and say so."
  (let ((id (+agent-shell-pstack-panel-id panel)))
    (+agent-shell-pstack-walkthrough-clean id)
    (message "Panel %s: removed its review refs" id)
    (+agent-shell-pstack-panels--refresh)))

(defun +agent-shell-pstack-panels--holding (manifest)
  "Describe briefly what MANIFEST's arena still holds."
  (let ((delegate (+agent-shell-arena-git-manifest-delegate manifest))
        (toplevel (abbreviate-file-name
                   (+agent-shell-arena-git-manifest-toplevel manifest))))
    (cond
     ((+agent-shell-pstack-arena--remote-p manifest)
      (format "its job and worktree on its host, and branch %s"
              (+agent-shell-arena-git-delegate-branch manifest)))
     ((null delegate)
      (format "its worktrees, checkouts and result refs in %s" toplevel))
     ((eq 'branch (+agent-shell-arena-git-delegate-isolation delegate))
      (if (memq (+agent-shell-arena-git-delegate-restore delegate)
                '(restored unneeded))
          "its record"
        (format "%s, on %s" toplevel
                (+agent-shell-arena-git-delegate-branch manifest))))
     (t (format "its worktree from %s, and branch %s" toplevel
                (+agent-shell-arena-git-delegate-branch manifest))))))

(defun +agent-shell-pstack-panels--forget (panel)
  "Forget PANEL, leaving its reports on disk."
  (remhash (+agent-shell-pstack-panel-id panel) +agent-shell-pstack-panel--panels))

(defun +agent-shell-pstack-panels-clear-delivered ()
  "Forget every finished panel whose follow-up was delivered.
Those holding nothing to clean go at once, with their review refs.
Those that still hold a
workspace, checkout or branch record are listed in one question, and
are cleaned up as x would and then forgotten, or else kept."
  (interactive)
  (let* ((delivered (seq-filter
                     (lambda (panel)
                       (and (+agent-shell-pstack-panel-delivered panel)
                            (+agent-shell-pstack-panels--finished-p panel)))
                     (+agent-shell-pstack-panel-list)))
         (held (seq-filter #'+agent-shell-pstack-panels--cleanable-p delivered))
         (free (seq-difference delivered held #'eq))
         (ids (lambda (panels)
                (mapconcat #'+agent-shell-pstack-panel-id panels ", "))))
    (unless delivered
      (user-error "No delivered panels to clear"))
    (dolist (panel free)
      (when (+agent-shell-pstack-walkthrough-reviews-p
             (+agent-shell-pstack-panel-id panel))
        (+agent-shell-pstack-panels--clean-reviews panel))
      (+agent-shell-pstack-panels--forget panel))
    (+agent-shell-pstack-panels--refresh)
    (cond
     ((null held)
      (message "Forgot %d delivered panel%s" (length free)
               (if (cdr free) "s" "")))
     ((yes-or-no-p
       (format "%s%d delivered panel%s still hold%s work:\n%s\nClean %s up \
as x would, then forget %s? "
               (if free (format "Forgot %d delivered panel%s.  "
                                (length free) (if (cdr free) "s" ""))
                 "")
               (length held) (if (cdr held) "s" "") (if (cdr held) "" "s")
               (mapconcat (lambda (panel)
                            (format "  %s: %s"
                                    (+agent-shell-pstack-panel-id panel)
                                    (+agent-shell-pstack-panels--holding
                                     (+agent-shell-pstack-panel-arena panel))))
                          held "\n")
               (if (cdr held) "them" "it") (if (cdr held) "them" "it")))
      (dolist (panel held)
        (let ((manifest (+agent-shell-pstack-panel-arena panel)))
          (+agent-shell-pstack-arena--cleanup
           manifest
           (lambda (error)
             (if (not error)
                 (+agent-shell-pstack-panels--forget panel)
               ;; Keep it, holding its arena again, so x can retry.
               (unless (+agent-shell-pstack-panel-arena panel)
                 (setf (+agent-shell-pstack-panel-arena panel) manifest)))
             (+agent-shell-pstack-panels--refresh))))))
     (t (message "Kept %s, which still hold%s work; x on each cleans it up"
                 (funcall ids held) (if (cdr held) "" "s"))))))

(provide '+agent-shell-pstack-panels)
;;; +agent-shell-pstack-panels.el ends here
