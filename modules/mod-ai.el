;;; mod-ai.el --- Agent shells and pstack -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Raghuvir Kasturi
;; Author: Raghuvir Kasturi <raghuvir.kasturi@gmail.com>

;;; Commentary:
;; Configure agent-shell, pstack, plans and conversation rendering.

;;; Code:

(eval-and-compile
  (require '+corelib))

;;; agent-shell - ACP agent client (Claude Code, Gemini, etc.)

;; agent-shell derives from comint (via shell-maker), which is intentionally
;; excluded from evil-collection (see +evil-collection).  Configure its
;; modal behavior locally so that normal state is for navigating responses and
;; A returns to the live prompt.

(autoload '+agent-shell-plans "+agent-shell-plans" nil t)

(autoload '+agent-shell-pstack-panels "+agent-shell-pstack-panels" nil t)

(use-package agent-shell
  :ensure t
  :commands agent-shell-switch-buffer
  :custom
  (agent-shell-openai-default-model-id "gpt-6.1-sol")
  (agent-shell-agent-configs
   (list #'agent-shell-openai-make-codex-config
         #'agent-shell-anthropic-make-claude-code-config))
  (agent-shell-preferred-agent-config '(preselect . codex))
  ;; Over ACP neither agent has its plan tool without these, so no plan
  ;; reaches agent-shell or `+agent-shell-plans'.
  (agent-shell-anthropic-claude-environment
   '("CLAUDE_CODE_ENABLE_TODO_TOOLS=1"))
  (agent-shell-openai-codex-environment
   '("CODEX_CONFIG={\"tools\":{\"update_plan\":{\"enabled\":true}}}"))
  :init
  (defun +agent-shell-project (&optional arg)
    "Open the current project's agent shell without toggling it.
With prefix ARG, preserve `agent-shell' prefix behavior."
    (interactive "P")
    (if (and (derived-mode-p 'agent-shell-mode)
             (null arg))
        (switch-to-buffer (agent-shell-shell-buffer :no-create t))
      (agent-shell arg)))

  (defun +agent-shell--project-buffer (project)
    "Return the most recently used agent shell for PROJECT."
    (autoload 'agent-shell-buffers "agent-shell")
    (let ((project-root
           (file-name-as-directory (expand-file-name project))))
      (seq-find
       (lambda (buffer)
         (equal project-root
                (with-current-buffer buffer
                  (agent-shell-cwd))))
       (agent-shell-buffers))))

  (defun +agent-shell--start-in-project (project)
    "Start and display an agent shell rooted at PROJECT."
    (let* ((project-root
            (file-name-as-directory (expand-file-name project)))
           (config
            (or (agent-shell--auto-preferred-config)
                (agent-shell-select-config :prompt "Start new agent: ")
                (error "No agent config found")))
           (shell-buffer
            (with-temp-buffer
              (setq default-directory project-root)
              (agent-shell--start
               :config config
               :no-focus t
               :new-session t
               :session-strategy agent-shell-session-strategy))))
      (agent-shell--display-and-insert-context shell-buffer nil)
      shell-buffer))

  (defun +agent-shell-in-project ()
    "Choose a Projectile project, then open its agent shell."
    (interactive)
    (require 'projectile)
    (let ((projects (projectile-relevant-known-projects)))
      (unless projects
        (user-error "There are no known projects"))
      (let ((project (projectile-completing-read
                      "Agent shell project: "
                      projects)))
        (if-let* ((shell-buffer
                   (+agent-shell--project-buffer project)))
            (switch-to-buffer shell-buffer)
          (+agent-shell--start-in-project project)))))

  (defun +agent-shell-append-to-latest-prompt ()
    "Enter insert state at the end of the latest prompt."
    (interactive)
    (goto-char (point-max))
    (evil-insert-state))

  (defun +agent-shell-activate-at-point ()
    "Activate the link or button at point, or use normal Evil RET behavior."
    (interactive)
    (if-let* ((map (get-char-property (point) 'keymap))
              (action (lookup-key map (kbd "RET")))
              ((commandp action)))
        (call-interactively action)
      (evil-ret)))

  (defun +agent-shell-setup-evil ()
    "Configure Evil behavior local to an agent-shell buffer."
    (setq-local evil-move-cursor-back nil
                evil-move-beyond-eol t)
    (evil-local-set-key 'normal (kbd "A")
                        #'+agent-shell-append-to-latest-prompt)
    (evil-local-set-key 'normal (kbd "RET")
                        #'+agent-shell-activate-at-point)
    (evil-local-set-key 'normal (kbd "<return>")
                        #'+agent-shell-activate-at-point)
    (evil-local-set-key 'normal (kbd "s-RET")
                        #'agent-shell-ui-toggle-fragment)
    (evil-local-set-key 'normal (kbd "s-<return>")
                        #'agent-shell-ui-toggle-fragment)
    (evil-local-set-key 'insert (kbd "C-p") #'comint-previous-input)
    (evil-local-set-key 'insert (kbd "C-n") #'comint-next-input))

  :hook (agent-shell-mode-hook . +agent-shell-setup-evil)
  :general
  (:states '(normal motion) :prefix ","
   ;; These commands belong to several local libraries, not agent-shell.
   :no-autoload t
   :keymaps '(agent-shell-mode-map +agent-shell-plans-mode-map
              +agent-shell-pstack-panels-mode-map
              +agent-shell-egress-summary-mode-map
              +agent-shell-arena-remote-transcript-mode-map
              +agent-shell-pstack-arena-trace-mode-map)
   "b" '(agent-shell-switch-buffer :wk "switch shell")
   "l" '(+agent-shell-plans :wk "plans")
   "p" '(+agent-shell-pstack-panels :wk "panels")
   "g" '(+agent-shell-egress-summary :wk "egress summary")
   "t" '(+agent-shell-pstack-arena-trace :wk "trace command"))
  (:states '(normal motion) :prefix "," :keymaps 'agent-shell-mode-map
   :no-autoload t
   "s" '(+agent-shell-pstack-mode :wk "toggle pstack")
   "m" '(+agent-shell-mermaid-refresh :wk "refresh diagrams")
   "r" '(+agent-shell-pstack-card-refresh :wk "refresh cards"))
  (:keymaps 'agent-shell-mode-map :states 'insert
            "RET" #'newline
            "TAB" #'self-insert-command
            "<tab>" #'self-insert-command
            "C-RET" #'agent-shell-submit
            "C-<return>" #'agent-shell-submit)
  (:keymaps 'agent-shell-mode-map :states 'normal
            "TAB" #'agent-shell-next-item
            "<tab>" #'agent-shell-next-item
            "<backtab>" #'agent-shell-previous-item
            "C-RET" #'agent-shell-submit
            "C-<return>" #'agent-shell-submit)
  :config
  (add-hook 'agent-shell-artist-mode-hook #'evil-emacs-state)
  (with-eval-after-load 'agent-shell-ui
    (define-key agent-shell-ui-fragment-map (kbd "RET") nil)
    (define-key agent-shell-ui-fragment-map (kbd "s-RET")
                #'agent-shell-ui-toggle-fragment)
    (define-key agent-shell-ui-fragment-map (kbd "s-<return>")
                #'agent-shell-ui-toggle-fragment))
  ;; Start in insert state, ready to type a prompt.
  (evil-set-initial-state 'agent-shell-mode 'insert))

(use-package agent-shell-notify
  :ensure nil
  :after agent-shell
  :demand t
  :config
  (agent-shell-notify-mode 1))

(use-package +agent-shell-perf
  :ensure nil
  :after agent-shell
  :demand t
  :config
  (+agent-shell-perf-mode 1))

(use-package +agent-shell-pstack-reload
  :ensure nil
  :commands (+agent-shell-pstack-reload))

(use-package +agent-shell-pstack
  :ensure nil
  :after agent-shell
  :demand t
  :general
  (:keymaps 'agent-shell-mode-map
            "C-c p" '(+agent-shell-pstack-mode :wk "pstack mode"))
  :config
  (+agent-shell-pstack-guard-mode 1))

(use-package +agent-shell-pstack-panel
  :ensure nil
  :after +agent-shell-pstack
  :demand t
  :general
  (:keymaps 'agent-shell-mode-map
            "C-c P" '(+agent-shell-pstack-panels :wk "pstack panels"))
  (:states '(normal motion) :keymaps '+agent-shell-pstack-panels-mode-map
           "RET" #'+agent-shell-pstack-panels-visit
           "<return>" #'+agent-shell-pstack-panels-visit
           "x" #'+agent-shell-pstack-panels-clean
           "c" #'+agent-shell-pstack-panels-cancel
           "D" '(+agent-shell-pstack-panels-clear-delivered :wk "clear delivered")
           "R" '(+agent-shell-pstack-panels-return :wk "return checkout")
           "l" '(+agent-shell-pstack-panel-log :wk "lead request log")
           "?" '(+agent-shell-pstack-panels-keys :wk "keys here")
           "TAB" #'magit-section-cycle
           "C-n" #'magit-section-forward
           "C-p" #'magit-section-backward
           "^" #'magit-section-up
           "<tab>" #'magit-section-cycle
           "n" #'magit-section-forward
           "p" #'magit-section-backward
           "M-n" #'magit-section-forward-sibling
           "M-p" #'magit-section-backward-sibling
           "gr" #'revert-buffer
           "q" #'quit-window)
  :config
  ;; Delegates and arena candidates run this config's tests, which load the
  ;; built packages and native code compiled for them.  The preflight
  ;; refuses an arena whose candidates could not load the test harness.
  (setf (alist-get user-emacs-directory +agent-shell-pstack-arena-profiles
                   nil nil #'equal)
        `(:shared ("elpaca")
          :read (,(expand-file-name "eln-cache/" user-emacs-directory))
          :preflight "emacs -Q --batch -L test -l config-test-support"))
  (+agent-shell-pstack-panel-mode 1))

(use-package +agent-shell-plans
  :ensure nil
  :after agent-shell
  :demand t
  :general
  (:keymaps 'agent-shell-mode-map
            "C-c L" '(+agent-shell-plans :wk "agent plans")))

(use-package +agent-shell-plans-view
  :ensure nil
  :general-config
  (:states '(normal motion) :keymaps '+agent-shell-plans-mode-map
           "RET" #'+agent-shell-plans-visit
           "<return>" #'+agent-shell-plans-visit
           "TAB" #'magit-section-cycle
           "<tab>" #'magit-section-cycle
           "n" #'magit-section-forward
           "p" #'magit-section-backward
           "C-n" #'magit-section-forward
           "C-p" #'magit-section-backward
           "M-n" #'magit-section-forward-sibling
           "M-p" #'magit-section-backward-sibling
           "^" #'magit-section-up
           "gr" #'revert-buffer
           "q" #'quit-window
           "?" '(+agent-shell-plans-keys :wk "keys here")))

(use-package +agent-shell-arena-remote
  :ensure nil
  :after +agent-shell-pstack-panel
  :demand t
  :general
  (:states '(normal motion)
   :keymaps '+agent-shell-arena-remote-transcript-mode-map
   "gr" #'+agent-shell-arena-remote-transcript-refresh
   "q" #'quit-window)
  :config
  (+agent-shell-arena-remote-mode 1))

(use-package +agent-shell-egress-summary
  :ensure nil
  :commands +agent-shell-egress-summary
  :general
  (:states '(normal motion) :keymaps '+agent-shell-egress-summary-mode-map
           "gr" #'revert-buffer
           "e" #'+agent-shell-egress-summary-export
           "q" #'quit-window))

(use-package +agent-shell-pstack-arena-trace
  :ensure nil
  :commands (+agent-shell-pstack-arena-trace)
  :general
  (:keymaps '+agent-shell-pstack-arena-trace-mode-map
            "C-c C-k" '(+agent-shell-pstack-arena-trace-stop :wk "stop trace"))
  (:states '(normal motion) :keymaps '+agent-shell-pstack-arena-trace-mode-map
           "q" #'quit-window))

(use-package +agent-shell-pstack-card
  :ensure nil
  :after +agent-shell-pstack-panel
  :demand t
  :general
  (:keymaps '+agent-shell-pstack-card-map
            "RET" #'+agent-shell-pstack-card-toggle-source
            "<return>" #'+agent-shell-pstack-card-toggle-source
            "<mouse-1>" #'+agent-shell-pstack-card-toggle-source
            "TAB" #'+agent-shell-pstack-card-toggle-brief
            "<tab>" #'+agent-shell-pstack-card-toggle-brief)
  :config
  (+agent-shell-pstack-card-mode 1))

(use-package +agent-shell-pstack-walkthrough
  :ensure nil
  :after +agent-shell-pstack-panel
  :demand t
  :config
  (+agent-shell-pstack-walkthrough-links-mode 1))

(use-package +agent-shell-mermaid
  :ensure nil
  :after agent-shell
  :demand t
  :custom (+agent-shell-mermaid-cache-directory (file-name-concat user-emacs-directory "var" "mermaid-cache"))
  :config
  (+agent-shell-mermaid-mode 1))

(elpaca (latex-to-svg-backend
         :host github :repo "alberti42/latex-to-svg-backend"))

(use-package agent-shell-math-renderer
  :ensure (agent-shell-math-renderer
           :host github
           :repo "alberti42/agent-shell-math-renderer")
  :after (agent-shell latex-to-svg-backend)
  :hook (agent-shell-mode-hook . agent-shell-math-renderer-mode)
  :config
  (add-hook 'enable-theme-functions
            #'agent-shell-math-renderer-on-appearance-change)
  (add-hook 'after-setting-font-hook
            #'agent-shell-math-renderer-on-appearance-change))

(provide 'mod-ai)
;;; mod-ai.el ends here
