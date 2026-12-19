;;; config-contracts-test.el --- Activation and key ownership -*- lexical-binding: t; -*-

;;; Commentary:
;; The module harness checks these contracts against installed autoloads.
;; Run: emacs -Q --batch -l test/run-ert.el config-modules-test

;;; Code:

(require 'config-test-support)

(defvar +default-minibuffer-maps)
(defvar evil-state)
(declare-function evil-local-mode "evil-core")
(declare-function evil-change-state "evil-core")

(defconst +contracts-overrides nil
  "Intentional replacements: ((MAP STATE KEY) OLD-OWNER NEW-OWNER REASON).
An owner is (MODULE PACKAGE); KEY uses `key-description' notation.")

(defvar +contracts--keys)
(defvar +contracts--commands)
(defvar +contracts--owner)
(defvar +contracts--after)

(defun +contracts--literal (value)
  (pcase value
    (`(,(or 'quote 'function 'kbd) ,x) x)
    (_ value)))

(defun +contracts--target (definition)
  "Return the static command, :dynamic for dispatch, or nil for a label."
  (pcase (+contracts--literal definition)
    ((and (pred symbolp) symbol) symbol)
    (`(defun ,name . ,_) name)
    (`(list ,target . ,_) (+contracts--target target))
    (`(,target ,(or :wk :which-key) . ,_) (+contracts--target target))
    (_ :dynamic)))

(defun +contracts--own (map state key target)
  (when-let* ((alias (assq map '((evil-normal-state-map normal)
                                 (evil-motion-state-map motion)
                                 (evil-insert-state-map insert)
                                 (evil-visual-state-map visual)
                                 (evil-emacs-state-map emacs)))))
    (setq map 'global-map state (cadr alias)))
  (let* ((slot (list map state (key-description key)))
         (old (cdr (gethash slot +contracts--keys))))
    (when (and +contracts--after (eq map 'global-map))
      (error "%S: global key %S gated by :after %S"
             +contracts--owner slot +contracts--after))
    (when (and old
               (not (cl-loop for (which from to reason) in +contracts-overrides
                             thereis (and (equal slot which) (equal old from)
                                          (equal +contracts--owner to)
                                          (stringp reason)
                                          (not (string-blank-p reason))))))
      (error "Duplicate key %S: %S and %S" slot old +contracts--owner))
    (puthash slot (cons target +contracts--owner) +contracts--keys)))

(defun +contracts--general (args)
  "Expand literal General scopes, including the separate insert prefix."
  (let (options trigger)
    (while (keywordp (car args))
      (let ((kw (pop args)))
        (setq options (plist-put options kw (+contracts--literal (pop args))))))
    (let ((maps (plist-get options :keymaps))
          (states (plist-get options :states)))
      (when (eq maps '+default-minibuffer-maps)
        (setq maps +default-minibuffer-maps))
      (when (eq (car-safe maps) 'append) (setq maps (list maps)))
      (while args
        (let ((key (pop args)))
          (unless args (error "%S: no definition for %S" +contracts--owner key))
          (when-let* ((target (+contracts--target (pop args))))
            (when (and (not (eq target :dynamic))
                       (not (plist-get options :no-autoload)))
              (setq trigger t))
            (dolist (state (or (ensure-list states) '(nil)))
              (let ((prefix (or (and (eq state 'insert)
                                     (plist-get options :non-normal-prefix))
                                (plist-get options :prefix))))
                (dolist (map (or (ensure-list maps) '(global-map)))
                  (+contracts--own map state
                                   (vconcat (and prefix (kbd prefix))
                                            (if (stringp key) (kbd key) key))
                                   target)))))))
      trigger)))

(defun +contracts--bind (args)
  (let ((map 'global-map))
    (while args
      (pcase (pop args)
        (:map (setq map (pop args)))
        (`(,(and key (pred stringp)) . ,target)
         (+contracts--own map nil (kbd key) target))
        ((and (pred consp) group) (+contracts--bind group))
        (other (error "%S: unsupported :bind %S" +contracts--owner other))))))

(defun +contracts--package (name args)
  (let ((+contracts--owner (list (car +contracts--owner) name))
        (disabled (memq :disabled args))
        (defer (cadr (memq :defer args)))
        (+contracts--after (or (cadr (memq :after args)) +contracts--after))
        keyword trigger)
    (unless (or (and disabled (cadr disabled))
                (and noninteractive (eq (cadr (memq :unless args))
                                        'noninteractive)))
      (dolist (arg args)
        (cond
         ((keywordp arg) (setq keyword arg))
         ((not arg))
         (t
          (when (memq keyword '(:commands :autoload :hook :mode :magic
                                :interpreter :after-call :bind :bind-keymap))
            (setq trigger t))
          (pcase keyword
            (:commands
             (when +contracts--after
               (error "%S: :commands gated by :after %S"
                      +contracts--owner +contracts--after))
             (dolist (cmd (ensure-list arg))
               (push (cons cmd +contracts--owner) +contracts--commands)))
            ((or :general :general-config)
             (when (and (+contracts--general arg) (eq keyword :general))
               (setq trigger t)))
            (:bind (+contracts--bind (if (stringp (car arg)) (list arg) arg)))
            ((or :init :preface :config) (+contracts--walk arg))))))
      (when (and defer (not (numberp defer)) (not trigger))
        (error "%S: :defer has no activation trigger" +contracts--owner)))))

(defun +contracts--walk (form)
  "Read declarations, never evaluate package bodies or quoted data."
  (when (consp form)
    (pcase form
      (`(,(or 'quote 'function '\`) . ,_) nil)
      (`(when (equal system-type 'darwin) . ,body)
       (when (eq system-type 'darwin) (mapc #'+contracts--walk body)))
      (`(when (and module-file-suffix (fboundp 'canvas-refresh)
                   (image-type-available-p 'canvas)) . ,body)
       (when (and module-file-suffix (fboundp 'canvas-refresh)
                  (image-type-available-p 'canvas))
         (mapc #'+contracts--walk body)))
      (`(use-package ,pkg . ,args) (+contracts--package pkg args))
      (`(general-define-key . ,args) (+contracts--general args))
      (`(+local-leader-set-key ,map . ,args)
       (+contracts--general `(:states '(normal motion) :prefix ","
                              :keymaps ,map ,@args)))
      (`(,(or 'global-set-key 'keymap-global-set) ,key ,target)
       (+contracts--general (list (+contracts--literal key) target)))
      (`(,(or 'define-key 'keymap-set) ,map ,key ,target . ,_)
       (unless (eq map 'input-decode-map)
         (+contracts--general (list :keymaps map (+contracts--literal key)
                                    target))))
      (`(evil-local-set-key ,state ,key ,target)
       (+contracts--general (list :states state :keymaps (list +contracts--owner)
                                  (+contracts--literal key) target)))
      (`(autoload ',cmd ,_ ,_ ,interactive . ,_)
       (when interactive (push (cons cmd +contracts--owner) +contracts--commands)))
      (_ (while (consp form) (+contracts--walk (pop form)))))))

(defun +contracts--public (cmd owner)
  (unless (commandp cmd) (error "%S: not an interactive command: %S" owner cmd))
  (when-let* ((fn (and (symbolp cmd) (symbol-function cmd)))
              ((autoloadp fn)))
    (unless (locate-library (cadr fn))
      (error "%S: missing autoload library for %s: %s" owner cmd (cadr fn)))))

(defun +contracts--effective (phase)
  "Check global commands in Evil states through Emacs' actual key lookup."
  (with-temp-buffer
    (fundamental-mode)
    (dolist (state '(nil normal motion insert visual emacs))
      (evil-local-mode (if state 1 -1))
      (when state (evil-change-state state))
      (maphash
       (lambda (slot binding)
         (pcase-let ((`(,map ,scope ,desc) slot)
                     (`(,target . ,owner) binding))
           (when (and (eq map 'global-map) (eq scope state))
             (let* ((key (kbd desc))
                    (raw (key-binding key nil t))
                    (actual (key-binding key))
                    (prefix (and (boundp target) (keymapp (symbol-value target)))))
               ;; Emacs can compose a prefix from multiple active maps.
               (unless (or (eq target :dynamic) (eq target raw)
                           (and prefix (keymapp raw)))
                 (error "%s %S: %S expected %S, got %S" phase slot owner
                        target (if (keymapp raw) :prefix raw)))
               (unless prefix
                 (+contracts--public actual (list phase slot owner)))))))
       +contracts--keys))))

(defun +contracts-check (modules)
  "Lint MODULES and check global commands before and after activation."
  (let ((+contracts--keys (make-hash-table :test #'equal))
        (+contracts--commands nil) (+contracts--after nil))
    (dolist (module modules)
      (let ((+contracts--owner (list module nil)))
        (with-temp-buffer
          (insert-file-contents (expand-file-name (concat "modules/" module ".el")
                                                  +config-test-root))
          (condition-case nil
              (while t (+contracts--walk (read (current-buffer))))
            (end-of-file nil)))))
    (dolist (phase '(cold first-input first-buffer first-file))
      (pcase phase
        ('first-input (run-hooks 'pre-command-hook))
        ('first-buffer (run-hooks '+first-buffer-hook))
        ('first-file (run-hooks '+first-file-hook)))
      (dolist (entry +contracts--commands)
        (+contracts--public (car entry) (cons phase (cdr entry))))
      (+contracts--effective phase))))

(ert-deftest +contracts-test-deferred-entry-points ()
  (let ((+contracts--owner '(fixture nil)) (+contracts--after nil)
        (+contracts--keys (make-hash-table :test #'equal))
        (+contracts--commands nil))
    (should-error (+contracts--walk '(use-package tool :after parent
                                       :general ("C-." #'ignore))))
    (should-error (+contracts--walk '(use-package tool :defer t
                                       :general ("x" '(nil :wk "group")))))
    (should-error (+contracts--walk '(use-package tool :defer t)))
    (should-error (+contracts--walk '(use-package tool :after parent
                                       :commands tool-open)))
    (+contracts--walk '(use-package tool :after parent :demand t))
    (+contracts--walk '(use-package tool :defer 2))
    (+contracts--walk '(use-package tool :defer t :after-call first-hook))
    (should-error (+contracts--public 'car 'fixture))))

(ert-deftest +contracts-test-key-ownership ()
  (let ((+contracts--keys (make-hash-table :test #'equal))
        (+contracts--owner '(fixture nil)) (+contracts--after nil))
    (+contracts--walk '(use-package first :general
                         (:states '(normal motion) "C-." #'ignore)))
    (+contracts--walk '(use-package other :general
                         (:states 'insert "C-." #'ignore)))
    (should-error (+contracts--walk '(keymap-set evil-normal-state-map
                                      "C-." #'forward-char)))
    (let ((+contracts-overrides
           '(((global-map normal "C-.") (fixture first) (fixture nil)
              "Intentional fixture replacement"))))
      (+contracts--walk '(keymap-set evil-normal-state-map "C-." #'forward-char)))
    (+contracts--walk '(+local-leader-set-key 'test-map "ab" #'ignore))
    (should-error (+contracts--walk '(general-define-key :keymaps 'test-map
                                      :states 'motion ", a b" #'other)))))

(ert-deftest +contracts-test-detect-late-replacement ()
  (require 'evil)
  (let ((+contracts--keys (make-hash-table :test #'equal))
        (+contracts--owner '(fixture nil)) (+contracts--after nil)
        (original (current-global-map))
        (map (copy-keymap (current-global-map))))
    (unwind-protect
        (progn
          (use-global-map map)
          (+contracts--walk '(keymap-global-set "<f32>" #'ignore))
          (keymap-set map "<f32>" #'ignore)
          (+contracts--effective 'cold)
          (keymap-set map "<f32>" #'forward-char)
          (should (string-match-p
                   "expected ignore, got forward-char"
                   (error-message-string
                    (should-error (+contracts--effective 'first-file))))))
      (use-global-map original))))

(provide 'config-contracts-test)
;;; config-contracts-test.el ends here
