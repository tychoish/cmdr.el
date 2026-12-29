;;; test-cmdr-ecosystem.el --- Tests for the ecosystem specs -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'cmdr-keys)
(require 'cmdr-ecosystem)

(ert-deftest cmdr-ecosystem-test/load-does-not-install ()
  (let ((cmdr-mode-map (make-sparse-keymap)))
    (load "cmdr-ecosystem" nil t)
    (should (equal cmdr-mode-map (make-sparse-keymap)))))

(ert-deftest cmdr-ecosystem-test/install-is-idempotent ()
  (let ((cmdr-mode-map (make-sparse-keymap))
        (names '(alert dired-icons sqlite-extras clipboard magit smerge docker shell eat anzu dape projectile popper ediff mail diff-review)))
    (seq-do #'cmdr-spec-install names)
    (let ((snapshot (copy-keymap cmdr-mode-map)))
      (seq-do #'cmdr-spec-install names)
      (should (equal snapshot cmdr-mode-map)))
    (should (commandp (keymap-lookup cmdr-mode-map "C-c C-d")))
    (should (commandp (keymap-lookup cmdr-mode-map "C-c p")))
    (should (eq (keymap-lookup cmdr-mode-map "C-x x c") #'execute-extended-clipboard-command))
    (should (eq (keymap-lookup cmdr-mode-map "C-x g s") #'magit-status))
    (should (eq (keymap-lookup cmdr-mode-map "C-x g v") #'magit-dash-review-select))
    (should (eq (keymap-lookup cmdr-mode-map "C-x d c") #'docker-containers))
    (should (eq (keymap-lookup cmdr-mode-map "C-c s e e") #'eat))
    (should (eq (keymap-lookup cmdr-mode-map "C-c q r") #'anzu-query-replace))
    (should (eq (keymap-lookup cmdr-mode-map "C-c '") #'popper-toggle))
    (should (eq (keymap-lookup cmdr-mode-map "C-c C-'") #'popper-toggle))
    (should (eq (keymap-lookup cmdr-mode-map "C-c \\") #'popper-cycle))
    (should (eq (keymap-lookup cmdr-mode-map "C-c /") #'switch-to-popup-buffer))
    (should (eq (keymap-lookup cmdr-mode-map "C-c M-'") #'popper-kill-latest-popup))
    (should (eq (keymap-lookup cmdr-mode-map "C-c C-M-'") #'popper-toggle-type))
    (should (commandp (keymap-lookup cmdr-mode-map "C-c m")))
    (should (eq (keymap-lookup cmdr-mode-map "C-c o c m") #'mailx-capture-task))
    (should (eq popper-display-control nil))
    (should (member 'help-mode popper-reference-buffers))
    (should (member 'Info-mode popper-reference-buffers))
    (should (member 'Custom-mode popper-reference-buffers))
    (should (member 'magit-diff-mode popper-reference-buffers))
    (should (member 'magit-revision-mode popper-reference-buffers))
    (should (member 'arch-install-mode popper-reference-buffers))
    (should (member 'hitl-plan-mode popper-reference-buffers))
    (should (member 'agent-shell-queue-item-view-mode popper-reference-buffers))
    (should (member 'stax-dashboard-mode popper-reference-buffers))
    (should (member 'compilation-mode popper-reference-buffers))
    (should (member 'messages-buffer-mode popper-reference-buffers))
    (should (member 'grep-mode popper-reference-buffers))
    (should (member 'occur-mode popper-reference-buffers))
    (should (eq magit-display-buffer-function
                'magit-display-buffer-same-window-except-diff-v1))
    (should (equal diff-review-command-prefix "C-c ,"))
    (should (eq ediff-window-setup-function 'ediff-setup-windows-plain))
    (should (eq ediff-split-window-function 'split-window-horizontally))))

(defvar magit-mode-map nil)

(ert-deftest cmdr-ecosystem-test/magit-keymap-bindings ()
  (let ((magit-mode-map (make-sparse-keymap))
        (features features))
    (setq magit-command-mode-map nil)
    (cmdr-spec-install 'magit)
    (should magit-command-mode-map)
    (should (eq (keymap-lookup magit-mode-map "/") magit-command-mode-map))
    (should (eq (keymap-lookup magit-command-mode-map "x") 'execute-extended-magit-command))
    (should (eq (keymap-lookup magit-command-mode-map "m") 'execute-extended-smerge-command))))

(ert-deftest cmdr-ecosystem-test/cmdr-git-link-enables-clipboard ()
  "Invoking `cmdr-git-link' forces `select-enable-clipboard' to t."
  (let ((select-enable-clipboard nil)
        captured)
    (should (fboundp 'cmdr-git-link))
    (cl-letf (((symbol-function 'call-interactively)
               (lambda (fn &rest _)
                 (when (eq fn #'git-link)
                   (setq captured select-enable-clipboard)))))
      (cmdr-git-link)
      (should (eq captured t))
      (should (eq select-enable-clipboard nil)))))

(defvar mu4e-main-mode-hook nil)
(defvar mu4e-headers-mode-hook nil)
(defvar mu4e-view-mode-hook nil)
(defvar mu4e-compose-mode-hook nil)

(ert-deftest cmdr-ecosystem-test/mail-spec-activates-owning-package ()
  "The mail spec defers to Mailx's keymaps and enables its global mode."
  (let ((spec (cmdr-spec-get 'mail)))
    (should spec)
    (should (equal (cmdr-spec-feature spec) 'mailx))
    (should (equal (cmdr-spec-deferred-keymaps spec)
                   '(("C-c m" mailx mailx-command-map "mailx"))))
    (should (equal (cmdr-spec-activate-hook spec) '(cmdr-mail-setup)))
    (let ((update-cmd (seq-find (lambda (c)
                                  (equal (cmdr-spec-command-transient-key c) "mu"))
                                (cmdr-spec-commands spec))))
      (should update-cmd)
      (should (eq (cmdr-spec-command-command update-cmd) 'mu4e-update-mail-and-index))
      (should (fboundp 'mu4e-update-mail-and-index)))))

(ert-deftest cmdr-ecosystem-test/mail-registers-home-frame-hooks ()
  "The mail spec registers and cleans up home-frame hooks on mu4e buffers."
  (let ((spec (cmdr-spec-get 'mail))
        (mu4e-main-mode-hook nil)
        (mu4e-headers-mode-hook nil)
        (mu4e-view-mode-hook nil)
        (mu4e-compose-mode-hook nil)
        (cmdr-mode-map (make-sparse-keymap)))
    (should (equal (cmdr-spec-hooks spec)
                   '((mu4e-main-mode-hook . cmdr-frame-record-home-frame)
                     (mu4e-headers-mode-hook . cmdr-frame-record-home-frame)
                     (mu4e-view-mode-hook . cmdr-frame-record-home-frame)
                     (mu4e-compose-mode-hook . cmdr-frame-record-home-frame))))
    (cmdr-spec-install 'mail)
    (dolist (hook '(mu4e-main-mode-hook
                    mu4e-headers-mode-hook
                    mu4e-view-mode-hook
                    mu4e-compose-mode-hook))
      (should (memq #'cmdr-frame-record-home-frame (symbol-value hook))))
    (cmdr-spec-remove-hooks 'mail)
    (dolist (hook '(mu4e-main-mode-hook
                    mu4e-headers-mode-hook
                    mu4e-view-mode-hook
                    mu4e-compose-mode-hook))
      (should-not (memq #'cmdr-frame-record-home-frame (symbol-value hook))))))

(defvar diff-review-file-command-map nil)
(defvar diff-review-mode-map nil)
(defvar diff-review-file-mode-map nil)
(defvar diff-review-command-prefix)
(defvar sprite-mode-map-prefix)
(defvar magit-display-buffer-function)

(ert-deftest cmdr-ecosystem-test/diff-review-keymap-bindings ()
  (let ((cmdr-mode-map (make-sparse-keymap))
        (diff-review-file-command-map (make-sparse-keymap))
        (diff-review-mode-map (make-sparse-keymap))
        (diff-review-file-mode-map (make-sparse-keymap))
        (diff-review-command-prefix "C-c _")
        (orig-custom-set (get 'diff-review-command-prefix 'custom-set))
        (features features))
    (put 'diff-review-command-prefix 'custom-set
         (lambda (symbol value)
           (set-default symbol value)
           (setcdr diff-review-file-mode-map nil)
           (when value
             (keymap-set diff-review-file-mode-map value diff-review-file-command-map))))
    (unwind-protect
        (progn
          (provide 'diff-review)
          (cmdr-spec-install 'diff-review)
          (should (equal diff-review-command-prefix "C-c ,"))
          (should (eq (keymap-lookup diff-review-file-mode-map "C-c , e")
                      #'magit-dash-review-send-to-agent))
          (should (eq (keymap-lookup diff-review-file-command-map "e") #'magit-dash-review-send-to-agent))
          (should (eq (keymap-lookup diff-review-file-command-map "h") #'magit-dash-review-stage-hitl))
          (should (eq (keymap-lookup diff-review-file-command-map "k") #'magit-dash-review-critique-hunk))
          (should (eq (keymap-lookup diff-review-file-command-map "w") #'magit-dash-review-draft-test))
          (should (eq (keymap-lookup diff-review-file-command-map "a") #'magit-dash-review-promote-draft))
          (should (eq (keymap-lookup diff-review-file-command-map "s") #'magit-dash-review-submit))
          (should (eq (keymap-lookup diff-review-file-command-map "y") #'magit-dash-review-sync))
          (should (eq (keymap-lookup diff-review-file-command-map "m") #'execute-extended-diff-review-command))
          (should (eq (keymap-lookup diff-review-file-mode-map "C-c , m")
                      #'execute-extended-diff-review-command))
          (should (eq (keymap-lookup diff-review-mode-map "e") #'magit-dash-review-send-to-agent))
          (should (eq (keymap-lookup diff-review-mode-map "h") #'magit-dash-review-stage-hitl))
          (should (eq (keymap-lookup diff-review-mode-map "s") #'magit-dash-review-submit))
          (should (eq (keymap-lookup diff-review-mode-map "y") #'magit-dash-review-sync))
          (should (eq (keymap-lookup diff-review-mode-map "b") #'magit-dash-review-open-backend))
          (should (eq (keymap-lookup diff-review-mode-map "m") #'execute-extended-diff-review-command))
          (should (commandp #'execute-extended-diff-review-command))
          (should (read-extended-command-for-diff-review-prefix-p 'diff-review-next-file nil))
          (should-not (read-extended-command-for-diff-review-prefix-p 'magit-status nil)))
      (put 'diff-review-command-prefix 'custom-set orig-custom-set)
      (when (bound-and-true-p diff-review-magit-mode)
        (diff-review-magit-mode -1)))))

(ert-deftest cmdr-ecosystem-test/sprite-spec-manages-prefix ()
  "The sprite spec sets `sprite-mode-map-prefix' on installation."
  (require 'cmdr-integrations)
  (let ((spec (cmdr-spec-get 'sprite))
        (sprite-mode-map-prefix nil))
    (should spec)
    (cmdr-spec--apply-settings (cmdr-spec-settings spec))
    (should (equal sprite-mode-map-prefix '("C-c t z" . cmdr-mode-map)))))

(ert-deftest cmdr-ecosystem-test/grepx-spec-registered ()
  "The grepx spec is registered with deferred keymap and activate hook."
  (let ((spec (cmdr-spec-get 'grepx)))
    (should spec)
    (should (equal (cmdr-spec-feature spec) 'grepx))
    (should (equal (cmdr-spec-activate-hook spec) '(grepx-mode)))
    (should (equal (cmdr-spec-deferred-keymaps spec)
                   '(("C-c g" grepx grepx-command-map "grepx"))))))

(ert-deftest cmdr-ecosystem-test/telega-spec-registered ()
  "The telega spec is registered with deferred keymaps and telegax activate hook."
  (let ((spec (cmdr-spec-get 'telega)))
    (should spec)
    (should (equal (cmdr-spec-feature spec) 'telegax))
    (should (equal (cmdr-spec-activate-hook spec) '(telegax-mode)))
    (should (equal (cmdr-spec-deferred-keymaps spec)
                   '(("C-c v" telegax telega-prefix-map "telega")
                     ("C-c n" telegax telega-prefix-map "telega"))))))

(ert-deftest cmdr-ecosystem-test/builder-spec-registered ()
  "The builder spec is registered with compile binding, hooks, and activate hook."
  (let ((spec (cmdr-spec-get 'builder)))
    (should spec)
    (should (equal (cmdr-spec-feature spec) 'builder-mode))
    (should (equal (cmdr-spec-activate-hook spec) '(builder-mode)))
    (should (equal (cmdr-spec-hooks spec)
                   '((compilation-mode-hook . cmdr-builder-setup)
                     (go-ts-mode-hook . cmdr-builder-setup)
                     (emacs-lisp-mode-hook . cmdr-builder-setup))))
    (should (equal (cmdr-spec-bindings spec)
                   '(("C-c t c" . builder-compile))))))

(defvar afp-fill-comments-only-mode-list)

(ert-deftest cmdr-ecosystem-test/aggressive-fill-spec-settings ()
  "The aggressive-fill spec limits aggressive filling to comments in prog modes."
  (let ((spec (cmdr-spec-get 'aggressive-fill))
        (afp-fill-comments-only-mode-list '(emacs-lisp-mode sh-mode)))
    (should spec)
    (should (eq (cmdr-spec-probe spec) 'aggressive-fill-paragraph-mode))
    (cmdr-spec--apply-settings (cmdr-spec-settings spec))
    (should (equal afp-fill-comments-only-mode-list '(prog-mode)))))

(defvar orgx-color-function)
(defvar cmdr-command-table)
(declare-function cmdr-command-command "cmdr")
(declare-function cmdr-command-transient-key "cmdr")
(declare-function cmdr-spec-flush-commands "cmdr-spec")

(ert-deftest cmdr-ecosystem-test/org-spec-settings ()
  "The org spec wires `orgx-color-function' to `cmdr-theme-get-color'."
  (let ((spec (cmdr-spec-get 'org))
        (orgx-color-function nil))
    (should spec)
    (should (equal (cmdr-spec-settings spec)
                   '((orgx-color-function . cmdr-theme-get-color))))
    (cmdr-spec--apply-settings (cmdr-spec-settings spec))
    (should (eq orgx-color-function #'cmdr-theme-get-color))))

(ert-deftest cmdr-ecosystem-test/org-plan-dispatch-commands ()
  "The org spec registers autoloaded `orgx-plan-dispatch-*' commands."
  (require 'cmdr)
  (require 'cmdr-integrations)
  (should-not (featurep 'orgx-plan-dispatch))
  (let ((spec (cmdr-spec-get 'org))
        (cmdr-mode-map (make-sparse-keymap))
        (cmdr-command-table nil)
        (cmdr-spec--pending nil)
        (cmdr-spec--installed (make-hash-table :test #'eq))
        (cmdr-spec--owned-hooks nil))
    (unwind-protect
        (progn
          (should (equal (seq-map #'cmdr-spec-command-command
                                  (cmdr-spec-commands spec))
                         '(orgx-capture org-agenda orgx-find-heading
                           orgx-plan-dispatch-heading
                           orgx-plan-dispatch-agenda
                           orgx-plan-dispatch-sweep)))
          (should (equal (seq-map #'cmdr-spec-command-transient-key
                                  (cmdr-spec-commands spec))
                         '("oc" "oa" "oh" "od" "op" "os")))
          (should (commandp #'orgx-plan-dispatch-heading))
          (should (commandp #'orgx-plan-dispatch-agenda))
          (should (commandp #'orgx-plan-dispatch-sweep))
          (cmdr-spec-install 'org)
          (cmdr-spec-flush-commands)
          (let ((entries (cdr (assq 'org-mode cmdr-command-table))))
            (should (equal (seq-map #'cmdr-command-command entries)
                           '(orgx-capture org-agenda orgx-find-heading
                             orgx-plan-dispatch-heading
                             orgx-plan-dispatch-agenda
                             orgx-plan-dispatch-sweep)))
            (should (equal (seq-map #'cmdr-command-transient-key entries)
                           '("oc" "oa" "oh" "od" "op" "os")))))
      (cmdr-spec-remove-hooks 'org))))

(ert-deftest cmdr-ecosystem-test/stax-plan-spec-registered ()
  "The stax-plan spec probes `stax-add-current' and registers autoloaded commands."
  (require 'cmdr)
  (require 'cmdr-integrations)
  (should-not (featurep 'stax-plan))
  (let ((spec (cmdr-spec-get 'stax-plan))
        (cmdr-mode-map (make-sparse-keymap))
        (cmdr-command-table nil)
        (cmdr-spec--pending nil)
        (cmdr-spec--installed (make-hash-table :test #'eq))
        (cmdr-spec--owned-hooks nil))
    (unwind-protect
        (progn
          (should spec)
          (should (eq (cmdr-spec-probe spec) 'stax-add-current))
          (should (eq (cmdr-spec-feature spec) 'stax-plan))
          (should (equal (seq-map #'cmdr-spec-command-command
                                  (cmdr-spec-commands spec))
                         '(stax-plan-start stax-plan-submit-review
                           stax-plan-revise stax-plan-signoff)))
          (should (equal (seq-map #'cmdr-spec-command-transient-key
                                  (cmdr-spec-commands spec))
                         '("xs" "xv" "xr" "xo")))
          (should (commandp #'stax-plan-start))
          (should (commandp #'stax-plan-submit-review))
          (should (commandp #'stax-plan-revise))
          (should (commandp #'stax-plan-signoff))
          (cmdr-spec-install 'stax)
          (cmdr-spec-install 'stax-plan)
          (cmdr-spec-flush-commands)
          (let ((entries (cdr (assq 'stax cmdr-command-table))))
            (should (equal (seq-map #'cmdr-command-command entries)
                           '(stax-add-current stax-pick stax-pick-anywhere
                             stax-dashboard stax-dispatch
                             stax-plan-start stax-plan-submit-review
                             stax-plan-revise stax-plan-signoff)))
            (should (equal (seq-map #'cmdr-command-transient-key entries)
                           '("xa" "xp" "xf" "xd" "xx" "xs" "xv" "xr" "xo")))))
      (cmdr-spec-remove-hooks))))

(ert-deftest cmdr-ecosystem-test/all-spec-commands-flush-without-collision ()
  "Installing and flushing every spec registers all commands without conflict."
  (require 'cmdr)
  (require 'cmdr-integrations)
  (let ((cmdr-mode-map (make-sparse-keymap))
        (cmdr-command-table nil)
        (cmdr-spec--pending nil)
        (cmdr-spec--installed (make-hash-table :test #'eq))
        (cmdr-spec--owned-hooks nil)
        (cmdr-spec-skipped nil))
    (unwind-protect
        (progn
          (seq-do #'cmdr-spec-install (seq-map #'cmdr-spec-name cmdr-spec-table))
          (cmdr-spec-flush-commands)
          (should-not cmdr-spec-skipped)
          (should (assq 'org-mode cmdr-command-table))
          (should (assq 'stax cmdr-command-table)))
      (cmdr-spec-remove-hooks))))

(ert-deftest cmdr-ecosystem-test/arch-list-binding ()
  "The `arch-list' integration spec binds C-c t a to `arch-list'."
  (require 'cmdr)
  (require 'cmdr-integrations)
  (let ((cmdr-mode-map (make-sparse-keymap))
        (cmdr-spec--pending nil)
        (cmdr-spec--installed (make-hash-table :test #'eq))
        (cmdr-spec--owned-hooks nil)
        (cmdr-spec-skipped nil))
    (unwind-protect
        (progn
          (cmdr-spec-install 'arch-list)
          (should (eq (keymap-lookup cmdr-mode-map "C-c t a") #'arch-list)))
      (cmdr-spec-remove-hooks))))

(provide 'test-cmdr-ecosystem)
;;; test-cmdr-ecosystem.el ends here
