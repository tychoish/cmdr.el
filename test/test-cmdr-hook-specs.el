;;; test-cmdr-hook-specs.el --- Tests for hook-only specs -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'cmdr-ecosystem)
(require 'cmdr-integrations)
(require 'cmdr-defaults)
(require 'cmdr-mode)

(defvar server-after-make-frame-hook)

(ert-deftest cmdr-hook-specs-test/registered-hooks ()
  (should (eq 'overmark-global-mode
              (alist-get 'prog-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'overmark)))))
  (should (eq 'treesit-auto-mode
              (alist-get 'prog-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'treesit-auto)))))
  (should (eq 'cmdr-latex-setup
              (alist-get 'LaTeX-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'latex)))))
  (should (eq 'cmdr-erc-require-tracking
              (alist-get 'erc-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'erc-tracking)))))
  (should (memq 'cmdr-magit-enable-diff-edit-hunk
                (ensure-list (alist-get 'magit-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'magit))))))
  (should (memq 'cmdr-agent-shell-mcpkit-setup
                (cmdr-spec-activate-hook (cmdr-spec-get 'agent-shell))))
  (should (memq 'cmdr-gptel-mcpkit-setup
                (cmdr-spec-activate-hook (cmdr-spec-get 'gptel)))))

(ert-deftest cmdr-hook-specs-test/discover-refresh-hooks ()
  (should (eq 'cmdr-spec-discover-soon
              (alist-get 'arch-elpa-after-package-install-hook
                         (cmdr-spec-hooks (cmdr-spec-get 'arch)))))
  (should (eq 'cmdr-spec-discover-soon
              (alist-get 'sprite-state-reload-hook
                         (cmdr-spec-hooks (cmdr-spec-get 'sprite))))))

(ert-deftest cmdr-hook-specs-test/discover-soon-coalesces ()
  (let ((cmdr-spec--discover-timer nil)
        (calls 0))
    (cl-letf (((symbol-function 'cmdr-spec-discover) (lambda () (cl-incf calls))))
      (unwind-protect
          (progn
            (cmdr-spec-discover-soon)
            (let ((first cmdr-spec--discover-timer))
              (cmdr-spec-discover-soon)
              (should-not (memq first timer-idle-list)))
            (should (= 1 (length (seq-filter (lambda (tm) (eq tm cmdr-spec--discover-timer))
                                             timer-idle-list))))
            (cmdr-spec--discover-from-timer)
            (should (= calls 1))
            (should-not cmdr-spec--discover-timer))
        (when (timerp cmdr-spec--discover-timer)
          (cancel-timer cmdr-spec--discover-timer))))))

(ert-deftest cmdr-hook-specs-test/ssh-agent-failure-is-cached ()
  (let ((cmdr--ssh-agent-failed-at nil)
        (probes 0))
    (cl-letf (((symbol-function 'set-up-ssh-agent) (lambda () (cl-incf probes) nil)))
      (cmdr-ensure-ssh-agent)
      (cmdr-ensure-ssh-agent)
      (should (= probes 1))
      (setq cmdr--ssh-agent-failed-at
            (time-subtract (current-time) (seconds-to-time 1000)))
      (cmdr-ensure-ssh-agent)
      (should (= probes 2)))))

(ert-deftest cmdr-hook-specs-test/winner-mode-self-removes ()
  (let ((window-setup-hook '(cmdr-enable-winner-mode))
        (server-after-make-frame-hook '(cmdr-enable-winner-mode))
        called)
    (cl-letf (((symbol-function 'winner-mode) (lambda (arg) (setq called arg))))
      (cmdr-enable-winner-mode))
    (should (equal called 1))
    (should-not window-setup-hook)
    (should-not server-after-make-frame-hook)))

(ert-deftest cmdr-hook-specs-test/nerd-icons-completion-self-removes ()
  (let ((minibuffer-setup-hook '(cmdr-nerd-icons-completion-setup))
        called)
    (cl-letf (((symbol-function 'nerd-icons-completion-mode) (lambda (arg) (setq called arg))))
      (cmdr-nerd-icons-completion-setup))
    (should (equal called 1))
    (should-not minibuffer-setup-hook)))

(ert-deftest cmdr-hook-specs-test/magit-diff-edit-hunk-enabled ()
  (put 'magit-diff-edit-hunk-commit 'disabled t)
  (cmdr-magit-enable-diff-edit-hunk)
  (should-not (get 'magit-diff-edit-hunk-commit 'disabled)))

(provide 'test-cmdr-hook-specs)
;;; test-cmdr-hook-specs.el ends here
