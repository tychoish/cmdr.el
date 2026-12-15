;;; test-cmdr-which-key.el --- Cmdr Which Key integration tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Tests for Cmdr's Which Key lifecycle.
;;; Code:
(require 'ert)
(require 'cmdr-mode)

(ert-deftest cmdr/repeated-enable-preserves-settings ()
  "Repeated activation keeps the original settings for teardown."
  (dlet ((which-key-idle-delay 10.0))
    (let ((cmdr-mode nil)
          (cmdr-mode--active nil)
          (cmdr-which-key-integration nil))
      (unwind-protect
          (progn
            (cmdr-mode 1)
            (cmdr-mode 1)
            (cmdr-mode -1)
            (should (= which-key-idle-delay 10.0)))
        (when cmdr-mode (cmdr-mode -1))))))

(ert-deftest cmdr/failed-enable-restores-settings ()
  "A failed Which-Key activation restores settings and removes hooks."
  (dlet ((which-key-idle-delay 10.0))
    (let ((cmdr-mode nil)
          (cmdr-mode--active nil)
          (cmdr-which-key-integration t)
          (cmdr-which-key-defer nil)
          (which-key-mode nil)
          (which-key-mode-hook nil))
      (cl-letf (((symbol-function 'which-key-mode)
                 (lambda (&rest _) (error "Activation failed"))))
        (should-error (cmdr-mode 1))
        (should-not cmdr-mode)
        (should-not cmdr-mode--active)
        (should-not which-key-mode-hook)
        (should (= which-key-idle-delay 10.0))))))

(ert-deftest cmdr/which-key-setup-runs-once ()
  "Configure Which-Key once whether it was already enabled or not."
  (seq-do
   (lambda (already-enabled)
     (let ((cmdr-mode nil)
           (cmdr-mode--active nil)
           (cmdr-which-key-integration t)
           (cmdr-which-key-defer nil)
           (which-key-mode already-enabled)
           (which-key-mode-hook nil)
           (setup-count 0))
       (cl-letf (((symbol-function 'which-key-setup-side-window-bottom)
                  (lambda () (setq setup-count (1+ setup-count)))))
         (unwind-protect
             (progn
               (cmdr-mode 1)
               (should (= setup-count 1)))
           (cmdr-mode -1)
           (unless already-enabled (which-key-mode -1))))))
   '(nil t)))

(ert-deftest cmdr/which-key-enabled-by-mode ()
  (let ((cmdr-which-key-integration t)
        (cmdr-which-key-defer nil))
    (unwind-protect
        (progn (which-key-mode -1) (cmdr-mode 1) (should which-key-mode))
      (cmdr-mode -1))))
(ert-deftest cmdr/which-key-opt-out ()
  (let ((cmdr-which-key-integration nil))
    (unwind-protect
        (progn (which-key-mode -1) (cmdr-mode 1) (should-not which-key-mode))
      (cmdr-mode -1))))

(ert-deftest cmdr/which-key-defers-until-trigger-and-cancels ()
  "With `cmdr-which-key-defer', enabling waits for trigger and cleans up on disable."
  (let ((cmdr-mode nil)
        (cmdr-mode--active nil)
        (cmdr-which-key-integration t)
        (cmdr-which-key-defer t)
        (which-key-mode nil)
        (pre-command-hook nil)
        (after-make-frame-functions nil)
        (enabled-calls 0))
    (cl-letf (((symbol-function 'daemonp) (lambda () nil))
              ((symbol-function 'which-key-mode)
               (lambda (arg)
                 (setq enabled-calls (1+ enabled-calls)
                       which-key-mode (> arg 0)))))
      (unwind-protect
          (progn
            (cmdr-mode 1)
            (should (= enabled-calls 0))
            (should (memq #'cmdr-mode--enable-which-key-once pre-command-hook))
            (run-hooks 'pre-command-hook)
            (should (= enabled-calls 1))
            (should which-key-mode)
            (should-not (memq #'cmdr-mode--enable-which-key-once pre-command-hook))
            (cmdr-mode -1)
            (setq which-key-mode nil)
            (cmdr-mode 1)
            (cmdr-mode -1)
            (should-not (memq #'cmdr-mode--enable-which-key-once pre-command-hook)))
        (when cmdr-mode (cmdr-mode -1))))))

(ert-deftest cmdr/which-key-defers-until-frame-in-daemon ()
  "In a frameless daemon, `cmdr-mode' defers `which-key-mode' until first frame."
  (let ((cmdr-mode nil)
        (cmdr-mode--active nil)
        (cmdr-which-key-integration t)
        (cmdr-which-key-defer t)
        (which-key-mode nil)
        (after-make-frame-functions nil)
        (enabled-calls 0))
    (cl-letf (((symbol-function 'daemonp) (lambda () t))
              ((symbol-function 'frame-list) (lambda () '(initial-frame)))
              ((symbol-function 'which-key-mode)
               (lambda (arg)
                 (setq enabled-calls (1+ enabled-calls)
                       which-key-mode (> arg 0)))))
      (unwind-protect
          (progn
            (cmdr-mode 1)
            (should (= enabled-calls 0))
            (should (memq #'cmdr-mode--enable-which-key-on-frame
                          after-make-frame-functions))
            (run-hook-with-args 'after-make-frame-functions 'client-frame)
            (should (= enabled-calls 1))
            (should-not (memq #'cmdr-mode--enable-which-key-on-frame
                              after-make-frame-functions)))
        (when cmdr-mode (cmdr-mode -1))))))

(ert-deftest cmdr/mode-managed-settings-lifecycle ()
  "Enabling cmdr-mode applies managed settings and disabling reverts them."
  (dlet ((which-key-idle-delay 10.0))
    (let ((cmdr-mode nil)
          (cmdr-mode--active nil))
      (unwind-protect
          (progn
            (cmdr-mode 1)
            (should (= which-key-idle-delay 0.25))
            (cmdr-mode -1)
            (should (= which-key-idle-delay 10.0)))
        (when cmdr-mode (cmdr-mode -1))))))

(provide 'test-cmdr-which-key)
;;; test-cmdr-which-key.el ends here
