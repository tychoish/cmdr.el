;;; test-cmdr-which-key.el --- Cmdr Which Key integration tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Tests for Cmdr's Which Key lifecycle.
;;; Code:
(require 'ert)
(require 'cmdr-mode)

(ert-deftest cmdr/repeated-enable-preserves-settings ()
  "Repeated activation keeps the original settings for teardown."
  (let ((cmdr-mode nil)
        (cmdr-mode--active nil)
        (cmdr-which-key-integration nil)
        (which-key-idle-delay 10.0))
    (unwind-protect
        (progn
          (cmdr-mode 1)
          (cmdr-mode 1)
          (cmdr-mode -1)
          (should (= which-key-idle-delay 10.0)))
      (when cmdr-mode (cmdr-mode -1)))))

(ert-deftest cmdr/failed-enable-restores-settings ()
  "A failed Which-Key activation restores settings and removes hooks."
  (let ((cmdr-mode nil)
        (cmdr-mode--active nil)
        (cmdr-which-key-integration t)
        (which-key-mode nil)
        (which-key-mode-hook nil)
        (which-key-idle-delay 10.0))
    (cl-letf (((symbol-function 'which-key-mode)
               (lambda (&rest _) (error "Activation failed"))))
      (should-error (cmdr-mode 1))
      (should-not cmdr-mode)
      (should-not cmdr-mode--active)
      (should-not which-key-mode-hook)
      (should (= which-key-idle-delay 10.0)))))

(ert-deftest cmdr/which-key-setup-runs-once ()
  "Configure Which-Key once whether it was already enabled or not."
  (seq-do
   (lambda (already-enabled)
     (let ((cmdr-mode nil)
           (cmdr-mode--active nil)
           (cmdr-which-key-integration t)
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
  (let ((cmdr-which-key-integration t))
    (unwind-protect
        (progn (which-key-mode -1) (cmdr-mode 1) (should which-key-mode))
      (cmdr-mode -1))))
(ert-deftest cmdr/which-key-opt-out ()
  (let ((cmdr-which-key-integration nil))
    (unwind-protect
        (progn (which-key-mode -1) (cmdr-mode 1) (should-not which-key-mode))
      (cmdr-mode -1))))

(ert-deftest cmdr/mode-managed-settings-lifecycle ()
  "Enabling cmdr-mode applies managed settings and disabling reverts them."
  (let ((which-key-idle-delay 10.0)
        (cmdr-mode nil))
    (unwind-protect
        (progn
          (cmdr-mode 1)
          (should (= which-key-idle-delay 0.25))
          (cmdr-mode -1)
          (should (= which-key-idle-delay 10.0)))
      (when cmdr-mode (cmdr-mode -1)))))

(provide 'test-cmdr-which-key)
;;; test-cmdr-which-key.el ends here
