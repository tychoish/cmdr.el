;;; test-cmdr-cycle.el --- Tests for context-scoped buffer cycling -*- lexical-binding: t; -*-

;;; Code:
(let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
       (root (file-name-directory (directory-file-name test-dir))))
  (add-to-list 'load-path root))

(require 'ert)
(require 'cl-lib)
(require 'cmdr-cycle)

(defmacro cmdr-cycle-test--with-state (&rest body)
  "Run BODY with isolated `cmdr-cycle' state."
  (declare (indent 0))
  `(let ((cmdr-cycle-groups nil)
         (cmdr-cycle--buffers nil)
         (cmdr-cycle--group nil)
         (cmdr-cycle-avoid-frame-duplicates t)
         (last-command nil))
     ,@body))

(ert-deftest cmdr-cycle-test/register-and-replace-in-place ()
  "Registering a group with an existing name replaces it in place."
  (cmdr-cycle-test--with-state
    (cmdr-register-cycle-group :name 'first :modes '(fundamental-mode))
    (cmdr-register-cycle-group :name 'second :modes '(text-mode))
    (cmdr-register-cycle-group :name 'first :label "updated" :modes '(prog-mode))
    (should (equal (mapcar #'cmdr-cycle-group-name cmdr-cycle-groups)
                   '(first second)))
    (should (equal (cmdr-cycle-group-label (cmdr-cycle-group-get 'first))
                   "updated"))
    (should (equal (cmdr-cycle-group-modes (cmdr-cycle-group-get 'first))
                   '(prog-mode)))))

(ert-deftest cmdr-cycle-test/register-requires-symbol-name ()
  "Reject non-symbol group names."
  (cmdr-cycle-test--with-state
    (should-error (cmdr-register-cycle-group :name "bad" :modes '(text-mode))
                  :type 'user-error)))

(ert-deftest cmdr-cycle-test/mode-detection-and-snapshot-stability ()
  "Cycle across mode-matched buffers forward and backward with stable snapshot."
  (cmdr-cycle-test--with-state
    (let ((b1 (generate-new-buffer " *cmdr-cyc-1*"))
          (b2 (generate-new-buffer " *cmdr-cyc-2*"))
          (b3 (generate-new-buffer " *cmdr-cyc-3*"))
          (other (generate-new-buffer " *cmdr-cyc-other*"))
          (current nil)
          (changed nil))
      (unwind-protect
          (progn
            (dolist (b (list b1 b2 b3))
              (with-current-buffer b (setq major-mode 'text-mode)))
            (with-current-buffer other (setq major-mode 'prog-mode))
            (cmdr-register-cycle-group
             :name 'text
             :modes '(text-mode)
             :buffers (lambda ()
                        (if changed (list b2 b1) (list b1 b2 b3)))
             :current (lambda () current)
             :display (lambda (buf) (setq current buf)))
            (with-current-buffer b1
              (setq current b1)
              (cmdr-cycle-next-buffer)
              (should (eq current b2))
              (setq changed t)
              (setq last-command 'cmdr-cycle-next-buffer)
              (cmdr-cycle-next-buffer)
              (should (eq current b3))
              (cmdr-cycle-next-buffer)
              (should (eq current b1))
              (setq last-command 'cmdr-cycle-previous-buffer)
              (cmdr-cycle-previous-buffer)
              (should (eq current b3))
              (kill-buffer b2)
              (cmdr-cycle-previous-buffer)
              (should (eq current b1))
              (setq last-command 'other-command)
              (setq current nil)
              (cmdr-cycle-next-buffer)
              (should (eq current b1))))
        (dolist (b (list b1 b2 b3 other))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest cmdr-cycle-test/default-buffer-list-filters-by-derived-mode ()
  "Default collector picks live buffers matching any derived mode in group."
  (cmdr-cycle-test--with-state
    (define-derived-mode cmdr-cycle-test-parent-mode fundamental-mode "Parent")
    (define-derived-mode cmdr-cycle-test-child-mode cmdr-cycle-test-parent-mode "Child")
    (let ((p (generate-new-buffer " *cmdr-cyc-p*"))
          (c (generate-new-buffer " *cmdr-cyc-c*"))
          (x (generate-new-buffer " *cmdr-cyc-x*"))
          (switched nil))
      (unwind-protect
          (progn
            (with-current-buffer p (cmdr-cycle-test-parent-mode))
            (with-current-buffer c (cmdr-cycle-test-child-mode))
            (cmdr-register-cycle-group
             :name 'hierarchy
             :modes '(cmdr-cycle-test-parent-mode)
             :display (lambda (buf) (push buf switched) (set-buffer buf)))
            (cl-letf (((symbol-function 'buffer-list) (lambda () (list p c x)))
                      ((symbol-function 'window-list) (lambda (&rest _) (list (selected-window)))))
              (with-current-buffer p
                (cmdr-cycle-next-buffer)
                (should (eq (car switched) c))
                (setq last-command 'cmdr-cycle-next-buffer)
                (cmdr-cycle-next-buffer)
                (should (eq (car switched) p)))))
        (dolist (b (list p c x))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest cmdr-cycle-test/avoids-frame-duplicates-and-errors-when-exhausted ()
  "Cycling skips buffers shown in other windows unless disabled."
  (cmdr-cycle-test--with-state
    (let ((b1 (generate-new-buffer " *cmdr-dup-1*"))
          (b2 (generate-new-buffer " *cmdr-dup-2*"))
          (b3 (generate-new-buffer " *cmdr-dup-3*"))
          (w1 (selected-window))
          (w2 (cons 'mock-win 'other))
          (current nil))
      (unwind-protect
          (progn
            (dolist (b (list b1 b2 b3))
              (with-current-buffer b (setq major-mode 'text-mode)))
            (cmdr-register-cycle-group
             :name 'text
             :modes '(text-mode)
             :buffers (lambda () (list b1 b2 b3))
             :current (lambda () current)
             :display (lambda (buf) (setq current buf)))
            (cl-letf (((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                      ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) b2 b1))))
              (with-current-buffer b1
                (setq current b1)
                (cmdr-cycle-next-buffer)
                (should (eq current b3))
                (let ((cmdr-cycle-avoid-frame-duplicates nil)
                      (last-command nil))
                  (setq current b1)
                  (cmdr-cycle-next-buffer)
                  (should (eq current b2)))))
            (let ((cmdr-cycle-groups nil)
                  (cmdr-cycle--buffers nil)
                  (cmdr-cycle--group nil)
                  (last-command nil))
              (cmdr-register-cycle-group
               :name 'two
               :modes '(text-mode)
               :buffers (lambda () (list b1 b2))
               :current (lambda () current)
               :display (lambda (buf) (setq current buf)))
              (cl-letf (((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                        ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) b2 b1))))
                (with-current-buffer b1
                  (setq current b1)
                  (should-error (cmdr-cycle-next-buffer) :type 'user-error)))))
        (dolist (b (list b1 b2 b3))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest cmdr-cycle-test/errors-for-unregistered-mode-and-empty-group ()
  "Signal user-error when current mode has no group or group has no live buffers."
  (cmdr-cycle-test--with-state
    (with-temp-buffer
      (should-error (cmdr-cycle-next-buffer) :type 'user-error))
    (cmdr-register-cycle-group :name 'empty :modes '(text-mode) :buffers (lambda () nil))
    (with-temp-buffer
      (setq major-mode 'text-mode)
      (should-error (cmdr-cycle-next-buffer) :type 'user-error))))

(provide 'test-cmdr-cycle)
;;; test-cmdr-cycle.el ends here
