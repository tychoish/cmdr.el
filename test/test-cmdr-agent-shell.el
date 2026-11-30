;;; test-cmdr-agent-shell.el --- Agent-shell cycling tests -*- lexical-binding: t; -*-

;;; Code:

(let* ((test-directory (file-name-directory (or load-file-name buffer-file-name)))
       (root (file-name-directory (directory-file-name test-directory))))
  (add-to-list 'load-path root))

(require 'ert)
(require 'cl-lib)
(require 'cmdr-integrations)

(defvar agent-shell-mode-map)
(defvar agent-shell-viewport-view-mode-map)
(defvar agent-shell-viewport-edit-mode-map)
(defvar agent-shell-prefer-viewport-interaction nil)

(defmacro cmdr-agent-shell-test--with-state (&rest body)
  "Run BODY with isolated cycling state and the agent-shell group."
  (declare (indent 0))
  `(let ((cmdr-cycle-groups nil)
         (cmdr-cycle--buffers nil)
         (cmdr-cycle--group nil))
     (cmdr-spec--install-cycle-group
      (car (cmdr-spec-cycle-groups (cmdr-spec-get 'agent-shell))))
     ,@body))

(ert-deftest cmdr-agent-shell-test/cycle-idle-order-and-stable-snapshot ()
  (cmdr-agent-shell-test--with-state
    "Cycle from oldest activity, keeping order as activity changes."
    (let ((old (generate-new-buffer " *asq-old*"))
          (recent (generate-new-buffer " *asq-recent*"))
          (unknown (generate-new-buffer " *asq-unknown*"))
          (cmdr-cycle--buffers nil)
          (last-command nil)
          (changed nil)
          current)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (if changed (list old recent) (list recent unknown old))))
                    ((symbol-function 'agent-shell-last-activity-time)
                     (lambda (&rest args)
                       (let ((buf (plist-get args :shell-buffer)))
                         (cond ((eq buf old) (seconds-to-time (if changed 30 10)))
                               ((eq buf recent) (seconds-to-time (if changed 5 20)))))))
                    ((symbol-function 'cmdr--agent-shell-current-buffer) (lambda () current))
                    ((symbol-function 'cmdr--agent-shell-display-buffer) (lambda (buf) (setq current buf))))
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current old))
            (setq changed t)
            (setq last-command 'cmdr-cycle-next-buffer)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current recent))
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current unknown))
            (setq last-command 'cmdr-cycle-previous-buffer)
            (cmdr-cycle-previous-buffer 'agent-shell)
            (should (eq current recent))
            (kill-buffer old)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current unknown))
            (setq last-command 'other-command)
            (setq current nil)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current recent)))
        (seq-do (lambda (buf) (when (buffer-live-p buf) (kill-buffer buf)))
                (list old recent unknown)))))
  )

(ert-deftest cmdr-agent-shell-test/cycle-empty-errors ()
  (cmdr-agent-shell-test--with-state
    "Cycling with no live sessions reports a user error."
    (let ((last-command nil))
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () nil)))
        (should-error (cmdr-cycle-next-buffer nil 'agent-shell) :type 'user-error))))
  )

(ert-deftest cmdr-agent-shell-test/cycle-avoids-buffers-in-other-windows ()
  (cmdr-agent-shell-test--with-state
    "Cycling skips buffers already displayed in other windows on the frame."
    (let ((b1 (generate-new-buffer " *asq-b1*"))
          (b2 (generate-new-buffer " *asq-b2*"))
          (b3 (generate-new-buffer " *asq-b3*"))
          (w1 (selected-window))
          (w2 (cons 'mock-window 'other))
          (cmdr-cycle--buffers nil)
          (cmdr-cycle-avoid-frame-duplicates t)
          (last-command nil)
          current)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list b1 b2 b3)))
                    ((symbol-function 'agent-shell-last-activity-time) (lambda (&rest _) nil))
                    ((symbol-function 'cmdr--agent-shell-current-buffer) (lambda () current))
                    ((symbol-function 'cmdr--agent-shell-display-buffer) (lambda (buf) (setq current buf)))
                    ((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                    ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) b2 b1))))
            (setq current b1)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current b3))
            (setq last-command 'cmdr-cycle-next-buffer)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current b1)))
        (seq-do (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
                (list b1 b2 b3)))))
  )

(ert-deftest cmdr-agent-shell-test/cycle-allows-duplicates-when-disabled ()
  (cmdr-agent-shell-test--with-state
    "Cycling visits buffers in other windows when avoid-frame-duplicates is nil."
    (let ((b1 (generate-new-buffer " *asq-b1*"))
          (b2 (generate-new-buffer " *asq-b2*"))
          (w1 (selected-window))
          (w2 (cons 'mock-window 'other))
          (cmdr-cycle--buffers nil)
          (cmdr-cycle-avoid-frame-duplicates nil)
          (last-command nil)
          current)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list b1 b2)))
                    ((symbol-function 'agent-shell-last-activity-time) (lambda (&rest _) nil))
                    ((symbol-function 'cmdr--agent-shell-current-buffer) (lambda () current))
                    ((symbol-function 'cmdr--agent-shell-display-buffer) (lambda (buf) (setq current buf)))
                    ((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                    ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) b2 b1))))
            (setq current b1)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current b2)))
        (seq-do (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
                (list b1 b2)))))
  )

(ert-deftest cmdr-agent-shell-test/cycle-errors-when-all-other-buffers-displayed ()
  (cmdr-agent-shell-test--with-state
    "Cycling reports user-error when all other buffers are displayed elsewhere."
    (let ((b1 (generate-new-buffer " *asq-b1*"))
          (b2 (generate-new-buffer " *asq-b2*"))
          (w1 (selected-window))
          (w2 (cons 'mock-window 'other))
          (cmdr-cycle--buffers nil)
          (cmdr-cycle-avoid-frame-duplicates t)
          (last-command nil)
          current)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list b1 b2)))
                    ((symbol-function 'agent-shell-last-activity-time) (lambda (&rest _) nil))
                    ((symbol-function 'cmdr--agent-shell-current-buffer) (lambda () current))
                    ((symbol-function 'cmdr--agent-shell-display-buffer) (lambda (buf) (setq current buf)))
                    ((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                    ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) b2 b1))))
            (setq current b1)
            (should-error (cmdr-cycle-next-buffer nil 'agent-shell) :type 'user-error))
        (seq-do (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
                (list b1 b2)))))
  )

(ert-deftest cmdr-agent-shell-test/cycle-avoids-viewport-in-other-window ()
  (cmdr-agent-shell-test--with-state
    "Cycling skips a shell whose viewport buffer is displayed in another window."
    (let ((b1 (generate-new-buffer " *asq-b1*"))
          (b2 (generate-new-buffer " *asq-b2*"))
          (b3 (generate-new-buffer " *asq-b3*"))
          (vp2 (generate-new-buffer " *asq-vp2*"))
          (w1 (selected-window))
          (w2 (cons 'mock-window 'other))
          (cmdr-cycle--buffers nil)
          (cmdr-cycle-avoid-frame-duplicates t)
          (last-command nil)
          current)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list b1 b2 b3)))
                    ((symbol-function 'agent-shell-last-activity-time) (lambda (&rest _) nil))
                    ((symbol-function 'cmdr--agent-shell-current-buffer) (lambda () current))
                    ((symbol-function 'cmdr--agent-shell-display-buffer) (lambda (buf) (setq current buf)))
                    ((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest args)
                       (when (eq (plist-get args :shell-buffer) b2) vp2)))
                    ((symbol-function 'window-list) (lambda (&rest _) (list w1 w2)))
                    ((symbol-function 'window-buffer) (lambda (win) (if (eq win w2) vp2 b1))))
            (setq current b1)
            (cmdr-cycle-next-buffer nil 'agent-shell)
            (should (eq current b3)))
        (seq-do (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
                (list b1 b2 b3 vp2))))))

(ert-deftest cmdr-agent-shell-test/current-shell-and-viewport ()
  "Resolve the canonical shell from both shell and viewport buffers."
  (let ((shell (generate-new-buffer " *cmdr-shell*")))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode)
            (should (eq (cmdr--agent-shell-current-buffer) shell)))
          (with-temp-buffer
            (setq major-mode 'agent-shell-viewport-view-mode)
            (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
                       (lambda () shell)))
              (should (eq (cmdr--agent-shell-current-buffer) shell)))))
      (kill-buffer shell))))

(ert-deftest cmdr-agent-shell-test/display-respects-viewport-preference ()
  "Display the existing viewport when preferred, otherwise display the shell."
  (let ((agent-shell-prefer-viewport-interaction t)
        (viewport 'viewport)
        displayed)
    (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
               (lambda (&rest _arguments) viewport))
              ((symbol-function 'switch-to-buffer)
               (lambda (buffer) (setq displayed buffer))))
      (cmdr--agent-shell-display-buffer 'shell)
      (should (eq displayed 'viewport))
      (setq viewport nil)
      (cmdr--agent-shell-display-buffer 'shell)
      (should (eq displayed 'shell))
      (setq viewport 'viewport
            agent-shell-prefer-viewport-interaction nil)
      (cmdr--agent-shell-display-buffer 'shell)
      (should (eq displayed 'shell)))))

(ert-deftest cmdr-agent-shell-test/navigation-bindings ()
  "Install cycling bindings in shell and both viewport maps."
  (let ((agent-shell-mode-map (make-sparse-keymap))
        (agent-shell-viewport-view-mode-map (make-sparse-keymap))
        (agent-shell-viewport-edit-mode-map (make-sparse-keymap))
        (cmdr-mode-map (make-sparse-keymap))
        (features (cons 'agent-shell (cons 'agent-shell-viewport features))))
    (cmdr-spec--activate-keymap-bindings (cmdr-spec-get 'agent-shell))
    (dolist (keymap (list agent-shell-mode-map
                         agent-shell-viewport-view-mode-map
                         agent-shell-viewport-edit-mode-map))
      (should (eq (keymap-lookup keymap "C-c SPC") #'cmdr-cycle-next-buffer))
      (should (eq (keymap-lookup keymap "C-c C-SPC") #'cmdr-cycle-previous-buffer)))))

(provide 'test-cmdr-agent-shell)
;;; test-cmdr-agent-shell.el ends here
