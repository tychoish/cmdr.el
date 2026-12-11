;;; test-cmdr-frame.el --- Tests for cmdr frame management -*- lexical-binding: t; -*-

(defvar use-system-tooltips)
(defvar modus-themes-after-load-theme-hook)

(require 'ert)
(require 'cmdr-ops)
(require 'cmdr-frame)

(ert-deftest cmdr-frame-test/disable-all-themes ()
  (let ((disabled nil)
        (custom-enabled-themes '(modus-operandi leuven)))
    (cl-letf (((symbol-function 'disable-theme)
               (lambda (theme) (push theme disabled))))
      (disable-all-themes)
      (should (equal '(leuven modus-operandi) disabled)))))

(ert-deftest cmdr-frame-test/ensure-frame-opacity-sets-default ()
  (let ((default-frame-alist nil)
        (frame-params nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ param val) (push (cons param val) frame-params))))
      (ensure-frame-opacity 90)
      (should (equal 90 (alist-get 'alpha default-frame-alist)))
      (should (equal 90 (alist-get 'alpha frame-params))))))

(ert-deftest cmdr-frame-test/ensure-frame-font-sets-default ()
  (let ((default-frame-alist nil)
        (applied-font nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'set-frame-font)
               (lambda (font &rest _) (setq applied-font font))))
      (ensure-frame-font "Source Code Pro" 13)
      (should (equal "Source Code Pro-13" (alist-get 'font default-frame-alist)))
      (should (equal "Source Code Pro-13" applied-font))
      ;; Idempotent
      (ensure-frame-font "Other Font" 15)
      (should (equal "Source Code Pro-13" (alist-get 'font default-frame-alist))))))

(ert-deftest cmdr-frame-test/contextual-menubar ()
  (let ((calls nil))
    (cl-letf (((symbol-function 'set-frame-parameter)
               (lambda (frame param val) (push (list frame param val) calls)))
              ((symbol-function 'display-graphic-p)
               (lambda (frame) (eq frame 'gui))))
      (contextual-menubar 'gui)
      (contextual-menubar 'tty)
      (should (equal '((gui menu-bar-lines 1)
                       (tty menu-bar-lines 0))
                     (reverse calls))))))

(ert-deftest cmdr-frame-test/frame-unset-background-for-tty ()
  (let ((bg nil) (fg nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
              ((symbol-function 'set-face-background)
               (lambda (_face color _frame) (setq bg color)))
              ((symbol-function 'set-face-foreground)
               (lambda (_face color _frame) (setq fg color))))
      (frame-unset-background-for-tty 'dummy-frame)
      (should (equal "unspecified-bg" bg))
      (should (equal "unspecified-fg" fg)))))

(ert-deftest cmdr-frame-test/cmdr-frame-mode-hooks ()
  (let ((was-on (bound-and-true-p cmdr-frame-mode)))
    (unwind-protect
        (progn
          (cmdr-frame-mode 1)
          (should (memq #'cmdr-frame--setup-frame after-make-frame-functions))
          (should (memq #'cmdr-frame--reapply-after-theme enable-theme-functions))
          (should (memq #'cmdr-frame--reapply-after-theme
                        modus-themes-after-load-theme-hook))
          (should (member cmdr-frame-readonly-display-buffer-entry display-buffer-alist))
          (cmdr-frame-mode -1)
          (should-not (memq #'cmdr-frame--setup-frame after-make-frame-functions))
          (should-not (memq #'cmdr-frame--reapply-after-theme enable-theme-functions))
          (should-not (memq #'cmdr-frame--reapply-after-theme
                            modus-themes-after-load-theme-hook))
          (should-not (member cmdr-frame-readonly-display-buffer-entry display-buffer-alist)))
      (if was-on
          (cmdr-frame-mode 1)
        (cmdr-frame-mode -1)))))

(ert-deftest cmdr-frame-test/buffer-home-frame ()
  (let ((cmdr-frame--buffer-home-frame nil)
        (frame (selected-frame)))
    (cmdr-frame-record-home-frame)
    (should (eq frame cmdr-frame--buffer-home-frame))))

(ert-deftest cmdr-frame-test/buffer-predicate ()
  (let ((b-scratch (generate-new-buffer "*cmdr-scratch*"))
        (b-file (generate-new-buffer "cmdr-file.txt")))
    (unwind-protect
        (progn
          (with-current-buffer b-file
            (setq buffer-file-name "/tmp/cmdr-file.txt"))
          (with-current-buffer b-scratch
            ;; Non-file buffer has no restriction
            (should (cmdr-frame-buffer-predicate b-file))
            (should (cmdr-frame-buffer-predicate b-scratch))))
      (kill-buffer b-scratch)
      (kill-buffer b-file))))

(ert-deftest cmdr-frame-test/readonly-file-buffer-p ()
  (let ((b-read (generate-new-buffer "*cmdr-read*"))
        (b-write (generate-new-buffer "*cmdr-write*")))
    (unwind-protect
        (progn
          (with-current-buffer b-read
            (setq buffer-file-name "/tmp/foo.txt"
                  buffer-read-only t))
          (with-current-buffer b-write
            (setq buffer-file-name "/tmp/bar.txt"
                  buffer-read-only nil))
          (should (cmdr-frame-readonly-file-buffer-p b-read nil))
          (should-not (cmdr-frame-readonly-file-buffer-p b-write nil)))
      (kill-buffer b-read)
      (kill-buffer b-write))))

(ert-deftest cmdr-frame-test/contextual-menubar-defaults-by-system ()
  (should (equal (eq system-type 'darwin) cmdr-frame-contextual-menubar)))

(ert-deftest cmdr-frame-test/ensure-frame-opacity-overrides-stale-default ()
  (let ((default-frame-alist '((alpha . 20)))
        (frame-params nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ param val) (push (cons param val) frame-params))))
      (ensure-frame-opacity 95)
      (should (equal 95 (alist-get 'alpha default-frame-alist)))
      (should (equal 95 (alist-get 'alpha frame-params))))))

(ert-deftest cmdr-frame-test/ensure-frame-opacity-handles-minor-mode-1-arg ()
  (let ((default-frame-alist nil)
        (frame-params nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ param val) (push (cons param val) frame-params))))
      (ensure-frame-opacity 1)
      (should (equal 95 (alist-get 'alpha default-frame-alist)))
      (should (equal 95 (alist-get 'alpha frame-params))))))

(ert-deftest cmdr-frame-test/ensure-frame-opacity-handles-float ()
  (let ((default-frame-alist nil)
        (frame-params nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'set-frame-parameter)
               (lambda (_ param val) (push (cons param val) frame-params))))
      (ensure-frame-opacity 0.90)
      (should (equal 90 (alist-get 'alpha default-frame-alist)))
      (should (equal 90 (alist-get 'alpha frame-params))))))

(ert-deftest cmdr-frame-test/tychoish-aliases-are-absent ()
  (seq-do (lambda (sym)
            (should-not (fboundp sym))
            (should-not (boundp sym)))
          '(tychoish--record-home-frame
            tychoish--frame-buffer-predicate
            tychoish--install-buffer-predicate
            tychoish--readonly-file-buffer-p
            tychoish--reuse-readonly-file-window
            tychoish--buffer-home-frame
            tychoish--readonly-display-buffer-entry)))

(defun cmdr-frame-test--with-saved-tooltip (fn)
  "Invoke FN while preserving `tooltip' `face-override-spec'."
  (let ((orig-spec (get 'tooltip 'face-override-spec))
        (cmdr-frame--saved-tooltip-override nil)
        (cmdr-frame--saved-system-tooltips nil))
    (unwind-protect
        (funcall fn)
      (put 'tooltip 'face-override-spec orig-spec)
      (face-spec-recalc 'tooltip nil))))

(ert-deftest cmdr-frame-test/tooltip-lifecycle-restores-state ()
  (cmdr-frame-test--with-saved-tooltip
   (lambda ()
     (let ((was-on (bound-and-true-p cmdr-frame-mode))
           (use-system-tooltips t)
           (cmdr-frame-high-contrast-tooltips t)
           (cmdr-frame-opacity nil)
           (cmdr-frame-contextual-menubar nil)
           (cmdr-frame-tty-transparent nil)
           (cmdr-frame-buffer-predicate nil)
           (cmdr-frame-reuse-readonly-windows nil)
           (orig-featurep (symbol-function 'featurep)))
       (put 'tooltip 'face-override-spec nil)
       (unwind-protect
           (cl-letf (((symbol-function 'featurep)
                      (lambda (feat &optional sub)
                        (unless (eq feat 'modus-themes)
                          (funcall orig-featurep feat sub))))
                     ((symbol-function 'frame-parameter)
                      (lambda (_frame param)
                        (when (eq param 'background-mode) 'light))))
             (cmdr-frame-mode -1)
             (cmdr-frame-mode 1)
             (should-not use-system-tooltips)
             (should (equal (face-attribute 'tooltip :background nil t) "#1e1e1e"))
             (should (equal (face-attribute 'tooltip :foreground nil t) "#ffffff"))
             (should (equal (face-attribute 'tooltip :box nil t)
                            '(:line-width 1 :color "#595959")))
             (cmdr-frame-mode -1)
             (should (eq use-system-tooltips t))
             (should-not (get 'tooltip 'face-override-spec)))
         (if was-on
             (cmdr-frame-mode 1)
           (cmdr-frame-mode -1)))))))

(ert-deftest cmdr-frame-test/tooltip-modus-operandi-and-vivendi ()
  (cmdr-frame-test--with-saved-tooltip
   (lambda ()
     (let ((orig-featurep (symbol-function 'featurep))
           (active-theme 'modus-operandi)
           (orig-operandi-props (get 'modus-operandi 'theme-properties))
           (orig-vivendi-props (get 'modus-vivendi 'theme-properties)))
       (unwind-protect
           (progn
             (put 'modus-operandi 'theme-properties '(:background-mode light))
             (put 'modus-vivendi 'theme-properties '(:background-mode dark))
             (cl-letf (((symbol-function 'featurep)
                        (lambda (feat &optional sub)
                          (or (eq feat 'modus-themes)
                              (funcall orig-featurep feat sub))))
                       ((symbol-function 'modus-themes-get-current-theme)
                        (lambda () active-theme))
                       ((symbol-function 'modus-themes-get-color-value)
                        (lambda (key &optional _with-overrides theme)
                          (pcase (list theme key)
                            ('(modus-operandi bg-main) "#ffffff")
                            ('(modus-operandi fg-dim) "#595959")
                            ('(modus-vivendi bg-main) "#000000")
                            ('(modus-vivendi fg-dim) "#989898")))))
               (cmdr-frame--apply-tooltip-face)
               (should (equal (face-attribute 'tooltip :background nil t) "#1e1e1e"))
               (should (equal (face-attribute 'tooltip :foreground nil t) "#ffffff"))
               (should (equal (face-attribute 'tooltip :box nil t)
                              '(:line-width 1 :color "#595959")))
               (setq active-theme 'modus-vivendi)
               (cmdr-frame--apply-tooltip-face)
               (should (equal (face-attribute 'tooltip :background nil t) "#f2f2f2"))
               (should (equal (face-attribute 'tooltip :foreground nil t) "#000000"))
               (should (equal (face-attribute 'tooltip :box nil t)
                              '(:line-width 1 :color "#989898")))))
         (put 'modus-operandi 'theme-properties orig-operandi-props)
         (put 'modus-vivendi 'theme-properties orig-vivendi-props))))))

(ert-deftest cmdr-frame-test/tooltip-fallback-and-opt-out ()
  (cmdr-frame-test--with-saved-tooltip
   (lambda ()
     (let ((orig-featurep (symbol-function 'featurep))
           (bg-mode 'dark))
       (cl-letf (((symbol-function 'featurep)
                  (lambda (feat &optional sub)
                    (unless (eq feat 'modus-themes)
                      (funcall orig-featurep feat sub))))
                 ((symbol-function 'frame-parameter)
                  (lambda (_frame param)
                    (when (eq param 'background-mode) bg-mode))))
         (cmdr-frame--apply-tooltip-face)
         (should (equal (face-attribute 'tooltip :background nil t) "#f2f2f2"))
         (should (equal (face-attribute 'tooltip :foreground nil t) "#000000"))
         (should (equal (face-attribute 'tooltip :box nil t)
                        '(:line-width 1 :color "#989898")))
         (setq bg-mode 'light)
         (cmdr-frame--apply-tooltip-face)
         (should (equal (face-attribute 'tooltip :background nil t) "#1e1e1e"))
         (should (equal (face-attribute 'tooltip :foreground nil t) "#ffffff"))
         (should (equal (face-attribute 'tooltip :box nil t)
                        '(:line-width 1 :color "#595959")))))
     (let ((was-on (bound-and-true-p cmdr-frame-mode))
           (use-system-tooltips t)
           (cmdr-frame-high-contrast-tooltips nil)
           (cmdr-frame-opacity nil)
           (cmdr-frame-contextual-menubar nil)
           (cmdr-frame-tty-transparent nil)
           (cmdr-frame-buffer-predicate nil)
           (cmdr-frame-reuse-readonly-windows nil))
       (put 'tooltip 'face-override-spec nil)
       (unwind-protect
           (progn
             (cmdr-frame-mode -1)
             (cmdr-frame-mode 1)
             (cmdr-frame--reapply-after-theme)
             (should (eq use-system-tooltips t))
             (should-not (get 'tooltip 'face-override-spec)))
         (if was-on
             (cmdr-frame-mode 1)
           (cmdr-frame-mode -1)))))))

(provide 'test-cmdr-frame)
;;; test-cmdr-frame.el ends here
