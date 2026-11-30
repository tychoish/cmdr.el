;;; test-cmdr-macros.el --- Tests for cmdr-macros -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for the self-contained cmdr macros.  Nothing here relies on
;; xtd-macro, early-init, or any personal configuration.

;;; Code:

(require 'ert)
(require 'cl-lib)

(let ((root (file-name-directory
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path root))

(require 'cmdr-macros)

;;; Independence

(ert-deftest cmdr-macros-test/no-xtd-or-hud-dependency ()
  "The library source never requires xtd-macro, hud, or early-init."
  (with-temp-buffer
    (insert-file-contents (locate-library "cmdr-macros.el"))
    (should-not (re-search-forward "(require '\\(xtd\\|hud\\|early-init\\)" nil t))
    (goto-char (point-min))
    (should-not (re-search-forward "with-slow-op-timer" nil t))))

(ert-deftest cmdr-macros-test/build-symbol-name ()
  "Parts are trimmed, sanitized, and hyphen-joined."
  (should (equal (cmdr--build-symbol-name "turn-on" "my var" nil "") "turn-on-my-var"))
  (should (equal (cmdr--build-symbol-name "a=b" "c_d") "a-b-c-d")))

;;; create-toggle-functions

(defvar cmdr-test--flag nil)

(create-toggle-functions cmdr-test--flag)

(ert-deftest cmdr-macros-test/toggle-functions ()
  "Generated commands set and flip the variable."
  (let ((cmdr-test--flag nil))
    (should (commandp 'turn-on-cmdr-test--flag))
    (turn-on-cmdr-test--flag)
    (should cmdr-test--flag)
    (toggle-cmdr-test--flag)
    (should-not cmdr-test--flag)
    (turn-on-cmdr-test--flag)
    (turn-off-cmdr-test--flag)
    (should-not cmdr-test--flag)))

(ert-deftest cmdr-macros-test/toggle-functions-options ()
  "SHORT-NAME, LOCAL, and KEYMAP/KEY are honored."
  (let ((expansion (macroexpand-1
                    '(create-toggle-functions some-var :short-name "thing" :local t
                                              :keymap m :key "t"))))
    (should (equal (seq-map (lambda (form) (and (eq (car-safe form) 'defun) (cadr form)))
                            (cdr expansion))
                   '(turn-on-thing-local turn-off-thing-local toggle-thing-local nil)))
    (should (equal (car (last expansion)) '(keymap-set m "t" #'toggle-thing-local)))
    (should (string-match-p "setq-local" (prin1-to-string expansion))))
  (should-error (macroexpand-1 '(create-toggle-functions v :keymap m)) :type 'user-error))

(declare-function turn-on-compiled "test-cmdr-macros")

(ert-deftest cmdr-macros-test/toggle-functions-compiled ()
  "Expansion works when byte-compiled."
  (let ((cmdr-test--flag nil)
        (fn (byte-compile (lambda ()
                            (create-toggle-functions cmdr-test--flag :short-name "compiled")
                            (turn-on-compiled)
                            cmdr-test--flag))))
    (should (funcall fn))))

;;; make-read-extended-command-for-prefix

(defvar cmdr-test--prefix-map (make-sparse-keymap))

(make-read-extended-command-for-prefix "cmdr-test"
  :bind-key "x"
  :bind-map cmdr-test--prefix-map
  :key-alias "cmdr-test-commands")

(ert-deftest cmdr-macros-test/extended-command-prefix ()
  "Predicate and command are generated and bound with a label."
  (should (commandp 'execute-extended-cmdr-test-command))
  (should (read-extended-command-for-cmdr-test-prefix-p 'cmdr-test-foo nil))
  (should-not (read-extended-command-for-cmdr-test-prefix-p 'other-foo nil))
  (should-error (macroexpand-1 '(make-read-extended-command-for-prefix "  ")) :type 'user-error)
  (let ((map (make-sparse-keymap)))
    (eval (macroexpand-1 `(make-read-extended-command-for-prefix "cmdr-test"
                            :bind-key "x" :bind-map ',map :key-alias "lbl"))
          t)
    (let ((elt (assq ?x (cdr map))))
      (should (equal (cadr elt) "lbl"))
      (should (eq (cddr elt) 'execute-extended-cmdr-test-command)))))

;;; cmdr-bind-deferred-keymap

(defvar cmdr-test--pkg-dir nil)

(defun cmdr-test--write-package (feature map-symbol map-form)
  "Write FEATURE into `cmdr-test--pkg-dir' defining MAP-SYMBOL as MAP-FORM."
  (with-temp-file (expand-file-name (format "%s.el" feature) cmdr-test--pkg-dir)
    (insert (format ";;; %s.el --- fake -*- lexical-binding: t; -*-\n" feature)
            (format "(defvar %s %s)\n(provide '%s)\n" map-symbol map-form feature))))

(defmacro cmdr-test--with-package-dir (&rest body)
  "Run BODY with a temporary directory on `load-path' for fake packages."
  (declare (indent 0))
  `(let* ((cmdr-test--pkg-dir (make-temp-file "cmdr-test-pkg" t))
          (load-path (cons cmdr-test--pkg-dir load-path))
          (unread-command-events nil))
     (unwind-protect
         (cl-letf (((symbol-function 'this-command-keys-vector)
                    (lambda () [?\C-c ?x])))
           ,@body)
       (delete-directory cmdr-test--pkg-dir t))))

(defun cmdr-test--stand-in (map key)
  "Return the command MAP binds at KEY."
  (lookup-key map (key-parse key)))

(ert-deftest cmdr-macros-test/deferred-macroexpand-without-package ()
  "Expanding and installing never loads the package."
  (let ((expansion (macroexpand-1
                    '(cmdr-bind-deferred-keymap m "x" 'cmdr-test-absent-pkg 'cmdr-test-absent-map "lbl")))
        (map (make-sparse-keymap)))
    (should expansion)
    (should-not (featurep 'cmdr-test-absent-pkg))
    (cmdr-bind-deferred-keymap map "x" 'cmdr-test-absent-pkg 'cmdr-test-absent-map "lbl")
    (should-not (featurep 'cmdr-test-absent-pkg))
    (should (commandp (cmdr-test--stand-in map "x")))))

(ert-deftest cmdr-macros-test/deferred-evaluate-args-once ()
  "Each argument form is evaluated exactly once, at install."
  (let ((counts (list 0 0 0 0 0))
        (map (make-sparse-keymap)))
    (let ((bump (lambda (i value)
                  (cl-incf (nth i counts))
                  value)))
      (cmdr-bind-deferred-keymap (funcall bump 0 map) (funcall bump 1 "x")
                                 (funcall bump 2 'cmdr-test-absent-pkg)
                                 (funcall bump 3 'cmdr-test-absent-map)
                                 (funcall bump 4 "lbl")))
    (should (equal counts '(1 1 1 1 1)))
    (ignore-errors (funcall (cmdr-test--stand-in map "x")))
    (should (equal counts '(1 1 1 1 1)))))

(ert-deftest cmdr-macros-test/deferred-first-use-replaces-and-replays ()
  "First use loads the package, swaps in the real map, keeps the label, replays."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-a 'cmdr-test-pkg-a-map
                              "(let ((m (make-sparse-keymap))) (keymap-set m \"y\" 'ignore) m)")
    (let ((map (make-sparse-keymap)))
      (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-a 'cmdr-test-pkg-a-map "lbl")
      (should-not (featurep 'cmdr-test-pkg-a))
      (funcall (cmdr-test--stand-in map "x"))
      (should (featurep 'cmdr-test-pkg-a))
      (should (eq (cmdr-test--stand-in map "x") (symbol-value 'cmdr-test-pkg-a-map)))
      (should (equal (cadr (assq ?x (cdr map))) "lbl"))
      (should (equal unread-command-events (list ?\C-c ?x))))))

(ert-deftest cmdr-macros-test/deferred-retry-after-failure ()
  "A load failure keeps the stand-in, does not replay, and can be retried."
  (cmdr-test--with-package-dir
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-b 'cmdr-test-pkg-b-map "lbl")))
      (should-error (funcall stand-in) :type 'file-missing)
      (should (eq (cmdr-test--stand-in map "x") stand-in))
      (should-not unread-command-events)
      (cmdr-test--write-package 'cmdr-test-pkg-b 'cmdr-test-pkg-b-map "(make-sparse-keymap)")
      (funcall stand-in)
      (should (eq (cmdr-test--stand-in map "x") (symbol-value 'cmdr-test-pkg-b-map)))
      (should (equal unread-command-events (list ?\C-c ?x))))))

(ert-deftest cmdr-macros-test/deferred-invalid-map-keeps-stand-in ()
  "A package whose symbol is not a keymap leaves the stand-in and does not replay."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-c 'cmdr-test-pkg-c-map "42")
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-c 'cmdr-test-pkg-c-map "lbl")))
      (should-error (funcall stand-in) :type 'user-error)
      (should (eq (cmdr-test--stand-in map "x") stand-in))
      (should-not unread-command-events))))

(ert-deftest cmdr-macros-test/deferred-no-replace-when-rebound ()
  "A binding replaced before first use is left alone; the key is still replayed."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-d 'cmdr-test-pkg-d-map "(make-sparse-keymap)")
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-d 'cmdr-test-pkg-d-map "lbl")))
      (keymap-set map "x" #'ignore)
      (funcall stand-in)
      (should (eq (cmdr-test--stand-in map "x") #'ignore)))))

(ert-deftest cmdr-macros-test/deferred-label-persists ()
  "The stand-in is labeled in the raw keymap, and the label survives the swap."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-e 'cmdr-test-pkg-e-map "(make-sparse-keymap)")
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-e 'cmdr-test-pkg-e-map "lbl")))
      (should (equal (cadr (assq ?x (cdr map))) "lbl"))
      (should (eq (cddr (assq ?x (cdr map))) stand-in))
      (funcall stand-in)
      (should (equal (cadr (assq ?x (cdr map))) "lbl"))
      (should (eq (cddr (assq ?x (cdr map))) (symbol-value 'cmdr-test-pkg-e-map))))))

(ert-deftest cmdr-macros-test/toggle-functions-require-key-with-keymap ()
  (should-error (macroexpand-1 '(create-toggle-functions some-var :keymap some-map))
                :type 'user-error))

(ert-deftest cmdr-macros-test/extended-command-default-key-alias ()
  "Without KEY-ALIAS the binding is labelled \"PREFIX-commands\" in `global-map' by default."
  (let ((form (macroexpand-1 '(make-read-extended-command-for-prefix "zzz" :bind-key "x"))))
    (should (string-match-p "global-map" (format "%S" form)))
    (should (string-match-p "zzz-commands" (format "%S" form)))))

(ert-deftest cmdr-macros-test/extended-command-runs-with-prefix-predicate ()
  (let ((seen nil))
    (cl-letf (((symbol-function 'execute-extended-command)
               (lambda (&rest _) (setq seen read-extended-command-predicate))))
      (execute-extended-cmdr-test-command))
    (should (eq seen 'read-extended-command-for-cmdr-test-prefix-p))))

(ert-deftest cmdr-macros-test/deferred-nested-key-sequence ()
  "A multi-key sequence is bound beneath its prefix and swapped in place."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-e 'cmdr-test-pkg-e-map "(make-sparse-keymap)")
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "C-c e" 'cmdr-test-pkg-e 'cmdr-test-pkg-e-map "E")))
      (should (eq stand-in (lookup-key map (kbd "C-c e"))))
      (funcall stand-in)
      (should (eq (symbol-value 'cmdr-test-pkg-e-map) (lookup-key map (kbd "C-c e"))))
      (should (equal "E" (cadr (assq ?e (cdr (lookup-key map (kbd "C-c"))))))))))

(ert-deftest cmdr-macros-test/deferred-second-use-after-swap-is-not-redirected ()
  "Calling the stand-in again after the swap leaves the real map in place."
  (cmdr-test--with-package-dir
    (cmdr-test--write-package 'cmdr-test-pkg-f 'cmdr-test-pkg-f-map "(make-sparse-keymap)")
    (let* ((map (make-sparse-keymap))
           (stand-in (cmdr-bind-deferred-keymap map "x" 'cmdr-test-pkg-f 'cmdr-test-pkg-f-map "F")))
      (funcall stand-in)
      (funcall stand-in)
      (should (eq (symbol-value 'cmdr-test-pkg-f-map) (cmdr-test--stand-in map "x"))))))

(provide 'test-cmdr-macros)
;;; test-cmdr-macros.el ends here
