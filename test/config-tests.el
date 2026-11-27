;;; config-tests.el --- Configuration regression tests -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -l test/config-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'eglot)

(defconst meqif-test/root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))

(defun meqif-test/package-config (package)
  "Read PACKAGE's :config without starting Emacs or installing packages."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "init.el" meqif-test/root))
    (goto-char (point-min))
    (catch 'config
      (while t
        (let ((form (read (current-buffer))))
          (when (and (eq (car-safe form) 'use-package)
                     (eq (cadr form) package))
            (throw 'config (cdr (memq :config form)))))))))

(ert-deftest meqif-test/elixir-save-formats-buffer-synchronously ()
  (let ((before-save-hook nil)
        (managed t)
        (calls 0))
    (mapc #'eval (meqif-test/package-config 'elixir-ts-mode))
    (with-temp-buffer
      (setq major-mode 'elixir-ts-mode)
      (insert "unsaved contents")
      (cl-letf (((symbol-function 'eglot-managed-p) (lambda () managed))
                ((symbol-function 'eglot-format-buffer)
                 (lambda ()
                   (should (equal (buffer-string) "unsaved contents"))
                   (cl-incf calls)
                   (erase-buffer)
                   (insert "formatted contents")))
                ((symbol-function 'async-shell-command)
                 (lambda (&rest _) (ert-fail "Formatter must not run asynchronously"))))
        (run-hooks 'before-save-hook)
        (should (equal (buffer-string) "formatted contents"))
        (should (= calls 1))
        (setq major-mode 'ruby-mode)
        (run-hooks 'before-save-hook)
        (should (= calls 1))
        (setq major-mode 'elixir-ts-mode
              managed nil)
        (run-hooks 'before-save-hook)
        (should (= calls 1))))))

(require 'gnutls)
(require 'tls)

(ert-deftest meqif-test/tls-uses-platform-trust-store ()
  (let* ((trustfiles gnutls-trustfiles)
         (programs tls-program)
         (gnutls-trustfiles (copy-tree trustfiles))
         (tls-program (copy-tree programs))
         (gnutls-verify-error nil))
    (cl-letf (((symbol-function 'global-auto-revert-mode) #'ignore)
              ((symbol-function 'savehist-mode) #'ignore)
              ((symbol-function 'file-exists-p)
               (lambda (file)
                 (when (string-suffix-p "cacert.pem" file)
                   (ert-fail "Startup must not depend on a private certificate bundle"))
                 nil)))
      (with-temp-buffer
        (load (expand-file-name "lisp/better-defaults.el" meqif-test/root) nil t)))
    (should (equal gnutls-trustfiles trustfiles))
    (should (equal tls-program programs))
    (should gnutls-verify-error)))

;;; config-tests.el ends here
