;;; config-tests.el --- Configuration regression tests -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -l test/config-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'eglot)

(defconst meqif-test/root
  (file-name-directory (directory-file-name (file-name-directory load-file-name))))

(dolist (package '(dash s f go-mode rspec-mode))
  (add-to-list 'load-path
               (expand-file-name (format "elpaca/builds/%s" package) meqif-test/root))
  (require package))
(load (expand-file-name "lisp/defuns.el" meqif-test/root) nil t)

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

(ert-deftest meqif-test/alternate-file-passes-filename-as-one-argument ()
  (dolist (command '(meqif/goto-alternate-file meqif/goto-alternate-file-other-window))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/project/app/a b;$(touch sentinel).rb")
      (let (opened)
        (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'project))
                  ((symbol-function 'project-root) (lambda (_) "/tmp/project/"))
                  ((symbol-function 'process-lines)
                   (lambda (&rest args)
                     (should (equal args '("alt" "app/a b;$(touch sentinel).rb")))
                     '("spec/a b_spec.rb")))
                  ((symbol-function 'find-file) (lambda (file) (setq opened file)))
                  ((symbol-function 'find-file-other-window) (lambda (file) (setq opened file))))
          (funcall command)
          (should (equal opened "spec/a b_spec.rb")))))))

(ert-deftest meqif-test/mix-format-quotes-filename ()
  (let ((before-save-hook nil))
    (mapc #'eval (meqif-test/package-config 'elixir-ts-mode)))
  (let ((filename "lib/a b'c;$(touch sentinel).ex")
        command)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'project))
              ((symbol-function 'project-root) (lambda (_) "/tmp/"))
              ((symbol-function 'async-shell-command) (lambda (cmd) (setq command cmd))))
      (meqif/elixir-mix-format filename)
      (with-temp-buffer
        (should (zerop (call-process "/bin/sh" nil t nil "-c"
                                     (concat "set -- " command "; printf '%s\\n' \"$#\" \"$1\" \"$2\" \"$3\""))))
        (should (equal (buffer-string) (format "3\nmix\nformat\n%s\n" filename)))))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'project))
              ((symbol-function 'project-root) (lambda (_) "/tmp/"))
              ((symbol-function 'async-shell-command) (lambda (cmd) (setq command cmd))))
      (meqif/elixir-mix-format)
      (should (equal command "mix format")))))

(ert-deftest meqif-test/go-save-hook-formats-only-go-buffers ()
  (let ((before-save-hook nil)
        (calls 0))
    (mapc #'eval (meqif-test/package-config 'go-mode))
    (cl-letf (((symbol-function 'gofmt) (lambda () (cl-incf calls))))
      (dotimes (_ 2)
        (with-temp-buffer
          (go-mode)
          (run-hooks 'before-save-hook)))
      (should (= calls 2))
      (with-temp-buffer
        (run-hooks 'before-save-hook))
      (should (= calls 2)))))

(ert-deftest meqif-test/rspec-docker-directory-does-not-leak-between-projects ()
  (dolist (form (meqif-test/package-config 'ruby-mode))
    (when (and (eq (car-safe form) 'defun)
               (memq (cadr form) '(guess-docker-cwd maybe-set-docker-cwd)))
      (eval form)))
  (let ((directory (make-temp-file "emacs-rspec project ' ;" t))
        (rspec-docker-cwd "/app/"))
    (unwind-protect
        (dolist (example '(("a" "ENV APP_HOME /project-a\n" "/project-a/")
                           ("b" "ENV APP_HOME=/project-b\n" "/project-b/")
                           ("missing-variable" "FROM ruby\n" nil)
                           ("empty-variable" "ENV APP_HOME \n" nil)
                           ("blank-variable" "ENV APP_HOME   \n" nil)
                           ("missing-file" nil nil)))
          (let ((root (file-name-as-directory (expand-file-name (car example) directory)))
                (contents (cadr example))
                (expected (caddr example)))
            (make-directory root)
            (when contents
              (with-temp-file (expand-file-name "Dockerfile" root) (insert contents)))
            (with-temp-buffer
              (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'project))
                        ((symbol-function 'project-root) (lambda (_) root)))
                (should (equal (guess-docker-cwd) expected))
                (maybe-set-docker-cwd)
                (should (equal rspec-docker-cwd (or expected "/app/")))
                (should (eq (local-variable-p 'rspec-docker-cwd) (not (null expected))))))
            (should (equal rspec-docker-cwd "/app/"))))
      (delete-directory directory t))))

(ert-deftest meqif-test/hunk-navigation-uses-diff-hl-and-recenters ()
  (let* ((hydra (cl-find-if
                 (lambda (form)
                   (and (eq (car-safe form) 'defhydra)
                        (eq (cadr form) 'hydra-git-hunk-navigation)))
                 (meqif-test/package-config 'hydra)))
         (heads (nthcdr 4 hydra)))
    (should hydra)
    (dolist (binding '(("j" . next) ("n" . next)
                       ("k" . previous) ("p" . previous)))
      (let (calls)
        (cl-letf (((symbol-function 'diff-hl-next-hunk)
                   (lambda () (push 'next calls)))
                  ((symbol-function 'diff-hl-previous-hunk)
                   (lambda () (push 'previous calls)))
                  ((symbol-function 'recenter)
                   (lambda () (push 'recenter calls))))
          (funcall (eval (cadr (assoc (car binding) heads))))
          (should (equal (nreverse calls) (list (cdr binding) 'recenter))))))))

(ert-deftest meqif-test/elpaca-bootstrap-pins-release-and-keeps-source-layout ()
  (let* ((bindings
          (with-temp-buffer
            (insert-file-contents (expand-file-name "init.el" meqif-test/root))
            (goto-char (point-min))
            (cl-loop for form = (read (current-buffer))
                     until (equal form '(elpaca-wait))
                     when (eq (car-safe form) 'defvar)
                     collect (list (cadr form) (caddr form)))))
         (settings
          (eval `(let* ((user-emacs-directory ,meqif-test/root)
                        (elpaca-sources-directory nil)
                        ,@bindings)
                   (list elpaca-installer-version elpaca-sources-directory
                         elpaca-builds-directory elpaca-order))
                t))
         (recipe (cdr (nth 3 settings))))
    (should (= (nth 0 settings) 0.12))
    (should (equal (nth 1 settings) (expand-file-name "elpaca/repos/" meqif-test/root)))
    (should (equal (nth 2 settings) (expand-file-name "elpaca/builds/" meqif-test/root)))
    (should (equal (plist-get recipe :ref) "v0.2.0"))
    (should (eq (plist-get recipe :inherit) 'ignore))
    (should (equal (plist-get recipe :build) '(:not elpaca-activate)))))

(require 'comp)

(ert-deftest meqif-test/early-init-disables-runtime-native-compilation ()
  (let ((native-comp-jit-compilation t)
        (gc-cons-threshold gc-cons-threshold)
        (default-frame-alist (copy-tree default-frame-alist)))
    (load (expand-file-name "early-init.el" meqif-test/root) nil t)
    (should-not native-comp-jit-compilation)))

;;; config-tests.el ends here
