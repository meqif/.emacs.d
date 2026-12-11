;;; early-init.el -*- lexical-binding: t; -*-

;; Adapted from https://github.com/hlissner/doom-emacs/blob/develop/early-init.el

;; Emacs HEAD (27+) introduces early-init.el, which is run before init.el,
;; before package and UI initialization happens.

;; Neomacs lacks emacs-build-time; use its source date for Elpaca's version checks.
(when (and (not (boundp 'elpaca-core-date))
           (equal invocation-name "neomacs"))
  (condition-case err
      (with-temp-buffer
        (unless (and (eq (call-process (expand-file-name invocation-name invocation-directory)
                                      nil t nil "--version") 0)
                     (goto-char (point-min))
                     (re-search-forward
                      "^Source date: \\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)T" nil t))
          (error "Cannot determine Neomacs source date from --version"))
        (setq elpaca-core-date
              (list (string-to-number
                     (concat (match-string 1) (match-string 2) (match-string 3))))))
    (error (display-warning 'elpaca (error-message-string err) :warning))))

;; Defer garbage collection further back in the startup process
(setopt gc-cons-threshold most-positive-fixnum)

;; In Emacs 27+, package initialization occurs before `user-init-file' is
;; loaded, but after `early-init-file'. Doom handles package initialization, so
;; we must prevent Emacs from doing it early!
(setopt package-enable-at-startup nil)
(fset #'package--ensure-init-file #'ignore)

;; Prevent the glimpse of un-styled Emacs by disabling these UI elements early.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)

;; Resizing the Emacs frame can be a terribly expensive part of changing the
;; font. By inhibiting this, we easily halve startup times with fonts that are
;; larger than the system default.
(setopt frame-inhibit-implied-resize t)

;; Prevent unwanted runtime builds in gccemacs (native-comp); packages are
;; compiled ahead-of-time when they are installed and site files are compiled
;; when gccemacs is installed.
(setopt native-comp-jit-compilation nil)

(when (featurep 'native-compile)
  ;; Silence compiler warnings as they can be pretty disruptive
  (setopt native-comp-async-report-warnings-errors nil))

(let ((dir (expand-file-name "lisp/async-eglot/" user-emacs-directory)))
  (setq load-path (cons dir (remove dir load-path)))
  (require-with-check 'completion-preview))

