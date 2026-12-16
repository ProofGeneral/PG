;;; coq-prog.el --- Choosing the Rocq of a project  -*- lexical-binding:t -*-

;; This file is part of Proof General.

;; Portions © Copyright 2026  Pierre Courtieu

;; Authors: Pierre Courtieu
;; Maintainer: Pierre Courtieu <Pierre.Courtieu@cnam.fr>

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; An installation of Rocq is designated by its program rocq (or
;; coqtop), like `coq-prog-name'.  The candidates are those of the opam
;; switches, if opam is installed, the one found in `exec-path', and
;; the programs designated during the session.  The Rocq is a setting
;; of the project, see `coq-project-id': all the files of a project
;; (_CoqProject, or else repository) are checked by the same Rocq,
;; which compiles their libraries.  The
;; choice holds for the session and takes precedence over
;; `coq-prog-name', even when set by a .dir-locals.el file, which is
;; neither written nor changed.  The backends choose with the commands
;; `coq-set-rocq' (Proof General) and `coq-eglot-set-rocq' (Eglot).
;; For the next sessions, `coq-prog-save' sets `coq-prog-name' in the
;; personal file .dir-locals-2.el of the project, not versioned.
;;
;; The programs are on the host of `default-directory', which may be
;; remote (TRAMP), like the process of Coq: they are looked for and run
;; there, see `coq-prog-executable-find' and `coq-prog-process-lines',
;; and named there, without the remote prefix of Emacs.
;;
;; `exec-path' and `process-environment' may be buffer-local, set by
;; packages like envrc or buffer-env for the directory of a project:
;; the programs are looked for and run from the buffer that needs them,
;; not from another one like a temporary buffer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)                       ;string-join, string-trim-right
(require 'coq-mode)                     ;coq-prog-name, coq-autodetect-progname
(require 'coq-project)                  ;coq-project-id

(defconst coq-prog--names '("rocq" "coqtop")
  "Names of the Rocq program, tried in this order.")

(defvar coq-prog--designated nil
  "Rocq programs designated during the session, file names for Emacs.
With their remote prefix on a remote host.  The most recent first, see
`coq-prog-read-executable'.")

(defvar coq-prog--candidates nil
  "Cache of the installations of the opam switches, see `coq-prog--found'.
An alist (HOST . CANDIDATES), HOST the remote prefix, nil for the local
host, see `coq-prog--host'.  See `coq-prog-rescan'.")

(defvar coq-prog--path-progs nil
  "Cache of the Rocq programs of `exec-path', see `coq-prog--path-found'.
An alist ((HOST . EXEC-PATH) . PROGRAM), PROGRAM nil if none: the
installations are the same for all the buffers of a host, but not their
`exec-path', which may be buffer-local.  See `coq-prog-rescan'.")

(defvar coq-prog--versions (make-hash-table :test #'equal)
  "Cache of `coq-prog-version', by host and file name.")

(defvar coq-prog--project-progs (make-hash-table :test #'equal)
  "Rocq programs of the projects for the session, by project.
See `coq-project-id' and `coq-set-project-prog'.")

(defun coq-prog--host ()
  "Remote prefix of `default-directory', like /ssh:host:, or nil if local.
See `file-remote-p'."
  (file-remote-p default-directory))

(defun coq-prog--remote (file)
  "Name for Emacs of FILE, a file name on the host of `default-directory'.
With the remote prefix of the host, if remote."
  (let ((host (coq-prog--host)))
    (if (and host (not (file-remote-p file)))
        (concat host file)
      file)))

(defun coq-prog--local (file)
  "Name of FILE on its host, without remote prefix, for its programs."
  (or (file-remote-p file 'localname) file))

(defun coq-prog-executable-in (names dir)
  "The first of the programs NAMES in directory DIR, a file name, or nil.
With the suffixes of the executables of the system, like .exe on
MS Windows, see `exec-suffixes'.  DIR is on the host of
`default-directory', the result too, without remote prefix."
  (let ((dir (coq-prog--remote dir)))
    (seq-some (lambda (name)
                (let ((file (locate-file name (list dir) exec-suffixes
                                         (lambda (file)
                                           (and (file-executable-p file)
                                                (not (file-directory-p
                                                      file)))))))
                  (and file (coq-prog--local file))))
              names)))

(defun coq-prog-executable-find (program)
  "Absolute file name of the executable PROGRAM, or nil if not found.
Like `executable-find', on the host of `default-directory', without
remote prefix.  On a remote host, in its path, Emacs 27 or later."
  (cond
   ((not (coq-prog--host)) (executable-find program))
   ((file-name-absolute-p program)
    (coq-prog-executable-in (list (file-name-nondirectory program))
                            (file-name-directory program)))
   (t (let ((file (ignore-errors
                    (with-no-warnings (executable-find program t)))))
        (and file (coq-prog--local file))))))

(defun coq-prog--program-in (bin)
  "The first of rocq and coqtop in directory BIN, or nil."
  (coq-prog-executable-in coq-prog--names bin))

(defun coq-prog-process-lines (program &rest args)
  "Output lines of PROGRAM with ARGS, or nil if it fails.
Run on the host of `default-directory', see `process-file'.  Run from
the current buffer, with its `exec-path' and `process-environment',
which may be buffer-local: only the output goes to a temporary buffer.
Without the trailing carriage returns of MS Windows."
  (let ((output (generate-new-buffer " *coq-prog-output*")))
    (unwind-protect
        (and (eq 0 (ignore-errors
                     (apply #'process-file program nil (list output nil) nil
                            args)))
             (with-current-buffer output
               (mapcar #'string-trim-right
                       (split-string (buffer-string) "\n" t))))
      (kill-buffer output))))

(defun coq-prog--opam (&rest args)
  "Output lines of opam with ARGS, or nil if opam is absent or fails."
  (and (coq-prog-executable-find "opam")
       (apply #'coq-prog-process-lines "opam" args)))

(defun coq-prog--opam-progs ()
  "Rocq programs of the opam switches, a list of (LABEL . FILE).
LABEL is the name of the switch, or the directory of a local switch."
  (let ((root (car (coq-prog--opam "var" "root"))))
    (delq nil
          (mapcar (lambda (switch)
                    (let* ((local (file-name-absolute-p switch))
                           (prefix (if local
                                       (expand-file-name "_opam" switch)
                                     (and root (expand-file-name switch root))))
                           (program (and prefix
                                         (coq-prog--program-in
                                          (expand-file-name "bin" prefix)))))
                      (and program
                           (cons (if local
                                     (file-name-nondirectory
                                      (directory-file-name switch))
                                   switch)
                                 program))))
                  (coq-prog--opam "switch" "list" "--short")))))

(defun coq-prog--name (program)
  "File name of PROGRAM without directory nor suffix like .exe.
See `exec-suffixes'."
  (let ((name (file-name-nondirectory program)))
    (or (seq-some (lambda (suffix)
                    (and (not (equal suffix ""))
                         (string-suffix-p suffix name t)
                         (substring name 0 (- (length suffix)))))
                  exec-suffixes)
        name)))

(defun coq-prog-label (program)
  "Short name of the Rocq PROGRAM: its opam switch, or its file name.
The switch of ~/.opam/SWITCH/bin/PROGRAM (opam/SWITCH/bin/PROGRAM on
MS Windows), or the project of a local switch PROJECT/_opam/bin/PROGRAM."
  (let* ((bin (directory-file-name (or (file-name-directory program) "")))
         (prefix (file-name-directory bin))
         (prefix-name (and prefix (file-name-nondirectory
                                   (directory-file-name prefix))))
         (parent (and prefix (file-name-directory (directory-file-name prefix))))
         (parent-name (and parent (file-name-nondirectory
                                   (directory-file-name parent)))))
    (cond
     ((not (equal (file-name-nondirectory bin) "bin"))
      (coq-prog--name program))
     ((equal prefix-name "_opam") parent-name)
     ((member parent-name '(".opam" "opam")) prefix-name)
     (t (coq-prog--name program)))))

(defun coq-prog--truename (file)
  "True name of FILE on the host of `default-directory'."
  (coq-prog--local (file-truename (coq-prog--remote file))))

(defun coq-prog-file (program)
  "True name of the executable PROGRAM, or PROGRAM if not found.
On the host of `default-directory'."
  (let ((file (coq-prog-executable-find program)))
    (if file (coq-prog--truename file) program)))

(defun coq-prog-same-p (program1 program2)
  "Non-nil if the Rocq programs PROGRAM1 and PROGRAM2 are the same.
The same executable, even through other names.  Nil if one of them is
nil, like a Rocq not found."
  (and program1 program2
       (equal (coq-prog-file program1) (coq-prog-file program2))))

(defun coq-prog--path-found ()
  "The Rocq program of `exec-path' on the host of `default-directory'.
Nil if none.  Cached by host and `exec-path', which may be
buffer-local."
  (let* ((key (cons (coq-prog--host) exec-path))
         (cached (assoc key coq-prog--path-progs)))
    (if cached
        (cdr cached)
      (let ((program (seq-some #'coq-prog-executable-find coq-prog--names)))
        (push (cons (cons (car key) (copy-sequence exec-path)) program)
              coq-prog--path-progs)
        program))))

(defun coq-prog--found ()
  "Installations found on the host of `default-directory', see
`coq-prog-candidates'.  Those of the opam switches are cached by host,
the one of `exec-path' by host and `exec-path'."
  (let* ((host (coq-prog--host))
         (cached (assoc host coq-prog--candidates))
         (opam (if cached
                   (cdr cached)
                 (let ((found (coq-prog--opam-progs)))
                   (push (cons host found) coq-prog--candidates)
                   found)))
         (program (coq-prog--path-found)))
    (append opam
            (and program
                 (list (cons (format "%s (exec-path)" (coq-prog-label program))
                             program))))))

(defun coq-prog-candidates ()
  "Rocq programs that may check a project, a list of (LABEL . FILE).
Those designated during the session, those of the opam switches, the
one found in `exec-path'.  Each executable once.  On the host of
`default-directory', see the commentary of coq-prog.el.  Cached,
see `coq-prog-rescan'."
  (let ((host (coq-prog--host))
        (seen nil))
    (seq-filter (lambda (candidate)
                  (let ((file (coq-prog--truename (cdr candidate))))
                    (unless (member file seen)
                      (push file seen))))
                (append (delq nil
                              (mapcar (lambda (file)
                                        (and (equal (file-remote-p file) host)
                                             (cons (abbreviate-file-name file)
                                                   (coq-prog--local file))))
                                      coq-prog--designated))
                        (coq-prog--found)))))

(defun coq-prog-rescan ()
  "Look again for the installations of Rocq, see `coq-prog-candidates'."
  (interactive)
  (setq coq-prog--candidates nil)
  (setq coq-prog--path-progs nil)
  (clrhash coq-prog--versions)
  (message "Coq: %d installations of Rocq found"
           (length (coq-prog-candidates))))

(defun coq-prog-version (program)
  "Version of the Rocq of PROGRAM, a string, or nil.
The one of the rocq or coqc program next to PROGRAM, a Rocq program or
another program of its installation.  Cached."
  (let* ((file (or (coq-prog-executable-find program) program))
         (key (cons (coq-prog--host) file))
         (cached (gethash key coq-prog--versions 'unknown)))
    (if (not (eq cached 'unknown))
        cached
      (puthash key
               (let ((bin (file-name-directory file)))
                 (seq-some
                  (lambda (name)
                    (let ((exe (and bin (coq-prog-executable-in (list name)
                                                                bin))))
                      (and exe
                           (let ((output (string-join
                                          (coq-prog-process-lines
                                           exe "--version")
                                          "\n")))
                             (and (string-match "version \\([0-9][^ \n]*\\)"
                                                output)
                                  (match-string 1 output))))))
                  '("rocq" "coqc")))
               coq-prog--versions))))

(defun coq-prog-describe (label program &optional suffix)
  "Name of the Rocq PROGRAM in menus: LABEL and its version.
SUFFIX, if non-nil, is a function returning a string to append, called
with PROGRAM: what a backend has to say about it."
  (let ((version (coq-prog-version program)))
    (concat (if version (format "%s (Rocq %s)" label version) label)
            (if suffix (funcall suffix program) ""))))

(defconst coq-prog--other "Other executable..."
  "Choice of `coq-prog-read' asking an executable.")

(defun coq-prog-read-executable (&optional check)
  "Ask a Rocq program, remember it for the session, return it.
CHECK, if non-nil, is a function called with the program before it is
remembered: it signals an error if the program cannot be used.  On the
host of `default-directory', without remote prefix."
  (let ((file (expand-file-name
               (read-file-name "Executable of rocq or coqtop: "
                               nil nil t nil #'file-executable-p))))
    (unless (and (file-executable-p file) (not (file-directory-p file)))
      (user-error "Coq: %s is not an executable" file))
    (unless (equal (file-remote-p file) (coq-prog--host))
      (user-error "Coq: %s is not on the host of %s" file default-directory))
    (when check (funcall check (coq-prog--local file)))
    (setq coq-prog--designated
          (cons file (delete file coq-prog--designated)))
    (coq-prog--local file)))

(defun coq-prog-read (prompt &optional current usable suffix check)
  "Ask a Rocq program with PROMPT, return it.
Among the candidates, see `coq-prog-candidates', or another executable.
CURRENT, a Rocq program, is the default.  USABLE, if non-nil, is a
predicate on programs: only the candidates satisfying it are offered.
SUFFIX completes their names, see `coq-prog-describe'.  CHECK checks
another executable, see `coq-prog-read-executable'."
  (let* ((candidates
          (mapcar (lambda (candidate)
                    (cons (coq-prog-describe (car candidate) (cdr candidate)
                                             suffix)
                          (cdr candidate)))
                  (seq-filter (lambda (candidate)
                                (or (not usable) (funcall usable (cdr candidate))))
                              (coq-prog-candidates))))
         (default (car (seq-find (lambda (candidate)
                                   (coq-prog-same-p (cdr candidate) current))
                                 candidates)))
         (choice (completing-read
                  prompt
                  (append (mapcar #'car candidates) (list coq-prog--other))
                  nil t nil nil default)))
    (if (equal choice coq-prog--other)
        (coq-prog-read-executable check)
      (cdr (assoc choice candidates)))))

(defconst coq-prog--personal-file ".dir-locals-2.el"
  "Personal file of directory variables, read after .dir-locals.el.
Meant not to be versioned, see `coq-prog-save'.  Emacs 26 or later.")

(defun coq-prog--project-directory (project)
  "Root directory of PROJECT, see `coq-project-id', or nil.
Nil for a file without project file nor repository, a project of its
own."
  (and (directory-name-p project) project))

(defconst coq-prog--no-project-file
  "No project file (_CoqProject) nor repository: its directory variables \
would apply to every Coq file below"
  "Why the Rocq of a file without project file nor repository is not saved.")

(defconst coq-prog--no-remote-dir-locals
  "Directory variables of remote files are not read, see \
`enable-remote-dir-locals'"
  "Why the Rocq of a remote project is not saved.")

(defun coq-prog--no-save (project)
  "Why the Rocq of PROJECT cannot be saved, a string, or nil.
See `coq-prog-save'."
  (cond
   ((not (coq-prog--project-directory project)) coq-prog--no-project-file)
   ((and (file-remote-p project) (not enable-remote-dir-locals))
    coq-prog--no-remote-dir-locals)))

(defun coq-prog--dir-locals-directory (dir)
  "Directory of the directory variables of the files of DIR, or nil.
Emacs reads those of the closest directory only."
  (let ((found (dir-locals-find-file (expand-file-name "_" dir))))
    (if (consp found) (car found) found)))

(defun coq-prog--read-settings (file)
  "The directory variables of FILE, a list, nil if FILE is absent or empty.
Signal a user error if FILE is not a list."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (forward-comment (buffer-size))
      (unless (eobp)
        (let ((settings (condition-case nil
                            (let ((read-circle nil)) (read (current-buffer)))
                          (error 'invalid))))
          (if (listp settings)
              settings
            (user-error "Coq: %s is not a list of settings, not changed"
                        file)))))))

(defun coq-prog-save (program &optional project)
  "Save PROGRAM as the Rocq of PROJECT for the next sessions.
PROJECT defaults to the one of the current buffer, see `coq-project-id'.
Set `coq-prog-name' for `coq-mode' in the personal file of directory
variables .dir-locals-2.el of its root directory: meant not to be
versioned, for you only.  Not for a file without project file nor
repository, a project of its own: the file would apply to every Coq
file below its directory.  Emacs asks whether to apply it, since it runs a
program.  The other settings of the file are kept, not its comments.
Ask confirmation if the file hides the directory variables of a parent
directory: Emacs reads those of the closest directory only.  Not for
a remote project, unless `enable-remote-dir-locals' is non-nil."
  (when (version< emacs-version "26")
    (user-error "Coq: Emacs 26 or later is needed to read %s"
                coq-prog--personal-file))
  (let* ((project (or project (coq-project-id)))
         (dir (let ((no-save (coq-prog--no-save project)))
                (when no-save
                  (user-error "Coq: %s not saved, %s"
                              (coq-project-name project)
                              (concat (downcase (substring no-save 0 1))
                                      (substring no-save 1))))
                project))
         (file (expand-file-name coq-prog--personal-file dir))
         (buffer (find-buffer-visiting file))
         (closest (coq-prog--dir-locals-directory dir))
         (settings (coq-prog--read-settings file))
         (mode (assq 'coq-mode settings)))
    (when (and buffer (buffer-modified-p buffer))
      (user-error "Coq: save or revert %s first" file))
    (when (and closest (not (file-equal-p closest dir))
               (not (yes-or-no-p
                     (format "Coq: the files of %s will no longer use the \
directory variables of %s.  Continue? "
                             (abbreviate-file-name dir)
                             (abbreviate-file-name closest)))))
      (user-error "Coq: Rocq not saved"))
    (setq settings
          (append (remq mode settings)
                  (list (cons 'coq-mode
                              (cons (cons 'coq-prog-name program)
                                    (seq-remove
                                     (lambda (setting)
                                       (eq (car-safe setting) 'coq-prog-name))
                                     (cdr mode)))))))
    (with-temp-file file
      (insert ";;; Personal directory variables  -*- no-byte-compile: t -*-\n"
              ";;; Not to be versioned, see (info \"(emacs) Directory Variables\")\n\n")
      (let ((print-length nil) (print-level nil))
        (pp settings (current-buffer))))
    (when buffer
      (with-current-buffer buffer (revert-buffer t t t)))
    (message "Coq: %s saved as the Rocq of %s in %s, personal: do not \
version it"
             (coq-prog-label program) (coq-project-name project)
             (abbreviate-file-name file))))

(defun coq-prog-menu-items (current action &optional usable suffix check)
  "Menu items choosing a Rocq, one per candidate, then another one.
CURRENT is the Rocq program in use, selected.  ACTION is a function
called with the Rocq program chosen.  USABLE, SUFFIX and CHECK are like
in `coq-prog-read': the candidates not USABLE are inactive.  An item
saves CURRENT for the project of the current buffer, see
`coq-prog-save'."
  (let ((project (coq-project-id)))
    (append
     (mapcar (lambda (candidate)
               (let ((program (cdr candidate)))
                 (vector (coq-prog-describe (car candidate) program suffix)
                         (lambda () (interactive) (funcall action program))
                         :style 'radio
                         :selected (coq-prog-same-p program current)
                         :active (or (not usable)
                                     (and (funcall usable program) t)))))
             (coq-prog-candidates))
     (list "---"
           (vector coq-prog--other
                   (lambda () (interactive)
                     (funcall action (coq-prog-read-executable check))))
           ["Look Again for Installations" coq-prog-rescan]
           "---"
           (vector "Save for the Project (personal)"
                   (lambda () (interactive) (coq-prog-save current project))
                   :active (and current (not (coq-prog--no-save project)))
                   :help (or (coq-prog--no-save project)
                             (format "Save it for the next sessions in %s, \
not to be versioned"
                                     coq-prog--personal-file)))))))

(defun coq-project-prog (&optional project)
  "Rocq program of PROJECT for the session, or nil.
PROJECT defaults to the one of the current buffer, see
`coq-project-id'.  See `coq-set-project-prog'."
  (gethash (or project (coq-project-id)) coq-prog--project-progs))

(defun coq-set-project-prog (project program)
  "Make PROGRAM the Rocq program of PROJECT for the session.
See `coq-project-id'.  Nil forgets the choice.  The backends do not
restart: see `coq-set-rocq' and `coq-eglot-set-rocq'."
  (if program
      (puthash project program coq-prog--project-progs)
    (remhash project coq-prog--project-progs)))

(defun coq-prog-of-project ()
  "Rocq program of the project of the current buffer, or nil if not found.
The one chosen for the session, see `coq-project-prog', or else
`coq-prog-name', or else the one found in `exec-path'.  An absolute
file name on the host of `default-directory', without remote prefix."
  (let ((program (or (coq-project-prog) coq-prog-name
                     (coq-autodetect-progname))))
    (and program (coq-prog-executable-find program))))

(provide 'coq-prog)

;;; coq-prog.el ends here
