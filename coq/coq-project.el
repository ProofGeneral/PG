;;; coq-project.el --- Coq load path and project file  -*- lexical-binding:t -*-

;; This file is part of Proof General.

;; Portions © Copyright 1994-2012  David Aspinall and University of Edinburgh
;; Portions © Copyright 2003-2021  Free Software Foundation, Inc.
;; Portions © Copyright 2001-2026  Pierre Courtieu
;; Portions © Copyright 2010, 2016  Erik Martin-Dorel
;; Portions © Copyright 2011-2013, 2016-2017  Hendrik Tews
;; Portions © Copyright 2015-2017  Clément Pit-Claudel

;; Authors: Hendrik Tews, Pierre Courtieu
;; Maintainer: Pierre.Courtieu<Pierre.Courtieu@cnam.fr>

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; The Coq load path (`coq-load-path') and the Coq project file
;; (_CoqProject, _RocqProject) setting it, with `coq-prog-args'.  It
;; needs no proof assistant.

;;; Code:

(require 'cl-lib)
(require 'subr-x)                       ;string-trim string-empty-p
(require 'local-vars-list)              ; in lib directory

(defvar coq-prog-args nil
  "Arguments of the Coq programs, on top of the load path.
Set from the project file by `coq-load-project-file', or as a file
variable.  With Proof General, this is also an option, see
`proof-prog-args'.")
(defvar coq-debug)

;; Arbitrary arguments can already be passed through _CoqProject.
;; However this is not true for all assistants, so we don't modify the
;; (defpgcustom prog-args) declaration.
(defun coq--string-list-p (obj)
  "Determine if OBJ is a list of strings."
  (or (null obj) (and (consp obj) (stringp (car obj)) (coq--string-list-p (cdr obj)))))

(put 'coq-prog-args 'safe-local-variable #'coq--string-list-p)

;;; utility functions for variables

(defun coq-load-path-safep (path)
  "Check if PATH is a safe value for `coq-load-path'."
  (and
   (listp path)
   (cl-every
    (lambda (entry)
      (or (stringp entry)
          (and (listp entry)
               (eq (car entry) 'rec)
               (cl-every 'stringp (cdr entry))
               (equal (length entry) 3))
          (and (listp entry)
               (eq (car entry) 'nonrec)
               (cl-every 'stringp (cdr entry))
               (equal (length entry) 3))
          (and (listp entry)
               (eq (car entry) 'recnoimport)
               (cl-every 'stringp (cdr entry))
               (equal (length entry) 3))
          (and (listp entry)
               (eq (car entry) 'package)
               (cl-every 'stringp (cdr entry))
               (equal (length entry) 2))
          (and (listp entry)
               (eq (car entry) 'ocamlimport)
               (cl-every 'stringp (cdr entry))
               (equal (length entry) 2))
          (and (listp entry)
               (cl-every 'stringp entry)
               (equal (length entry) 2))))
    path)))

(defcustom coq-load-path nil
  "Non-standard Coq library load path.
This list specifies the LoadPath extension for coqdep, coqc and
coqtop.  Usually, the elements of this list are strings (for
\"-I\") or lists of two strings (for \"-R\" dir path and
\"-Q\" dir path).

The possible forms of elements of this list correspond to the 4
forms of include options (`-I' `-Q' and `-R').  An element can be

  - A list of the form `(\\='ocamlimport dir)', specifying (in 8.5) a
    directory to be added to Ocaml path (`-I').
  - A list of the form `(\\='package name)', specifying (since 9.3) a
    ocamlfind package with Rocq files.
  - A list of the form `(\\='rec dir path)' (where dir and path are
    strings) specifying a directory to be recursively mapped to the
    logical path `path' (`-R dir path').
  - A list of the form `(\\='recnoimport dir path)' (where dir and
    path are strings) specifying a directory to be recursively
    mapped to the logical path `path' (`-Q dir path'), but not
    imported (modules accessible for import with qualified names
    only).  Note that -Q dir \"\" has a special, nonrecursive meaning.
  - A list of the form (8.4 only) `(\\='nonrec dir path)', specifying a
    directory to be mapped to the logical path 'path' ('-I dir -as path').

For convenience the symbol `rec' can be omitted and entries of
the form `(dir path)' are interpreted as `(rec dir path)'.

A plain string maps to -Q ... \"\" in 8.5, and -I ... in 8.4.

Under normal circumstances this list does not need to
contain the Coq standard library or \".\" for the current
directory (see `coq-load-path-include-current').

WARNING: if you use Coq <= 8.4, the meaning of these options is
not the same (-I is for Coq path)."
  :type '(repeat (choice (string :tag "simple directory without path (-Q \"\") in 8.5, -I in 8.4")
                         (list :tag
                               "recursive directory with path (-R ... ...)"
                               (const rec)
                               (string :tag "directory")
                               (string :tag "log path"))
                         (list :tag
                               "recursive directory without recursive import with path (-Q ... ...)"
                               (const recnoimport)
                               (string :tag "directory")
                               (string :tag "log path"))
                         (list :tag
                               "ocamlfind package for Rocq"
                               (const package)
                               (string :tag "name"))
                         (list :tag
                               "compatibility for of -I (-I ... -as ... in coq<=8.4)"
                               (const nonrec)
                               (string :tag "directory")
                               (string :tag "log path"))
                         (list :tag
                               "ocaml path (-I ...)"
                               (const ocamlimport)
                               (string :tag "directory")
                               (string :tag "log path"))))
  :safe 'coq-load-path-safep
  :group 'coq-auto-compile)

(make-variable-buffer-local 'coq-load-path)

(defcustom coq-load-path-include-current t
  "If t, let coqdep search the current directory too.
Should be t for normal users.  If t, pass -Q dir \"\" to coqdep when
processing files in directory \"dir\" in addition to any entries in
`coq-load-path'.

This setting is only relevant with Coq < 8.5."
  :type 'boolean
  :safe 'booleanp
  :group 'coq-auto-compile)

(defun coq-option-of-load-path-entry (entry &optional pre-v85)
  "Translate a single ENTRY from `coq-load-path' into options.
See `coq-load-path' for the possible forms of ENTRY and to which
options they are translated.  Use a non-nil PRE-V85 flag to
request compatibility handling of flags."
  (if pre-v85
      ;; FIXME Which base directory do we expand against? Should the entries of
      ;; load-path just always be absolute?
      ;; NOTE we don't handle 'recnoimport in 8.4, and we don't handle 'nonrec
      ;; in 8.5.
      (pcase entry
        ((or (and (pred stringp) dir) `(ocamlimport ,dir))
         (list "-I" (expand-file-name dir)))
        (`(nonrec ,dir ,alias)
         (list "-I" (expand-file-name dir) "-as" alias))
        ((or `(rec ,dir ,alias) `(,dir ,alias))
         (list "-R" (expand-file-name dir) alias)))
    (pcase entry
      ((and (pred stringp) dir)
       (list "-Q" (expand-file-name dir) ""))
      (`(ocamlimport ,dir)
       (list "-I" (expand-file-name dir)))
      (`(package ,name)
       (list "-package" name))
      (`(recnoimport ,dir ,alias)
       (list "-Q" (expand-file-name dir) alias))
      ((or `(rec ,dir ,alias) `(,dir ,alias))
       (list "-R" (expand-file-name dir) alias)))))

(defun coq-include-options (loadpath &optional current-directory pre-v85)
  "Build the base list of include options for coqc, coqdep and coqtop.
The options list includes all entries from argument LOADPATH
\(which should be `coq-load-path' of the buffer that invoked the
compilation) prefixed with suitable options and (for Coq<8.5), if
`coq-load-path-include-current' is enabled, the directory base of
FILE.  The resulting list is fresh for every call, callers can
append more arguments with `nconc'.

CURRENT-DIRECTORY should be an absolute directory name.  It can be nil if
`coq-load-path-include-current' is nil.

A non-nil PRE-V85 flag requests compatibility handling of flags."
  (unless (coq-load-path-safep loadpath)
    (error "Invalid value in coq-load-path"))
  (when (and pre-v85 coq-load-path-include-current)
    (cl-assert current-directory)
    (push current-directory loadpath))
  (cl-loop for entry in loadpath
           append (coq-option-of-load-path-entry entry pre-v85)))

(defcustom coq-use-project-file t
  "If t, when opening a Coq file read the dominating _CoqProject.
If t, when a Coq file is opened, Proof General will look for a
project file (see `coq-project-filename') somewhere in the
current directory or its parent directories.  If there is one,
its contents are read and used to determine the arguments that
must be given to coqtop.  In particular it sets the load
path (including the -R lib options) (see `coq-load-path')."
  :type 'boolean
  :safe 'booleanp
  :group 'coq)

;; FIXME: should we add "Make" as a valid project name? Maybe only if
;; _xxProject is not present? And/Or if its content seems ok?
;; \\` and \\' avoid matching "_CoqProject~" and such
(defcustom coq-project-file-regexp "\\`\\(_coqproject\\|_rocqproject\\)\\'"
  "The regexp matching file names which PG detects as Coq/Rocq project files.

It is used by `coq--default-project-find-file' in a case insensitive way."
  :type 'string
  :safe 'stringp
  :group 'coq)


(defun coq--default-project-find-file (dir)
  "Default function for `coq-project-filename'.

If DIR contains an acceptable Coq/Rocq project file, return it.  Return
nil otherwise.  See `coq-project-filename'."
  (when (file-directory-p dir)
    (let* ((case-fold-search t) (files (directory-files dir)))
      (cl-find-if (lambda (s) (string-match coq-project-file-regexp s nil)) files))))

(defcustom coq-project-filename 'coq--default-project-find-file
  "Variable containing the function detecting a project file.

See its default value `coq--default-project-find-file' for an example.

The function takes one argument, the name of a directory, and returns
the name of a Coq/Rocq project file it contains if there is one.  Return
nil otherwise.

This is used to detect the Coq project file (using
`locate-dominating-file').  By default we accept _CoqProject and
_RocqProject (and any case-variant of these) without checking Coq/Rocq
version.  If you want something smarter please redefine
`coq-project-filename' directly by using:

\(setq coq-project-filename #\\='my-own-predicate)

About the Coq/Rocq project file (cf. Coq documentation on project files
and \"makefile generation\"):

The Coq project file of a Coq development should contain the arguments
given to Coq_makefile. In particular it contains the -I and -R
options (preferably one per line). If `coq-use-coqproject' is
t (default) the content of this file will be used by Proof General to
infer the `coq-load-path' and the `coq-prog-args' variables that set the
coqtop invocation by Proof General. This is now the recommended way of
configuring the coqtop invocation. Local file variables may still be
used to override the Coq project file\\='s configuration. .dir-locals.el
files also work and override project file settings."
  :type 'function
  :group 'coq)

(defun coq-find-project-file ()
  "Return (BUF ALREADYOPEN) where BUF is the buffer visiting Coq project file.
ALREADYOPEN is t if buffer already existed."
  (when buffer-file-name
    (let* ((projectfiledir
            (locate-dominating-file
             buffer-file-name
             (lambda (f) (funcall coq-project-filename f)))))
      (when projectfiledir
	(let* ((projectfilel (funcall coq-project-filename projectfiledir))
               (projectfile (expand-file-name projectfilel projectfiledir))
	       ;; we store this intermediate result to know if we have to kill
	       ;; the coq project buffer at the end
	       (projectbufferalreadyopen (find-buffer-visiting projectfile))
	       (projectbuffer (or projectbufferalreadyopen
				  (find-file-noselect projectfile t t))))
	  (list projectbuffer projectbufferalreadyopen))))))

;;; The project of a buffer

;; Found from the directory of the file up to the root of the file
;; system, never below.

(defun coq-project--vc-root (dir)
  "Root directory of the version control repository of DIR, or nil.
Any version control system with a root, like Git or Mercurial, see
`vc-handled-backends'; a Git submodule is a repository of its own.
Nil if the root is the home directory or above it: a repository of the
configuration of the user is not a project."
  (let* ((backend (ignore-errors (vc-responsible-backend dir)))
         (root (and backend
                    (ignore-errors (vc-call-backend backend 'root dir)))))
    (when root
      (setq root (file-name-as-directory (expand-file-name root dir)))
      (unless (file-in-directory-p
               (expand-file-name (concat (file-remote-p root) "~/"))
               root)
        root))))

(defun coq-project-file (&optional dir)
  "The dominating Coq project file (_CoqProject) of DIR, or nil.
DIR defaults to `default-directory'.  Nil if `coq-use-project-file' is
nil.  An absolute file name, see `coq-project-filename'."
  (let* ((dir (or dir default-directory))
         (root (and coq-use-project-file
                    (locate-dominating-file
                     dir (lambda (d) (funcall coq-project-filename d))))))
    (and root
         (expand-file-name (funcall coq-project-filename root)
                           (expand-file-name root)))))

(defun coq-project-root (&optional dir)
  "Root directory of the project of the files of DIR, or nil.
DIR defaults to `default-directory'.  The directory of the dominating
Coq project file (_CoqProject), if any and `coq-use-project-file' is
non-nil, see `coq-project-file', or else the root of the version
control repository of DIR, see `coq-project--vc-root'.  As a directory
name."
  (let* ((dir (or dir default-directory))
         (file (coq-project-file dir)))
    (if file
        (file-name-directory file)
      (coq-project--vc-root dir))))

(defun coq-project-id ()
  "Project of the current buffer, shared by the other files of the project.
Its root directory, see `coq-project-root'.  Otherwise the file is a
project of its own: its file name, or the buffer name if it visits no
file.  Two buffers are in the same project if their projects are
`equal'."
  (or (coq-project-root) buffer-file-name (buffer-name)))

(defun coq-project-name (&optional project)
  "Name of PROJECT in messages, by default the one of the current buffer.
Its root directory, or the file if it is a project of its own.  See
`coq-project-id'."
  (let ((project (or project (coq-project-id))))
    (if (directory-name-p project)
        (abbreviate-file-name project)
      (file-name-nondirectory project))))

;; The syntax of project files is that of `rocq makefile'; see "The grammar of
;; _RocqProject" in the Rocq reference manual and lib/coqProject_file.ml.

(defconst coq--project-file-token-regexp
  "[ \t\n\r]+\\|#.*$\\|\"\\(?1:[^\"]*\\)\"\\|\\(?1:[^ \t\n\r#\"][^ \t\n\r#]*\\)\\|\\(?2:\"\\)"
  "Regexp matching one blank, comment or token of a project file.
Group 1 holds the token, group 2 an unterminated string.")

(defconst coq--arg-value-token-regexp "\\(?:[^ ']+\\|'[^']*'?\\)+"
  "Regexp matching one argument, quotes included, in a -arg value.")

(defun coq--project-file-tokenize (contents)
  "Split CONTENTS of a project file into tokens.
A double quote at the start of a token protects blanks and \"#\" up to
the next double quote; there is no escape character."
  (let ((pos 0) (tokens nil))
    (while (string-match coq--project-file-token-regexp contents pos)
      (setq pos (match-end 0))
      (when (match-beginning 2) (error "Unterminated string in project file"))
      (when (match-beginning 1) (push (match-string 1 contents) tokens)))
    (nreverse tokens)))

(defun coq--split-arg-value (value)
  "Split VALUE, the argument of a -arg option, into coqtop arguments."
  (when (cl-oddp (cl-count ?' value))
    (error "Unpaired single quote in -arg value: %S" value))
  (let ((pos 0) (args nil))
    (while (string-match coq--arg-value-token-regexp value pos)
      (setq pos (match-end 0))
      (push (replace-regexp-in-string "'" "" (match-string 0 value) t t) args))
    (nreverse args)))

(defconst coq--makefile-switch-arities
  '(("-R" . 2)
    ("-Q" . 2)
    ("-I" . 1)
    ("-package" . 1)
    ("-arg" . 1)
    ("-opt" . 0)
    ("-byte" . 0)))

(defun coq--read-one-option-from-project-file (switch arity raw-args)
  "Cons SWITCH with ARITY arguments from RAW-ARGS.
If ARITY is nil, return SWITCH."
  (cond
   ((not arity) switch)
   ((< (length raw-args) arity)
    (message "Invalid _CoqProject: not enough arguments for %S" switch)
    switch)
   (t
    (let ((arguments (cl-subseq raw-args 0 arity)))
      (cons switch arguments)))))

(defun coq--read-options-from-project-file (contents)
  "Read options from CONTENTS of _CoqProject.
Returns a mixed list of option-value pairs and strings.  The form
\"-I DIR -as PATH\" of Coq 8.4, refused since, gives (\"-I\" DIR) only,
with a message."
  (let ((raw-args (coq--project-file-tokenize contents))
        (options nil))
    (while raw-args
      (let* ((switch (pop raw-args))
             (arity (cdr (assoc switch coq--makefile-switch-arities))))
        (push (coq--read-one-option-from-project-file switch arity raw-args) options)
        (setq raw-args (nthcdr (or arity 0) raw-args))
        (when (and (equal switch "-I") (equal (car raw-args) "-as"))
          (let ((dir (nth 1 (car options))) (path (nth 1 raw-args)))
            (message "Coq: \"-I %s -as %s\" of Coq 8.4 in the project file \
is ignored, write \"-R %s %s\" or \"-Q %s %s\" instead"
                     dir path dir path dir path))
          (setq raw-args (nthcdr 2 raw-args)))))
    (nreverse options))) ; Order of options is important sometimes (Cf. #7980)

(defun coq--extract-prog-args (options)
  "Extract coqtop arguments from _CoqProject options OPTIONS.
OPTIONS is a list or conses (switch . argument) and strings.
Note that the semantics of the -arg flags in Coq project files
are weird: -arg \"a b\" means pass a and b, separately, to
coqtop.  But -arg \"\\='a b\\='\" means to pass a and b together."
  (let ((args nil))
    ;; Not -byte and -opt: options of rocq makefile, Rocq refuses them.
    (dolist (opt options)
      (pcase opt
        (`("-arg" ,concatenated-args)
         (setq args (append args (coq--split-arg-value concatenated-args))))))
    args))

(defun coq--extract-load-path-1 (option base-directory)
  "Convert one _CoqProject OPTION, relative to BASE-DIRECTORY."
  (pcase option
    (`("-I" ,path)
     (list 'ocamlimport (expand-file-name path base-directory)))
    (`("-package" ,name)
     (list 'package name))
    (`("-R" ,path ,alias)
     (list 'rec (expand-file-name path base-directory) alias))
    (`("-Q" ,path ,alias)
     (list 'recnoimport (expand-file-name path base-directory) alias))))

(defun coq--extract-load-path (options base-directory)
  "Extract LoadPath from _CoqProject options OPTIONS.
OPTIONS is a list or conses (switch . arguments) and strings.
Paths are taken relative to BASE-DIRECTORY."
  (cl-loop for opt in options
           for extracted = (coq--extract-load-path-1 opt base-directory)
           when extracted collect extracted))

;; optional args allow to implement the precedence of dir/file local vars
(defun coq--project-file-error (file err)
  "Report the error ERR in the project FILE, return nil."
  (message "Coq: %s ignored: %s" (abbreviate-file-name file)
           (error-message-string err))
  nil)

(defun coq--read-project-file-safely (contents file)
  "Options of CONTENTS of the project FILE, nil if they cannot be read.
See `coq--read-options-from-project-file'.  Rocq refuses such a file
too: a message tells why."
  (condition-case err (coq--read-options-from-project-file contents)
    (error (coq--project-file-error file err))))

(defun coq-load-project-file-with-avoid (&optional avoidargs avoidpath)
  "Set `coq-prog-args' and `coq-load-path' from _CoqProject.
If AVOIDARGS or AVOIDPATH is set, do not set the corresponding
variable."
  (pcase-let* ((`(,proj-file-buf ,no-kill) (coq-find-project-file)))
    (if (not proj-file-buf)
        (coq-project-file-missing-message)
      (let* ((contents (with-current-buffer proj-file-buf (buffer-string)))
             (proj-file-name (buffer-file-name proj-file-buf))
             (options (coq--read-project-file-safely contents proj-file-name))
             (proj-file-dir (file-name-directory proj-file-name))
             (proj-file-local-dir (or (file-remote-p proj-file-dir 'localname)
                                      proj-file-dir)))
        (unless avoidargs
          (setq coq-prog-args
                (condition-case err (coq--extract-prog-args options)
                  (error (coq--project-file-error proj-file-name err)))))
        (unless avoidpath (setq coq-load-path (coq--extract-load-path options proj-file-local-dir)))
        (let ((msg
               (cond
                ((and avoidpath avoidargs) "Coqtop args and load path")
                (avoidpath "Coqtop load path")
                (avoidargs "Coqtop args")
                (t ""))))
          (message
           "Coq project file detected: %s%s." proj-file-name
           (if (or avoidpath avoidargs)
               (concat "\n(" msg " overridden by dir/file local values)")
             "")))
        (when (bound-and-true-p coq-debug)
          (message "coq-prog-args: %S" coq-prog-args)
          (message "coq-load-path: %S" coq-load-path))
        (unless no-kill (kill-buffer proj-file-buf))))))

(defun coq-load-project-file ()
  "Set `coq-prog-args' and `coq-load-path' according to _CoqProject file.
Obeys `coq-use-project-file'.  Note that if a variable is already set
by dir/file local variables, this function will not override its value.
See `coq-project-filename' to change the name of the project file, and
`coq-use-project-file' to disable this feature."
  (when coq-use-project-file
    ;; Let us reread dir/file local vars, in case the user mmodified them
    (let* ((oldargs (assoc 'coq-prog-args file-local-variables-alist))
           (oldpath (assoc 'coq-load-path file-local-variables-alist)))
      (coq-load-project-file-with-avoid oldargs oldpath))))


(defun coq-load-project-file-rehack ()
  "Reread file/dir local vars and call `coq-load-project-file'.
Does nothing if `coq-use-project-file' is nil."
  (when coq-use-project-file
    ;; Let us reread dir/file local vars, in case the user mmodified them
    (hack-local-variables)
    ;; Useless since coq-load-project-file is in hack-local-variables-hook:
    ;;(coq-load-project-file)
    ))


;; Since coq-project-filename can be set via .dir-locals.el or file
;; variable, `coq-load-project-file' must run only *after* local
;; variables are set.  The `coq-mode' function, which runs before, adds
;; it to the buffer-local `hack-local-variables-hook'.  See
;; www.emacswiki.org/emacs/LocalVariables.

;; NOTE: the coq-prog-arg variable is local to the buffer, and it is
;; re-populated each time coq is launched on this buffer. In other
;; words: this hook is useful for coq files on which coq will not be
;; run.

;; TODO: also read COQBIN somewhere?


(defun coq-toggle-use-project-file ()
  (interactive)
  (setq coq-use-project-file (not coq-use-project-file))
  (when coq-use-project-file (coq-load-project-file-rehack))
  ;; FIXME What should we do when disabling project file? since
  ;; local variables override project file anyway, reading them
  ;; again is useless. Let us do nothing.
  ;;(setq coq-load-path nil)
  ;;(setq coq-prog-args nil)
  )

(defun coq-project-file-missing-message ()
  "Say that the current file has no project file (_CoqProject).
In a repository, suggest `coq-create-project-file'."
  (let ((root (coq-project--vc-root default-directory)))
    (if root
        (message "Coq: no project file (_CoqProject) in %s, M-x \
coq-create-project-file creates one"
                 (abbreviate-file-name root))
      (message "Coq project file not detected."))))

;;; Creating a project file

(defvar coq-project-file-created-hook nil
  "Hook run after `coq-create-project-file' created a project file.
Each function gets the absolute name of the file.  The Coq backends
update their buffers of the project there.")

(defconst coq-project--logical-name-regexp
  "\\`[[:alpha:]_][[:alnum:]_']*\\(?:\\.[[:alpha:]_][[:alnum:]_']*\\)*\\'"
  "Regexp matching a logical name of Rocq: identifiers separated by dots.")

(defun coq-project--default-logical-name (root)
  "Default logical name for the files of the directory ROOT.
The name of ROOT, made an identifier of Rocq."
  (let ((name (replace-regexp-in-string
               "[^[:alnum:]_']" "_"
               (file-name-nondirectory (directory-file-name root)))))
    (if (string-match-p "\\`[[:alpha:]_]" name) name (concat "_" name))))

(defun coq-project--read-logical-name (root)
  "Ask the logical name for the files of ROOT until it is valid.
The answer starts with the default name, see
`coq-project--default-logical-name'; erased, it is the empty name."
  (let* ((default (coq-project--default-logical-name root))
         (prompt (format "Logical name of the files of %s (empty for none): "
                         (abbreviate-file-name root)))
         (name nil))
    (while (not name)
      (let ((answer (string-trim (read-string prompt default))))
        (if (or (string-empty-p answer)
                (string-match-p coq-project--logical-name-regexp answer))
            (setq name answer)
          (setq prompt (format "Not identifiers separated by dots: %s.  \
Logical name (empty for none): "
                               answer)))))
    name))

(defconst coq-project--file-header
  "# Rocq project file.  -*- mode: conf-space -*-
# \"-R DIR NAME\": the file DIR/X/Y.v is the module NAME.X.Y (DIR
# relative to this file); \"-arg OPTION\": option of Rocq.  Read when a
# .v file is opened: after a change, reopen the .v files and restart
# Rocq.  See \"_CoqProject\" in the Rocq reference manual.
"
  "Comments at the start of a project file made by `coq-create-project-file'.
The first line sets the mode of Emacs: `conf-space-mode' shows the
options, strings and comments.")

(defun coq-create-project-file ()
  "Create a project file (_CoqProject) for the files of the current one.
In the root of the repository of the file, or else in its directory.
The project file binds this root to a logical name, which you are asked,
with \"-R . NAME\": the file DIR/FILE.v of the root is the module
NAME.DIR.FILE, and Require finds the files of the project.  With the
empty name, \"-R . \"\"\", it is the module DIR.FILE.  Add the
options of Rocq of the project to the project file, with -arg, see the
Rocq reference manual.  The new file, which explains this in comments,
is shown in another window; Proof General and Rocq read it when a .v
file is opened, so after a change reopen the .v files and restart Rocq.
If a project file already exists, offer to open it instead.  The files
compiled before have other logical names, see
`coq-clean-compiled-files'."
  (interactive)
  (let ((existing (let ((coq-use-project-file t)) (coq-project-file))))
    (if existing
        (when (y-or-n-p (format "Coq: %s is the project file, open it? "
                                (abbreviate-file-name existing)))
          (find-file existing))
      (let* ((dir (file-name-as-directory
                   (expand-file-name
                    (if buffer-file-name (file-name-directory buffer-file-name)
                      default-directory))))
             (root (or (coq-project--vc-root dir) dir))
             (name (coq-project--read-logical-name root))
             (file (expand-file-name "_CoqProject" root)))
        (with-temp-file file
          (insert coq-project--file-header
                  "-R . " (if (string-empty-p name) "\"\"" name) "\n"))
        (run-hook-with-args 'coq-project-file-created-hook file)
        (display-buffer (find-file-noselect file))
        (message "Coq: %s created.  Files compiled before have other \
logical names: M-x coq-clean-compiled-files"
                 (abbreviate-file-name file))))))

(defconst coq-project-menu-entries
  '(["Use project file" coq-toggle-use-project-file
     :style toggle
     :selected (and (boundp 'coq-use-project-file) coq-use-project-file)
     ]
    ["Create Project File" coq-create-project-file
     :help "Create a _CoqProject binding the root of the project to a \
logical name"])
  "Entries of the project file, common to all Coq backends.
A list of menu items, not a submenu: Proof General puts them in its
COQ PROG (ARGS) submenu.")


;;; Setting the Coq program and load path with file variables
;; Formerly coq-local-vars.el.

(defvar coq-prog-name)
(defvar coq-load-path)


(defconst coq-local-vars-doc nil
  "Documentation-only variable.

PROJECT FILE

The recommended way of setting coqtop options (-I, -R and others)
is to use a project file.  See the Coq documentation (\"generating
makefile\") for details.  The default name of the project file is
\"_CoqProject\" (can be configured via `coq-project-filename')
and its content should be a list of options to be given to
Coq_makefile (one option per line).  Here is an example:

-R foo bar
-I foo2
-arg -foo3
...(optionally followed by all .v files to be compiled)

If `coq-use-project-file' is t (default) ProofGeneral reads the
project file and sets coqtop options accordingly (via variable
`coq-load-path' and variable `coq-prog-args').  In this example the
coqtop invocation will be:

coqtop -foo3 -R foo bar -I foo2

FILE VARIABLES

If for some reason you want to avoid or override the project file
method, you can use the file variables.  See Info node `(emacs)File
Variables'.  This feature of Emacs allows to set Emacs variables on a
per-file basis.  File Variables are (usually) written as a list at the
end of the file.

We provide the following feature to help you:

\\[coq-ask-insert-coq-args] sets the options of Rocq in the file
variables of a Coq file without project file by asking you the
directories of its load path and the other options.  It is accessible
in the menu `Coq' -> `COQ PROG (ARGS)' -> `Set Coq Args for this File'.

The Rocq program is not a file variable: they are versioned with the
file, and the Rocq installed differs from one user to the other.  It is
chosen in the menu `Coq' -> `Rocq Version', and saved for the project
in its personal file .dir-locals-2.el, see `coq-set-rocq'.

You should be able to use this feature without reading the rest
of this documentation, which explains how it is used for Coq.  For
more precision, refer to the Emacs info manual at ((Emacs)File
Variables).

In Coq projects involving multiple directories, it is usually
necessary to set the variable `coq-load-path' for each file.  For
example, if the file .../dir/bar/foo.v builds on material in
.../dir/theories/, then one would put the following local
variable section at the end of foo.v:

\(*
*** Local Variables:
*** coq-load-path: ((\"../util\" \"util\") \"../theories\")
*** End:
*)

This way the necessary \"-I\" options are added to all
invocations of `coqtop', `coqdep' and `coqc'.  Note that the
option \"-I\" \"../theories\" is specific to file foo.v.  Setting
`coq-load-path' globally via Emacs Customization is therefore
usually inappropriate.  With this local variables list, Emacs will
set `coq-load-path' only when inside a buffer that visits foo.v.
Other buffers can have their own value of
`coq-load-path' (probably coming from their own local variable
lists).

If you use `make' for the compilation of Coq modules you can set
`coq-compile-command' as local variable.  For instance, if the
makefile is located in \".../dir\", you could set

\(*
*** Local Variables:
*** coq-load-path: (\"../theories\")
*** coq-compile-command: \"make -C .. %p/%o\"
*** End:
*)

This way, if foo.v contains the command \"Require bar.\" then
\"make -C .. .../theories/bar.vo\" will run, just before the
require command is sent to coqtop (assuming that bar.v is found
in .../theories).

\(Note that `coq-compile-command' is quite flexible because of
its use of substitution keys. A file local setting of
`coq-compile-command' should therefore usually not be
necessary.)")


(defun coq-insert-coq-prog-name (progname coqloadpath)
  "Insert or modify the local variables `coq-prog-name' and `coq-load-path'.
Set them to PROGNAME and COQLOADPATH respectively.  These variables
describe the coqtop command to be launched on this file."
  (add-file-local-variable 'coq-prog-name progname)
  (add-file-local-variable 'coq-load-path coqloadpath)
  ;; coq-guess-command-line uses coq-prog-name, so set it
  (make-local-variable 'coq-prog-name)
  (setq coq-prog-name progname)
  (make-local-variable 'coq-load-path)
  (setq coq-load-path coqloadpath))


(defun coq-read-directory (prompt &optional default maynotmatch initialcontent)
  "Ask for (using PROMPT) and return a directory name.
Do not insert the default directory."
  (let*
      ;; read-file-name here because it is convenient to see .v files when
      ;; selecting directories to add to the path. Moreover read-directory-name
      ;; does not seem to exist in fsf emacs?? temporarily disable graphical
      ;; dialog, as read-file-name does not allow to select a directory
      ((current-use-dialog-box use-dialog-box)
       (_dummy (setq use-dialog-box nil))
       (fname (file-name-nondirectory default))
       (dir (file-name-directory default))
       (path
        (read-file-name prompt dir fname (not maynotmatch) initialcontent)))
    (setq use-dialog-box current-use-dialog-box)
    path))

(defun coq-ask-load-path (&optional olddirs)
  "Ask for and return the information to put into `coq-load-path'.
Optional argument OLDDIRS specifies the previous value of `coq-load-path', it
will be used to suggest values to the user."
  (let (loadpath option)
    ;; first suggest previous directories
    (dolist (olddir olddirs)
      (if (y-or-n-p (format "Keep the directory %s? " olddir))
          (setq loadpath (cons olddir loadpath))))
    ;; then ask for more
    (setq option (coq-read-directory
                  "Add directory to the load path (TAB to complete, empty to stop): " ""))
    (while (not (string-equal option ""))
      (setq loadpath (cons option loadpath)) ;reversed
      (setq option (coq-read-directory
                    "Add directory to the load path (TAB to complete, empty to stop): " "")))
    (message "Note: Syntax for option \"-R physicalpath logicalpath\":\ncoq-load-path: ((\"physicalpath\" \"logicalpath\") <other paths>)")
    (reverse loadpath)))

(defun coq-ask-prog-name (&optional oldvalue)
  "Ask for and return the local variables `coq-prog-name'.
These variable describes the coqtop command to be launched on this file.
Optional argument OLDVALUE specifies the previous value of `coq-prog-name', it
will be used to suggest a value to the user."
  (let* ((deflt (or oldvalue "coqtop"))
         (cmd (coq-read-directory
               (concat "coq program name (default \"" oldvalue "\"): ")
               deflt t))
         (cmd (if (string-equal cmd "") oldvalue cmd)))
    (if (and
         (string-match " " cmd)
         (not (y-or-n-p "The prog name contains spaces, are you sure ? ")))
        (coq-ask-prog-name oldvalue) ; retry
      cmd)))


(defun coq-ask-insert-coq-prog-name ()
  "Ask for and insert the local variables `coq-prog-name' and `coq-load-path'.
These variables describe the coqtop command to be launched on this file."
  (interactive)
  (let* ((oldname (local-vars-list-get-safe 'coq-prog-name))
         (oldpath (local-vars-list-get-safe 'coq-load-path))
         (progname (coq-ask-prog-name oldname))
         (loadpath (coq-ask-load-path oldpath)))
    (coq-insert-coq-prog-name progname loadpath)))

(make-obsolete 'coq-ask-insert-coq-prog-name
               "the Rocq program is chosen with `coq-set-rocq', \
the options with `coq-ask-insert-coq-args'"
               "4.6")

(defun coq-ask-insert-coq-args ()
  "Ask the options of Rocq for the current file, set them as file variables.
The directories of its load path, `coq-load-path', and the other
options, `coq-prog-args', in the local variables list at the end of the
file, for this file only.  Not for a file with a project file
\(_CoqProject), which gives the options of its files: offer to open it
instead.  The Rocq program is chosen with `coq-set-rocq', not in a
file variable, versioned with the file."
  (interactive)
  (let ((project-file (coq-project-file)))
    (if project-file
        (when (y-or-n-p (format "Coq: the options of Rocq are those of %s, \
open it? "
                                (abbreviate-file-name project-file)))
          (find-file project-file))
      (let* ((loadpath (coq-ask-load-path
                        (local-vars-list-get-safe 'coq-load-path)))
             (args (split-string-and-unquote
                    (read-string
                     "Other options of Rocq (empty for none): "
                     (combine-and-quote-strings
                      (local-vars-list-get-safe 'coq-prog-args))))))
        (if loadpath
            (add-file-local-variable 'coq-load-path loadpath)
          (delete-file-local-variable 'coq-load-path))
        (if args
            (add-file-local-variable 'coq-prog-args args)
          (delete-file-local-variable 'coq-prog-args))
        (setq-local coq-load-path loadpath)
        (setq-local coq-prog-args args)))))

(provide 'coq-project)
(provide 'coq-local-vars)               ; compatibility, see coq-local-vars.el

;;; coq-project.el ends here
