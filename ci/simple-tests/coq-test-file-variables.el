;;; coq-test-file-variables.el --- Test the file variables of Coq  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; Test the priority of the file variables (and directory variables)
;; over the project file (_CoqProject, _RocqProject) for
;; `coq-load-path' and `coq-prog-args', and the choice of the Coq
;; programs by `coq-pg-detect-programs', run just before starting Coq:
;; detected when the options are nil, otherwise kept, and never
;; changed by Proof General (#869).  Coq is not started.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)

(require 'ert)
(require 'cl-lib)

(defvar coq-load-path)
(defvar coq-prog-args)
(defvar coq-prog-name)
(defvar coq-compiler)
(defvar coq-dependency-analyzer)
(defvar coq--detected-compiler)
(defvar coq--detected-dependency-analyzer)
(defvar proof-prog-name)
(defvar proof-prog-name-ask)

(declare-function coq-pg-detect-programs "coq")
(declare-function coq-ask-insert-coq-args "coq-project")
(declare-function coq-autodetect-progname "coq-mode")
(declare-function coq--compiler "coq-system")
(declare-function coq--dependency-analyzer "coq-system")


;;; utility functions

(defmacro coq-test-file-variables-with-file (project local-variables &rest body)
  "Run BODY in a buffer visiting a Coq file, with PROJECT and LOCAL-VARIABLES.
PROJECT is the content of a _RocqProject file next to it, or nil for
none.  LOCAL-VARIABLES is a list of strings \"VAR: VALUE\" for the
Local Variables section of the file.  The variable `dir' is bound to
the directory of the file in BODY."
  (declare (indent 2) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "file_variables" t)))
          (file (expand-file-name "a.v" dir))
          (enable-local-variables :all)
          (local-variables ,local-variables)
          buffer)
     (unwind-protect
         (progn
           (when ,project
             (with-temp-file (expand-file-name "_RocqProject" dir)
               (insert ,project)))
           (with-temp-file file
             (insert "Definition x := 0.\n")
             (when local-variables
               (insert "(* Local Variables: *)\n")
               (dolist (var local-variables)
                 (insert "(* " var " *)\n"))
               (insert "(* End: *)\n")))
           (find-file file)
           (setq buffer (current-buffer))
           ,@body)
       (when buffer
         (with-current-buffer buffer
           (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defmacro coq-test-file-variables-detect (&rest body)
  "Run `coq-pg-detect-programs' then BODY, restoring the global options."
  (declare (indent 0) (debug t))
  `(let ((proof-prog-name proof-prog-name)
         (proof-prog-name-ask proof-prog-name-ask)
         (coq-compiler coq-compiler)
         (coq-dependency-analyzer coq-dependency-analyzer)
         (coq--detected-compiler coq--detected-compiler)
         (coq--detected-dependency-analyzer coq--detected-dependency-analyzer)
         (coq-prog-name coq-prog-name))
     ,@body))

(defmacro coq-test-file-variables-with-progs (&rest body)
  "Run BODY with fake coqtop, coqc and coqdep in a temporary directory.
They do not obey the Rocq command line interface.  In BODY, `progdir'
is bound to their directory, which is not in `exec-path'."
  (declare (indent 0) (debug t))
  `(let ((progdir (file-name-as-directory (make-temp-file "progdir" t))))
     (unwind-protect
         (progn
           (dolist (prog '("coqtop" "coqc" "coqdep"))
             (let ((file (expand-file-name prog progdir)))
               (with-temp-file file
                 (insert "#!/bin/sh\nexit 0\n"))
               (set-file-modes file #o755)))
           ,@body)
       (delete-directory progdir t))))

(defconst coq-test-file-variables-project
  "-R theories Foo\n-arg -w -arg all\n"
  "Project file of the tests.")


;;; tests

(ert-deftest coq-test-file-variables-project-file ()
  "Without file variables, the project file sets the load path and the args."
  (coq-test-file-variables-with-file coq-test-file-variables-project nil
    (should (equal coq-load-path
                   `((rec ,(expand-file-name "theories" dir) "Foo"))))
    (should (equal coq-prog-args '("-w" "all")))))

(ert-deftest coq-test-file-variables-over-project-file ()
  "File variables have priority over the project file, one by one."
  (coq-test-file-variables-with-file coq-test-file-variables-project
      '("coq-load-path: ((\"lib\" \"Bar\"))")
    (should (equal coq-load-path '(("lib" "Bar"))))
    (should (equal coq-prog-args '("-w" "all"))))
  (coq-test-file-variables-with-file coq-test-file-variables-project
      '("coq-prog-args: (\"-type-in-type\")")
    (should (equal coq-load-path
                   `((rec ,(expand-file-name "theories" dir) "Foo"))))
    (should (equal coq-prog-args '("-type-in-type"))))
  (coq-test-file-variables-with-file coq-test-file-variables-project
      '("coq-load-path: ((\"lib\" \"Bar\"))"
        "coq-prog-args: (\"-type-in-type\")")
    (should (equal coq-load-path '(("lib" "Bar"))))
    (should (equal coq-prog-args '("-type-in-type")))))

(ert-deftest coq-test-file-variables-dir-locals ()
  "Directory variables also have priority over the project file."
  (coq-test-file-variables-with-file coq-test-file-variables-project nil
    (with-temp-file (expand-file-name ".dir-locals.el" dir)
      (insert "((coq-mode . ((coq-prog-args . (\"-type-in-type\")))))\n"))
    (revert-buffer t t)
    (should (equal coq-prog-args '("-type-in-type")))
    (should (equal coq-load-path
                   `((rec ,(expand-file-name "theories" dir) "Foo"))))))

(ert-deftest coq-test-file-variables-prog-name-detected ()
  "By default, the Coq program is detected just before starting Coq.
`coq-prog-name' is left nil."
  (coq-test-file-variables-with-file nil nil
    (coq-test-file-variables-detect
      (setq coq-prog-name nil)
      (setq proof-prog-name "not-a-coq-program")
      (coq-pg-detect-programs)
      (should (equal proof-prog-name (coq-autodetect-progname)))
      (should-not coq-prog-name))))

(ert-deftest coq-test-file-variables-prog-name-asked ()
  "The Coq program given by the user with `proof-prog-name-ask' is kept.
It is used for this session only: `coq-prog-name' is left nil."
  (coq-test-file-variables-with-file nil nil
    (coq-test-file-variables-detect
      (setq coq-prog-name nil)
      (setq proof-prog-name-ask t)
      (setq proof-prog-name "/asked/rocq")
      (coq-pg-detect-programs)
      (should (equal proof-prog-name "/asked/rocq"))
      (should-not coq-prog-name))))

(ert-deftest coq-test-file-variables-prog-name-customized ()
  "A customized Coq program is kept."
  (coq-test-file-variables-with-file nil nil
    (coq-test-file-variables-detect
      (let ((customized (get 'coq-prog-name 'customized-value)))
        (unwind-protect
            (progn
              ;; like `customize-set-variable', without saving
              (put 'coq-prog-name 'customized-value '("/customized/rocq"))
              (setq coq-prog-name "/customized/rocq")
              (coq-pg-detect-programs)
              (should (equal proof-prog-name "/customized/rocq"))
              (should (equal coq-prog-name "/customized/rocq")))
          (put 'coq-prog-name 'customized-value customized))))))

(ert-deftest coq-test-file-variables-prog-name-setq ()
  "A Coq program set with `setq' is kept and not overwritten (#869).
It is set after the file was opened, when `coq-pg-setup' had already
set `proof-prog-name'."
  (coq-test-file-variables-with-file nil nil
    (coq-test-file-variables-detect
      (setq coq-prog-name "/setq/coqtop")
      (coq-pg-detect-programs)
      (should (equal proof-prog-name "/setq/coqtop"))
      (should (equal coq-prog-name "/setq/coqtop")))))

(ert-deftest coq-test-file-variables-prog-name-local ()
  "The Coq program and the compilers given by file variables are kept."
  (coq-test-file-variables-with-progs
    (let ((prog (expand-file-name "coqtop" progdir)))
      (coq-test-file-variables-with-file nil
          (list (format "coq-prog-name: %S" prog)
                "coq-compiler: \"/local/coqc\""
                "coq-dependency-analyzer: \"/local/coqdep\"")
        (coq-test-file-variables-detect
          (coq-pg-detect-programs)
          (should (equal proof-prog-name prog))
          (should (equal coq-prog-name prog))
          (should (equal coq-compiler "/local/coqc"))
          (should (equal coq-dependency-analyzer "/local/coqdep"))
          (should (equal (coq--compiler) "/local/coqc"))
          (should (equal (coq--dependency-analyzer) "/local/coqdep")))))))

(ert-deftest coq-test-file-variables-compilers-follow-prog-name ()
  "Without settings, coqc and coqdep are taken next to the Coq program.
The options themselves stay nil."
  (coq-test-file-variables-with-progs
    (coq-test-file-variables-with-file nil nil
      (coq-test-file-variables-detect
        (setq coq-prog-name (expand-file-name "coqtop" progdir))
        (setq coq-compiler nil)
        (setq coq-dependency-analyzer nil)
        (coq-pg-detect-programs)
        (should (equal (coq--compiler) (expand-file-name "coqc" progdir)))
        (should (equal (coq--dependency-analyzer)
                       (expand-file-name "coqdep" progdir)))
        (should-not coq-compiler)
        (should-not coq-dependency-analyzer)))))

;;; setting the options in file variables

(ert-deftest coq-test-file-variables-ask-args ()
  "`coq-ask-insert-coq-args' writes the options in file variables.
Not the Rocq program.  Asked again, the previous ones are proposed, and
those emptied are removed."
  (coq-test-file-variables-with-file nil nil
    (let ((asked nil))
      (cl-letf (((symbol-function 'coq-ask-load-path)
                 (lambda (&optional old)
                   (push old asked)
                   '(("lib" "Bar"))))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional initial &rest _)
                   (push initial asked)
                   "-w all")))
        (coq-ask-insert-coq-args))
      (should (equal asked '("" nil)))
      (should (equal coq-load-path '(("lib" "Bar"))))
      (should (equal coq-prog-args '("-w" "all")))
      (should (string-match-p "coq-load-path: ((\"lib\" \"Bar\"))"
                              (buffer-string)))
      (should (string-match-p "coq-prog-args: (\"-w\" \"all\")"
                              (buffer-string)))
      (should-not (string-match-p "coq-prog-name" (buffer-string)))
      (setq asked nil)
      (cl-letf (((symbol-function 'coq-ask-load-path)
                 (lambda (&optional old)
                   (push old asked)
                   nil))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional initial &rest _)
                   (push initial asked)
                   "")))
        (coq-ask-insert-coq-args))
      (should (equal asked '("-w all" (("lib" "Bar")))))
      (should-not coq-load-path)
      (should-not coq-prog-args)
      (should-not (string-match-p "coq-load-path\\|coq-prog-args"
                                  (buffer-string))))))

(ert-deftest coq-test-file-variables-ask-args-project-file ()
  "`coq-ask-insert-coq-args' asks nothing for a file with a project file.
It offers to open the project file instead."
  (coq-test-file-variables-with-file coq-test-file-variables-project nil
    (let ((text (buffer-string)))
      (cl-letf (((symbol-function 'coq-ask-load-path)
                 (lambda (&rest _) (error "Asked")))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (error "Asked")))
                ((symbol-function 'y-or-n-p) #'ignore))
        (coq-ask-insert-coq-args))
      (should (equal (buffer-string) text))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (let ((project (save-window-excursion
                         (coq-ask-insert-coq-args)
                         (current-buffer))))
          (unwind-protect
              (should (equal (buffer-file-name project)
                             (expand-file-name "_RocqProject" dir)))
            (kill-buffer project)))))))

(provide 'coq-test-file-variables)

;;; coq-test-file-variables.el ends here
