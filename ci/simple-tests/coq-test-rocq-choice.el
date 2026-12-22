;;; coq-test-rocq-choice.el --- Test the choice of Rocq  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; Test the choice of the Rocq of a project, see
;; coq-prog.el: the candidates, their labels and versions, the
;; project of a buffer, the menu items, and for Proof General
;; `coq-set-rocq' and `coq-pg-detect-programs'.  Coq is not started:
;; the Rocq programs are fake ones.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)

(require 'ert)
(require 'cl-lib)
(require 'coq-prog)
(require 'coq)

(defvar coq-prog-name)
(defvar coq-use-project-file)
(defvar coq-prog--candidates)
(defvar coq-prog--path-progs)
(defvar coq-prog--designated)
(defvar coq-prog--versions)
(defvar coq-prog--project-progs)
(defvar proof-prog-name)

(declare-function coq-prog--opam "coq-prog")
(declare-function coq-pg-detect-programs "coq")

(defmacro coq-test-rocq-choice (&rest body)
  "Run BODY with fresh caches and choices, and a temporary directory.
In BODY, `dir' is bound to the directory, removed at the end."
  (declare (indent 0) (debug t))
  `(let ((dir (file-name-as-directory (make-temp-file "rocq-choice" t)))
         (coq-prog--candidates nil)
         (coq-prog--path-progs nil)
         (coq-prog--designated nil)
         (coq-prog--versions (make-hash-table :test #'equal))
         (coq-prog--project-progs (make-hash-table :test #'equal))
         (coq-prog-name nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory dir t))))

(defun coq-test-rocq-choice-program (file &optional version)
  "Make the fake program FILE, printing VERSION with --version.
Create its directory if needed.  Return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert "#!/bin/sh\n")
    (when version
      (insert (format "echo 'The Rocq Prover, version %s'\n" version))))
  (set-file-modes file #o755)
  file)

(defmacro coq-test-rocq-choice-visit (file &rest body)
  "Run BODY in a buffer visiting FILE, killed at the end."
  (declare (indent 1) (debug t))
  `(let ((buffer (find-file-noselect ,file)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer))))


(ert-deftest coq-test-rocq-choice-label ()
  "The label of a Rocq is its opam switch, or its file name."
  (should (equal (coq-prog-label "/home/u/.opam/rocq-9.0/bin/rocq")
                 "rocq-9.0"))
  (should (equal (coq-prog-label "/home/u/dev/_opam/bin/rocq") "dev"))
  (should (equal (coq-prog-label "/usr/bin/coqtop") "coqtop"))
  (should (equal (coq-prog-label "/opt/rocq/build/rocq") "rocq")))

(ert-deftest coq-test-rocq-choice-label-windows ()
  "On MS Windows, the opam root is opam and the programs end with .exe."
  (let ((exec-suffixes '(".exe" "")))
    (should (equal (coq-prog-label
                    "c:/Users/u/AppData/Local/opam/rocq-9.0/bin/rocq.exe")
                   "rocq-9.0"))
    (should (equal (coq-prog-label "c:/rocq/bin/coqtop.exe") "coqtop"))
    (should (equal (coq-prog-label "c:/rocq/rocq.EXE") "rocq"))))

(ert-deftest coq-test-rocq-choice-exe ()
  "The programs of an installation are found with their suffix, like .exe.
Its Rocq, and its version."
  (coq-test-rocq-choice
    (let ((exec-suffixes '(".exe" ""))
          (bin (expand-file-name "switch/bin/" dir)))
      (coq-test-rocq-choice-program (expand-file-name "rocq.exe" bin) "9.1.0")
      (should (equal (coq-prog--program-in bin)
                     (expand-file-name "rocq.exe" bin)))
      (should (equal (coq-prog-version (expand-file-name "rocq.exe" bin))
                     "9.1.0"))
      ;; a directory is not a program
      (make-directory (expand-file-name "coqtop" bin))
      (should (equal (coq-prog-executable-in '("coqtop" "rocq") bin)
                     (expand-file-name "rocq.exe" bin))))))

(ert-deftest coq-test-rocq-choice-candidates ()
  "The candidates: designated ones, opam switches, the one of `exec-path'.
Each executable once, even through a link."
  (coq-test-rocq-choice
    (let* ((root (expand-file-name "opam/" dir))
           (switch (coq-test-rocq-choice-program
                    (expand-file-name "rocq-9.2/bin/rocq" root)))
           (local (coq-test-rocq-choice-program
                   (expand-file-name "proj/_opam/bin/coqtop" dir)))
           (path-bin (expand-file-name "path/" dir))
           (designated (coq-test-rocq-choice-program
                        (expand-file-name "other/rocq" dir)))
           (exec-path (list path-bin)))
      (make-directory path-bin)
      ;; the Rocq of exec-path is a link to the one of the switch
      (make-symbolic-link switch (expand-file-name "rocq" path-bin))
      (cl-letf (((symbol-function 'coq-prog--opam)
                 (lambda (&rest args)
                   (if (equal args '("var" "root"))
                       (list (directory-file-name root))
                     (list "rocq-9.2" "empty-switch"
                           (expand-file-name "proj" dir))))))
        (should (equal (coq-prog-candidates)
                       `(("rocq-9.2" . ,switch) ("proj" . ,local))))
        (push designated coq-prog--designated)
        (should (equal (car (coq-prog-candidates))
                       (cons (abbreviate-file-name designated) designated)))
        ;; cached until looked for again
        (coq-test-rocq-choice-program
         (expand-file-name "rocq-9.3/bin/rocq" root))
        (should (= (length (coq-prog-candidates)) 3))))))

(defun coq-test-rocq-choice-script (file script)
  "Make the shell script FILE running SCRIPT.  Return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert "#!/bin/sh\n" script "\n"))
  (set-file-modes file #o755)
  file)

(ert-deftest coq-test-rocq-choice-buffer-path ()
  "The Rocq of `exec-path' is the one of the buffer.
`exec-path' may be buffer-local, set by envrc for instance."
  (coq-test-rocq-choice
    (let* ((rocq-a (coq-test-rocq-choice-program
                    (expand-file-name "a/bin/rocq" dir)))
           (rocq-b (coq-test-rocq-choice-program
                    (expand-file-name "b/bin/rocq" dir)))
           (exec-path nil)
           (in-buffer
            (lambda (rocq)
              (with-temp-buffer
                (setq-local exec-path (list (file-name-directory rocq)))
                (coq-prog-candidates)))))
      (cl-letf (((symbol-function 'coq-prog--opam) #'ignore))
        (should (equal (funcall in-buffer rocq-a)
                       `(("rocq (exec-path)" . ,rocq-a))))
        (should (equal (funcall in-buffer rocq-b)
                       `(("rocq (exec-path)" . ,rocq-b))))
        (should (equal (funcall in-buffer rocq-a)
                       `(("rocq (exec-path)" . ,rocq-a))))
        (should-not (coq-prog-candidates))))))

(ert-deftest coq-test-rocq-choice-buffer-environment ()
  "The programs run with the `exec-path' and `process-environment' of
the buffer, which may be buffer-local, set by envrc for instance."
  (coq-test-rocq-choice
    (let ((bin (expand-file-name "bin/" dir))
          (exec-path nil))
      (coq-test-rocq-choice-script (expand-file-name "opam" bin)
                                   "echo \"switch-of-$COQ_TEST_PROJECT\"")
      (with-temp-buffer
        (setq-local exec-path (list bin))
        (setq-local process-environment
                    (cons "COQ_TEST_PROJECT=a" process-environment))
        (should (equal (coq-prog-process-lines "opam") '("switch-of-a")))
        (should (equal (coq-prog--opam "switch" "list" "--short")
                       '("switch-of-a"))))
      ;; not found with the global `exec-path'
      (should-not (coq-prog-process-lines "opam"))
      (should-not (coq-prog--opam "switch" "list" "--short")))))

(ert-deftest coq-test-rocq-choice-version ()
  "The version of a Rocq is the one printed by the rocq next to it."
  (coq-test-rocq-choice
    (let ((rocq (coq-test-rocq-choice-program
                 (expand-file-name "bin/rocq" dir) "9.1.0")))
      (should (equal (coq-prog-version rocq) "9.1.0"))
      (should (equal (coq-prog-describe "mine" rocq) "mine (Rocq 9.1.0)"))
      (should (equal (coq-prog-describe "mine" rocq (lambda (_) ", more"))
                     "mine (Rocq 9.1.0), more"))
      (should-not (coq-prog-version (expand-file-name "nothing/rocq" dir))))))

(ert-deftest coq-test-rocq-choice-project ()
  "The files under the same project file are in the same project.
A file without project file is a project of its own."
  (coq-test-rocq-choice
    (let ((project (expand-file-name "p/" dir)))
      (make-directory (expand-file-name "sub" project) t)
      (write-region "" nil (expand-file-name "_CoqProject" project))
      (make-directory (expand-file-name "alone" dir))
      (let ((a (coq-test-rocq-choice-visit (expand-file-name "a.v" project)
                 (coq-project-id)))
            (b (coq-test-rocq-choice-visit (expand-file-name "sub/b.v" project)
                 (coq-project-id)))
            (c-file (expand-file-name "alone/c.v" dir)))
        (should (equal a project))
        (should (equal b project))
        (coq-test-rocq-choice-visit c-file
          (should (equal (coq-project-id) c-file))
          (should (equal (coq-project-name) "c.v")))
        (coq-test-rocq-choice-visit (expand-file-name "a.v" project)
          (let ((coq-use-project-file nil))
            (should (equal (coq-project-id)
                           (expand-file-name "a.v" project)))))))))

(ert-deftest coq-test-rocq-choice-project-vc ()
  "Without project file, the project is the repository of the file.
Of any version control system, a Git submodule is one of its own.  Not
the home directory, and a project file comes first.  Saved there."
  (coq-test-rocq-choice
    (let ((git (expand-file-name "git/" dir))
          (hg (expand-file-name "hg/" dir))
          (home (expand-file-name "home/" dir))
          (rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir)))
          (enable-local-variables :all))
      (dolist (d '("git/.git" "git/sub" "git/lib" "git/p" "hg/.hg"
                   "home/.git" "home/w"))
        (make-directory (expand-file-name d dir) t))
      (write-region "gitdir: ../.git/modules/lib\n" nil
                    (expand-file-name "lib/.git" git))
      (write-region "" nil (expand-file-name "p/_CoqProject" git))
      (should (equal (coq-project-root (expand-file-name "sub/" git)) git))
      (should (equal (coq-project-root (expand-file-name "lib/" git))
                     (expand-file-name "lib/" git)))
      (should (equal (coq-project-root (expand-file-name "p/" git))
                     (expand-file-name "p/" git)))
      (should (equal (coq-project-root hg) hg))
      (should-not (coq-project-root dir))
      (let ((process-environment (cons (concat "HOME=" home)
                                       process-environment)))
        (should-not (coq-project-root (expand-file-name "w/" home)))
        (coq-test-rocq-choice-visit (expand-file-name "w/b.v" home)
          (should (equal (coq-project-id) buffer-file-name))))
      (coq-test-rocq-choice-visit (expand-file-name "sub/a.v" git)
        (should (equal (coq-project-id) git))
        (should-not (coq-prog--no-save git))
        (coq-prog-save rocq))
      (should (file-exists-p (expand-file-name ".dir-locals-2.el" git)))
      (coq-test-rocq-choice-visit (expand-file-name "b.v" git)
        (should (equal coq-prog-name rocq))))))

(ert-deftest coq-test-rocq-choice-set ()
  "`coq-set-rocq' chooses the Rocq of the project, before `coq-prog-name'.
Without Coq running, nothing stops."
  (coq-test-rocq-choice
    (let ((rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir)))
          (other (coq-test-rocq-choice-program (expand-file-name "b/rocq" dir))))
      (coq-test-rocq-choice-visit (expand-file-name "x.v" dir)
        (setq-local coq-prog-name other)
        (should (equal (coq-prog-of-project) other))
        (coq-set-rocq rocq)
        (should (equal (coq-project-prog) rocq))
        (should (equal (coq-prog-of-project) rocq)))
      ;; another file, another project
      (coq-test-rocq-choice-visit (expand-file-name "y.v" dir)
        (should-not (coq-project-prog))))))

(ert-deftest coq-test-rocq-choice-detect ()
  "Proof General starts the Rocq of the project; an answer to
`proof-prog-name-ask' becomes the Rocq of the project."
  (coq-test-rocq-choice
    (let ((rocq (coq-test-rocq-choice-program (expand-file-name "a/coqtop" dir)))
          (asked (coq-test-rocq-choice-program
                  (expand-file-name "b/coqtop" dir)))
          (proof-prog-name proof-prog-name))
      (coq-test-rocq-choice-visit (expand-file-name "x.v" dir)
        (cl-letf (((symbol-function 'coq-prog-args) #'ignore))
          (setq-local coq-prog-name "/elsewhere/coqtop")
          (coq-set-project-prog (coq-project-id) rocq)
          (let ((proof-prog-name-ask nil))
            (coq-pg-detect-programs)
            (should (equal proof-prog-name rocq)))
          (let ((proof-prog-name-ask t))
            (setq proof-prog-name asked)
            (coq-pg-detect-programs)
            (should (equal proof-prog-name asked))
            (should (equal (coq-project-prog) asked))))))))

(ert-deftest coq-test-rocq-choice-menu ()
  "The menu items: the current Rocq selected, the unusable inactive."
  (coq-test-rocq-choice
    (let* ((rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir)))
           (other (coq-test-rocq-choice-program (expand-file-name "b/rocq" dir)))
           (coq-prog--designated (list rocq other))
           (chosen nil)
           (items (cl-letf (((symbol-function 'coq-prog--opam) #'ignore))
                    (let ((exec-path nil)
                          (default-directory dir))
                      (coq-prog-menu-items
                       rocq (lambda (program) (setq chosen program))
                       (lambda (program) (equal program rocq))))))
           (first (nth 0 items))
           (second (nth 1 items)))
      (should (= (length items) 7))
      ;; saving the current Rocq, in a buffer of no project
      (should-not (plist-get (append (seq-drop (car (last items)) 2) nil)
                             :active))
      (should (plist-get (append (seq-drop first 2) nil) :selected))
      (should (plist-get (append (seq-drop first 2) nil) :active))
      (should-not (plist-get (append (seq-drop second 2) nil) :selected))
      (should-not (plist-get (append (seq-drop second 2) nil) :active))
      (funcall (aref first 1))
      (should (equal chosen rocq)))))

;; Note: the buffer of `coq-test-rocq-choice-menu' visits no file and
;; its directory is in no repository: its project has no directory,
;; nothing to save.

(defun coq-test-rocq-choice-settings (file)
  "The directory variables of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (read (current-buffer))))

(ert-deftest coq-test-rocq-choice-save ()
  "`coq-save-rocq' saves the Rocq in the personal file of the project.
The other settings are kept, and the files of the project use it."
  (skip-unless (not (version< emacs-version "26")))
  (coq-test-rocq-choice
    (let* ((rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir)))
           (project (expand-file-name "p/" dir))
           (file (expand-file-name ".dir-locals-2.el" project))
           (enable-local-variables :all))
      (make-directory (expand-file-name "sub" project) t)
      (write-region "" nil (expand-file-name "_CoqProject" project))
      (write-region ";; mine\n((nil . ((fill-column . 70)))
 (coq-mode . ((coq-prog-name . \"/old/rocq\") (coq-prog-args . (\"-w\")))))"
                    nil file)
      ;; older: Emacs reads the directory variables again only if
      ;; their modification time changes, saved in the same tick of
      ;; the clock it would not
      (set-file-times file (time-subtract nil 60))
      (coq-test-rocq-choice-visit (expand-file-name "a.v" project)
        (coq-set-rocq rocq)
        (coq-save-rocq))
      (let ((settings (coq-test-rocq-choice-settings file)))
        (should (equal (alist-get 'nil settings) '((fill-column . 70))))
        (should (equal (alist-get 'coq-mode settings)
                       `((coq-prog-name . ,rocq) (coq-prog-args "-w")))))
      ;; the next session, without choice
      (clrhash coq-prog--project-progs)
      (coq-test-rocq-choice-visit (expand-file-name "sub/b.v" project)
        (should (equal coq-prog-name rocq))
        (should (equal (coq-prog-of-project) rocq))))))

(ert-deftest coq-test-rocq-choice-save-alone ()
  "The Rocq of a file without project file is not saved.
Its directory variables would apply to every Coq file below."
  (skip-unless (not (version< emacs-version "26")))
  (coq-test-rocq-choice
    (let ((rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir))))
      (coq-test-rocq-choice-visit (expand-file-name "x.v" dir)
        (should-error (coq-prog-save rocq) :type 'user-error)
        (let ((item (car (last (cl-letf (((symbol-function 'coq-prog--opam)
                                          #'ignore))
                                 (let ((exec-path nil))
                                   (coq-prog-menu-items rocq #'ignore)))))))
          (should-not (plist-get (append (seq-drop item 2) nil) :active))
          (should (string-match-p "No project file"
                                  (plist-get (append (seq-drop item 2) nil)
                                             :help)))))
      (should-not (file-exists-p (expand-file-name ".dir-locals-2.el" dir))))))

(ert-deftest coq-test-rocq-choice-save-checks ()
  "Saving asks before hiding the directory variables of a parent.
A file that is not a list of settings is not changed."
  (skip-unless (not (version< emacs-version "26")))
  (coq-test-rocq-choice
    (let* ((rocq (coq-test-rocq-choice-program (expand-file-name "a/rocq" dir)))
           (project (expand-file-name "p/" dir))
           (file (expand-file-name ".dir-locals-2.el" project))
           (asked nil))
      (make-directory project)
      (write-region "" nil (expand-file-name "_CoqProject" project))
      (write-region "((nil . ((fill-column . 70))))" nil
                    (expand-file-name ".dir-locals.el" dir))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_prompt) (setq asked t) nil)))
        (should-error (coq-prog-save rocq project) :type 'user-error))
      (should asked)
      (should-not (file-exists-p file))
      (write-region "((nil . " nil file)
      (should-error (coq-prog-save rocq project) :type 'user-error)
      (should (equal (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string))
                     "((nil . ")))))

(provide 'coq-test-rocq-choice)

;;; coq-test-rocq-choice.el ends here
