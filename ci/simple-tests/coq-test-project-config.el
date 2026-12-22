;;; coq-test-project-config.el --- Test creating a project file and cleaning -*- lexical-binding: t; -*-
;;
;; This file is part of Proof General.
;;
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; `coq-create-project-file', `coq-clean-compiled-files' and the
;; suggestion of cleaning when Rocq refuses a compiled file.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)
(require 'coq-system)
(require 'coq-compile-common)
(require 'ert)

(defmacro coq-test-project-config-in-dir (&rest body)
  "Run BODY with `default-directory' a new temporary directory."
  (declare (indent 0) (debug t))
  `(let ((default-directory
          (file-name-as-directory (make-temp-file "coq-project-config" t))))
     (unwind-protect (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer)
                    (file-in-directory-p (buffer-file-name buffer)
                                         default-directory))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory default-directory t))))

(defun coq-test-project-config-created (line)
  "Check the _CoqProject just created: comments, then LINE.
It is shown in a buffer, and it parses as without the comments."
  (let ((contents (with-temp-buffer
                    (insert-file-contents "_CoqProject")
                    (buffer-string))))
    (should (equal contents (concat coq-project--file-header line)))
    (should (eq (buffer-local-value
                 'major-mode (find-buffer-visiting (expand-file-name "_CoqProject")))
                'conf-space-mode))
    (should (equal (coq--read-options-from-project-file contents)
                   (coq--read-options-from-project-file line)))
    contents))

(defun coq-test-project-config-touch (&rest files)
  "Create the empty FILES, and their directories."
  (dolist (file files)
    (make-directory (or (file-name-directory (expand-file-name file))
                        default-directory)
                    t)
    (write-region "" nil file nil 'silent)))

;;; Creating a project file

(ert-deftest coq-project-default-logical-name ()
  (should (equal (coq-project--default-logical-name "/a/mon-projet/")
                 "mon_projet"))
  (should (equal (coq-project--default-logical-name "/a/Foo_1/") "Foo_1"))
  (should (equal (coq-project--default-logical-name "/a/2024/") "_2024"))
  (dolist (name '("Foo" "Foo.Bar" "_x" "a'" "été.Ça"))
    (should (string-match-p coq-project--logical-name-regexp name)))
  (dolist (name '("" "1a" "Foo." ".Foo" "Foo..Bar" "a-b" "a b"))
    (should-not (string-match-p coq-project--logical-name-regexp name))))

(ert-deftest coq-project-create-file ()
  "The project file binds the directory, the hook gets it."
  (coq-test-project-config-in-dir
    (let ((answers '("1bad" "Good.Name"))
          (created nil)
          (coq-project-file-created-hook nil))
      (add-hook 'coq-project-file-created-hook
                (lambda (file) (push file created)))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "a.v"))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (pop answers))))
          (coq-create-project-file))
        (setq buffer-file-name nil))
      (should (null answers))
      (should (equal created (list (expand-file-name "_CoqProject"))))
      ;; It parses as expected.
      (should (equal (coq--extract-load-path
                      (coq--read-options-from-project-file
                       (coq-test-project-config-created "-R . Good.Name\n"))
                      default-directory)
                     (list (list 'rec (expand-file-name ".") "Good.Name")))))))

(ert-deftest coq-project-create-file-default-name ()
  "The answer starts with the default name."
  (coq-test-project-config-in-dir
    (let ((coq-project-file-created-hook nil))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "a.v"))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt initial &rest _) initial)))
          (coq-create-project-file))
        (setq buffer-file-name nil))
      (coq-test-project-config-created
       (format "-R . %s\n"
               (coq-project--default-logical-name default-directory))))))

(ert-deftest coq-project-create-file-empty-name ()
  "The empty name gives -R . \"\"."
  (coq-test-project-config-in-dir
    (let ((coq-project-file-created-hook nil))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "a.v"))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " ")))
          (coq-create-project-file))
        (setq buffer-file-name nil))
      (should (equal (coq--extract-load-path
                      (coq--read-options-from-project-file
                       (coq-test-project-config-created "-R . \"\"\n"))
                      default-directory)
                     (list (list 'rec (expand-file-name ".") "")))))))

(ert-deftest coq-project-create-file-existing ()
  "An existing project file is not replaced, it is offered to open."
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch "sub/a.v")
    (write-region "-Q . Old\n" nil "_CoqProject" nil 'silent)
    (let ((asked nil) (coq-project-file-created-hook nil))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "sub/a.v"))
        (setq default-directory (expand-file-name "sub/"))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (setq asked prompt) nil))
                  ((symbol-function 'read-string)
                   (lambda (&rest _) (error "Asked a name"))))
          (coq-create-project-file))
        (setq buffer-file-name nil))
      (should (string-match-p "_CoqProject" asked))
      (should-not (file-exists-p "sub/_CoqProject"))
      (should (equal (with-temp-buffer
                       (insert-file-contents "_CoqProject")
                       (buffer-string))
                     "-Q . Old\n")))))

(ert-deftest coq-project-file-created-pg ()
  "Proof General reads the new project file in the buffers of the project."
  (require 'coq)
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch "sub/a.v")
    (let ((buffer (find-file-noselect "sub/a.v")))
      (unwind-protect
          (progn
            (should (null (buffer-local-value 'coq-load-path buffer)))
            (write-region "-R . Foo\n" nil "_CoqProject" nil 'silent)
            (run-hook-with-args 'coq-project-file-created-hook
                                (expand-file-name "_CoqProject"))
            (should (equal (buffer-local-value 'coq-load-path buffer)
                           (list (list 'rec (expand-file-name ".") "Foo")))))
        (kill-buffer buffer)))))

;;; Reading a project file

(ert-deftest coq-project-file-byte-opt-not-passed ()
  "The options -byte and -opt of rocq makefile are not passed to Rocq."
  (should (equal (coq--extract-prog-args
                  (coq--read-options-from-project-file
                   "-byte\n-opt\n-arg -w\n-R . Foo\na.v"))
                 '("-w"))))

(ert-deftest coq-project-file-I-as ()
  "The form -I DIR -as PATH of Coq 8.4 does not hide the next options."
  (let ((options (coq--read-options-from-project-file
                  "-I src -as Foo\n-R . Bar\n-arg -w")))
    (should (equal (coq--extract-load-path options "/p/")
                   '((ocamlimport "/p/src") (rec "/p" "Bar"))))
    (should (equal (coq--extract-prog-args options) '("-w")))))

(ert-deftest coq-project-file-read-safely ()
  "A project file that cannot be read gives no option, and no error."
  (should (null (coq--read-project-file-safely "-arg \"-w all\n-arg -foo"
                                               "/p/_CoqProject")))
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch "a.v")
    (dolist (contents '("-R . Foo\n-arg \"-w all\n"
                        "-R . Foo\n-arg \"-w 'all\""))
      (write-region contents nil "_CoqProject" nil 'silent)
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "a.v"))
        (let ((coq-load-path nil) (coq-prog-args nil))
          (coq-load-project-file-with-avoid)
          (should (null coq-prog-args)))
        (setq buffer-file-name nil)))))

;;; Cleaning compiled files

(ert-deftest coq-compiled-files ()
  "The files compiled from a .v file, not the others."
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch
     "a.v" "a.vo" "a.vos" "a.vok" "a.glob" ".a.aux"
     "sub/b.v" "sub/b.vo" "sub/b.vio"
     "lib.vo" "lib.glob" "c.v" "notes.txt"
     ".git/x.v" ".git/x.vo" "_opam/y.v" "_opam/y.vo")
    (should (equal (sort (mapcar #'file-relative-name
                                 (coq-compiled-files default-directory))
                         #'string<)
                   '(".a.aux" "a.glob" "a.vo" "a.vok" "a.vos"
                     "sub/b.vio" "sub/b.vo")))))

(ert-deftest coq-clean-compiled-files-delete ()
  "Without makefile, the compiled files are deleted after confirmation."
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch "a.v" "a.vo" ".a.aux" "lib.vo")
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name "a.v"))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (coq-clean-compiled-files))
      (should (file-exists-p "a.vo"))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
        (coq-clean-compiled-files))
      (setq buffer-file-name nil))
    (should-not (file-exists-p "a.vo"))
    (should-not (file-exists-p ".a.aux"))
    (should (file-exists-p "a.v"))
    (should (file-exists-p "lib.vo"))))

(ert-deftest coq-clean-compiled-files-make ()
  "With a makefile in the root, make clean runs there."
  (coq-test-project-config-in-dir
    (coq-test-project-config-touch "_CoqProject" "Makefile" "sub/a.v"
                                   "sub/a.vo")
    (let ((root default-directory) (ran nil))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "sub/a.v"))
        (setq default-directory (expand-file-name "sub/"))
        (cl-letf (((symbol-function 'compile)
                   (lambda (command &rest _)
                     (setq ran (list command default-directory)))))
          (coq-clean-compiled-files))
        (setq buffer-file-name nil))
      (should (equal ran (list "make clean" root)))
      (should (file-exists-p "sub/a.vo")))))

(defconst coq-test-refused-compiled-files
  '("Error when parsing .vo (from file /tmp/a.vo) for library a: File /tmp/a.vo
has bad version number 90001 (expected 90299). It is corrupted or was
compiled with another version of Rocq."
    "Error: File /tmp/a.vo has bad magic number 81100 (expected 1131376929).
It is corrupted or was compiled with another version of Coq."
    "Error when parsing .vo (from file /tmp/a.vo) for library a: The file /tmp/a.vo was compiled with OCaml
5.4.1 while this instance of Rocq was compiled with OCaml 5.1.0."
    "Compiled library b (in file /tmp/b.vo) makes inconsistent assumptions over library a"
    "Error: The file /tmp/a.vo contains library a and not library Foo.a.")
  "Errors of Rocq 8.11 to 9.3 refusing a compiled file.")

(ert-deftest coq-compile-suggest-cleaning ()
  (let ((said nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest _) (setq said format))))
      (dolist (error coq-test-refused-compiled-files)
        (setq said nil)
        (coq-compile-suggest-cleaning error)
        (should (string-match-p "coq-clean-compiled-files" said)))
      (setq said nil)
      (coq-compile-suggest-cleaning "Error: The reference foo was not found.")
      (coq-compile-suggest-cleaning nil)
      (should (null said)))))

(provide 'coq-test-project-config)

;;; coq-test-project-config.el ends here
