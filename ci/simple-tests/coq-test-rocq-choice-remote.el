;;; coq-test-rocq-choice-remote.el --- Choice of Rocq in remote files  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; Test the choice of Rocq for a remote file (TRAMP), see coq-prog.el:
;; the programs are looked for and run on the host of the file, and
;; named there without remote prefix.  The host is simulated by the
;; method mock of the tests of TRAMP: a shell on the local machine, with
;; its own path, `tramp-remote-path', which Emacs does not use for local
;; files.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)

(require 'ert)
(require 'cl-lib)
(require 'tramp)
(require 'coq-prog)
(require 'coq)

(defvar coq-prog--candidates)
(defvar coq-prog--path-progs)
(defvar coq-prog--designated)
(defvar coq-prog--versions)
(defvar coq-prog--project-progs)

(declare-function coq-prog--opam "coq-prog")

;; like in the tests of TRAMP
(add-to-list 'tramp-methods
             `("mock"
               (tramp-login-program ,tramp-default-remote-shell)
               (tramp-login-args (("-i")))
               (tramp-remote-shell ,tramp-default-remote-shell)
               (tramp-remote-shell-args ("-c"))
               (tramp-connection-timeout 10)))
(add-to-list 'tramp-default-host-alist
             `("\\`mock\\'" nil ,(system-name)))

(defun coq-test-rocq-choice-remote-program (file version)
  "Make the fake Rocq program FILE, printing VERSION with --version."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert "#!/bin/sh\n"
            (format "echo 'The Rocq Prover, version %s'\n" version)))
  (set-file-modes file #o755)
  file)

(defmacro coq-test-rocq-choice-remote (&rest body)
  "Run BODY with a fake Rocq in the path of the remote host only.
In BODY, `dir' is a temporary directory, `bin' the one of the Rocq
program, `rocq' its file name, in the path of the remote host only, and
`remote' the name of `dir' for Emacs on the remote host."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "rocq-remote" t)))
          (bin (expand-file-name "bin/" dir))
          (rocq (coq-test-rocq-choice-remote-program
                 (expand-file-name "rocq" bin) "9.1.0"))
          (remote (concat "/mock::" dir))
          (tramp-remote-path (list bin "/bin" "/usr/bin"))
          (exec-path nil)
          (coq-prog--candidates nil)
          (coq-prog--path-progs nil)
          (coq-prog--designated nil)
          (coq-prog--versions (make-hash-table :test #'equal))
          (coq-prog--project-progs (make-hash-table :test #'equal))
          (coq-prog-name nil))
     (tramp-cleanup-all-connections)
     (unwind-protect
         (cl-letf (((symbol-function 'coq-prog--opam) #'ignore))
           ,@body)
       (tramp-cleanup-all-connections)
       (delete-directory dir t))))

(ert-deftest coq-test-rocq-choice-remote-candidates ()
  "The Rocq of the path of the remote host is a candidate there only.
Named without remote prefix, with its version found there."
  (coq-test-rocq-choice-remote
    (let ((default-directory remote))
      (should (equal (coq-prog-executable-find "rocq") rocq))
      (should (equal (coq-prog-candidates)
                     (list (cons "rocq (exec-path)" rocq))))
      (should (equal (coq-prog-version rocq) "9.1.0"))
      (should (equal (coq-prog-file "rocq") (file-truename rocq)))
      (should (equal (coq-prog-process-lines "rocq" "--version")
                     '("The Rocq Prover, version 9.1.0"))))
    ;; not in the path of the local host
    (let ((default-directory dir))
      (should-not (coq-prog-executable-find "rocq"))
      (should-not (coq-prog-candidates)))))

(ert-deftest coq-test-rocq-choice-remote-project ()
  "In a remote project, the Rocq of the project is the one of the host.
It is not saved unless the directory variables of remote files are read."
  (coq-test-rocq-choice-remote
    (write-region "" nil (expand-file-name "_CoqProject" dir))
    (let ((buffer (find-file-noselect (concat remote "a.v"))))
      (unwind-protect
          (with-current-buffer buffer
            (should (file-remote-p (coq-project-id)))
            (should (equal (file-remote-p (coq-project-id) 'localname) dir))
            (should (equal (coq-prog-of-project) rocq))
            (let ((item (car (last (coq-prog-menu-items rocq #'ignore)))))
              (should-not (plist-get (append (seq-drop item 2) nil) :active)))
            (should-error (coq-prog-save rocq) :type 'user-error)
            (let ((enable-remote-dir-locals t))
              (coq-prog-save rocq))
            (should (equal (with-temp-buffer
                             (insert-file-contents
                              (expand-file-name ".dir-locals-2.el" dir))
                             (read (current-buffer)))
                           `((coq-mode (coq-prog-name . ,rocq))))))
        (kill-buffer buffer)))))

(provide 'coq-test-rocq-choice-remote)

;;; coq-test-rocq-choice-remote.el ends here
