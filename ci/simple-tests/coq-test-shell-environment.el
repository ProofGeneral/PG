;;; coq-test-shell-environment.el --- Test the environment of the Coq process  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; Test that the Coq process and the coqdep process run in the
;; environment of the Coq script buffer, also when `exec-path' and
;; `process-environment' are buffer-local there, as set by envrc,
;; direnv or opam tools (issue #866).
;;
;; Coq is not needed: the prover is a fake shell script, which writes
;; its environment to a file when started as the prover (with argument
;; -emacs) or as coqdep (with a .v file argument), and exits.  Program
;; names are unique, such that a real Coq installation cannot be found
;; by accident.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)

(require 'ert)
(require 'coq)                          ; the options bound by the tests

(defvar coq-prog-name)
(defvar coq-prog-env)
(defvar coq-dependency-analyzer)
(defvar proof-prog-name)
(defvar proof-shell-buffer)

(declare-function proof-shell-start "proof-shell")
(declare-function proof-shell-live-buffer "proof-shell")
(declare-function coq-seq-get-library-dependencies "coq-seq-compile")

(defconst coq-test-shell-env-prover "pg-test-fake-coqtop"
  "Name of the fake prover.")

(defconst coq-test-shell-env-coqdep "pg-test-fake-coqdep"
  "Name of the fake coqdep.")


;;; utility functions

(defun coq-test-shell-env-write-fake (file out)
  "Write a fake Coq program to FILE, which writes its environment to OUT.
The environment is written when the program is started as the prover
or as coqdep.  Otherwise, it behaves like Coq 8.18 for the version and
help queries of Proof General."
  (with-temp-file file
    (insert "#!/bin/sh\n"
            "case \" $* \" in\n"
            "  *\" -emacs \"*|*.v\" \"*)\n"
            "    { echo \"FOO=${PG_TEST_FOO-unset}\"\n"
            "      echo \"PROGENV=${PG_TEST_PROGENV-unset}\"\n"
            "    } > " (shell-quote-argument out) "\n"
            "    case \" $* \" in *.v\" \"*) echo \"a.vo a.glob: a.v\";; esac\n"
            "    exit 0;;\n"
            "  *\" -v \"*) echo \"The Coq Proof Assistant, version 8.18.0\";;\n"
            "esac\n"
            "exit 0\n"))
  (set-file-modes file #o755))

(defun coq-test-shell-env-read (out)
  "Wait for OUT to be written by a fake program and return its content.
Return an alist (VAR . VALUE), or nil if OUT did not appear within 5
seconds."
  (with-timeout (5 nil)
    (while (not (and (file-exists-p out)
                     (> (file-attribute-size (file-attributes out)) 0)))
      (accept-process-output nil 0.05))
    ;; let the fake program finish writing
    (accept-process-output nil 0.1)
    (with-temp-buffer
      (insert-file-contents out)
      (mapcar (lambda (line)
                (let ((parts (split-string line "=")))
                  (cons (car parts) (cadr parts))))
              (split-string (buffer-string) "\n" t)))))

(defun coq-test-shell-env-kill-shell ()
  "Kill the proof shell and its associated buffers, without asking."
  (when (buffer-live-p proof-shell-buffer)
    (let ((proc (get-buffer-process proof-shell-buffer)))
      (when proc
        (set-process-query-on-exit-flag proc nil)
        (delete-process proc)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer proof-shell-buffer))))

(defun coq-test-shell-env-start (out)
  "Start the prover from the current buffer and return what it wrote to OUT.
Errors while starting are ignored: if the prover could not be
started, OUT is not written and nil is returned."
  (when (file-exists-p out)
    (delete-file out))
  (condition-case err
      (proof-shell-start)
    (error (message "proof-shell-start: %S" err)))
  (coq-test-shell-env-read out))

(defmacro coq-test-shell-env-with-file (&rest body)
  "Run BODY in a buffer visiting a Coq file, with fake Coq programs.
In BODY, `bin' is bound to the directory of the fake programs, which
is not in `exec-path', and `out' to the file they write their
environment to.  Global options changed by BODY are restored."
  (declare (indent 0) (debug t))
  `(let* ((enable-local-variables :all)
          (proof-prog-name proof-prog-name)
          (coq-prog-name coq-prog-name)
          (coq-prog-env coq-prog-env)
          (coq-dependency-analyzer coq-dependency-analyzer)
          ;; last, such that nothing can fail before `unwind-protect'
          (dir (file-name-as-directory (make-temp-file "shell_env" t)))
          (bin (file-name-as-directory (expand-file-name "bin" dir)))
          (out (expand-file-name "env.out" dir))
          (file (expand-file-name "a.v" dir))
          buffer)
     (unwind-protect
         (progn
           (make-directory bin)
           (coq-test-shell-env-write-fake
            (expand-file-name coq-test-shell-env-prover bin) out)
           (coq-test-shell-env-write-fake
            (expand-file-name coq-test-shell-env-coqdep bin) out)
           (should-not (executable-find coq-test-shell-env-prover))
           (with-temp-file file
             (insert "Definition x := 0.\n"))
           (find-file file)
           (setq buffer (current-buffer))
           ,@body)
       (coq-test-shell-env-kill-shell)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defun coq-test-shell-env-local (bin &rest vars)
  "Make `exec-path' and `process-environment' buffer-local, like envrc.
BIN is added in front of `exec-path' and of PATH, and VARS (strings
\"VAR=VALUE\") are added to `process-environment', in the current
buffer only."
  (setq-local exec-path (cons (directory-file-name bin) exec-path))
  (setq-local process-environment
              (append (list (concat "PATH=" bin path-separator (getenv "PATH")))
                      vars
                      process-environment)))


;;; tests

(ert-deftest coq-test-shell-env-local-exec-path ()
  "The prover is found in a buffer-local `exec-path' (#866)."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin)
    (setq-local coq-prog-name coq-test-shell-env-prover)
    (should (coq-test-shell-env-start out))))

(ert-deftest coq-test-shell-env-local-process-environment ()
  "The prover gets a buffer-local `process-environment'."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin "PG_TEST_FOO=local")
    ;; absolute: test the environment, not the search in exec-path
    (setq-local coq-prog-name (expand-file-name coq-test-shell-env-prover bin))
    (let ((env (coq-test-shell-env-start out)))
      (should env)
      (should (equal (cdr (assoc "FOO" env)) "local")))))

(ert-deftest coq-test-shell-env-prog-env-with-local-environment ()
  "`coq-prog-env' is passed, also with a buffer-local `process-environment'."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin "PG_TEST_FOO=local")
    (setq-local coq-prog-name (expand-file-name coq-test-shell-env-prover bin))
    (setq coq-prog-env '("PG_TEST_PROGENV=yes"))
    (let ((env (coq-test-shell-env-start out)))
      (should env)
      (should (equal (cdr (assoc "FOO" env)) "local"))
      (should (equal (cdr (assoc "PROGENV" env)) "yes")))))

(ert-deftest coq-test-shell-env-global ()
  "Global `exec-path' and `process-environment' still work (opam-switch-mode)."
  (coq-test-shell-env-with-file
    (let ((exec-path (cons (directory-file-name bin) exec-path))
          (process-environment (cons "PG_TEST_FOO=global" process-environment)))
      (setq-local coq-prog-name coq-test-shell-env-prover)
      (let ((env (coq-test-shell-env-start out)))
        (should env)
        (should (equal (cdr (assoc "FOO" env)) "global"))))))

(ert-deftest coq-test-shell-env-restart ()
  "The environment is taken again when the prover is restarted.
The *coq* buffer is reused, so values copied into it on the first
start must not stick."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin "PG_TEST_FOO=first")
    (setq-local coq-prog-name coq-test-shell-env-prover)
    (let ((env (coq-test-shell-env-start out)))
      (should env)
      (should (equal (cdr (assoc "FOO" env)) "first")))
    ;; the fake prover exited; make sure PG sees it dead
    (with-timeout (5 nil)
      (while (proof-shell-live-buffer)
        (accept-process-output nil 0.05)))
    (should-not (proof-shell-live-buffer))
    (setq-local process-environment
                (cons "PG_TEST_FOO=second" process-environment))
    (let ((env (coq-test-shell-env-start out)))
      (should env)
      (should (equal (cdr (assoc "FOO" env)) "second")))))

(ert-deftest coq-test-shell-env-prog-name-not-resolved ()
  "Starting the prover does not leave an absolute `proof-prog-name'.
Otherwise the program found for one buffer would be used for the
next one, even with another `exec-path'."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin)
    (setq-local coq-prog-name coq-test-shell-env-prover)
    (should (coq-test-shell-env-start out))
    (should (equal proof-prog-name coq-test-shell-env-prover))))

(defun coq-test-shell-env-coqdep (file out)
  "Run coqdep on FILE with sequential compilation, return what it wrote to OUT."
  (require 'coq-seq-compile)
  (when (file-exists-p out)
    (delete-file out))
  (condition-case err
      (coq-seq-get-library-dependencies file)
    (error (message "coq-seq-get-library-dependencies: %S" err)))
  (coq-test-shell-env-read out))

(ert-deftest coq-test-shell-env-coqdep-seq-environment ()
  "coqdep runs in the environment of the script buffer (sequential compilation)."
  (coq-test-shell-env-with-file
    (coq-test-shell-env-local bin "PG_TEST_FOO=local")
    ;; global, as set by `coq-pg-detect-programs': test the environment only
    (setq coq-dependency-analyzer coq-test-shell-env-coqdep)
    (let ((env (coq-test-shell-env-coqdep file out)))
      (should env)
      (should (equal (cdr (assoc "FOO" env)) "local")))))

(ert-deftest coq-test-shell-env-coqdep-seq-local-option ()
  "A file-local `coq-dependency-analyzer' is used (sequential compilation)."
  (coq-test-shell-env-with-file
    (setq-local coq-dependency-analyzer
                (expand-file-name coq-test-shell-env-coqdep bin))
    (should (coq-test-shell-env-coqdep file out))))

(provide 'coq-test-shell-environment)

;;; coq-test-shell-environment.el ends here
