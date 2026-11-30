;;; coq-test-leading-bullet.el --- Test of a bullet at the buffer start  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; A bullet or a curly bracket at the very start of a buffer made
;; `coq-empty-command-p' recur forever: splitting the script into
;; commands failed with "Lisp nesting exceeds `max-lisp-eval-depth'".
;; Without backend: the splitting is the same in all of them.

;;; Code:

;; before loading coq-mode.el, which defines it
(defvar coq-use-pg)
(setq coq-use-pg nil)

(require 'proof-site)
(require 'ert)
(with-temp-buffer (coq-mode))           ; loads it, through its autoload

(declare-function coq-empty-command-p "coq-indent")
(declare-function coq-script-parse-cmdend-forward "coq-indent")

(defun leading-bullet-commands (text)
  "The commands of TEXT, as split for scripting, without the comments.
Like `proof-segment-up-to-parser': skip the blanks, then parse."
  (with-temp-buffer
    (insert text)
    (coq-mode)
    (goto-char (point-min))
    (let ((commands nil))
      (while (progn (skip-chars-forward " \t\n") (not (eobp)))
        (let* ((start (point))
               (kind (coq-script-parse-cmdend-forward)))
          (should kind)
          (when (eq kind 'cmd)
            (push (buffer-substring-no-properties start (point)) commands))))
      (nreverse commands))))

(ert-deftest coq-test-leading-bullet ()
  "A bullet or a curly bracket at the buffer start is a command."
  (should (equal (leading-bullet-commands "*(* comment *)\nCheck 1.")
                 '("*" "Check 1.")))
  (should (equal (leading-bullet-commands "- Check 1.")
                 '("-" "Check 1.")))
  (should (equal (leading-bullet-commands "+\nCheck 1.")
                 '("+" "Check 1.")))
  (should (equal (leading-bullet-commands "{ Check 1. }")
                 '("{" "Check 1." "}")))
  (should (equal (leading-bullet-commands "2:{ Check 1. }")
                 '("2:{" "Check 1." "}")))
  ;; after a comment, after a command: as before
  (should (equal (leading-bullet-commands "(* comment *) - Check 1.")
                 '("-" "Check 1.")))
  (should (equal (leading-bullet-commands "Check 1.\n* Check 2.")
                 '("Check 1." "*" "Check 2."))))

(ert-deftest coq-test-leading-bullet-empty-command ()
  "Before a bullet at the buffer start, the command is empty."
  (with-temp-buffer
    (insert "* Check 1.")
    (coq-mode)
    (goto-char (point-min))
    (should (coq-empty-command-p))
    (goto-char 2)
    (should (coq-empty-command-p))))

(provide 'coq-test-leading-bullet)

;;; coq-test-leading-bullet.el ends here
