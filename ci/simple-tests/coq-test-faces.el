;;; coq-test-faces.el --- Test the faces of Coq buffers  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; Test the font-lock keywords of the script, goals and response
;; buffers, without Coq.  Font-lock does not run by itself in batch
;; mode: without these tests, a broken keyword goes unnoticed.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)
(require 'ert)
(require 'font-lock)
(require 'coq-syntax)

(defun coq-test-faces-expressions (keywords)
  "The face expressions of font-lock KEYWORDS.
As compiled by font-lock, (t KEYWORDS COMPILED...): each compiled
keyword is (MATCHER HIGHLIGHT...), a HIGHLIGHT is (SUBEXP FACE ...) or
anchored, (MATCHER PRE POST HIGHLIGHT...)."
  (let ((compiled (with-temp-buffer
                    (setq-local font-lock-set-defaults t) ; else an error
                    (font-lock-compile-keywords keywords)))
        faces)
    (dolist (keyword (cddr compiled))
      (dolist (highlight (cdr keyword))
        (if (numberp (car highlight))
            (push (nth 1 highlight) faces)
          (dolist (anchored (nthcdr 3 highlight))
            (push (nth 1 anchored) faces)))))
    (nreverse faces)))

(defun coq-test-faces-invalid (keywords)
  "The face expressions of KEYWORDS that do not evaluate to a face.
Each one with its value, or the error of its evaluation.  nil, no face,
is valid: a keyword without face, like (proof-zap-commas), has it."
  (let (invalid)
    (dolist (expression (coq-test-faces-expressions keywords))
      (condition-case err
          (let ((face (eval expression t)))
            (unless (or (null face) (facep face))
              (push (list expression face) invalid)))
        (error (push (list expression err) invalid))))
    (nreverse invalid)))

(ert-deftest coq-test-faces-keywords ()
  "The faces of the font-lock keywords evaluate to faces.
Font-lock evaluates them at each fontification: a face name must also
be a constant naming the face, like `proof-error-face'."
  (dolist (keywords '(coq-font-lock-keywords-1
                      coq-goals-font-lock-keywords
                      coq-response-font-lock-keywords))
    (should (coq-test-faces-expressions (symbol-value keywords)))
    (let ((invalid (coq-test-faces-invalid (symbol-value keywords))))
      (ert-info ((format "Invalid faces in %s: %S" keywords invalid))
        (should-not invalid)))))

(ert-deftest coq-test-faces-error-header ()
  "Only the header of an error message has `coq-error-header-face'."
  (with-temp-buffer
    (insert "Error: The reference foo was not found in the current environment.")
    (setq-local font-lock-defaults '(coq-response-font-lock-keywords))
    (font-lock-mode 1)                  ; not on in batch mode
    (font-lock-ensure)
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'coq-error-header-face))
    (should (search-forward "The reference" nil t))
    (should-not (get-text-property (match-beginning 0) 'face))))

(provide 'coq-test-faces)

;;; coq-test-faces.el ends here
