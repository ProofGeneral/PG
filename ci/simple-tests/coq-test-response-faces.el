;;; coq-test-response-faces.el --- Test the faces of the response  -*- lexical-binding: t -*-
;;
;; This file is part of Proof General.
;;
;; License:     GPL (GNU GENERAL PUBLIC LICENSE)

;;; Commentary:
;;
;; Test the font-lock keywords of the response buffer, without Coq.

;;; Code:

(require 'proof-site)
(proof-ready-for-assistant 'coq)
(require 'ert)
(require 'coq-syntax)

(defun response-faces-face-of (text)
  "Face of the first occurrence of TEXT in the current buffer."
  (goto-char (point-min))
  (should (search-forward text nil t))
  (get-text-property (match-beginning 0) 'face))

(ert-deftest response-faces-error-header ()
  "Only the header of an error message has `coq-error-header-face'."
  (with-temp-buffer
    (insert "Error: The reference foo was not found in the current environment.")
    (setq-local font-lock-defaults '(coq-response-font-lock-keywords))
    (font-lock-mode 1)                  ; not on in batch mode
    (font-lock-ensure)
    (should (eq (response-faces-face-of "Error:") 'coq-error-header-face))
    (should-not (response-faces-face-of "The reference"))))

(provide 'coq-test-response-faces)

;;; coq-test-response-faces.el ends here
