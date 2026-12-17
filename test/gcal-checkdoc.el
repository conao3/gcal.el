;;; gcal-checkdoc.el --- Batch Checkdoc runner for gcal  -*- lexical-binding: t; -*-

;;; Commentary:

;; Check package files and directory-local settings without evaluating them.

;;; Code:

(require 'cl-lib)
(require 'checkdoc)

(defun gcal-checkdoc-batch ()
  "Check files named in the remaining arguments, then exit."
  (let ((issues 0)
        (checkdoc-spellcheck-documentation-flag nil)
        (checkdoc-diagnostic-buffer "*gcal Checkdoc*"))
    (cl-letf (((symbol-function 'checkdoc-error)
               (lambda (position message)
                 (cl-incf issues)
                 (princ (format "%s:%d: %s\n" buffer-file-name
                                (line-number-at-pos position) message)))))
      (dolist (file command-line-args-left)
        (with-temp-buffer
          (insert-file-contents file t)
          (emacs-lisp-mode)
          (checkdoc-current-buffer t))))
    (kill-emacs (if (= issues 0) 0 1))))

(provide 'gcal-checkdoc)
;;; gcal-checkdoc.el ends here
