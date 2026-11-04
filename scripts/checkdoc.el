;;; checkdoc.el --- batch checkdoc for elwl -*- lexical-binding: t; -*-

;; Copyright (C) 2026  elwl contributors

;;; Commentary:

;; Batch checkdoc runner for the `maak checkdoc' task.  Files to check are
;; passed on the command line.

;;; Code:

(require 'checkdoc)

(let ((failed nil))
  (dolist (file command-line-args-left)
    (with-current-buffer (find-file-noselect file)
      (let ((checkdoc-pending-errors nil)
            (checkdoc-autofix-flag nil)
            (checkdoc-diagnostic-buffer
             (format " *elwl-checkdoc-%s*" (file-name-nondirectory file))))
        (unwind-protect
            (condition-case err
                (progn
                  (checkdoc-current-buffer t)
                  (when checkdoc-pending-errors
                    (setq failed t)
                    (with-current-buffer (get-buffer-create
                                          checkdoc-diagnostic-buffer)
                      (princ (buffer-string)))))
              (error
               (setq failed t)
               (princ (format "%s: %s\n" file err))))
          (when (get-buffer checkdoc-diagnostic-buffer)
            (kill-buffer checkdoc-diagnostic-buffer))))))
  (kill-emacs (if failed 1 0)))

;;; checkdoc.el ends here
