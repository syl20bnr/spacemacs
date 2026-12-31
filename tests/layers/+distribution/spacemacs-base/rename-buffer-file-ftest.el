;;; rename-buffer-file-ftest.el --- Spacemacs Functional Test File  -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2012-2025 Sylvain Benner & Contributors
;;
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;;; License: GPLv3

(require 'cl-lib)
(require 'ert)

(defun test--rename-current-buffer-file (edit)
  "Visit a file, insert EDIT, rename the file and save the buffer.
Return a list with the modified flag after the rename and the
contents of the renamed file after saving."
  (let* ((dir (file-name-as-directory (make-temp-file "spacemacs-rename" t)))
         (old (concat dir "old.txt"))
         (new (concat dir "new.txt"))
         (buffer (progn (write-region "saved\n" nil old nil 'silent)
                        (find-file-noselect old))))
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert edit)
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) new)))
            (spacemacs/rename-current-buffer-file))
          (should (equal (file-truename new) (file-truename buffer-file-name)))
          (should (equal "new.txt" (buffer-name)))
          (should-not (file-exists-p old))
          (let ((modified (buffer-modified-p)))
            (save-buffer)
            (list modified
                  (with-temp-buffer
                    (insert-file-contents new)
                    (buffer-string)))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-directory dir t))))

(ert-deftest test-rename-current-buffer-file--keeps-unsaved-edits ()
  (should (equal '(t "saved\nunsaved\n")
                 (test--rename-current-buffer-file "unsaved\n"))))

(ert-deftest test-rename-current-buffer-file--unmodified-stays-unmodified ()
  (should (equal '(nil "saved\n")
                 (test--rename-current-buffer-file ""))))
