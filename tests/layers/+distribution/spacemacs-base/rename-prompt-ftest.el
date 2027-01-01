;;; rename-prompt-ftest.el --- File rename prompt tests -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest spacemacs/rename-prompt-uses-parent-directory ()
  "Keep the directory valid with and without a prefix argument."
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "notes.md" temporary-file-directory))
    (let ((read-file-name-function
           (lambda (_prompt dir _default _mustmatch initial _predicate)
             (throw 'rename-prompt (list dir initial))))
          (parent (file-name-directory buffer-file-name)))
      (should (equal (catch 'rename-prompt
                       (spacemacs/rename-buffer-visiting-a-file))
                     (list parent "notes.md")))
      (should (equal (catch 'rename-prompt
                       (spacemacs/rename-buffer-visiting-a-file '(4)))
                     (list parent nil))))))

;;; rename-prompt-ftest.el ends here
