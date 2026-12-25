;;; core-custom-settings-utest.el --- Spacemacs Unit Test File -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2026 Sylvain Benner & Contributors
;;
;; Author: David J. Sankel <camior@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

(require 'cl-lib)
(require 'core-custom-settings)

;; ---------------------------------------------------------------------------
;; spacemacs/initialize-custom-file
;; ---------------------------------------------------------------------------

(ert-deftest test-initialize-custom-file--includes-lexical-binding-cookie ()
  (let* ((tmp-dir (make-temp-file "spacemacs-custom-settings-test-" t))
         (spacemacs--custom-file (expand-file-name ".custom-settings" tmp-dir))
         (custom-file nil)
         (warnings nil))
    (unwind-protect
        (progn
          (spacemacs/initialize-custom-file)
          (should (equal custom-file spacemacs--custom-file))
          (should (file-exists-p spacemacs--custom-file))
          (with-temp-buffer
            (insert-file-contents spacemacs--custom-file)
            (should (equal ";; -*- mode: emacs-lisp; lexical-binding: t -*-"
                           (buffer-substring-no-properties
                            (point-min) (line-end-position)))))
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (&rest args) (push args warnings))))
            (load spacemacs--custom-file nil t))
          (should (null warnings)))
      (delete-directory tmp-dir t))))

;; ---------------------------------------------------------------------------
;; spacemacs/write-custom-settings-to-dotfile
;; ---------------------------------------------------------------------------

(ert-deftest test-write-custom-settings-to-dotfile--skips-header-comments ()
  (let* ((tmp-dir (make-temp-file "spacemacs-custom-settings-test-" t))
         (spacemacs--custom-file (expand-file-name ".custom-settings" tmp-dir))
         (dotfile (expand-file-name "init.el" tmp-dir))
         (custom-file nil)
         (make-backup-files nil))
    (unwind-protect
        (progn
          (spacemacs/initialize-custom-file)
          (with-temp-file spacemacs--custom-file
            (insert-file-contents spacemacs--custom-file)
            (goto-char (point-max))
            (insert "(custom-set-variables '(foo t))\n"))
          (with-temp-file dotfile
            (insert ";; -*- mode: emacs-lisp; lexical-binding: t -*-\n"))
          (cl-letf (((symbol-function 'dotspacemacs/location)
                     (lambda () dotfile)))
            (spacemacs/write-custom-settings-to-dotfile))
          (let ((buf (find-buffer-visiting dotfile)))
            (when buf (kill-buffer buf)))
          (with-temp-buffer
            (insert-file-contents dotfile)
            (let ((contents (buffer-string)))
              (should (string-match-p
                       "(defun dotspacemacs/emacs-custom-settings ()"
                       contents))
              (should (string-match-p "(custom-set-variables '(foo t))" contents))
              (should-not (string-match-p "This file is where Emacs writes"
                                          contents)))))
      (delete-directory tmp-dir t))))
