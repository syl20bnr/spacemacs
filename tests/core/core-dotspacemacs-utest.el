;;; core-dotspacemacs-utest.el --- Tests for core-dotspacemacs.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2012-2026 Sylvain Benner & Contributors
;;
;; Author: Aaron L Zeng <me@bcc32.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(require 'cl-lib)
(require 'core-dotspacemacs)

(ert-deftest spacemacs/title-prepare-001 ()
  "Basic functional tests for `spacemacs/title-prepare'."
  ;; `spacemacs/title-prepare' is used with `:eval' in a `frame-title-format';
  ;; thus, its output will be interpreted by `format-mode-line'.  However,
  ;; `format-mode-line' always returns an empty string in batch Emacs, so any
  ;; assertions which use that function are vacuous unless this test is run
  ;; interactively.

  ;; Built-in format specifiers (not exhaustive)

  (should (equal (spacemacs/title-prepare "%b") "%b"))
  (should (equal (spacemacs/title-prepare "%F") "%F"))

  ;; Spacemacs-specific format specifiers

  ;; %a: abbreviated file name, or buffer name
  (with-temp-buffer
    (should (equal (spacemacs/title-prepare "%a") (buffer-name))))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/foo")
    (should (equal (spacemacs/title-prepare "%a")
                   (abbreviate-file-name buffer-file-name))))
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "~/foo"))
    (should (equal (spacemacs/title-prepare "%a")
                   "~/foo")))

  ;; %t: `projectile-project-name'; not tested to avoid a dependency on
  ;; projectile.el

  ;; %I: `invocation-name'
  (should (equal (spacemacs/title-prepare "%I") invocation-name))
  ;; %S: `system-name'
  (should (equal (spacemacs/title-prepare "%S") (system-name)))
  ;; %U: Username
  (should (equal (spacemacs/title-prepare "%U") user-login-name)))

(ert-deftest spacemacs/title-prepare-percent-in-filename ()
  "Regression test for file names containing \"%\" characters."
  (let ((buffer-names '(" *temp%*" " *temp%%*" " *temp%%%*" " *temp%%%%*"
                        " *temp%f*" " *temp%f%*" " *temp%f%%*" " *temp%f%%%*")))
    (cl-flet ((test-title-in-temp-buffer (buffer-name)
                (with-temp-buffer
                  (rename-buffer buffer-name)
                  ;; `spacemacs/title-prepare' is used with `:eval' in a
                  ;; `frame-title-format'; thus, its output will be interpreted
                  ;; by `format-mode-line'.  However, `format-mode-line' always
                  ;; returns an empty string in batch Emacs, so don't call it
                  ;; here.  Instead, we check the result by ensuring that it
                  ;; matches how you would escape a string to be rendered
                  ;; verbatim.
                  (spacemacs/title-prepare "%a"))))
      (dolist (buffer-name buffer-names)
        (should (equal (test-title-in-temp-buffer buffer-name)
                       (replace-regexp-in-string "%" "%%"
                                                 buffer-name)))))))

(ert-deftest dotspacemacs/test-dotfile-skips-org-when-hidden-and-passing ()
  "Hidden passing dotfile tests must not load `org-mode'."
  (let ((dotspacemacs-test-results-buffer "*dotfile-test-results-utest*")
        (org-calls 0)
        (indent-calls 0)
        (init-ok t))
    (unwind-protect
        (cl-letf (((symbol-function 'configuration-layer/discover-layers) #'ignore)
                  ((symbol-function 'dotspacemacs/location) (lambda () "/tmp/test.spacemacs"))
                  ((symbol-function 'dotspacemacs//test-dotspacemacs/layers) (lambda () t))
                  ((symbol-function 'dotspacemacs//test-dotspacemacs/init) (lambda () init-ok))
                  ((symbol-function 'switch-to-buffer-other-window) #'ignore)
                  ((symbol-function 'org-mode)
                   (lambda () (setq org-calls (1+ org-calls))))
                  ((symbol-function 'org-indent-mode)
                   (lambda () (setq indent-calls (1+ indent-calls)))))
          ;; Hidden + passing: skips org-mode and org-indent-mode.
          (should (dotspacemacs/test-dotfile t))
          (should (= 0 org-calls))
          (should (= 0 indent-calls))
          ;; Hidden + failing: enables org-mode so caller can display results.
          (setq init-ok nil)
          (should-not (dotspacemacs/test-dotfile t))
          (should (= 1 org-calls))
          (should (= 1 indent-calls))
          ;; Visible + passing: enables org-mode.
          (setq init-ok t)
          (should (dotspacemacs/test-dotfile nil))
          (should (= 2 org-calls))
          (should (= 2 indent-calls)))
      (when (get-buffer dotspacemacs-test-results-buffer)
        (kill-buffer dotspacemacs-test-results-buffer)))))

(provide 'core-dotspacemacs-utest)
;;; core-dotspacemacs-utest.el ends here
