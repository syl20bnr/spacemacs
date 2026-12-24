;;; core-spacemacs-buffer-ftest.el --- Spacemacs Unit Test File
;;
;; Copyright (c) 2012-2025 Sylvain Benner & Contributors
;;
;; Author: Sylvain Benner <sylvain.benner@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
(require 'core-spacemacs-buffer)

(setq-default fill-column 80
	      spacemacs-buffer--window-width 75)

;; ---------------------------------------------------------------------------
;; spacemacs-buffer//notes-render-framed-text
;; ---------------------------------------------------------------------------

(defvar test-text
  "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua.")

(ert-deftest test-render-framed-text--msg-width-caption-and-padding ()
  (should (equal (spacemacs-buffer//notes-render-framed-text test-text "Caption" "Botcaption" 4 32 32)
		 "╭─ Caption ────────────────────╮
│                              │
│    Lorem ipsum dolor sit     │
│    amet, consectetur         │
│    adipiscing elit, sed      │
│    do eiusmod tempor         │
│    incididunt ut labore      │
│    et dolore magna           │
│    aliqua.                   │
│                              │
╰─ Botcaption ─────────────────╯
"
                 )))

(ert-deftest test-render-framed-text--msg-width-caption-no-padding ()
  (should (equal (spacemacs-buffer//notes-render-framed-text test-text "Caption" "Botcaption" nil 32 32)
		 "╭─ Caption ────────────────────╮
│                              │
│ Lorem ipsum dolor sit amet,  │
│ consectetur adipiscing elit, │
│ sed do eiusmod tempor        │
│ incididunt ut labore et      │
│ dolore magna aliqua.         │
│                              │
╰─ Botcaption ─────────────────╯
"
                 )))

(ert-deftest test-render-framed-text--msg-width-no-caption-no-padding ()
  (should (equal (spacemacs-buffer//notes-render-framed-text test-text nil nil nil 32 32)
                 "╭──────────────────────────────╮
│                              │
│ Lorem ipsum dolor sit amet,  │
│ consectetur adipiscing elit, │
│ sed do eiusmod tempor        │
│ incididunt ut labore et      │
│ dolore magna aliqua.         │
│                              │
╰──────────────────────────────╯"
                 )))

(ert-deftest test-render-framed-text--msg-no-width-no-caption-no-padding ()
  (should (equal (spacemacs-buffer//notes-render-framed-text test-text)
		 "╭─────────────────────────────────────────────────────────────────────────╮
│                                                                         │
│ Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod │
│ tempor incididunt ut labore et dolore magna aliqua.                     │
│                                                                         │
╰─────────────────────────────────────────────────────────────────────────╯"
                 )))

(ert-deftest test-render-framed-text--msg-short-text ()
  (should (equal (spacemacs-buffer//notes-render-framed-text "Short content.")
		 "╭────────────────╮
│                │
│ Short content. │
│                │
╰────────────────╯"
                 )))

(ert-deftest test-render-framed-text--msg-several-paragraphs ()
  (should (equal (spacemacs-buffer//notes-render-framed-text
                  (concat "\n"
                          test-text "\n\n\n"
                          test-text "\n\n"
			  test-text "\n"))
		 "╭─────────────────────────────────────────────────────────────────────────╮
│                                                                         │
│                                                                         │
│ Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod │
│ tempor incididunt ut labore et dolore magna aliqua.                     │
│                                                                         │
│                                                                         │
│ Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod │
│ tempor incididunt ut labore et dolore magna aliqua.                     │
│                                                                         │
│ Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod │
│ tempor incididunt ut labore et dolore magna aliqua.                     │
│                                                                         │
│                                                                         │
╰─────────────────────────────────────────────────────────────────────────╯"
                 )))

(ert-deftest test-render-framed-text--file-caption-and-padding ()
  (should (equal (spacemacs-buffer//notes-render-framed-text
                  (concat spacemacs-test-directory "core/data/framed-text.txt")
		  "Caption" "Botcaption" 4 62 62)
		 "╭─ Caption ──────────────────────────────────────────────────╮
│                                                            │
│    Lorem ipsum dolor sit amet, consectetur adipiscing      │
│    elit, sed do eiusmod tempor incididunt ut labore et     │
│    dolore magna aliqua. Ut enim ad minim veniam, quis      │
│    nostrud exercitation ullamco laboris nisi ut aliquip    │
│    ex ea commodo consequat. Duis aute irure dolor in       │
│    reprehenderit in voluptate velit esse cillum dolore     │
│    eu fugiat nulla pariatur. Excepteur sint occaecat       │
│    cupidatat non proident, sunt in culpa qui officia       │
│    deserunt mollit anim id est laborum.                    │
│                                                            │
╰─ Botcaption ───────────────────────────────────────────────╯
"
                 )))

(ert-deftest test-banner-fit-height-size--does-not-call-recentf-before-init ()
  "Computing banner height before initialization must not toggle `recentf-mode'."
  (let ((spacemacs-initialized nil)
        (dotspacemacs-startup-lists '((recents . 5)))
        (recentf-calls 0))
    (cl-letf (((symbol-function 'recentf-mode)
               (lambda (&rest _) (setq recentf-calls (1+ recentf-calls)))))
      (should (>= (spacemacs-buffer//banner-fit-height-size) 3))
      (should (= 0 recentf-calls)))))

(ert-deftest test-goto-buffer--auto-banner-renders-startup-lists-once ()
  "Refreshing `*spacemacs*' with `'auto' banner scale renders startup lists once."
  (let ((spacemacs-buffer-name "*spacemacs-test-banner*")
        (spacemacs-initialized t)
        (dotspacemacs-startup-banner 'official)
        (dotspacemacs-startup-banner-scale 'auto)
        (dotspacemacs-startup-lists '((recents . 3)))
        (dotspacemacs-startup-buffer-show-version nil)
        (dotspacemacs-startup-buffer-show-icons nil)
        (spacemacs-buffer--window-width spacemacs-buffer--window-width)
        (spacemacs-buffer--last-width nil)
        (spacemacs--default-mode-line nil)
        (orig-fit-height (symbol-function 'spacemacs-buffer//banner-fit-height-size))
        (list-render-count 0)
        (fit-height-seen nil))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'image-type-available-p) (lambda (_) t))
                  ((symbol-function 'create-image) (lambda (&rest _) '(image :type png)))
                  ((symbol-function 'image-size) (lambda (&rest _) '(20.0 . 10.0)))
                  ((symbol-function 'insert-image)
                   (lambda (&rest _) (insert "[BANNER-IMAGE]")))
                  ((symbol-function 'spacemacs-buffer//do-insert-startupify-lists)
                   (lambda ()
                     (setq list-render-count (1+ list-render-count))
                     (insert "Recent Files:\n  a\n  b\n  c\n")))
                  ((symbol-function 'spacemacs-buffer//banner-fit-height-size)
                   (lambda ()
                     (setq fit-height-seen spacemacs-buffer--startup-list-line-height)
                     (funcall orig-fit-height)))
                  ((symbol-function 'spacemacs-buffer//notes-redisplay-current-note) #'ignore)
                  ((symbol-function 'spacemacs-buffer//insert-footer) #'ignore)
                  ((symbol-function 'configuration-layer/display-summary) #'ignore)
                  ((symbol-function 'spacemacs//redisplay) #'ignore))
          ;; First render and second refresh (while `spacemacs-buffer-mode' is read-only)
          (spacemacs-buffer/goto-buffer t t)
          (should (= 1 list-render-count))
          (should (= 5 fit-height-seen))
          (spacemacs-buffer/goto-buffer t t)
          (should (= 2 list-render-count))
          (should (= 5 fit-height-seen))
          (with-current-buffer spacemacs-buffer-name
            (let ((text (buffer-string)))
              (should (string-search "[BANNER-IMAGE]" text))
              (should (string-search "Recent Files:" text))
              (should (< (string-search "[BANNER-IMAGE]" text)
                         (string-search "Recent Files:" text))))))
      (when (get-buffer spacemacs-buffer-name)
        (kill-buffer spacemacs-buffer-name)))))
