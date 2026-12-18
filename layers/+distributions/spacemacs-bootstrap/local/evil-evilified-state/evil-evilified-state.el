;;; evil-evilified-state.el --- A minimalistic evil state  -*- lexical-binding: nil; -*-
;;
;; Copyright (c) 2012-2025 Sylvain Benner & Contributors
;;
;; Author: Sylvain Benner <sylvain.benner@gmail.com>
;; Keywords: convenience editing evil spacemacs
;; Created: 22 Mar 2015
;; Version: 1.0
;; Package-Requires: ((evil "1.0.9"))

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
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Define a `evilified' evil state inheriting from `emacs' state and
;; setting a minimalist list of Vim key bindings (like navigation, search, ...)

;; The shadowed original mode key bindings are automatically reassigned
;; following a set of rules:
;; Keys such as
;; /,:,h,j,k,l,n,N,v,V,gg,G,C-f,C-b,C-d,C-e,C-u,C-y and C-z
;; are working as in Evil.
;; Other keys will be moved according to this pattern:
;; a -> A -> C-a -> C-A
;; The first unreserved key will be used.
;; There is an exception for g, which will be directly
;; bound to C-G, since G and C-g (latest being an important escape key in Emacs)
;; are already being used.  Also, move SPC -> ', / -> \, and : -> |

;; Evilified state is for buffers that are mostly single-key commands, such as
;; the Org agenda, Dired and package menus.  Entering evilified state also
;; sets up the buffer so the mode's keys keep working, including during short
;; trips into other Evil states:

;; - Visual: Visual state also enables Normal state's keymap, and Evil's
;;   keymaps take precedence over the major mode's.  For a selection started
;;   from evilified state, Normal's keymap is emptied and Visual's is cut
;;   down to a few commands, while motions still come from Motion state.
;;   Both keymaps are restored exactly when the selection ends.
;; - Normal: <escape> returns to evilified state.
;; - Single keys on text whose `keymap' property has an evilified submap are
;;   redirected to that submap.
;; - `evil-surround-mode' is turned off in the buffer.

;; Evilified state is meant to be a buffer's only Evil state, apart from
;; short trips to Visual or Normal state, so `evil-evilified-state-exit-hook'
;; does not call `evil-evilified-state-exit'.  Code that enters evilified
;; state in other buffers (such as edebug support) calls it when done.

;;; Code:

(require 'evil)
(require 'bind-map)

(defvar evilified-state--major-mode nil
  "Major mode in which the buffer entered evilified state.")
(make-variable-buffer-local 'evilified-state--major-mode)
(put 'evilified-state--major-mode 'permanent-local t)

(defvar evilified-state--visual-state-keymaps nil
  "Saved (SYMBOL LOCAL-P VALUE) bindings during an evilified visual selection.")
(make-variable-buffer-local 'evilified-state--visual-state-keymaps)

(defvar evilified-state--evil-surround-was-enabled nil
  "Used to restore evil-surround-mode when exiting evilified state.")
(make-variable-buffer-local 'evilified-state--evil-surround-was-enabled)

(evil-define-state evilified
  "Evilified state.
 Hybrid `emacs state' with carefully selected Vim key bindings.
 See spacemacs conventions for more info."
  :tag " <N'> "
  :enable (emacs)
  :message "-- EVILIFIED BUFFER --"
  :cursor box)

(bind-map spacemacs-default-map
  :prefix-cmd spacemacs-cmds
  :evil-keys (dotspacemacs-leader-key)
  :evil-states (evilified)
  :override-minor-modes t
  :override-mode-name spacemacs-leader-override-mode)

(evil-define-command evil-force-evilified-state ()
  "Switch to evilified state without recording current command."
  :repeat abort
  :suppress-operator t
  (evil-evilified-state))

(defun evilified-state--pre-command-hook ()
  "Redirect key bindings to `evilified-state'.
Needed to bypass keymaps set as text properties."
  (unless (bound-and-true-p isearch-mode)
    (when (memq evil-state '(evilified visual))
      (let* ((map-or-symbol (get-char-property (point) 'keymap))
             (map (if (and (symbolp map-or-symbol) (boundp map-or-symbol))
                      (symbol-value map-or-symbol)
                    map-or-symbol))
             (evilified-map (when map (cdr (assq 'evilified-state map))))
             (command (when (and evilified-map
                                 (eq 1 (length (this-command-keys))))
                        (lookup-key evilified-map (this-command-keys)))))
        (when command (setq this-command command))))))

(evil-define-command evilified-state--normal-state-escape ()
  "Return to evilified state, if the buffer was evilified in its major mode.
Otherwise, run `evil-force-normal-state'."
  :repeat abort
  :suppress-operator t
  (if (eq major-mode evilified-state--major-mode)
      (evil-evilified-state)
    (evil-force-normal-state)))

(defun evilified-state--setup-normal-state-keymap ()
  "Make escape from normal state return to evilified state."
  ;; This binding is in Evil's per-buffer Normal keymap, which Evil keeps when
  ;; the major mode is re-run (for example, when the Org agenda is rebuilt).
  (setq evilified-state--major-mode major-mode)
  (evil-local-set-key 'normal [escape] #'evilified-state--normal-state-escape))

(defun evilified-state--restore-normal-state-keymap ()
  "Restore the normal state keymap."
  (evil-local-set-key 'normal [escape] nil)
  (setq evilified-state--major-mode nil)
  (evil-normal-state))

(defun evilified-state--clear-normal-state-keymap ()
  "Clear the normal state keymap."
  (setq-local evil-normal-state-map (cons 'keymap nil))
  (evil-normalize-keymaps))

(defun evilified-state--setup-visual-state-keymap ()
  "Setup the visual state keymap."
  (setq-local evil-visual-state-map
              (cons 'keymap (list (cons ?a evil-outer-text-objects-map)
                                  (cons ?i evil-inner-text-objects-map)
                                  (cons ?o 'exchange-point-and-mark)
                                  (cons ?y 'evil-yank)
                                  (cons 'escape 'evil-exit-visual-state)))))

(defun evilified-state--evilified-state-on-entry ()
  "Setup evilified state."
  (when (derived-mode-p 'magit-mode)
    ;; Courtesy of evil-magit package
    ;; without this set-mark-command activates visual-state which is just
    ;; annoying ;; and introduces possible bugs
    (remove-hook 'activate-mark-hook 'evil-visual-activate-hook t))
  (when (bound-and-true-p evil-surround-mode)
    (setq evilified-state--evil-surround-was-enabled t)
    (make-local-variable 'evil-surround-mode)
    (evil-surround-mode -1))
  (evilified-state--setup-normal-state-keymap)
  (add-hook 'pre-command-hook 'evilified-state--pre-command-hook nil 'local)
  (add-hook 'evil-visual-state-entry-hook
            'evilified-state--visual-state-on-entry nil 'local)
  (add-hook 'evil-visual-state-exit-hook
            'evilified-state--visual-state-on-exit nil 'local))

(defun evilified-state--evilified-state-on-exit ()
  "Undo evilified state's buffer setup, and switch to Normal state.
Leaving evilified state does not automatically run this; see the Commentary.
Only code that enters evilified state temporarily, such as edebug support, calls
this."
  (when evilified-state--evil-surround-was-enabled
    (evil-surround-mode 1)
    (setq evilified-state--evil-surround-was-enabled nil))
  (evilified-state--visual-state-on-exit)
  (evilified-state--restore-normal-state-keymap)
  (remove-hook 'pre-command-hook 'evilified-state--pre-command-hook 'local)
  (remove-hook 'evil-visual-state-entry-hook
               'evilified-state--visual-state-on-entry 'local)
  (remove-hook 'evil-visual-state-exit-hook
               'evilified-state--visual-state-on-exit 'local))

(defalias 'evil-evilified-state-exit 'evilified-state--evilified-state-on-exit)

(defun evilified-state--visual-state-on-entry ()
  "Use restricted keymaps for a selection entered from evilified state."
  (when (eq 'evilified evil-previous-state)
    (setq evilified-state--visual-state-keymaps
          (mapcar (lambda (symbol)
                    (list symbol (local-variable-p symbol) (symbol-value symbol)))
                  '(evil-normal-state-map evil-visual-state-map)))
    (evilified-state--setup-visual-state-keymap)
    (evilified-state--clear-normal-state-keymap)))

(defun evilified-state--visual-state-on-exit ()
  "Restore the keymap bindings saved on entering an evilified selection."
  (when evilified-state--visual-state-keymaps
    (dolist (binding evilified-state--visual-state-keymaps)
      (pcase-let ((`(,symbol ,local-p ,value) binding))
        (if local-p
            (set (make-local-variable symbol) value)
          (kill-local-variable symbol))))
    (setq evilified-state--visual-state-keymaps nil)))

(add-hook 'evil-evilified-state-entry-hook
          'evilified-state--evilified-state-on-entry)

;; Rebuilding a buffer's major mode (such as an Org agenda refresh) kills its
;; buffer-local hooks, but `evil-state' survives, so evilified state is not
;; re-entered and these hooks are not added back.  Mark them permanent so they
;; survive too.
;;
;; `evil-evilified-state-exit' removes them, but it is rarely called.  So if the
;; buffer changes to a major mode that is not evilified, the hooks remain.  Each
;; one checks the Evil state before doing anything, so leftover hooks are
;; harmless.
(put 'evilified-state--pre-command-hook 'permanent-local-hook t)
(put 'evilified-state--visual-state-on-entry 'permanent-local-hook t)
(put 'evilified-state--visual-state-on-exit 'permanent-local-hook t)

;;; default key bindings for all evilified buffers

;; This first one seems redundant with the `bind-map' call above, but in fact,
;; with :override-minor-modes non-nil, `bind-map' no longer sets the key
;; directly in the state keymap.  Since `evilified-state-evilify-map' relies on
;; the bindings in `evil-evilified-state-map' to determine which keys to
;; relocate, we must explicitly add it here.
(define-key evil-evilified-state-map (kbd dotspacemacs-leader-key) 'spacemacs-cmds)
(define-key evil-evilified-state-map "/" 'evil-search-forward)
(define-key evil-evilified-state-map ":" 'evil-ex)
(define-key evil-evilified-state-map "h" 'evil-backward-char)
(define-key evil-evilified-state-map "j" 'evil-next-visual-line)
(define-key evil-evilified-state-map "k" 'evil-previous-visual-line)
(define-key evil-evilified-state-map "l" 'evil-forward-char)
(define-key evil-evilified-state-map "n" 'evil-search-next)
(define-key evil-evilified-state-map "N" 'evil-search-previous)
(define-key evil-evilified-state-map "v" 'evil-visual-char)
(define-key evil-evilified-state-map "V" 'evil-visual-line)
(define-key evil-evilified-state-map "gg" 'evil-goto-first-line)
(define-key evil-evilified-state-map "G" 'evil-goto-line)
(define-key evil-evilified-state-map (kbd "C-f") 'evil-scroll-page-down)
(define-key evil-evilified-state-map (kbd "C-b") 'evil-scroll-page-up)
(define-key evil-evilified-state-map (kbd "C-e") 'evil-scroll-line-down)
(define-key evil-evilified-state-map (kbd "C-y") 'evil-scroll-line-up)
(define-key evil-evilified-state-map (kbd "C-d") 'evil-scroll-down)
(define-key evil-evilified-state-map (kbd "C-u") 'evil-scroll-up)
(define-key evil-evilified-state-map (kbd "C-o") 'evil-jump-backward)
(cond
 ((display-graphic-p)
  ;; In GUI Emacs, use <C-i>, which can be distinguished from <tab>, to avoid
  ;; shadowing any TAB key bindings.
  (define-key evil-evilified-state-map (kbd "<C-i>") 'evil-jump-forward))
 (evil-want-C-i-jump
  ;; In terminal mode, and only if explicitly requested by the user, use C-i,
  ;; which shadows TAB key bindings.
  (define-key evil-evilified-state-map (kbd "C-i") 'evil-jump-forward)))
(define-key evil-evilified-state-map (kbd "C-z") 'evil-emacs-state)
(define-key evil-evilified-state-map (kbd "C-w") 'evil-window-map)
(setq evil-evilified-state-map-original (copy-keymap evil-evilified-state-map))

;;;###autoload
(defmacro evilified-state-evilify-map (map &rest props)
  "Evilify MAP.

Available PROPS:

`:mode SYMBOL'
A mode SYMBOL associated with MAP. Used to add SYMBOL to the list of modes
defaulting to `evilified-state'.

`:evilified-map SYMBOL'
A map SYMBOL of an alternate evilified map, if nil then
`evil-evilified-state-map' is used.

`:eval-after-load SYMBOL'
If specified the evilification of MAP is deferred to the loading of the feature
bound to SYMBOL. May be required for some lazy-loaded maps.

`:pre-bindings EXPRESSIONS'
One or several EXPRESSIONS with the form `KEY FUNCTION':
   KEY1 FUNCTION1
   KEY2 FUNCTION2
These bindings are set in MAP before the evilification happens.

`:bindings EXPRESSIONS'
One or several EXPRESSIONS with the form `KEY FUNCTION':
   KEY1 FUNCTION1
   KEY2 FUNCTION2
These bindings are set directly in evil-evilified-state-map submap.
   ...
Each pair KEYn FUNCTIONn is defined in MAP after the evilification of it."
  (declare (indent 1))
  (let* ((mode (plist-get props :mode))
         (evilified-map (or (plist-get props :evilified-map)
                            'evil-evilified-state-map-original))
         (eval-after-load (plist-get props :eval-after-load))
         (pre-bindings (evilified-state--mplist-get props :pre-bindings))
         (bindings (evilified-state--mplist-get props :bindings))
         (defkey (when bindings `(evil-define-key 'evilified ,map ,@bindings)))
         (body
          `(,@(evilified-state--define-pre-bindings map pre-bindings)
            (let* ((evilified-map-local (copy-keymap ,evilified-map))
                   (sorted-map (evilified-state--sort-keymap
                                evilified-map-local))
                   processed)
              (mapc (lambda (map-entry)
                      (unless (member (car map-entry) processed)
                        (setq processed (evilified-state--evilify-event
                                         ,map ',map evilified-map-local
                                         (car map-entry) (cdr map-entry)))))
                    sorted-map)
              (unless ,(null defkey)
                (,@defkey)))
            (unless ,(null mode)
              (evilified-state--configure-default-state ',mode)))))
    (if (null eval-after-load)
        `(progn ,@body)
      `(with-eval-after-load ',eval-after-load (progn ,@body)))))
(put 'evilified-state-evilify-map 'lisp-indent-function 'defun)

(defun evilified-state--define-pre-bindings (map pre-bindings)
  "Return a list of forms to define PRE-BINDINGS in MAP."
  (let ((pre-binding-forms))
    (while pre-bindings
      (let ((key (pop pre-bindings))
            (func (pop pre-bindings)))
        (push `(define-key ,map ,key ,func)
              pre-binding-forms)))
    (nreverse pre-binding-forms)))

(defun evilified-state--configure-default-state (mode)
  "Configure default state for the passed mode."
  (evil-set-initial-state mode 'evilified))

(defun evilified-state--evilify-event (map map-symbol evil-map event evil-value
                                           &optional processed pending-funcs)
  "Evilify EVENT in MAP and return a list of PROCESSED events."
  (if (and event (or evil-value pending-funcs))
      (let* ((kbd-event (kbd (single-key-description event)))
             (map-value (lookup-key map kbd-event))
             (evil-value (or evil-value
                             (lookup-key evil-map kbd-event)
                             (car (pop pending-funcs)))))
        (when evil-value
          (evil-define-key 'evilified map kbd-event evil-value))
        (when map-value
          (add-to-list 'pending-funcs (cons map-value event) 'append))
        (push event processed)
        (setq processed (evilified-state--evilify-event
                         map map-symbol evil-map
                         (evilified-state--find-new-event event) nil
                         processed pending-funcs)))
    (when pending-funcs
      (message
       (concat (format (concat "Auto-evilification could not remap these "
                               "functions in map `%s':\n")
                       map-symbol)
               (mapconcat (lambda (x)
                            (format "   - `%s' originally mapped on `%s'"
                                    (car x) (single-key-description (cdr x))))
                          pending-funcs "\n")))))
  processed)

(defun evilified-state--find-new-event (event)
  "Return a new event for the evilified EVENT."
  (when event
    (cond
     ((equal event ?\a) nil) ; C-g (cannot remap C-g)
     ((equal event 32) ?')   ; space
     ((equal event ?/) ?\\)
     ((equal event ?:) ?|)
     ((and (numberp event) (<= ?a event) (<= event ?z)) (- event 32))
     ((equal event ?G) (+ (expt 2 25) ?\a)) ; G is mapped directly to C-S-g
     ((and (numberp event) (<= ?A event) (<= event ?Z)) (- event 64))
     ((and (numberp event) (<= 1 event) (<= event 26)) (+ (expt 2 25) event)))))

(defun evilified-state--sort-keymap (map)
  "Sort MAP following the order: `s' > `S' > `C-s' > `C-S-s'"
  (let (list)
    (map-keymap (lambda (a b) (push (cons a b) list)) map)
    (sort list
          (lambda (a b)
            (setq a (car a) b (car b))
            (if (integerp a)
                (if (integerp b)
                    (if (and (< a 256) (< b 256))
                        (> a b)
                      (< a b))
                  t)
              (if (integerp b) nil
                (string< a b)))))))

(defun evilified-state--mplist-get (plist prop)
  "Get the values associated to PROP in PLIST, a modified plist.

A modified plist is one where keys are keywords and values are
all non-keywords elements that follow it.

If there are multiple properties with the same keyword, only the first property
and its values is returned.

Currently this function infloops when the list is circular."
  (let ((tail plist)
        result)
    (while (and (consp tail) (not (eq prop (car tail))))
      (pop tail))
    ;; pop the found keyword
    (pop tail)
    (while (and (consp tail) (not (keywordp (car tail))))
      (push (pop tail) result))
    (nreverse result)))

(provide 'evil-evilified-state)

;;; core-evilified-state.el ends here
