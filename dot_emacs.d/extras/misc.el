;; all the things too small for their own file, but too big to be in
;; init.el and which don't have a general theme of their own.

;; which-key is a minor mode for Emacs that displays the key indings
;; following your currently entered incomplete command (a prefix) in a
;; popup.
(use-package  which-key
  :blackout
  :init
  (setq which-key-sort-order 'which-key-key-order-alpha)
  (which-key-mode)
  :bind* (("C-z ?" . which-key-show-top-level))
  :config
  (progn (which-key-mode t)
	 (which-key-add-key-based-replacements "C-z ?" "top level bindings")))

(use-package  comment-dwim-2  :bind (("M-;" . comment-dwim-2)))

(use-package  persistent-scratch
  :config (persistent-scratch-setup-default))

;; ripgrep search
(use-package  rg)

;; When you visit a file, point goes to the last place where it was
;; when you previously visited the same file.
(use-package  saveplace
  :init (save-place-mode 1)
  :config
  (progn
    (setq-default save-place t)
    (setq save-place-limit nil)))

(use-package easysession
  :ensure t
  :delight
  :diminish ES
  :custom
  ;; Interval between automatic session saves
  (easysession-save-interval (* 10 60))
  :init
  ;; Name the session after the TMUX session (falling back to "main"),
  ;; mirroring how the Emacs server is named in init.el, so each tmux
  ;; session persists its own state. Runs at depth 101, before the load
  ;; hook below (depth 102), so the correct session is loaded.
  (add-hook 'emacs-startup-hook
            (lambda ()
              (easysession-set-current-session-name
               (or (and (fboundp 'my/tmux-session-name)
                        (my/tmux-session-name))
                   "main")))
            101)
  (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
  (add-hook 'emacs-startup-hook #'easysession-save-mode 103))

;;Vundo (visual undo) displays the undo history as a tree and lets you
;;move in the tree to go back to previous buffer states. To use
;;vundo,type M-x vundo RET in the buffer you want to undo. An undo
;;tree buffer should pop up.
(use-package vundo)


;; C-w becomes backspace if no region active. If a region is active,
;; delete it.
(defun vz/backward-delete-or-kill-region (arg)
  "Run `kill-region' if region is active or
`backward-delete-char'."
  (interactive "p")
  (if (use-region-p)
      (kill-region (region-beginning) (region-end))
    (if (bound-and-true-p paredit-mode)
        (paredit-backward-delete arg)
      (backward-delete-char arg))))
(bind-key "C-w" 'vz/backward-delete-or-kill-region)

;; forward-sentence and org-forward-sentence (both M-e by default)
;; seem spectacularly useless at detecting the end of sentences in
;; English. Try this instead.
(use-package  sentence-navigation
  :defer t)
(bind-key "M-e" 'sentence-nav-forward)
(bind-key "M-a" 'sentence-nav-backward)

(use-package avy
  :bind (("M-j" . avy-goto-char-timer)))

;; Helpful is an alternative to the built-in Emacs help that provides
;; much more contextual information.
(use-package helpful)
(bind-key "C-h f" #'helpful-callable)
(bind-key "C-h v" #'helpful-variable)
(bind-key "C-h k" #'helpful-key)
(bind-key "C-h x" #'helpful-command)

;; Replace highlighted text with what I type rather than just
;; inserting at point.
(delete-selection-mode t)

;;This package can show available bindings in the current buffer.
(use-package free-keys
  :commands free-keys)

;; see http://www.dr-qubit.org/undo-tree/undo-tree.txt for instructions - C-x u is the shit
(use-package undo-tree
  :init
  (global-undo-tree-mode))

;; Prevent undo tree files from polluting the file systems
(setq undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo")))

(use-package dumb-jump
  :ensure t
  :custom
  (dumb-jump-prefer-searcher 'rg)
  (xref-show-definitions-function #'consult-xref)
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(context-menu-mode t)

; Source - https://stackoverflow.com/a/358740
; Posted by user45273, modified by community. See post 'Timeline' for change history
; Retrieved 2026-12-09, License - CC BY-SA 3.0

;; bury *scratch* buffer instead of kill it
(defadvice kill-buffer (around kill-buffer-around-advice activate)
  (let ((buffer-to-kill (ad-get-arg 0)))
    (if (equal buffer-to-kill "*scratch*")
        (bury-buffer)
      ad-do-it)))
