;; -*- lexical-binding: t;

;;; Below are fragments from my Emacs configuration file
;;; (`~/.emacs.d/init.el`) using
;;; [straight.el](https://github.com/radian-software/straight.el) instead of
;;; Emacs builtin `package.el`.  (For old `package.el` based version
;;; see [here](/dotemacs/2022-02-15/)).

;;; The newest version of this config is available from a [github
;;; repo](https://github.com/lukpank/.emacs.d).


;;; Bootstrap straight.el
;;; ---------------------

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(setq package-enable-at-startup nil)
(straight-use-package 'use-package)


;;; Productivity
;;; ------------

;;; ### Options ###

(add-to-list 'load-path "~/.emacs.d/local")

(set-default 'display-line-numbers 'relative)

(editorconfig-mode 1)
(setq gdb-many-windows t
      project-mode-line 'non-remote)

(setq custom-file "~/.emacs.d/custom.el")
(if (file-exists-p custom-file)
    (load custom-file))

;;; ### More efficient buffer/file selection ###

;;; Requires:
;;; [ripgrep](https://github.com/BurntSushi/ripgrep) (rg) and git.

(setq recentf-max-saved-items 100)
(recentf-mode)

(use-package vertico
  :straight t
  :config
  (vertico-mode 1))

(use-package orderless
  :straight t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-pcm-leading-wildcard t))

(use-package marginalia
  :straight t
  :config
  (marginalia-mode 1))

(use-package consult
  :straight t
  :bind ("C-x b" . consult-buffer))

;;; ### Window selection enhancements ###

(winner-mode 1)

(use-package ace-window
  :straight t
  :config
  (setq aw-dispatch-always t
	aw-keys '(?a ?s ?d ?f ?j ?k ?l ?q ?w ?e ?r)
	aw-scope 'frame))

(global-set-key (kbd "C-<left>") #'windmove-left)
(global-set-key (kbd "C-<right>") #'windmove-right)
(global-set-key (kbd "C-<up>") #'windmove-up)
(global-set-key (kbd "C-<down>") #'windmove-down)

(eval-after-load 'comint
  (lambda ()
    (define-key comint-mode-map (kbd "C-<up>") #'windmove-up)
    (define-key comint-mode-map (kbd "C-<down>") #'windmove-down)))

;;; ### In buffer movement enhancements ###

;;; Improved in buffer search

(use-package ace-jump-mode
  :straight t)

;;; Go to last change in the current buffer

(use-package goto-chg
  :straight t
  :defer)

;;; ### Editing enhancements ###

;;; Adding, removing and changing pairs

(use-package smartparens
  :straight t
  :hook ((text-mode prog-mode) . sp--init))

;;; Edit with multiple cursors

(use-package phi-search
  :straight t
  :defer)

(use-package multiple-cursors
  :straight t
  :defer)

;;; Fix trailing spaces but only in modified lines

(use-package ws-butler
  :straight (ws-butler :type git :host github :repo "lewang/ws-butler" :branch "master")
  :hook (prog-mode . ws-butler-mode))

;;; Toggle window zoom

(use-package zoom-window
  :straight t
  :defer
  :bind ("C-c a z" . zoom-window-zoom))

;;; ### Switching buffers ###

;;; Harpoon-like buffer switch

(use-package javelin
  :straight t
  :config
  (global-javelin-minor-mode 1))

;;; ### Switching tabs ###

(defun my-tab-select-1 () (interactive) (tab-select 1))
(defun my-tab-select-2 () (interactive) (tab-select 2))
(defun my-tab-select-3 () (interactive) (tab-select 3))
(defun my-tab-select-4 () (interactive) (tab-select 4))
(defun my-tab-select-5 () (interactive) (tab-select 5))
(defun my-tab-select-6 () (interactive) (tab-select 6))
(defun my-tab-select-7 () (interactive) (tab-select 7))
(defun my-tab-select-8 () (interactive) (tab-select 8))
(defun my-tab-select-9 () (interactive) (tab-select 9))


;;; Modal editing and key definitions
;;; ---------------------------------

;;; Mode and some options

(use-package meow
  :straight t
  :config
  (setq meow-expand-hint-remove-delay 2.0
	meow-use-cursor-position-hack t
	meow-escape-delay 0.2))

;;; Better terminal handling

(setq meow-ignore-keymap (make-keymap))
(meow-define-state ignore
  "meow state with no keys"
  :lighter " [G]"
  :keymap meow-ignore-keymap)
(add-to-list 'meow-mode-state-list
	     '(term-mode . ignore))

(defun my-term-line-mode ()
  (interactive)
  (term-line-mode)
  (meow-normal-mode))

(defun my-term-char-mode ()
  (interactive)
  (term-char-mode)
  (meow-ignore-mode))

(defun my-term-load-hook-fn ()
  (define-key term-mode-map (kbd "C-c C-j") 'my-term-line-mode)
  (define-key term-mode-map (kbd "C-c C-k") 'my-term-char-mode)
  (define-key term-raw-escape-map (kbd "C-j") 'my-term-line-mode)
  (define-key term-raw-escape-map (kbd "C-k") 'my-term-char-mode))

(add-hook 'term-load-hook #'my-term-load-hook-fn)

;;; More like kakoune

(add-to-list 'meow-selection-command-fallback
	     '(meow-kill . meow-delete))

(defun my-insert-at-beginning-of-line-text ()
  (interactive)
  (beginning-of-line-text)
  (meow-insert))

(defun my-append-at-end-of-line ()
  (interactive)
  (end-of-line)
  (if (region-active-p)
      (meow-cancel-selection))
  (meow-insert))

(defun my-switch-to-alternate-buffer ()
  (interactive)
  (switch-to-buffer (other-buffer)))

;;; Support for multiple cursors

(defun my-meow-till-expand (n c)
  (interactive "p\ncExpand till:")
  (my-meow-till n c t))

(defun my-meow-till (n c &optional expand)
  (interactive "p\ncTill:")
  (if (and (boundp 'multiple-cursors-mode) multiple-cursors-mode)
      (mc/execute-command-for-all-cursors
       (lambda ()
	 (interactive)
	 (meow-till n c expand)))
      (meow-till n c expand)))

(defun my-meow-find-expand (n c)
  (interactive "p\ncExpand find:")
  (my-meow-find n c t))

(defun my-meow-find (n c &optional expand)
  (interactive "p\ncFind:")
  (if (and (boundp 'multiple-cursors-mode) multiple-cursors-mode)
      (mc/execute-command-for-all-cursors
       (lambda ()
	 (interactive)
	 (meow-find n c expand)))
      (meow-find n c expand)))

;;; Key definitions (mix of kakoune keys, meow keys and my own)

(meow-motion-define-key
 '("j" . meow-next)
 '("k" . meow-prev)
 '("<escape>" . ignore))

(meow-normal-define-key
 '("<escape>" . ignore)
 '("(" . meow-page-up)
 '(")" . meow-page-down)
 '("," . meow-inner-of-thing)
 '("-" . negative-argument)
 '("." . meow-bounds-of-thing)
 '("/" . meow-visit)
 '("0" . meow-expand-0)
 '("1" . meow-expand-1)
 '("2" . meow-expand-2)
 '("3" . meow-expand-3)
 '("4" . meow-expand-4)
 '("5" . meow-expand-5)
 '("6" . meow-expand-6)
 '("7" . meow-expand-7)
 '("8" . meow-expand-8)
 '("9" . meow-expand-9)
 '(":" . "M-x")
 '(";" . meow-reverse)
 '(">" . meow-indent)
 '("[" . meow-beginning-of-thing)
 '("]" . meow-end-of-thing)
 '("`" . downcase-dwim)
 '("a" . meow-append)
 '("A" . my-append-at-end-of-line)
 '("b" . meow-back-word)
 '("B" . meow-back-symbol)
 '("c" . meow-change)
 '("C" . meow-change-save)
 '("d" . meow-kill)
 '("e" . meow-next-word)
 '("E" . meow-next-symbol)
 '("f" . my-meow-find)
 '("F" . my-meow-find-expand)
 '("g." . goto-last-change)
 '("g:" . meow-goto-line)
 '("ga" . my-switch-to-alternate-buffer)
 '("gb" . meow-pop-marker)
 '("gd" . meow-find-ref)
 '("ge" . end-of-buffer)
 '("gf" . find-file-at-point)
 '("gg" . beginning-of-buffer)
 '("gh" . beginning-of-line)
 '("gi" . beginning-of-line-text)
 '("gj" . join-line)
 '("gJ" . meow-join)
 '("gl" . end-of-line)
 '("go" . meow-pop-or-unpop-to-mark)
 '("gr" . xref-find-references)
 '("sb" . sp-backward-sexp)
 '("sB" . sp-backward-barf-sexp)
 '("sd" . sp-down-sexp)
 '("sf" . sp-forward-sexp)
 '("sF" . sp-forward-barf-sexp)
 '("ss" . sp-slurp-hybrid-sexp)
 '("su" . sp-backward-up-sexp)
 '("swc" . sp-wrap-curly)
 '("swr" . sp-wrap-round)
 '("sws" . sp-wrap-square)
 '("swu" . sp-unwrap-sexp)
 '("swx" . sp-rewrap-sexp)
 '("gy" . eglot-find-typeDefinition)
 '("G" . meow-grab)
 '("h" . meow-left)
 '("H" . meow-left-expand)
 '("i" . meow-insert)
 '("I" . my-insert-at-beginning-of-line-text)
 '("j" . meow-next)
 '("J" . meow-next-expand)
 '("k" . meow-prev)
 '("K" . meow-prev-expand)
 '("l" . meow-right)
 '("L" . meow-right-expand)
 '("m" . meow-block)
 '("M" . meow-to-block)
 '("n" . meow-search)
 '("N" . mc/mark-next-like-this)
 '("o" . meow-open-below)
 '("O" . meow-open-above)
 '("p" . meow-yank)
 '("q" . meow-end-or-call-kmacro)
 '("Q" . kmacro-start-macro-or-insert-counter)
 '("r" . repeat)
 '("R" . meow-replace)
 '("S" . mc/edit-ends-of-lines)
 '("t" . my-meow-till)
 '("T" . my-meow-till-expand)
 '("u" . meow-undo)
 '("U" . undo-redo)
 '("vv" . recenter)
 '("w" . meow-mark-word)
 '("W" . meow-mark-symbol)
 '("x" . meow-line)
 '("X" . meow-line-expand)
 '("y" . meow-save)
 '("|" . shell-command-on-region)
 '("~" . upcase-dwim))

(meow-leader-define-key
 '("0" . meow-digit-argument)
 '("1" . meow-digit-argument)
 '("2" . meow-digit-argument)
 '("3" . meow-digit-argument)
 '("4" . meow-digit-argument)
 '("5" . meow-digit-argument)
 '("6" . meow-digit-argument)
 '("7" . meow-digit-argument)
 '("8" . meow-digit-argument)
 '("9" . meow-digit-argument)
 '(";" . meow-cancel-selection)
 '("ab" . project-switch-to-buffer)
 '("ac" . meow-comment)
 '("ag" . magit)
 '("aj" . next-error)
 '("ak" . previous-error)
 '("am" . project-compile)
 '("ar" . ivy-resume)
 '("br" . remember)
 '("bR" . remember-region)
 '("d" . ace-jump-char-mode)
 '("fa" . consult-fd)
 '("fp" . project-find-file)
 '("fr" . consult-recent-file)
 '("j" . ace-jump-word-mode)
 '("k" . ace-jump-line-mode)
 '("la" . eglot-code-actions)
 '("lf" . eglot-format)
 '("lh" . eldoc)
 '("N" . mc/mark-previous-like-this)
 '("oa" . my-ample-theme)
 '("od" . my-dark-theme)
 '("ol" . my-light-theme)
 '("ot" . consult-theme)
 '("p" . meow-clipboard-yank)
 '("r" . meow-query-replace)
 '("sa" . consult-git-grep)
 '("sb" . consult-line-multi)
 '("sg" . consult-ripgrep)
 '("si" . consult-imenu)
 '("sj" . consult-imenu-multi)
 '("sl" . consult-line)
 '("sm" . consult-mark)
 '("so" . consult-outline)
 '("sp" . project-find-regexp)
 '("sP" . project-query-replace-regexp)
 '("sr" . consult-register)
 '("t0" . tab-close)
 '("t1" . my-tab-select-1)
 '("t2" . my-tab-select-2)
 '("t3" . my-tab-select-3)
 '("t4" . my-tab-select-4)
 '("t5" . my-tab-select-5)
 '("t6" . my-tab-select-6)
 '("t7" . my-tab-select-7)
 '("t8" . my-tab-select-8)
 '("t9" . my-tab-select-9)
 '("te" . tab-last)
 '("th" . tab-previous)
 '("tl" . tab-next)
 '("tn" . tab-new)
 '("tr" . tab-recent)
 '("tR" . tab-rename)
 '("ts" . tab-switch)
 '("u" . meow-pop-selection)
 '("U" . meow-undo-in-selection)
 '("w" . ace-window)
 '("y" . meow-clipboard-save))

;;; Turn on the mode

(meow-global-mode 1)

;;; Programming modes
;;; -----------------

;;; ### LSP ###

(defun my-eglot-managed-mode-hook-fn ()
  (if (eglot-managed-p)
      (eglot-inlay-hints-mode -1)))

(add-hook 'eglot-managed-mode-hook 'my-eglot-managed-mode-hook-fn)

;;; ### Treesiter ###

(setq treesit-enabled-modes t
      treesit-auto-install-grammar 'always
      treesit-language-source-alist
      '((c3 "https://github.com/c3lang/tree-sitter-c3")))

;;; ### Go ###

(add-hook 'go-ts-mode-hook 'eglot-ensure)

;;; ### Templ ###

(use-package templ-ts-mode
  :straight (templ-ts-mode :type git :host github :repo "danderson/templ-ts-mode"
			   :fork (:host github :repo "easilok/templ-ts-mode" :branch "fix-emacs-31"))
  :defer)

;;; ### Cython ###

(use-package cython-mode
  :straight t
  :defer)

;;; ### C3 ###

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(c3-ts-mode . ("c3_ls"))))

(setq c3-ts-mode-indent-offset 8)

(add-hook 'c3-ts-mode-hook 'eglot-ensure)

(autoload #'c3-ts-mode "c3-ts-mode" nil t)

(defun load-grammar-c3-ts-mode ()
  (require 'treesit)
  (treesit-ensure-installed 'c3)
  (c3-ts-mode))

(if (treesit-language-available-p 'c3)
    (add-to-list 'auto-mode-alist '("\\.c3[it]?\\'" . c3-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.c3[it]?\\'" . load-grammar-c3-ts-mode)))


;;; Other modes
;;; -----------

;;; ### Markdown ###

(when (>= emacs-major-version 31)
  (autoload #'markdown-ts-mode "markdown-ts-mode" nil t)
  (add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-ts-mode)))

;;; ### Terminal ###

(use-package shell-pop
  :straight t
  :bind ("<f8>" . shell-pop)
  :custom
  (shell-pop-universal-key "C-c a t")
  (shell-pop-window-position "bottom")
  (shell-pop-shell shell-file-name)
  (shell-pop-window-size 30)
  (shell-pop-full-span t)
  (shell-pop-autocd-to-working-dir nil)
  (shell-pop-shell-type '("terminal" "*terminal*"
			  (lambda ()
			    (term shell-pop-term-shell)))))

;;; ### Git ###

(use-package magit
  :straight t
  :bind (:map magit-mode-map
	      ("C-k" . magit-discard)))

;;; Appearance
;;; ----------

;;; ### Minimalistic look ###

(setq inhibit-startup-screen t)
(set-scroll-bar-mode 'right)
(menu-bar-mode 0)
(tool-bar-mode 0)
(scroll-bar-mode 0)
(blink-cursor-mode -1)

;;; ### Mode line ###

(use-package sleek-modeline
  :straight (sleek-modeline
             :type git
             :host github
             :repo "abidanBrito/sleek-modeline")
  :custom
  (sleek-modeline-show-modal-state t)
  :config
  (sleek-modeline-mode 1))

;;; ### Themes ###

(use-package au-themes
  :straight t
  :defer)

(use-package ample-theme
  :straight t
  :defer)

(defun my-dark-theme ()
  (interactive)
  (load-theme 'au-parchment-night t))

(defun my-ample-theme ()
  (interactive)
  (load-theme 'ample t))

(defun my-light-theme ()
  (interactive)
  (load-theme 'modus-operandi t))

(if (file-exists-p "~/.lightmode")
    (my-light-theme)
  (my-dark-theme))
