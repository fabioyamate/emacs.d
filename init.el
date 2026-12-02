;;; init.el --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:
;; ============================================================================
;; 1. Performance de Startup & Gerenciamento de Pacotes (Emacs 29+)
;; ============================================================================

;; Aumenta o threshold do GC durante o boot para acelerar a leitura do init.el
(setq gc-cons-threshold (* 50 1024 1024))
;; Restaura para 16MB após o startup para evitar travamentos durante a digitação
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024))))

(setq load-prefer-newer t)

(require 'package)
(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))

(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))
(package-initialize)

(unless package-archive-contents
  (package-refresh-contents))

;; use-package já é nativo no Emacs 29+ (não precisa de require nem package-install)
(setq use-package-always-ensure t)
(setq use-package-verbose t)

;; Isola variáveis geradas pelo Customize fora do init.el
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

;; ============================================================================
;; 2. Interface, Arquivos e Configurações Gerais
;; ============================================================================

(defconst savefile-dir (expand-file-name "savefile" user-emacs-directory))
(unless (file-exists-p savefile-dir)
  (make-directory savefile-dir t))

(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(menu-bar-mode -1)
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(blink-cursor-mode -1)

(setq ring-bell-function 'ignore
      inhibit-startup-screen t
      scroll-margin 0
      scroll-conservatively 100000
      scroll-preserve-screen-position 1
      require-final-newline t
      tab-always-indent 'complete
      large-file-warning-threshold 100000000)

(setq-default indent-tabs-mode nil
              tab-width 4
              truncate-lines t)

(line-number-mode t)
(column-number-mode t)
(size-indication-mode t)
(delete-selection-mode t)
(global-auto-revert-mode t)
(global-hl-line-mode 1)
(fset 'yes-or-no-p 'y-or-n-p)

(setq frame-title-format
      '((:eval (if (buffer-file-name)
                   (abbreviate-file-name (buffer-file-name))
                 "%b"))))

;; Fonte protegida para não falhar em modo terminal (-nw)
(when (display-graphic-p)
  (set-frame-font "Hack-16" nil t))

;; Backups e autosaves no diretório temporário
(setq backup-directory-alist `((".*" . ,temporary-file-directory))
      auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))

;; UTF-8
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)

;; Hippie expand
(setq hippie-expand-try-functions-list
      '(try-expand-dabbrev
        try-expand-dabbrev-all-buffers
        try-expand-dabbrev-from-kill
        try-complete-file-name-partially
        try-complete-file-name
        try-expand-all-abbrevs
        try-expand-list
        try-expand-line
        try-complete-lisp-symbol-partially
        try-complete-lisp-symbol))

;; Atalhos globais
(global-set-key (kbd "M-/") #'hippie-expand)
(global-set-key (kbd "s-/") #'hippie-expand)
(global-set-key (kbd "C-x C-b") #'ibuffer)
(global-set-key (kbd "C-x \\") #'align-regexp)
(global-set-key (kbd "s-<") #'beginning-of-buffer)
(global-set-key (kbd "s->") #'end-of-buffer)
(global-set-key (kbd "s-q") #'fill-paragraph)
(global-set-key (kbd "s-x") #'execute-extended-command)

(define-key 'help-command (kbd "C-f") #'find-function)
(define-key 'help-command (kbd "C-k") #'find-function-on-key)
(define-key 'help-command (kbd "C-v") #'find-variable)
(define-key 'help-command (kbd "C-l") #'find-library)
(define-key 'help-command (kbd "C-i") #'info-display-manual)

;; ============================================================================
;; 3. Pacotes Nativos (Built-in -> :ensure nil)
;; ============================================================================

(use-package lisp-mode
  :ensure nil
  :hook ((emacs-lisp-mode . eldoc-mode)
         (lisp-interaction-mode . eldoc-mode)
         (eval-expression-minibuffer-setup . eldoc-mode))
  :bind (:map emacs-lisp-mode-map
              ("C-c C-z" . bozhidar-visit-ielm)
              ("C-c C-c" . eval-defun)
              ("C-c C-b" . eval-buffer))
  :config
  (defun bozhidar-visit-ielm ()
    "Switch to default `ielm' buffer. Start `ielm' if it's not already running."
    (interactive)
    (require 'crux)
    (crux-start-or-switch-to 'ielm "*ielm*")))

(use-package ielm
  :ensure nil
  :hook (ielm-mode . eldoc-mode))

(use-package paren
  :ensure nil
  :config
  (show-paren-mode 1))

(use-package abbrev
  :ensure nil
  :custom
  (save-abbrevs 'silently)
  :config
  (setq-default abbrev-mode t))

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-buffer-name-style 'forward)
  (uniquify-separator "/")
  (uniquify-after-kill-buffer-p t)
  (uniquify-ignore-buffers-re "^\\*"))

(use-package saveplace
  :ensure nil
  :custom
  (save-place-file (expand-file-name "saveplace" bozhidar-savefile-dir))
  :config
  (save-place-mode 1))

(use-package savehist
  :ensure nil
  :custom
  (savehist-additional-variables '(search-ring regexp-search-ring))
  (savehist-autosave-interval 60)
  (savehist-file (expand-file-name "savehist" savefile-dir))
  :config
  (savehist-mode 1))

(use-package recentf
  :ensure nil
  :custom
  (recentf-save-file (expand-file-name "recentf" savefile-dir))
  (recentf-max-saved-items 500)
  (recentf-max-menu-items 15)
  (recentf-auto-cleanup 'never)
  :config
  (recentf-mode 1))

(use-package windmove
  :ensure nil
  :config
  (windmove-default-keybindings))

(use-package dired
  :ensure nil
  :custom
  (dired-recursive-deletes 'always)
  (dired-recursive-copies 'always)
  (dired-dwim-target t)
  :config
  (put 'dired-find-alternate-file 'disabled nil)
  (require 'dired-x))

(use-package whitespace
  :ensure nil
  :hook ((prog-mode . whitespace-mode)
         (text-mode . whitespace-mode)
         (before-save . whitespace-cleanup))
  :custom
  (whitespace-style '(face tabs empty trailing)))

(use-package flyspell
  :ensure nil
  :hook ((text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode))
  :init
  (when (eq system-type 'windows-nt)
    (add-to-list 'exec-path "C:/Program Files (x86)/Aspell/bin/"))
  :custom
  (ispell-program-name "aspell")
  (ispell-extra-args '("--sug-mode=ultra")))

;; ============================================================================
;; 4. Tema, Navegação & Completion (Ido + Projectile sem conflito com Helm)
;; ============================================================================

(use-package solarized-theme
  :config
  (load-theme 'solarized-dark t))

(use-package exec-path-from-shell
  :if (memq window-system '(mac ns))
  :config
  (exec-path-from-shell-initialize))

(use-package ido
  :ensure nil
  :custom
  (ido-enable-prefix nil)
  (ido-enable-flex-matching t)
  (ido-create-new-buffer 'always)
  (ido-use-filename-at-point 'guess)
  (ido-max-prospects 10)
  (ido-save-directory-list-file (expand-file-name "ido.hist" savefile-dir))
  (ido-default-file-method 'selected-window)
  (ido-auto-merge-work-directories-length -1)
  :config
  (ido-mode 1))

(use-package ido-completing-read+
  :after ido
  :config
  (ido-ubiquitous-mode 1))

(use-package flx-ido
  :after ido
  :custom
  (ido-use-faces nil)
  :config
  (flx-ido-mode 1))

(use-package smex
  :bind ("M-x" . smex))

(use-package projectile
  :demand t
  :bind (("s-p" . projectile-command-map)
         ("C-t" . projectile-find-file))
  :custom
  (projectile-completion-system 'ido)
  :config
  (projectile-mode 1))

(use-package avy
  :bind (("<f18>" . avy-goto-word-or-subword-1)
         ("s-," . avy-goto-char))
  :custom
  (avy-background t))

(use-package expand-region
  :bind ("C-=" . er/expand-region))

(use-package anzu
  :bind (("M-%" . anzu-query-replace)
         ("C-M-%" . anzu-query-replace-regexp))
  :config
  (global-anzu-mode 1))

(use-package multiple-cursors
  :bind (("C-S-c C-S-c" . mc/edit-lines)
         ("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)
         ("C-c C-<" . mc/mark-all-like-this)))

(use-package easy-kill
  :bind ([remap kill-ring-save] . easy-kill))

(use-package move-text
  :bind (([(meta shift up)] . move-text-up)
         ([(meta shift down)] . move-text-down)))

(use-package zop-to-char
  :bind (("M-z" . zop-up-to-char)
         ("M-Z" . zop-to-char)))

(use-package imenu-anywhere
  :bind (("C-c i" . imenu-anywhere)
         ("s-i" . imenu-anywhere)))

(use-package crux
  :bind (("C-c o" . crux-open-with)
         ("M-o" . crux-smart-open-line)
         ("C-c n" . crux-cleanup-buffer-or-region)
         ("C-c f" . crux-recentf-ido-find-file)
         ("C-M-z" . crux-indent-defun)
         ("C-c u" . crux-view-url)
         ("C-c e" . crux-eval-and-replace)
         ("C-c w" . crux-swap-windows)
         ("C-c D" . crux-delete-file-and-buffer)
         ("C-c r" . crux-rename-buffer-and-file)
         ("C-c t" . crux-visit-term-buffer)
         ("C-c k" . crux-kill-other-buffers)
         ("C-c TAB" . crux-indent-rigidly-and-copy-to-clipboard)
         ("C-c I" . crux-find-user-init-file)
         ("C-c S" . crux-find-shell-init-file)
         ("s-r" . crux-recentf-ido-find-file)
         ("s-j" . crux-top-join-line)
         ("C-^" . crux-top-join-line)
         ("s-k" . crux-kill-whole-line)
         ("C-<backspace>" . crux-kill-line-backwards)
         ("s-o" . crux-smart-open-line-above)
         ([remap move-beginning-of-line] . crux-move-beginning-of-line)
         ([(shift return)] . crux-smart-open-line)
         ([(control shift return)] . crux-smart-open-line-above)
         ([remap kill-whole-line] . crux-kill-whole-line)
         ("C-c s" . crux-ispell-word-then-abbrev)))

;; ============================================================================
;; 5. Git, Busca, Autocomplete & Diagnósticos
;; ============================================================================

(use-package magit
  :bind ("C-x g" . magit-status))

(use-package diff-hl
  :hook ((dired-mode . diff-hl-dired-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :init
  (global-diff-hl-mode 1))

(use-package ag
  :defer t)

(use-package pt
  :defer t)

(use-package company
  :hook (after-init . global-company-mode))

(use-package flycheck
  :hook (after-init . global-flycheck-mode))

(use-package super-save
  :config
  (super-save-mode 1))

(use-package which-key
  ;; No Emacs 30+ virou nativo; no Emacs 29 ainda é instalado do ELPA
  :ensure t
  :config
  (which-key-mode 1))

;; ============================================================================
;; 6. Lisp & Ecossistema Clojure (100% Lazy)
;; ============================================================================

(use-package elisp-slime-nav
  :hook ((emacs-lisp-mode . elisp-slime-nav-mode)
         (ielm-mode . elisp-slime-nav-mode)))

(use-package paredit
  :hook ((emacs-lisp-mode . paredit-mode)
         (lisp-interaction-mode . paredit-mode)
         (ielm-mode . paredit-mode)
         (lisp-mode . paredit-mode)
         (eval-expression-minibuffer-setup . paredit-mode)
         (clojure-mode . paredit-mode)
         (cider-repl-mode . paredit-mode))
  :bind (:map paredit-mode-map
              ("M-?" . nil)))

(use-package yasnippet
  :hook (clojure-mode . yas-minor-mode)
  :config
  (yas-reload-all))

(use-package aggressive-indent
  :hook ((emacs-lisp-mode . aggressive-indent-mode)
         (clojure-mode . aggressive-indent-mode)))

(use-package rainbow-delimiters
  :hook ((emacs-lisp-mode . rainbow-delimiters-mode)
         (ielm-mode . rainbow-delimiters-mode)
         (clojure-mode . rainbow-delimiters-mode)
         (cider-repl-mode . rainbow-delimiters-mode)
         (haskell-mode . rainbow-delimiters-mode)))

(use-package rainbow-mode
  :hook (prog-mode . rainbow-mode))

(use-package clojure-mode
  :hook (clojure-mode . subword-mode)
  :init
  (setenv "LEIN_USE_BOOTCLASSPATH" "no")
  :config
  (put-clojure-indent 'flow 'defun)
  (put-clojure-indent 'fact 1)
  (put-clojure-indent 'facts 1)
  (put-clojure-indent 'against-background 0)
  (put-clojure-indent 'provided 0)
  (put-clojure-indent 'fnk 'defun)
  (put-clojure-indent 'mlet 1)
  (put-clojure-indent 'branch 'defun)
  (put-clojure-indent 'alet 'defun)
  (put-clojure-indent 'as-of 'defun)
  (put-clojure-indent 'request-context 'defun)
  (put-clojure-indent 'for-all 'defun))

(use-package cider
  :hook ((cider-mode . eldoc-mode)
         (cider-repl-mode . eldoc-mode)))

(use-package clj-refactor
  :hook (clojure-mode . clj-refactor-mode)
  :custom
  (cljr-favor-prefix-notation nil)
  (cljr-auto-clean-ns t)
  :config
  (cljr-add-keybindings-with-prefix "C-c C-m"))

;; ============================================================================
;; 7. Outras Linguagens (Carregamento sob demanda por extensão/hook)
;; ============================================================================

(use-package css-mode
  :ensure nil
  :custom
  (css-indent-offset 2))

(use-package ruby-mode
  :ensure nil
  :hook (ruby-mode . subword-mode))

(use-package inf-ruby
  :hook (ruby-mode . inf-ruby-minor-mode))

(use-package erlang
  :defer t)

(use-package markdown-mode
  :mode ("\\.md\\'" "\\.markdown\\'"))

(use-package yaml-mode
  :mode "\\.ya?ml\\'")

(use-package json-mode
  :mode ("\\.json\\'" "\\.json\\.base\\'")
  :custom
  (js-indent-level 4))

(use-package elm-mode
  :mode "\\.elm\\'"
  :hook ((elm-mode . elm-indent-simple-mode)
         (elm-mode . elm-format-on-save-mode)))

(use-package idris-mode
  :mode "\\.idr\\'")

(use-package haskell-mode
  :mode "\\.hs\\'"
  :bind (:map haskell-mode-map
              ("M-." . haskell-mode-jump-to-def-or-tag)
              ("C-c C-c" . haskell-compile)
              ("C-c C-l" . haskell-process-load-or-reload)
              ("C-`" . haskell-interactive-bring)
              ("C-c C-t" . haskell-process-do-type)
              ("C-c C-i" . haskell-process-do-info))
  :custom
  (haskell-stylish-on-save t)
  (haskell-tags-on-save t)
  (haskell-compile-cabal-build-command "stack build")
  (haskell-process-suggest-remove-import-lines t)
  (haskell-process-auto-import-loaded-modules t)
  (haskell-process-log t)
  (haskell-process-type 'stack-ghci)
  (haskell-indentation-layout-offset 4)
  (haskell-indentation-left-offset 4)
  :hook ((haskell-mode . haskell-indentation-mode)
         (haskell-mode . interactive-haskell-mode)
         (haskell-mode . haskell-doc-mode)
         (haskell-mode . haskell-auto-insert-module-template)
         (haskell-mode . subword-mode))
  :config
  (add-hook 'haskell-mode-hook (lambda () (setq-local tab-width 4))))

;; ============================================================================
;; 8. Ajustes Específicos Windows
;; ============================================================================

(when (eq system-type 'windows-nt)
  (setq w32-pass-lwindow-to-system nil
        w32-lwindow-modifier 'super
        w32-pass-rwindow-to-system nil
        w32-rwindow-modifier 'super
        w32-pass-apps-to-system nil
        w32-apps-modifier 'hyper)

  (when (display-graphic-p)
    (set-frame-font "Source Code Pro 18" nil t))

  (add-to-list 'exec-path "C:/Program Files/Git/bin")
  (add-to-list 'exec-path "C:/Program Files/Git/mingw64/bin")
  (setenv "PATH" (concat "C:/Program Files/Git/bin;"
                         "C:/Program Files/Git/mingw64/bin;"
                         (getenv "PATH")))
  (add-to-list 'exec-path "C:/Program Files/7-Zip"))

;;; init.el ends here
