;;; init.el --- Emacs init file  -*- lexical-binding: t -*-
;;; Commentary:
;; Remember to use `\\[set-selective-display]' (C-x $)
;;; Code:

;; Always download packages we need
(require 'use-package-ensure)
(setq use-package-always-ensure t)

;; Where my custom elisp lives
(defconst my-elisp-dir (expand-file-name "elisp/" user-emacs-directory))

;; MELPA
(use-package package
  :config
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
  (add-to-list 'package-archives '("org" . "https://orgmode.org/elpa/") t))

(message "Starting Emacs...")

;; Load customizations
(setq custom-file (concat user-emacs-directory "custom.el"))
(if (file-exists-p custom-file)
    (load custom-file))


;; Custom functions
(defvar darwin-p (eq system-type 'darwin)
  "Is this machine darwin?")

(defmacro when-darwin (&rest body)
  "Evaluate BODY when the system is darwin."
  `(when (eq system-type 'darwin)
     ,@body))

(defun my-add-whitespace-hook ()
  "Add a hook to cleanup whitespace on save."
  ; previously used write-contents-functions, interesting hook.
  (add-hook 'before-save-hook #'delete-trailing-whitespace nil t))

(defun my-prog-auto-fill ()
  "Auto fill only comments in `prog-mode'. Used as a hook."
  (setq-local comment-auto-fill-only-comments t)
  (auto-fill-mode))

(defun my-git-configure-user ()
  "Configure the current git repository with my details."
  (interactive)
  (shell-command (concat "git config --local user.name dantecatalfamo && git config --local user.email " user-mail-address))
  (message "Git configured with username dantecatalfamo and email %s" user-mail-address))

(defun my-lsp-install-save-hooks ()
  "Add hooks for lsp-mode.")
  ; (add-hook 'before-save-hook #'lsp-format-buffer nil t)
  ;; (add-hook 'before-save-hook #'lsp-organize-imports nil t))

(defun my-lsp-conditionally-defer ()
    "Only run `lsp-deferred' if a buffer is local."
    (when (null (file-remote-p default-directory))
      (lsp-deferred)
      (my-lsp-install-save-hooks)))


(defun my-go-playground ()
  "Create a go playground buffer."
  (interactive)
  (let ((default-directory (car (process-lines "mktemp" "-d"))))
    (find-file "playground.go")
    (insert "package main

import \"fmt\"

func main () {
    fmt.Println(\"hello\")
}")
    (lsp-workspace-folders-add ".")
    (add-hook 'after-save-hook (lambda () (compile "go run playground.go")) 0 t)))

(defun my-diff-this-buffer-with-file ()
  "Diffs the current buffer with the saved file."
  (interactive)
  (if (not buffer-file-name)
      (message "Buffer has no file on disk.")
    (diff-buffer-with-file (current-buffer))
    (switch-to-buffer-other-frame "*Diff*")))

(defun my-capitalize-first-char (&optional string)
  "Capitalize only the first character of the input STRING."
  (when (and string (> (length string) 0))
    (let ((first-char (substring string nil 1))
          (rest-str   (substring string 1)))
      (concat (capitalize first-char) rest-str))))

;; Package configuration
(use-package agent-shell)


(use-package async
  :init
  (async-bytecomp-package-mode))


(use-package autorevert
  :ensure nil
  :diminish
  :hook (after-init . global-auto-revert-mode))


(use-package browse-at-remote
  :commands browse-at-remote)


(use-package cape
  :ensure t
  :bind ("C-c p" . cape-prefix-map)
  :config
  (add-hook 'completion-at-point-functions (cape-capf-super #'cape-dabbrev #'cape-file #'cape-dict #'cape-emoji)))


(use-package cc-mode
  :ensure nil
  :defer t
  :hook (c-mode . (lambda () (setq tab-width 8))))


(use-package corfu
  :ensure t
  :defer nil
  :bind
  (:map corfu-map ("C-SPC" . #'corfu-insert-separator))
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode)
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  ;; (corfu-quit-at-boundary t)
  (corfu-quit-no-match t)
  (corfu-preview-current nil)
  (corfu-popupinfo-delay 0.5)
  :config
  (add-hook 'eshell-mode-hook (lambda () (setq-local corfu-auto nil))))


(use-package corfu-terminal
  :after corfu
  :config
  (unless (display-graphic-p)
    (corfu-terminal-mode +1)))


(use-package consult
  :bind (("C-x b" . #'consult-buffer)
	     ("M-y" . #'consult-yank-from-kill-ring)
         ("C-c g" . #'consult-ripgrep)
         ("C-c i" . #'consult-imenu)
         ("C-c o" . #'consult-line))
  :config
  (add-to-list 'consult-buffer-filter "\\`\\*helpful.*\\*\\'" )
  (consult-customize consult-buffer :preview-key nil)
  ; Make consult-grep work with OpenBSD grep
  (when (and (eq system-type 'berkeley-unix) (string-match-p "openbsd" system-configuration))
    (setq consult-grep-args '("grep" "--null --line-buffered -i -n -I -R"))))


(use-package consult-gh
  :defer t
  :after consult)


(use-package delsel
  :ensure nil
  :config
  (delete-selection-mode))


(use-package descr-text
  :ensure nil
  :bind (("C-h T" . describe-char)))


(use-package diff
  :ensure nil
  :bind ("C-c d" . my-diff-this-buffer-with-file))


(use-package diff-hl
  :defer t
  :hook ((after-init . global-diff-hl-mode)
         (diff-hl-mode . (lambda () (unless (display-graphic-p) diff-hl-margin-mode)))
         (diff-hl-mode . diff-hl-flydiff-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (set-face-background 'diff-hl-insert nil)
  (set-face-background 'diff-hl-change nil)
  (set-face-background 'diff-hl-delete nil))


(use-package diminish)


(use-package dired
  :ensure nil
  :config
  ;; (setq dired-kill-when-opening-new-dired-buffer t)
  (setq dired-dwim-target t))


(use-package dockerfile-mode
  :defer t)


(use-package doom-themes
  :ensure t
  :config
  (load-theme 'doom-tomorrow-night t))


(use-package dumb-jump
  :defer t
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))


(use-package eat
  :defer t
  :hook ((eat-mode . (lambda () (setq show-trailing-whitespace nil)))
         (eshell-mode . eat-eshell-mode)))


(use-package eldoc
  :ensure nil
  :diminish)

(use-package emacs
  :ensure nil
  :custom
  (enable-recursive-minibuffers t)
  :init
  ;; (setq visible-bell t) ; disable computer beep
  (setq ring-bell-function 'ignore)
  (setq-default indent-tabs-mode nil)
  (setq inhibit-splash-screen t)
  (setq-default tab-width 4)
  (setq require-final-newline t)
  (setq backup-directory-alist '(("." . (expand-file-name "backup" user-emacs-directory)))
	    backup-by-copying t     ; Don't mess up hard links
	    version-control t       ; Use version numbers on backups
	    delete-old-versions t   ; Don't keep everything for all time
	    kept-new-versions 10    ; How many new versions to keep
	    kept-old-versions 5)    ; How many old
  (setq frame-resize-pixelwise t) ; Pixel perfect window resize
  (setq inhibit-x-resources t)  ; Fix emacsclient issues
  (setq initial-scratch-message nil) ; Start scratch buffer empty
  (setq switch-to-buffer-obey-display-actions t)   ; Make switching buffers more consistent
  (setq sentence-end-double-space nil) ; Only one space between senteces for auto-fill.
  (setq echo-keystrokes 0.1) ; Don't wait long before showing keystrokes
  (setq-default auto-hscroll-mode 'current-line) ; Only horizontally scroll the current line
  (setq-default truncate-lines t) ; Truncate lines instead of wrapping
  (setq word-wrap t) ; Word-wrap instead of wrapping in the middle of words
  (setq user-full-name "Dante Catalfamo")
  (setq user-mail-address "dante.catalfamo@gmail.com")
  (add-to-list 'default-frame-alist '(font . "MonoLisa-12"))
  (setq tab-always-indent 'complete) ; Used for corfu tab completion

  ;; MacOS titlebar and emojis
  (when-darwin
   (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
   (setq ns-use-proxy-icon  nil)
   (set-fontset-font t '(#x1f000 . #x1faff) (font-spec :family "Apple Color Emoji")))

  ;; The cursor can't go into prompt in the minibuffer
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  (defvar my-global-mode-string-line
    '(:eval (if (display-graphic-p) "  [" "- ["))
    "Add space between the mode string and global mode stringg.")

  ;; ;; (setf (nthcdr 2 mode-line-format) (cons "%I " (nthcdr 2 mode-line-format))) ; Format default string
  ;; (unless darwin-p
  ;;   (setf (car global-mode-string) my-global-mode-string-line) ; Add bracket to beginning
  ;;   (add-to-list 'global-mode-string "]"  t)) ; Add closing bracket

  (setq frame-title-format '("%b@" (:eval (or (file-remote-p default-directory 'host) system-name)) " — Emacs"))

  (setq-default mode-line-format '("%e"
                                   mode-line-front-space
                                   "%I "
                                   mode-line-mule-info
                                   mode-line-client
                                   mode-line-modified
                                   mode-line-remote
                                   mode-line-frame-identification
                                   mode-line-buffer-identification
                                   "   "
                                   mode-line-position
                                   (vc-mode vc-mode)
                                   "  "
                                   mode-line-modes
                                   mode-line-misc-info
                                   mode-line-end-spaces)))



(use-package embark
  :bind (("C-." . embark-act)))
         ;; ("M-." . embark-dwim)))


(use-package embark-consult
  :defer t)


(use-package expand-region
  :ensure t
  :bind (("C-=" . er/expand-region)))


(use-package flycheck
  :ensure t
  :hook (prog-mode . flycheck-mode))


(use-package flyspell
  :ensure nil
  :hook (text-mode . flyspell-mode))


(use-package font-lock
  :ensure nil
  :defer t
  :custom-face
  (font-lock-comment-face ((t (:italic t)))))


(use-package forge
  :after magit)


(use-package frame
  :ensure nil
  :config
  (blink-cursor-mode t)) ; For emacsclient


(use-package gcmh
  :diminish
  :config
  (setq gcmh-high-cons-threshold (* 16 1024 1024)) ; 16mb
  (setq gcmh-idle-delay 5)
  (gcmh-mode))


(use-package gdb-mi
  :init
  (setq gdb-many-windows t))


(use-package ghostel
  :bind (("C-x m" . my-maybe-ghostel)
         :map ghostel-semi-char-mode-map
         ; ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (defun my-maybe-ghostel ()
    "Start ghostel if we're on linux/macos.
No procompiled binaries for BSDs so fallback to eat for simlicity"
    (interactive)
    (if (eq system-type 'berkeley-unix)
        (eat)
      (ghostel)))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))


(use-package go-mode
  :mode "\\.go\\'"
  :hook ((go-mode . (lambda() (setq-local tab-width 4)))
         (go-mode . (lambda() (setq fill-column 100)))
         (before-save . gofmt-before-save)))


(use-package goto-addr
  :init
  (goto-address-mode))


(use-package helpful
  :bind (("C-h f" . helpful-callable)
         ("C-h v" . helpful-variable)
         ("C-h k" . helpful-key)
         ("C-c C-d" . helpful-at-point)))


(use-package hl-line
  :config
  (global-hl-line-mode))


(use-package hl-todo
  :config
  (global-hl-todo-mode))


(use-package holy-buffers
  :load-path my-elisp-dir
  :bind (("C-x k" . #'holy-buffers-kill-buffer)))


(use-package iedit
  :bind ("C-;" . iedit-mode))


(use-package inf-ruby
  :defer t)


(use-package isearch
  :ensure nil
  :custom
  (isearch-wrap-pause 'no)
  (isearch-lazy-count t))


(use-package imenu
  :ensure nil
  :commands imenu
  :init
  (setq imenu-auto-rescan t))


(use-package kind-icon
  :after corfu
  :config
  (setq kind-icon-use-icons t)
  (setq kind-icon-blend-background t)
  (setq kind-icon-default-face 'corfu-default)
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))


(use-package kmacro
  :ensure nil
  :bind (("C-x (" . kmacro-start-macro-or-insert-counter)
         ("C-x )" . kmacro-end-or-call-macro)))


(use-package latex-preview-pane
  :ensure t
  :commands latex-preview-pane-mode)


(use-package lsp-mode
  :hook ((lsp-mode . lsp-enable-which-key-integration)
         ; (c-mode . my-lsp-conditionally-defer)
         ; (c++-mode . lsp-deferred)
         (go-mode . lsp-deferred)
         (go-mode . my-lsp-install-save-hooks)
         (zig-mode . lsp-deferred)
         (rust-mode . lsp-deferred)
         (web-mode . lsp-deferred)
         (web-mode . my-lsp-install-save-hooks)
         (typescript-mode . lsp-deferred)
         (typescript-mode . my-lsp-install-save-hooks))
  :commands (lsp lsp-deferred)
  :init
  (setq lsp-file-watch-threshold 5000)
  (setq lsp-keymap-prefix "C-c s")
  (setq read-process-output-max (* 1024 1024)))


(use-package lsp-ui
  :hook (lsp-mode . lsp-ui-mode))


(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status))
  :config
  (setq magit-diff-refine-hunk 'all
        magit-diff-refine-ignore-whitespace t))


(use-package marginalia
  :init
  (marginalia-mode))


(use-package midnight
  :ensure nil
  :config
  (add-to-list 'clean-buffer-list-kill-regexps "\\`\\*helpful ")
  (midnight-mode))


(use-package mise
  :if (file-exists-p (expand-file-name "mise" "~/.local/bin"))
  :hook ((after-init . global-mise-mode))
  :config
  (setq mise-executable (expand-file-name "mise" "~/.local/bin")))


(use-package mistty)


(use-package mouse
  :ensure nil
  :config
  (when (null (display-graphic-p))
    (xterm-mouse-mode))
  (context-menu-mode))


(use-package mwheel
  :ensure nil
  :config
  ;; Enable horizontal scrolling
  (setq mouse-wheel-tilt-scroll t)
  (setq mouse-wheel-flip-direction t))


(use-package ns-win ;; Only available on MacOS builds
  :ensure nil
  :if darwin-p
  :config
  ;; Use command key as meta in macos
  (setq mac-option-modifier 'super
        mac-command-modifier 'meta))


(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil))


(use-package ox-gfm
  :after org)


(use-package ox-ssh
  :ensure t
  :after org
  :config
  (setq org-ssh-header "IgnoreUnknown AddKeysToAgent,UseKeychain

Host *
  AddKeysToAgent yes
  UseKeychain yes
  IdentityAgent ~/.1password/agent.sock
"))



(use-package org
  :ensure nil
  ;; :defer nil
  ;; :ensure org-plus-contrib
  :hook ((org-mode . auto-fill-mode)
         (org-mode . my-add-whitespace-hook))
  :bind (("C-c a" . org-agenda)
         ("C-c b" . org-switchb)
         ("C-c c" . org-capture)
         ("C-c l" . org-store-link))
  :config
  (setq org-log-done 'time)             ; Can be 'time or 'note
  (setq org-directory "~/Org")
  (setq org-default-notes-file "~/Org/Notes.org")
  (setq org-capture-templates
        '(("t" "Todo (Notes)" entry (file "") "* TODO %?\n  %i\n  %a")
          ("n" "Note (Generic)" entry (file "") "* %?")))
  ;; (setq org-special-ctrl-a/e t)
  ;; (setq org-hide-leading-stars t)
  ;; (setq org-hide-emphasis-markers t)
  ;; (setq org-agenda-span 'fortnight)
  (setq org-agenda-hide-tags-regexp "noexport")
  ;; (setq org-agenda-start-day nil)
  (setq org-agenda-start-on-weekday nil)
  (setq org-refile-targets '((nil :maxlevel . 9)
                             (org-agenda-files :maxlevel . 3)))
  (setq org-refile-use-outline-path 'file)
  (setq org-adapt-indentation t)
  (setq org-outline-path-complete-in-steps nil)
  (setq org-refile-allow-creating-parent-nodes 'confirm)
  (setq org-src-tab-acts-natively nil)
  (setq org-edit-src-content-indentation 0)
  (setq org-confirm-babel-evaluate nil)
  (setq org-babel-load-languages '((emacs-lisp . t)
                                   (shell . t)
                                   (python . t)
                                   (ruby . t)
                                   (http . t)))
  (setq org-startup-folded t))


(use-package org-journal
  :defer
  :bind (:prefix "C-c j"
         :prefix-map my-org-journal-map
         ("j" . org-journal-new-entry)
         ("f" . my-org-journal-fleet))
  :init
  (defvar org-journal-dir nil)
  (setq org-journal-dir "~/Org/Journal/")
  (setq org-journal-file-type 'monthly))


(use-package package-lint
  :commands package-lint-current-buffer)


(use-package pdf-tools
  :ensure t
  :hook ((after-init . pdf-loader-install)))


(use-package prog-mode
  :ensure nil
  :hook ((prog-mode . display-line-numbers-mode)
         (prog-mode . my-add-whitespace-hook)
         (prog-mode . my-prog-auto-fill)
         (prog-mode . (lambda () (setq show-trailing-whitespace t)))))


(use-package python
  :ensure nil
  :defer t
  :config
  (setq python-indent-offset 4))


(use-package rainbow-delimiters
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode))


(use-package ready-player
  :hook (after-init . ready-player-mode))


(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 200)
  :hook (after-init . recentf-mode)
  :init
  (add-to-list 'midnight-hook #'recentf-save-list))


(use-package repo-helper
  :ensure nil
  :load-path my-elisp-dir
  :bind (("C-c e" . repo-change-project)))


(use-package rmsbolt
  :defer t)


(use-package rubocop
  :hook (ruby-mode . rubocop-mode)
  :config
  (setq rubocop-autocorrect-on-save t))


(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode))


(use-package saveplace
  :ensure nil
  :hook (after-init . save-place-mode))


(use-package simple
  :ensure nil
  :config
  (column-number-mode)  ; Show column in modeline
  (setq eval-expression-print-length nil)  ; print entire expression in scratch
  (setq save-interprogram-paste-before-kill t))
  ; https://www.reddit.com/r/emacs/comments/2s0hiq/comment/cnl038k
  ;; (advice-add #'backward-kill-word :around (lambda (orig-fun &rest args)
                                             ;; (cl-flet a))))


(use-package sly
  :defer t
  :init
  (setq inferior-lisp-program "sbcl"))


(use-package sly-macrostep
  :ensure t
  :after sly)


(use-package sly-overlay
  :ensure t
  :after sly)


(use-package smartparens
  :diminish
  :hook (prog-mode . smartparens-mode)
  :config
  (sp-local-pair '(emacs-lisp-mode) "'" "'" :actions nil)
  (sp-local-pair '(emacs-lisp-mode) "`" "`" :actions nil)
  (sp-local-pair '(lisp-mode) "'" "'" :actions nil)
  (sp-local-pair '(lisp-mode) "`" "`" :actions nil))


(use-package so-long   ; Prevent files with long lines from freezing emacs
  :ensure nil
  :hook (after-init . global-so-long-mode))


(use-package solaire-mode
  :after doom-themes
  :config
  (solaire-global-mode))


(use-package sql
  :defer t
  :config
  (push '((local-dev (sql-product 'mysql)
                (sql-server "127.0.0.1")
                (sql-user "fleet")
                (sql-password "insecure")
                (sql-database "fleet")
                (sql-port 3306)))
      sql-connection-alist))


(use-package tab-bar
  :ensure nil
  :if (version<= "27" emacs-version)
  :bind (("C-x t >" . tab-bar-history-forward)
         ("C-x t <" . tab-bar-history-back))
  :init
  (tab-bar-mode)
  (tab-bar-history-mode))


(use-package tex
  :defer t
  :ensure auctex
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq-default TeX-master nil))


(use-package tramp
  :defer t
  :config
  ;; https://coredumped.dev/2025/06/18/making-tramp-go-brrrr./
  (setq remote-file-name-inhibit-locks t)
  (setq tramp-use-scp-direct-remote-copying t)
  (setq remote-file-name-inhibit-auto-save-visited t)
  (setq tramp-copy-size-limit (* 1024 1024)) ;; 1MB
  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "scp")
   'remote-direct-async-process)
  (setq magit-tramp-pipe-stty-settings 'pty)
  (with-eval-after-load 'tramp
    (with-eval-after-load 'compile
      (remove-hook 'compilation-mode-hook #'tramp-compile-disable-ssh-controlmaster-options))))


(use-package undo-tree
  :diminish
  :hook (after-init . global-undo-tree-mode)
  :init
  (setq undo-tree-visualizer-diff t)
  (setq undo-tree-auto-save-history t)
  (setq undo-tree-history-directory-alist `(("." . ,(expand-file-name "undo-tree" user-emacs-directory)))))


(use-package unfill
  :defer t
  :bind (("C-M-q" . unfill-paragraph)))


(use-package uniline
  :defer t)


(use-package vertico
  :init
  (vertico-mode)
  (vertico-mouse-mode)
  (vertico-multiform-mode)
  :custom
  (vertico-count 35)
  (vertico-cycle t))


(use-package web-mode
  :mode ("\\.phtml\\'"
         "\\.tpl\\.php\\'"
         "\\.[agj]sp\\'"
         "\\.as[cp]x\\'"
         "\\.erb\\'"
         "\\.mustache\\'"
         "\\.djhtml\\'"
         "\\.html?\\'"
         "\\.tsx?\\'")
  :hook ((web-mode . (lambda() (setq-local tab-width 2
                                           standard-indent 2)))
         )
  :init
  (setq web-mode-enable-current-element-highlight t)
  (setq web-mode-code-indent-offset 2)
  (setq web-mode-markup-indent-offset 2)
  (setq web-mode-css-indent-offset 2)
  (setq web-mode-auto-close-style 2))


(use-package wgrep
  :defer t)


(use-package which-key
  :diminish ;; " WK"
  :hook (after-init . which-key-mode)
  :config
  (which-key-setup-side-window-right-bottom)
  (setq which-key-idle-delay 2.0)
  (setq which-key-max-description-length 40))


(use-package whole-line-or-region
  :config
  (whole-line-or-region-global-mode 1)
  ;; Can't diminish using :diminish, symbol is different
  (diminish 'whole-line-or-region-local-mode ""))


(use-package window
  :ensure nil
  :bind (("M-o" . #'other-window)))


(use-package xref
  :ensure nil
  :config
  (when (version<= "28.1" emacs-version)
    (setq xref-show-definitions-function #'xref-show-definitions-completing-read)))


(use-package yasnippet
  :diminish (yas-minor-mode . "")
  :hook (after-init . yas-global-mode))


(use-package yaml-mode
  :defer t)


(use-package zig-mode
  :ensure t
  :config
  (setq zig-format-on-save nil))



(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)
;;; init.el ends here
