;;; -*- lexical-binding: t -*-
(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

(use-package s)
(use-package dash)

(use-package exec-path-from-shell
  :defer nil
  :ensure t
  :if (memq window-system '(mac ns x))
  :init
  (exec-path-from-shell-initialize))

(use-package emacs
  :custom
  (tab-always-indent 'complete)
  (read-extended-command-predicate #'command-completion-default-include-p)
  :config
  (global-auto-revert-mode t)

  (global-so-long-mode 1)

  (require 'server)
  (unless (server-running-p) (server-start))

  (defvar al/meta-spc-map (make-sparse-keymap))
  (global-set-key (kbd "M-SPC") al/meta-spc-map)

  (setq grep-save-buffers t)

  (define-key al/meta-spc-map "R" 'point-to-register)
  (define-key al/meta-spc-map "r" 'jump-to-register)
  (advice-add 'jump-to-register :after (lambda (&rest r)
                                         (when (eq major-mode 'shell-mode)
                                           (end-of-buffer))))
  (setq register-preview-delay 0)

  (add-to-list 'custom-theme-load-path
               (expand-file-name "lisp" user-emacs-directory))
  (load-theme 'amber-mono t nil)
  (define-key al/meta-spc-map (kbd "t") 'mono-themes-switch)
  (if (equal (system-name) "asus-void")
      (set-face-attribute 'default nil :height 100)
    (set-face-attribute 'default nil :height 120))

  (set-fontset-font t 'emoji "Noto Color Emoji" nil 'prepend)

  (defface al/mode-line-remote
    '((t :weight bold))
    "Face for the remote (tramp) indicator in the mode line.")
  (defvar al/mode-line-remote
    '(:eval (when-let* ((remote (file-remote-p default-directory)))
              (propertize (format " /%s:%s@%s "
                                  (file-remote-p default-directory 'method)
                                  (or (file-remote-p default-directory 'user)
                                      user-login-name)
                                  (file-remote-p default-directory 'host))
                          'face 'al/mode-line-remote
                          'help-echo (concat "Remote: " remote)))))
  (put 'al/mode-line-remote 'risky-local-variable t)
  (unless (member '("" al/mode-line-remote) (default-value 'mode-line-format))
    (setq-default mode-line-format
                  (cons '("" al/mode-line-remote) (default-value 'mode-line-format))))

  (defun al/rename-buffer-prefill (newname &optional unique)
    (interactive
     (list (read-string "Rename buffer (to new name): "
                        (buffer-name) 'buffer-name-history)
           current-prefix-arg)))
  (advice-add 'rename-buffer :before #'al/rename-buffer-prefill)

  (global-set-key (kbd "M-q") 'fill-paragraph)
  (setq inhibit-startup-screen t)
  (setq initial-buffer-choice t)
  (setq user-emacs-directory (expand-file-name "~/.config/emacs/.emacs.d"))
  (setq custom-file (expand-file-name "custom.el" user-emacs-directory))
  (setq ring-bell-function 'ignore)
  (setq-default indent-tabs-mode nil)
  (setq confirm-nonexistent-file-or-buffer nil)
  (setq comint-completion-addsuffix nil)
  (setq use-short-answers t)

  (defun al/open-init ()
    (interactive)
    (find-file "~/.config/emacs/init.el"))
  (define-key al/meta-spc-map (kbd "a i") 'al/open-init)

  (require 's)
  (defun al/named-shell (name)
    (interactive "sName:")
    (shell (s-concat name)))
  (define-key al/meta-spc-map (kbd "a s") 'al/named-shell)
  (add-hook 'shell-mode-hook
            (lambda ()
              (setenv "PAGER" "cat")))
  (setq-default cursor-in-non-selected-windows nil)
  (add-hook 'prog-mode-hook 'hl-line-mode)

  (blink-cursor-mode -1)

  (setq-default truncate-lines nil)
  (global-visual-line-mode 1)
  (setq visual-wrap-extra-indent 2)

  (defun al/truncate ()
    (interactive)
    (visual-line-mode -1)
    (visual-wrap-prefix-mode -1)
    (toggle-truncate-lines))

  (add-hook 'compilation-mode-hook 'al/truncate)

  (global-visual-wrap-prefix-mode 1)
  (set-display-table-slot standard-display-table 'truncation ?\ )

  (setq redisplay-skip-fontification-on-input t
        fast-but-imprecise-scrolling t
        inhibit-compacting-font-caches t)
  (setq-default bidi-paragraph-direction 'left-to-right
                bidi-inhibit-bpa t)

  (add-hook 'emacs-startup-hook
            (lambda () (setq gc-cons-threshold (* 32 1024 1024))))

  (setq read-process-output-max (* 1024 1024)
        process-adaptive-read-buffering nil)

  (setq make-backup-files nil)
  (setq auto-save-default nil)
  (setq align-region-separate 'entire)

  (setq isearch-regexp-lax-whitespace t)
  (global-set-key (kbd "C-s") 'isearch-forward-regexp)
  (global-set-key (kbd "C-r") 'isearch-backward-regexp)
  (defun al/isearch-mark-with-region ()
    (interactive)
    (let ((x isearch-other-end)
          (y (point)))
      (goto-char x)
      (call-interactively 'set-mark-command)
      (goto-char y))
    (isearch-exit))

  (define-key isearch-mode-map (kbd "C-SPC") 'al/isearch-mark-with-region)

  (global-set-key (kbd "C-M-v") 'scroll-other-window-down)
  (global-set-key (kbd "C-M-S-v") 'scroll-other-window)

  (add-hook 'prog-mode-hook (lambda ()
                              (display-line-numbers-mode)
                              (setq display-line-numbers-type 'relative)))

  (add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)
  (setq compilation-always-kill t
        compilation-ask-about-save nil
        compilation-scroll-output 'first-error)

  (define-key project-prefix-map (kbd "C") 'project-recompile)
  (define-key al/meta-spc-map (kbd "C") 'recompile)
  (define-key al/meta-spc-map (kbd "c") 'compile)

  (setq js-indent-level 2
        js-jsx-indent-level 2)

  (global-set-key (kbd "C-z") 'repeat)
  (global-set-key (kbd "C-x C-f") 'find-file)
  (global-set-key (kbd "C-x C-S-f") 'ffap)

  (defun al/backward-kill-or-kill-region ()
    (interactive)
    (if (region-active-p)
        (call-interactively 'kill-region)
      (call-interactively 'backward-kill-word)))
  (global-set-key (kbd "C-w") 'al/backward-kill-or-kill-region)

  (setq enable-recursive-minibuffers t)
  (minibuffer-depth-indicate-mode 1)
  (setq context-menu-mode t)
  (setq read-extended-command-predicate #'command-completion-default-include-p)
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt)))

(use-package pixel-scroll
  :ensure nil
  :preface
  (defun al/scroll-half-page-down ()
    "Smoothly scroll the text up by half a window."
    (interactive)
    (pixel-scroll-precision-interpolate (- (/ (window-text-height nil t) 2)) nil 1))
  (defun al/scroll-half-page-up ()
    "Smoothly scroll the text down by half a window."
    (interactive)
    (pixel-scroll-precision-interpolate (/ (window-text-height nil t) 2) nil 1))
  :custom
  (pixel-scroll-precision-interpolate-page t)
  (pixel-scroll-precision-use-momentum t)
  :bind
  (([remap scroll-up-command] . al/scroll-half-page-down)
   ([remap scroll-down-command] . al/scroll-half-page-up))
  :init
  (pixel-scroll-precision-mode 1))

(use-package winner
  :ensure nil
  :init
  (winner-mode 1)
  :config
  (define-key al/meta-spc-map (kbd "w u") 'winner-undo)
  (define-key al/meta-spc-map (kbd "w r") 'winner-redo))

(use-package system-sleep
  :ensure nil
  :init
  (defun al/system-sleep-has-dbus-p ()
    (featurep 'dbusbind))
  (advice-add 'system-sleep-enable :before-while #'al/system-sleep-has-dbus-p))

(use-package vertico
  :custom
  (vertico-scroll-margin 0)
  (vertico-count 20)
  (vertico-resize nil)
  (vertico-cycle t)
  :init
  (vertico-mode)
  (keymap-set vertico-map "C-;" #'vertico-quick-exit)
  (keymap-set vertico-map "C-:" #'vertico-quick-insert))

(use-package vertico-repeat
  :ensure nil
  :after vertico
  :hook (minibuffer-setup . vertico-repeat-save)
  :bind ("M-R" . vertico-repeat))

(use-package marginalia
  :init
  (marginalia-mode)
  :config
  (defun al/marginalia--agent-shell-fork (buffer)
    "Fork label for agent-shell BUFFER, or nil if it isn't a fork."
    (when-let* (((boundp 'al/agent-shell-fork-info))
                (info (buffer-local-value 'al/agent-shell-fork-info buffer)))
      (format "⑂ %s %s"
              (replace-regexp-in-string " [^ ]+ agent\\(<[0-9]+>\\)?\\'" ""
                                        (or (plist-get info :parent) "?"))
              (format-time-string "%H:%M" (plist-get info :time)))))

  (defun al/marginalia--agent-shell-fork-width ()
    "Width of the fork column: the widest fork label, 0 if there are none."
    (min 30 (apply #'max 0
                   (mapcar (lambda (b)
                             (if-let* ((label (al/marginalia--agent-shell-fork b)))
                                 (string-width label)
                               0))
                           (seq-filter
                            (lambda (b)
                              (provided-mode-derived-p
                               (buffer-local-value 'major-mode b)
                               'agent-shell-mode))
                            (buffer-list))))))

  (defun al/marginalia--space-left (cand used)
    "Columns left after CAND and USED annotation columns."
    (let* ((win (or (active-minibuffer-window) (selected-window)))
           (cand-col (max (string-width (if (stringp cand) cand ""))
                          (buffer-local-value 'marginalia--cand-width-max
                                              (window-buffer win)))))
      (max 10 (- (window-width win) cand-col used 2))))

  (defun al/marginalia-annotate-buffer (cand)
    (when-let* ((buffer (get-buffer cand)))
      (if (not (buffer-live-p buffer))
          (marginalia-annotate-buffer cand)
        (let* ((host (and (provided-mode-derived-p
                           (buffer-local-value 'major-mode buffer)
                           'agent-shell-mode)
                          (or (file-remote-p
                               (buffer-local-value 'default-directory buffer)
                               'host)
                              'local)))
               (fork-width (if host (al/marginalia--agent-shell-fork-width) 0))
               (head (if host
                         (concat
                          (marginalia--fields
                           ((if (stringp host) (format "tramp:%s" host) "local")
                            :width 20 :face (if (stringp host) 'warning 'success)))
                          (when (> fork-width 0)
                            (concat marginalia-separator
                                    (propertize
                                     (marginalia--truncate
                                      (or (al/marginalia--agent-shell-fork buffer) "")
                                      fork-width)
                                     'face 'marginalia-key)))
                          marginalia-separator
                          (marginalia--buffer-status buffer))
                       (marginalia--fields
                        ((marginalia--buffer-status buffer)))))
               (file (marginalia--buffer-file buffer))
               (room (al/marginalia--space-left
                      cand (+ (string-width head)
                              (string-width marginalia-separator)))))
          (concat head marginalia-separator
                  (propertize (if (> (string-width file) room)
                                  (marginalia--truncate file (- room))
                                file)
                              'face 'marginalia-file-name))))))
  (setf (alist-get 'buffer marginalia-annotators)
        '(al/marginalia-annotate-buffer marginalia-annotate-buffer builtin none)))

(use-package embark
  :ensure t
  :bind
  (("C-." . embark-act)
   ("C-h B" . embark-bindings))
  :custom
  (prefix-help-command #'embark-prefix-help-command)
  :config
  (dolist (cmd '(kill-buffer embark-kill-buffer-and-window))
    (setf (alist-get cmd embark-pre-action-hooks)
          (remq 'embark--confirm (alist-get cmd embark-pre-action-hooks)))))

(use-package consult
  :ensure t
  :bind
  (("C-x b" . consult-buffer)
   ("C-x 4 b" . consult-buffer-other-window)
   ("C-x 5 b" . consult-buffer-other-frame)
   ("C-x t b" . consult-buffer-other-tab)
   ("C-x r b" . consult-bookmark)
   ("C-x p b" . consult-project-buffer)
   ("M-s g" . consult-git-grep))
  :config
  (defvar al/consult-agent-shell-modes '(agent-shell-mode))
  (defvar al/consult-shell-modes
    '(shell-mode eshell-mode vterm-mode term-mode))

  (defun al/consult--shell-buffer-p (buffer)
    (apply #'provided-mode-derived-p
           (buffer-local-value 'major-mode buffer)
           (append al/consult-agent-shell-modes al/consult-shell-modes)))

  (defun al/consult--agent-shell-buffers ()
    "Agent shells as a tree, forks under their parent (see agent-shell block)."
    (if (fboundp 'al/agent-shell--tree-candidates)
        (mapcar (lambda (c)
                  (let* ((label (copy-sequence (car c)))
                         (prefix (- (length label) (length (buffer-name (cdr c))))))
                    (put-text-property 0 prefix 'face 'shadow label)
                    (cons label (cdr c))))
                (al/agent-shell--tree-candidates))
      (consult--buffer-query :mode al/consult-agent-shell-modes
                             :sort 'visibility :as #'consult--buffer-pair)))
  (defun al/consult--shell-buffers ()
    (consult--buffer-query :mode al/consult-shell-modes
                           :sort 'visibility :as #'consult--buffer-pair))
  (defun al/consult--non-shell-buffers ()
    (consult--buffer-query :sort 'visibility :as #'consult--buffer-pair
                           :predicate (lambda (b) (not (al/consult--shell-buffer-p b)))))

  (defun al/consult--buffer-source (name narrow items)
    (list :name name :narrow narrow :category 'buffer
          :face 'consult-buffer :history 'buffer-name-history
          :state #'consult--buffer-state :items items))

  (defvar al/consult-source-agent-shell
    (al/consult--buffer-source "Agent Shell" ?a #'al/consult--agent-shell-buffers))
  (defvar al/consult-source-shell
    (al/consult--buffer-source "Shell" ?s #'al/consult--shell-buffers))

  (setq consult-source-buffer
        (plist-put consult-source-buffer :items #'al/consult--non-shell-buffers))

  (dolist (source '(al/consult-source-shell al/consult-source-agent-shell))
    (unless (memq source consult-buffer-sources)
      (setq consult-buffer-sources
            (append (list (car consult-buffer-sources) source)
                    (cdr consult-buffer-sources))))))

(use-package recentf
  :ensure nil
  :init
  (recentf-mode 1)
  :custom
  (recentf-max-saved-items 200))

(use-package embark-consult
  :ensure t
  :demand t
  :after (embark consult))

(use-package consult-ls-git
  :ensure t
  :bind ("M-s l" . consult-ls-git-ls-files))

(use-package savehist
  :init
  (savehist-mode)
  :config
  (add-to-list 'savehist-additional-variables 'vertico-repeat-history))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-category-defaults nil)
  (completion-pcm-leading-wildcard t))

(use-package paredit
  :hook emacs-lisp-mode
  :bind (:map paredit-mode-map
              ("M-q" . nil)
              ("M-s" . nil)))

(use-package magit
  :ensure t
  :config
  (setq magit-diff-refine-hunk 'all))

(use-package avy
  :ensure t
  :bind
  (("C-:" . avy-goto-char-2)
   ("C-M-;" . avy-goto-char-in-line)
   :map isearch-mode-map
   ("C-;" . avy-isearch)))

(use-package whitespace
  :init (add-hook 'prog-mode-hook 'whitespace-mode)
  :config
  (setq whitespace-style '(face trailing tabs tab-mark space-before-tab missing-newline-at-eof)))

(use-package gptel
  :ensure t
  :config
  (gptel-make-gemini "Gemini" :key (exec-path-from-shell-copy-env "GEMINI_API_KEY") :stream t)
  (gptel-make-gh-copilot "Copilot")
  (setq gptel-log-level 'debug))

(use-package markdown-mode
  :ensure t
  :config
  (setq markdown-command "pandoc -f gfm -t html5"))

(use-package org
  :ensure t
  :config
  (setq org-confirm-babel-evaluate nil))

(use-package which-key
  :init
  (setq which-key-idle-delay 0)
  (which-key-mode))

(use-package replace
  :ensure nil
  :bind (:map occur-mode-map
         ("C-c C-p" . occur-edit-mode)))

(use-package eglot
  :ensure t
  :config
  (setq eglot-ignored-server-capabilities '(:semanticTokensProvider))
  (setq eglot-events-buffer-config '(:size 0)))

(use-package vterm
  :config
  (add-hook 'vterm-mode-hook (lambda () (hl-line-mode -1))))

(use-package yaml-mode)

(use-package ace-window
  :bind (("M-o" . ace-window))
  :custom
  (aw-background nil)
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  :config
  (setq aw-display-mode-overlay nil)
  (add-to-list 'aw-ignored-buffers " *agents*")
  (ace-window-display-mode))

(use-package corfu
  :init
  (global-corfu-mode))

(use-package docker)

(use-package multiple-cursors
  :bind (("C-S-c C-S-c" . mc/edit-lines)
         ("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)
         ("C-c C-<" . mc/mark-all-like-this))
  :config
  (setq mc/always-run-for-all t)
  (require 'phi-replace)
  (defun al/use-phi-search ()
    (if multiple-cursors-mode (progn
                                (message "enabled")
                                (global-set-key (kbd "C-s") 'phi-search)
                                (global-set-key (kbd "C-r") 'phi-search-backward)
                                (global-set-key (kbd "M-%") 'phi-replace-query))

      (message "disabled")
      (global-set-key (kbd "C-s") 'isearch-forward-regexp)
      (global-set-key (kbd "C-r") 'isearch-backward-regexp)
      (global-set-key (kbd "M-%") 'query-replace)))
  (add-hook 'multiple-cursors-mode-hook 'al/use-phi-search))

(use-package phi-search)

(use-package expand-region
  :bind (("C-=" . er/expand-region)))

(use-package dumb-jump
  :ensure t
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  (setq xref-show-definitions-function #'xref-show-definitions-completing-read))

(use-package crux
  :ensure t
  :init
  (define-key al/meta-spc-map (kbd "w t") 'crux-transpose-windows))

(use-package rotate
  :config
  (define-key al/meta-spc-map (kbd "w r") 'rotate-window)
  (define-key al/meta-spc-map (kbd "w R") 'rotate-layout))

(use-package yasnippet
  :ensure t
  :bind (:map yas-minor-mode-map
              ("C-c y" . yas-expand)         ("C-c & C-n" . yas-next-field)
              ("C-c & C-p" . yas-prev-field))
  :config
  (yas-global-mode 1)
  (define-key yas-minor-mode-map (kbd "TAB") nil)
  (define-key yas-minor-mode-map (kbd "<tab>") nil))

(use-package yasnippet-snippets
  :ensure t)

(use-package wgrep
  :config
  (setq wgrep-auto-save-buffer t))

(use-package dired
  :ensure nil
  :config
  (when (equal window-system 'mac)
    (setq insert-directory-program "gls"))
  (setq dired-listing-switches "-alh")
  (setq dired-dwim-target t)
  (define-key dired-mode-map (kbd "C-c C-p") 'wdired-change-to-wdired-mode))

(use-package dired-du
  :vc (:url "https://github.com/calancha/dired-du")
  :config
  (setq dired-du-size-format t)
  (add-hook 'dired-mode 'dired-du-mode))

(use-package tramp
  :ensure nil
  :config
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  (connection-local-set-profile-variables
   'al/direct-async '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh") 'al/direct-async)
  (add-to-list 'tramp-connection-properties
               (list "\\`/ssh:\\(?:[^@:]+@\\)?lamov\\(?:\\.com\\)?:" "direct-async"
                     (list "-T" "-o"
                           (concat "ControlPath="
                                   (expand-file-name
                                    "tramp.%C"
                                    (or small-temporary-file-directory
                                        tramp-compat-temporary-file-directory))))))
  (setq tramp-ssh-controlmaster-options
        (concat "-o ControlMaster=auto"
                " -o ControlPath="
                (expand-file-name "tramp.%%C"
                                  (or small-temporary-file-directory
                                      tramp-compat-temporary-file-directory))
                " -o ControlPersist=10000m"))
  (setq remote-file-name-inhibit-locks t))

(use-package vc
  :ensure nil
  :config
  (setq vc-handled-backends '(Git)))

(use-package cider
  :config nil)

(use-package agent-shell
  :ensure t
  :ensure-system-package
  ((claude-agent-acp . "npm install -g @agentclientprotocol/claude-agent-acp"))
  :commands (al/agent-latest-show al/agent-shell-switch-tree
             agent-shell-anthropic-start-claude-code al/acp-mux-sessions
             al/agents-panel al/agents-panel-select
             al/agents-panel-quick-exit al/agents-panel-quick-jump
             al/agent-shell-tag)
  :init
  (keymap-global-set "C-;" #'al/agents-panel-quick-exit)
  (define-key al/meta-spc-map (kbd "a m") 'al/acp-mux-sessions)
  (define-key al/meta-spc-map (kbd "a t") 'al/agent-shell-tag)
  (define-key al/meta-spc-map (kbd "a n") 'agent-shell-anthropic-start-claude-code)
  (define-key al/meta-spc-map (kbd "a l") 'al/agent-latest-show)
  (define-key al/meta-spc-map (kbd "a r") 'agent-shell-restart)
  (define-key al/meta-spc-map (kbd "a f") 'agent-shell-fork)
  (define-key al/meta-spc-map (kbd "a p") 'al/agents-panel)
  (define-key al/meta-spc-map (kbd "a a") 'al/agents-panel-select)
  (define-key al/meta-spc-map (kbd "a :") 'al/agents-panel-quick-exit)
  (define-key al/meta-spc-map (kbd "a \"") 'al/agents-panel-quick-jump)
  :custom
  (shell-maker-prompt-before-killing-buffer nil)
  (agent-shell-header-style 'text)
  (agent-shell-busy-indicator-frames '("|" "/" "-" "\\"))
  :config
  (setq agent-shell-session-restore-verbosity 'full)

  (defun al/agent-shell-tramp-path (path)
    "Map PATH between Emacs TRAMP names and the remote agent's local paths."
    (cond ((null path) path)
          ((file-remote-p path) (file-local-name path))
          ((and (file-name-absolute-p path)
                (file-remote-p default-directory))
           (concat (file-remote-p default-directory) path))
          (t path)))
  (setq agent-shell-path-resolver-function #'al/agent-shell-tramp-path)

  (defun al/agent-shell-local-transcript-path ()
    "Transcript path for local shells; nil over TRAMP, where each append re-uploads the file."
    (unless (file-remote-p default-directory)
      (agent-shell--default-transcript-file-path)))
  (setq agent-shell-transcript-file-path-function #'al/agent-shell-local-transcript-path)

  (defun al/agent-shell-claude-chrome (orig &rest args)
    "Start local Claude shells with Claude in Chrome on."
    (let ((agent-shell-anthropic-claude-environment
           (if (file-remote-p (buffer-local-value 'default-directory
                                                  (plist-get args :buffer)))
               agent-shell-anthropic-claude-environment
             (cons (concat "CLAUDE_CODE_EXECUTABLE="
                           (expand-file-name "bin/claude-chrome"
                                             (file-name-directory
                                              user-init-file)))
                   agent-shell-anthropic-claude-environment))))
      (apply orig args)))
  (advice-add 'agent-shell-anthropic-make-claude-client
              :around #'al/agent-shell-claude-chrome)

  (defvar al/agent-shell-use-mux t
    "Non-nil to run Claude shells through acp-mux.")

  (defvar al/acp-mux-script
    (expand-file-name "acp-mux/acp-mux" (file-name-directory user-init-file))
    "The acp-mux script in the dotfiles' submodule.")

  (defun al/acp-mux--program (remote)
    "The acp-mux command on REMOTE, or the submodule's script when REMOTE is nil."
    (if remote
        "acp-mux"
      al/acp-mux-script))

  (defun al/acp-mux-install (remote)
    "Copy the submodule's acp-mux to ~/.local/bin on REMOTE (a TRAMP prefix)."
    (interactive (list (or (al/acp-mux--read-remote)
                           (user-error "Local shells run the submodule's acp-mux"))))
    (let ((target (concat remote "~/.local/bin/acp-mux")))
      (make-directory (file-name-directory target) t)
      (copy-file al/acp-mux-script target t)
      (set-file-modes target #o755)
      (message "Installed acp-mux on %s" remote)))

  (defun al/agent-shell-claude-mux (orig &rest args)
    "Start Claude shells through acp-mux, installing it on remotes if missing."
    (let ((remote (file-remote-p (buffer-local-value
                                  'default-directory (plist-get args :buffer)))))
      (if (not al/agent-shell-use-mux)
          (apply orig args)
        (when (and remote
                   (not (let ((default-directory remote))
                          (executable-find "acp-mux" t))))
          (al/acp-mux-install remote))
        (let ((agent-shell-anthropic-claude-acp-command
               (list (al/acp-mux--program remote) "attach")))
          (apply orig args)))))
  (advice-add 'agent-shell-anthropic-make-claude-client
              :around #'al/agent-shell-claude-mux)

  (defvar-local al/acp-mux--turn-running nil
    "Non-nil while acp-mux reports a prompt running in this shell's session.
The prompt may come from another client, which `shell-maker-busy' misses.")

  (defun al/agent-shell-working-p ()
    (or (shell-maker-busy) al/acp-mux--turn-running))

  (defun al/acp-mux--show-turn (buffer)
    (with-current-buffer buffer
      (when (and al/acp-mux--turn-running agent-shell-show-busy-indicator)
        (agent-shell-heartbeat-start
         :heartbeat (map-elt agent-shell--state :heartbeat)))))

  (defun al/acp-mux--on-busy (event)
    "Track acp-mux's `_mux/busy' notification in EVENT's shell."
    (when (equal (map-nested-elt event '(:acp-notification method)) "_mux/busy")
      (with-current-buffer (map-nested-elt event '(:state :buffer))
        (setq al/acp-mux--turn-running
              (map-nested-elt event '(:acp-notification params busy)))
        (cond (al/acp-mux--turn-running (al/acp-mux--show-turn (current-buffer)))
              ((not (shell-maker-busy))
               (agent-shell-heartbeat-stop
                :heartbeat (map-elt agent-shell--state :heartbeat)))))
      t))
  (advice-add 'agent-shell-anthropic--notification-handler
              :before-until #'al/acp-mux--on-busy)

  (defun al/acp-mux--turn-setup ()
    (let ((buf (current-buffer)))
      (dolist (ev '(prompt-ready turn-complete))
        (agent-shell-subscribe-to
         :shell-buffer buf :event ev
         :on-event (lambda (_) (al/acp-mux--show-turn buf))))))
  (add-hook 'agent-shell-mode-hook #'al/acp-mux--turn-setup)

  (defun al/acp-mux--read-remote ()
    "The current buffer's TRAMP prefix, else one picked from open buffers.
Nil stands for this machine, offered as \"local\"."
    (or (file-remote-p default-directory)
        (let ((hosts (delete-dups
                      (delq nil (mapcar (lambda (b)
                                          (file-remote-p
                                           (buffer-local-value 'default-directory b)))
                                        (buffer-list))))))
          (when hosts
            (let ((host (completing-read "Host: " (cons "local" hosts)
                                         nil t nil nil "local")))
              (unless (equal host "local") host))))))

  (defvar-local al/acp-mux--remote nil
    "TRAMP prefix of the host this session list shows, nil for this machine.")

  (defun al/acp-mux--call (remote &rest args)
    "Run acp-mux with ARGS on REMOTE (nil for this machine), return its output."
    (let ((default-directory (or remote "~/")))
      (with-temp-buffer
        (unless (zerop (apply #'process-file (al/acp-mux--program remote)
                              nil t nil args))
          (error "acp-mux %s failed: %s" (car args) (string-trim (buffer-string))))
        (buffer-string))))

  (defun al/acp-mux--duration (s)
    "S seconds as 45s, 12m, 3h05m or 2d04h."
    (cond ((< s 60) (format "%ds" s))
          ((< s 3600) (format "%dm" (/ s 60)))
          ((< s 86400) (format "%dh%02dm" (/ s 3600) (/ (% s 3600) 60)))
          (t (format "%dd%02dh" (/ s 86400) (/ (% s 86400) 3600)))))

  (defun al/acp-mux--sessions (remote)
    "Live sessions on REMOTE (nil for this machine), as alists."
    (json-parse-string (al/acp-mux--call remote "list" "--json")
                       :object-type 'alist :array-type 'list :null-object nil))

  (defun al/acp-mux--refresh ()
    (setq tabulated-list-entries
          (mapcar
           (lambda (s)
             (let-alist s
               (list .sessionId
                     (vector (substring .sessionId 0 (min 8 (length .sessionId)))
                             .state
                             (if (equal .state "idle")
                                 (al/acp-mux--duration .idleSeconds)
                               "-")
                             (number-to-string .clients)
                             (or .tag "-")
                             (or .cwd "")
                             (or .title "")))))
           (al/acp-mux--sessions al/acp-mux--remote))))

  (define-derived-mode al/acp-mux-mode tabulated-list-mode "acp-mux"
    "Live acp-mux sessions on a host."
    (setq tabulated-list-format [("Session" 9 t) ("State" 8 t) ("Idle" 14 nil)
                                 ("Clients" 8 t) ("Tag" 14 t) ("Dir" 30 t)
                                 ("Title" 0 nil)])
    (add-hook 'tabulated-list-revert-hook #'al/acp-mux--refresh nil t)
    (tabulated-list-init-header))
  (keymap-set al/acp-mux-mode-map "RET" #'al/acp-mux-open)
  (keymap-set al/acp-mux-mode-map "k" #'al/acp-mux-kill)
  (keymap-set al/acp-mux-mode-map "t" #'al/acp-mux-tag)

  (defun al/acp-mux--read-tag ()
    (completing-read "Tag: " (al/agents-panel--section-tags)))

  (defun al/acp-mux--response-to (id)
    "The JSON-RPC response with ID among the complete lines of this buffer."
    (seq-some (lambda (line)
                (let ((msg (ignore-errors
                             (json-parse-string line :object-type 'alist))))
                  (and (equal (alist-get 'id msg) id)
                       (not (alist-get 'method msg))
                       msg)))
              (butlast (split-string (buffer-string) "\n"))))

  (defun al/acp-mux--retag (remote id dir tag)
    "Tag the live acp-mux session ID (in DIR on REMOTE) with TAG.
Briefly attaches as a client, resuming the session with the tag in its _meta."
    (let* ((default-directory (or remote "~/"))
           (buffer (generate-new-buffer " *acp-mux-tag*"))
           (process (make-process :name "acp-mux-tag" :buffer buffer
                                  :command (list (al/acp-mux--program remote) "attach")
                                  :connection-type 'pipe :noquery t :file-handler t))
           (request `((jsonrpc . "2.0") (id . 1) (method . "session/resume")
                      (params . ((sessionId . ,id) (cwd . ,dir) (mcpServers . [])
                                 (_meta . ((acpMux . ((tag . ,tag)))))))))
           response)
      (unwind-protect
          (with-current-buffer buffer
            (process-send-string process (concat (json-serialize request) "\n"))
            (while (and (not (setq response (al/acp-mux--response-to 1)))
                        (process-live-p process))
              (accept-process-output process 10))
            (when-let* ((err (or (alist-get 'error response)
                                 (and (not response) "no response"))))
              (error "acp-mux could not tag %s: %S" id err)))
        (delete-process process)
        (kill-buffer buffer))))

  (defun al/acp-mux-tag (tag)
    "Tag the session at point with TAG."
    (interactive (list (al/acp-mux--read-tag)) al/acp-mux-mode)
    (let ((id (or (tabulated-list-get-id) (user-error "No session here"))))
      (al/acp-mux--retag al/acp-mux--remote id (aref (tabulated-list-get-entry) 5) tag)
      (revert-buffer)))

  (defun al/agent-shell-tag (tag)
    "Tag this agent shell's acp-mux session with TAG."
    (interactive (list (al/acp-mux--read-tag)))
    (let* ((shell (or (al/agents-panel--shell-of (current-buffer))
                      (user-error "Not in an agent shell")))
           (dir (buffer-local-value 'default-directory shell))
           (id (or (map-nested-elt (buffer-local-value 'agent-shell--state shell)
                                   '(:session :id))
                   (user-error "This shell has no session yet"))))
      (al/acp-mux--retag (file-remote-p dir) id
                         (directory-file-name (file-local-name dir)) tag)
      (al/agents-panel--fetch-mux-sessions)
      (message "Tagged %s with %s" id tag)))

  (defun al/acp-mux-sessions (remote)
    "List acp-mux sessions on REMOTE, with how long each has been idle."
    (interactive (list (al/acp-mux--read-remote)))
    (with-current-buffer (get-buffer-create
                          (format "*acp-mux %s*" (or remote "local")))
      (al/acp-mux-mode)
      (setq al/acp-mux--remote remote
            default-directory (or remote "~/"))
      (al/acp-mux--refresh)
      (tabulated-list-print)
      (pop-to-buffer (current-buffer))))

  (defun al/acp-mux-kill ()
    "Kill the session at point."
    (interactive nil al/acp-mux-mode)
    (let ((id (or (tabulated-list-get-id) (user-error "No session here"))))
      (message "%s" (string-trim (al/acp-mux--call al/acp-mux--remote "kill" id)))
      (revert-buffer)))

  (defun al/acp-mux-open ()
    "Show the session at point, attaching a new shell if none shows it."
    (interactive nil al/acp-mux-mode)
    (let* ((id (or (tabulated-list-get-id) (user-error "No session here")))
           (dir (aref (tabulated-list-get-entry) 5))
           (shell (seq-find (lambda (b)
                              (equal (map-nested-elt
                                      (buffer-local-value 'agent-shell--state b)
                                      '(:session :id))
                                     id))
                            (agent-shell-buffers))))
      (if shell
          (agent-shell--display-buffer shell)
        (al/acp-mux--attach al/acp-mux--remote id dir))))

  (defun al/acp-mux--attach (remote id dir)
    "Start a shell in DIR on REMOTE attached to the running session ID."
    (let ((default-directory (concat (or remote "") (file-name-as-directory dir))))
      (agent-shell--start :config (agent-shell-anthropic-make-claude-code-config)
                          :session-id id
                          :new-session t)))

  (defun al/acp-mux--solely-attached-session (shell)
    "(REMOTE . ID) of SHELL's acp-mux session when SHELL is its only client."
    (let ((remote (file-remote-p (buffer-local-value 'default-directory shell)))
          (id (map-nested-elt (buffer-local-value 'agent-shell--state shell)
                              '(:session :id))))
      (when-let* (((and id al/agent-shell-use-mux))
                  (session (seq-find
                            (lambda (s) (equal (alist-get 'sessionId s) id))
                            (al/acp-mux--sessions remote)))
                  ((<= (alist-get 'clients session) 1)))
        (cons remote id))))

  (defun al/acp-mux--kill-session (session)
    "Kill SESSION, a (REMOTE . ID) pair."
    (message "%s" (string-trim (al/acp-mux--call (car session) "kill" (cdr session))))
    (al/agents-panel--fetch-mux-sessions))

  (defun al/agent-shell-kill ()
    "Kill this agent shell, and its acp-mux session if no other shell is attached."
    (interactive)
    (let* ((shell (or (al/agents-panel--shell-of (current-buffer))
                      (user-error "Not in an agent shell")))
           (orphaned (al/acp-mux--solely-attached-session shell)))
      (kill-buffer shell)
      (when (and orphaned (not (buffer-live-p shell)))
        (al/acp-mux--kill-session orphaned))))

  (defun al/agent-shell-restart-kill-mux-session (orig &rest args)
    "Restart the shell, then kill the acp-mux session it left behind."
    (let* ((shell (agent-shell--current-shell))
           (orphaned (and shell (al/acp-mux--solely-attached-session shell))))
      (apply orig args)
      (when (and orphaned
                 (not (buffer-live-p shell))
                 (not (equal (cdr orphaned) (plist-get args :session-id))))
        (al/acp-mux--kill-session orphaned))))
  (advice-add 'agent-shell-restart :around #'al/agent-shell-restart-kill-mux-session)
  (dolist (map (list agent-shell-mode-map agent-shell-viewport-view-mode-map
                     agent-shell-viewport-edit-mode-map))
    (keymap-set map "C-x K" #'al/agent-shell-kill))

  (defvar-local al/agent-shell--transcript-pending nil
    "List of (FILE-PATH . TEXT) waiting to be appended, newest first.")
  (defvar al/agent-shell--transcript-flushing nil
    "Non-nil while flushing, so appends go straight to the file.")

  (defun al/agent-shell--transcript-defer (orig &rest args)
    "Queue remote transcript appends instead of writing each chunk."
    (let ((file-path (plist-get args :file-path)))
      (if (and file-path (file-remote-p file-path)
               (not al/agent-shell--transcript-flushing))
          (push (cons file-path (plist-get args :text))
                al/agent-shell--transcript-pending)
        (apply orig args))))
  (advice-add 'agent-shell--append-transcript
              :around #'al/agent-shell--transcript-defer)

  (defun al/agent-shell--transcript-flush (&optional buffer)
    "Write queued transcript text for BUFFER, one append per file."
    (let ((buffer (or buffer (current-buffer))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when al/agent-shell--transcript-pending
            (let ((entries (nreverse al/agent-shell--transcript-pending))
                  (al/agent-shell--transcript-flushing t))
              (setq al/agent-shell--transcript-pending nil)
              (dolist (group (seq-group-by #'car entries))
                (agent-shell--append-transcript
                 :file-path (car group)
                 :text (mapconcat #'cdr (cdr group) "")))))))))

  (defun al/agent-shell--transcript-setup ()
    "Flush queued transcript text at turn end, on error and on kill."
    (let ((buf (current-buffer)))
      (dolist (ev '(turn-complete error clean-up))
        (agent-shell-subscribe-to
         :shell-buffer buf :event ev
         :on-event (lambda (_) (al/agent-shell--transcript-flush buf))))
      (add-hook 'kill-buffer-hook #'al/agent-shell--transcript-flush nil t)))
  (add-hook 'agent-shell-mode-hook #'al/agent-shell--transcript-setup)

  (defvar-local al/agent-shell--last-message nil
    "Text of the latest agent message in this shell.")
  (defvar-local al/agent-shell--last-message-key nil
    "Message group of `al/agent-shell--last-message'.")
  (defvar-local al/agent-shell-fork-info nil
    "Plist (:parent NAME :time TIME :message TEXT) when this shell is a fork.")
  (defvar al/agent-shell--forking nil
    "Fork info for the shell being created by `agent-shell-fork'.")

  (defun al/agent-shell--fork-capture (orig &rest args)
    (let* ((parent (agent-shell--current-shell))
           (al/agent-shell--forking
            (when parent
              (list :parent (buffer-name parent)
                    :parent-buffer parent
                    :time (current-time)
                    :message (buffer-local-value 'al/agent-shell--last-message
                                                 parent)))))
      (apply orig args)))
  (advice-add 'agent-shell-fork :around #'al/agent-shell--fork-capture)

  (defun al/agent-shell--fork-adopt ()
    (when al/agent-shell--forking
      (setq al/agent-shell-fork-info al/agent-shell--forking)))
  (add-hook 'agent-shell-mode-hook #'al/agent-shell--fork-adopt)

  (defvar al/ssh-hostnames (make-hash-table :test #'equal))

  (defun al/ssh-hostname (alias)
    "The HostName ~/.ssh/config gives ALIAS, or ALIAS itself."
    (with-memoization (gethash alias al/ssh-hostnames)
      (with-temp-buffer
        (if (and (eql 0 (call-process "ssh" nil t nil "-G" alias))
                 (progn (goto-char (point-min))
                        (re-search-forward "^hostname \\(.+\\)$" nil t)))
            (match-string 1)
          alias))))

  (defun al/agent-shell--pwd ()
    (let* ((dir (abbreviate-file-name default-directory))
           (remote (file-remote-p dir))
           (host (file-remote-p dir 'host)))
      (format "%s@%s:%s"
              (or (file-remote-p dir 'user) user-login-name)
              (if host (al/ssh-hostname host) (system-name))
              (directory-file-name (string-remove-prefix (or remote "") dir)))))

  (defun al/agent-shell-buffer-name (agent-name _project-name)
    (format "(%s) %s agent" (al/agent-shell--pwd) (downcase agent-name)))
  (setq agent-shell-buffer-name-format #'al/agent-shell-buffer-name)

  (defvar-local al/agent-shell--base-name nil
    "Buffer name before any /rename, without a <N> suffix.")
  (defvar-local al/agent-shell--rename-pending nil
    "Non-nil from a /rename until the agent reports the new title.")

  (defun al/agent-shell--apply-name (title)
    "Rename the current shell, and its viewport, to include TITLE."
    (let* ((title (string-trim (replace-regexp-in-string "[ \t\n]+" " " title)))
           (old (buffer-name))
           (viewport (get-buffer (concat old agent-shell-viewport--suffix))))
      (unless (string-empty-p title)
        (unless al/agent-shell--base-name
          (setq al/agent-shell--base-name
                (replace-regexp-in-string "<[0-9]+>\\'" "" old)))
        (let ((new (rename-buffer (format "%s %s" title al/agent-shell--base-name) t)))
          (when viewport
            (with-current-buffer viewport
              (rename-buffer (concat new agent-shell-viewport--suffix) t)))))))

  (defun al/agent-shell--rename-setup ()
    (let ((buf (current-buffer)))
      (agent-shell-subscribe-to
       :shell-buffer buf :event 'input-submitted
       :on-event
       (lambda (event)
         (let ((prompt (or (map-nested-elt event '(:data :prompt)) "")))
           (with-current-buffer buf
             (setq al/agent-shell--rename-pending nil))
           (when (string-match "\\`\\s-*/rename\\_>\\s-*\\(.*\\)" prompt)
             (let ((name (match-string 1 prompt)))
               (with-current-buffer buf
                 (if (string-empty-p name)
                     (setq al/agent-shell--rename-pending t)
                   (al/agent-shell--apply-name name))))))))
      (agent-shell-subscribe-to
       :shell-buffer buf :event 'session-title-changed
       :on-event
       (lambda (event)
         (with-current-buffer buf
           (when al/agent-shell--rename-pending
             (setq al/agent-shell--rename-pending nil)
             (al/agent-shell--apply-name
              (map-nested-elt event '(:data :title)))))))))
  (add-hook 'agent-shell-mode-hook #'al/agent-shell--rename-setup)

  (defun al/agent-shell--fork-summary (info)
    (let ((msg (string-trim
                (replace-regexp-in-string "[ \t\n]+" " "
                                          (or (plist-get info :message) "")))))
      (replace-regexp-in-string
       "[<>&]"
       (lambda (c) (pcase c ("<" "‹") (">" "›") ("&" "＆")))
       (format "⑂ %s %s%s"
               (plist-get info :parent)
               (format-time-string "%H:%M" (plist-get info :time))
               (if (string-empty-p msg) ""
                 (format ": “%s”" (truncate-string-to-width msg 40 nil nil "…"))))
       t t)))

  (defun al/agent-shell--parent (shell)
    (when-let* ((info (buffer-local-value 'al/agent-shell-fork-info shell))
                (parent (or (plist-get info :parent-buffer)
                            (get-buffer (plist-get info :parent)))))
      (and (buffer-live-p parent) (not (eq parent shell)) parent)))

  (defvar-local al/agent-shell--created nil
    "When this shell was first seen, for a stable order in the agents panel.")

  (defun al/agent-shell--created (shell)
    "Return SHELL's creation time, recording now if not yet known."
    (with-current-buffer shell
      (or al/agent-shell--created
          (setq al/agent-shell--created (float-time)))))
  (add-hook 'agent-shell-mode-hook
            (lambda () (al/agent-shell--created (current-buffer))))

  (defun al/agent-shell--tree-candidates (&optional stable)
    "Return (LABEL . SHELL) pairs in tree order, most recent roots first.
With STABLE, roots are oldest first, so the order doesn't change on
visiting a shell.  Each LABEL carries an `al/tree-cont' property: the
prefix that continues the tree on a line below the label."
    (let* ((shells (if stable
                       (seq-sort-by #'al/agent-shell--created #'<
                                    (agent-shell-buffers))
                     (agent-shell-buffers)))
           (children (lambda (parent)
                       (seq-sort-by
                        (lambda (b) (float-time
                                     (plist-get (buffer-local-value
                                                 'al/agent-shell-fork-info b)
                                                :time)))
                        #'<
                        (seq-filter (lambda (b) (eq (al/agent-shell--parent b)
                                                    parent))
                                    shells))))
           result)
      (cl-labels ((walk (shell prefix depth lastp)
                    (let* ((kids (funcall children shell))
                           (next (if (zerop depth) ""
                                   (concat prefix (if lastp "   " "│  "))))
                           (label (concat (if (zerop depth) ""
                                            (concat prefix (if lastp "└─ " "├─ ")))
                                          (buffer-name shell))))
                      (put-text-property 0 1 'al/tree-cont
                                         (concat next (if kids "│  " "   "))
                                         label)
                      (push (cons label shell) result)
                      (while kids
                        (walk (car kids) next (1+ depth) (null (cdr kids)))
                        (setq kids (cdr kids))))))
        (dolist (shell shells)
          (unless (memq (al/agent-shell--parent shell) shells)
            (walk shell "" 0 t))))
      (nreverse result)))

  (defun al/agent-shell--path (shell)
    "Return SHELL's cwd for display, as /method:user@host:path if remote."
    (with-current-buffer shell
      (let ((dir (agent-shell-cwd)))
        (propertize
         (if (file-remote-p dir)
             (format "/%s:%s@%s:%s"
                     (file-remote-p dir 'method)
                     (or (file-remote-p dir 'user) user-login-name)
                     (file-remote-p dir 'host)
                     (directory-file-name (file-local-name dir)))
           (abbreviate-file-name (directory-file-name dir)))
         'face 'completions-annotations))))

  (defun al/agent-shell--visit (shell)
    "Show SHELL, or its viewport if viewports are preferred, in this window."
    (switch-to-buffer (or (when agent-shell-prefer-viewport-interaction
                            (agent-shell-viewport--buffer
                             :shell-buffer shell :existing-only t))
                          shell)))

  (defvar al/agents-panel-buffer " *agents*")
  (defvar al/agents-panel--timer nil)
  (defvar al/agents-panel--picking nil
    "Non-nil while avy picks an item, so redraws don't wipe its hints.")
  (defvar al/agents-panel--mux-sessions nil
    "Alist of (REMOTE . SESSIONS) from the last `acp-mux list' on each host.
REMOTE is a TRAMP prefix, nil for this machine; SESSIONS are alists.")
  (defvar al/agents-panel--mux-processes nil
    "Alist of (REMOTE . PROCESS) for each host's latest `acp-mux list'.")

  (defface al/agents-panel-active '((t :underline t))
    "Face for the active shell in the agents panel.")

  (defvar-keymap al/agents-panel-mode-map
    "RET" #'al/agents-panel-visit
    "<mouse-1>" #'al/agents-panel-visit
    "n" #'al/agents-panel-next
    "p" #'al/agents-panel-previous
    "k" #'al/agents-panel-kill-session
    "q" #'al/agents-panel-leave)

  (define-derived-mode al/agents-panel-mode special-mode "Agents"
    "Running agent shells, forks under their parent, then detached sessions."
    (setq truncate-lines t
          left-margin-width 1
          cursor-type 'bar
          mode-line-format
          '(:eval (let ((shells (agent-shell-buffers))
                        (detached (length (al/agents-panel--detached-sessions))))
                    (concat
                     (format " Agents: %d active, %d working" (length shells)
                             (seq-count (lambda (b) (with-current-buffer b
                                                      (al/agent-shell-working-p)))
                                        shells))
                     (when (> detached 0)
                       (format ", %d detached" detached)))))))

  (defun al/agents-panel--shell-of (buffer)
    "Return the agent shell BUFFER shows: itself, or a viewport's shell."
    (with-current-buffer buffer
      (cond ((derived-mode-p 'agent-shell-mode) buffer)
            ((derived-mode-p 'agent-shell-viewport-view-mode
                             'agent-shell-viewport-edit-mode)
             (agent-shell-viewport--shell-buffer buffer)))))

  (defun al/agents-panel--main-window ()
    "Return the most recently used window outside the panel."
    (get-mru-window nil t nil t))

  (defun al/agents-panel--mux-hosts ()
    "Nil for this machine, then TRAMP prefixes of hosts open buffers are connected to."
    (cons nil (delete-dups
               (delq nil (mapcar (lambda (b)
                                   (file-remote-p (buffer-local-value 'default-directory b)
                                                  nil t))
                                 (buffer-list))))))

  (defun al/agents-panel--list-mux-sessions (remote)
    "Start `acp-mux list' on REMOTE, storing its sessions and redrawing when done."
    (let ((default-directory (or remote "~/"))
          (out (generate-new-buffer " *acp-mux list*" t)))
      (make-process
       :name "acp-mux list"
       :buffer out
       :command (list "sh" "-c" (concat (shell-quote-argument (al/acp-mux--program remote))
                                        " list --json 2>/dev/null"))
       :connection-type 'pipe
       :noquery t
       :file-handler t
       :sentinel
       (lambda (proc _event)
         (unless (process-live-p proc)
           (when (zerop (process-exit-status proc))
             (with-demoted-errors "acp-mux list: %S"
               (setf (alist-get remote al/agents-panel--mux-sessions nil nil #'equal)
                     (with-current-buffer out
                       (json-parse-string (buffer-string)
                                          :object-type 'alist
                                          :array-type 'list
                                          :null-object nil)))))
           (kill-buffer out)
           (al/agents-panel--refresh))))))

  (defun al/agents-panel--fetch-mux-sessions ()
    "Ask acp-mux here and on connected TRAMP hosts for their sessions."
    (let ((hosts (al/agents-panel--mux-hosts)))
      (setq al/agents-panel--mux-sessions
            (seq-filter (lambda (entry) (member (car entry) hosts))
                        al/agents-panel--mux-sessions))
      (dolist (remote hosts)
        (unless (process-live-p (alist-get remote al/agents-panel--mux-processes
                                           nil nil #'equal))
          (setf (alist-get remote al/agents-panel--mux-processes nil nil #'equal)
                (al/agents-panel--list-mux-sessions remote))))))

  (defun al/agents-panel--detached-sessions ()
    "acp-mux sessions that no agent shell here shows, each with its `remote'."
    (let ((shown (mapcar (lambda (b)
                           (map-nested-elt (buffer-local-value 'agent-shell--state b)
                                           '(:session :id)))
                         (agent-shell-buffers))))
      (sort (seq-remove (lambda (s) (member (alist-get 'sessionId s) shown))
                        (mapcan (lambda (entry)
                                  (mapcar (lambda (s) (cons (cons 'remote (car entry)) s))
                                          (cdr entry)))
                                al/agents-panel--mux-sessions))
            :key (lambda (s) (list (or (alist-get 'remote s) "")
                                   (alist-get 'sessionId s))))))

  (defun al/agent-shell--ended-p (shell)
    "Non-nil when SHELL's agent process has exited, e.g. its acp-mux session was killed."
    (when-let* ((client (map-elt (buffer-local-value 'agent-shell--state shell) :client))
                (process (map-elt client :process)))
      (not (process-live-p process))))

  (defun al/agents-panel--shell-item (cand width active)
    "Two-line panel text for CAND, a (LABEL . SHELL) tree candidate."
    (let* ((label (car cand))
           (shell (cdr cand))
           (name (buffer-name shell))
           (prefix (substring label 0 (- (length label) (length name))))
           (cont (get-text-property 0 'al/tree-cont label)))
      (propertize
       (concat
        (cond ((al/agent-shell--ended-p shell)
               (propertize "● " 'face 'error 'help-echo "Session ended"))
              ((with-current-buffer shell (al/agent-shell-working-p))
               (propertize "● " 'face 'warning 'help-echo "Working"))
              (t (propertize "○ " 'face 'success 'help-echo "Ready")))
        (propertize prefix 'face 'shadow)
        (propertize (truncate-string-to-width
                     name (max 1 (- width (string-width prefix) 2)) nil nil "…")
                    'face (if (eq shell active)
                              '(bold al/agents-panel-active)
                            'bold))
        "\n  "
        (propertize cont 'face 'shadow)
        (truncate-string-to-width
         (al/agent-shell--path shell)
         (max 1 (- width (string-width cont) 2)) nil nil "…")
        "\n")
       'al/item shell 'mouse-face 'highlight)))

  (defun al/agents-panel--session-item (session width)
    "Two-line panel text for SESSION, a detached acp-mux session."
    (let-alist session
      (let ((details (concat (if .remote
                                 (concat (file-remote-p .remote 'host) ":"
                                         (directory-file-name (or .cwd "")))
                               (abbreviate-file-name (directory-file-name (or .cwd ""))))
                             (if (equal .state "idle")
                                 (format " · idle %s" (al/acp-mux--duration .idleSeconds))
                               " · working")
                             (when (> .clients 0)
                               (format " · %d elsewhere" .clients)))))
        (propertize
         (concat
          (if (equal .state "idle")
              (propertize "◌ " 'face 'shadow 'help-echo "Detached")
            (propertize "● " 'face 'warning 'help-echo "Detached, working"))
          (propertize (truncate-string-to-width
                       (or .title (substring .sessionId 0 8))
                       (max 1 (- width 2)) nil nil "…")
                      'face 'italic)
          "\n  "
          (propertize (truncate-string-to-width details (max 1 (- width 2)) nil nil "…")
                      'face 'completions-annotations)
          "\n")
         'al/item .sessionId 'al/session session 'mouse-face 'highlight))))

  (defun al/agents-panel--mux-session-tag (id)
    "Tag of the acp-mux session ID on any known host, or nil."
    (seq-some (lambda (entry)
                (when-let* ((s (seq-find (lambda (s) (equal (alist-get 'sessionId s) id))
                                         (cdr entry))))
                  (alist-get 'tag s)))
              al/agents-panel--mux-sessions))

  (defun al/agents-panel--section-tags ()
    "Sorted tags of the acp-mux sessions on all known hosts; each gets a section."
    (sort (seq-uniq (delq nil (mapcar #'al/agents-panel--section-tag
                                      (mapcan (lambda (entry)
                                                (mapcar (lambda (s) (alist-get 'tag s))
                                                        (cdr entry)))
                                              al/agents-panel--mux-sessions))))
          #'string<))

  (defun al/agents-panel--section-tag (tag)
    "TAG when it names a section, nil when the session is untagged."
    (and (stringp tag) (not (string-empty-p tag)) tag))

  (defun al/agents-panel--tagged-tree-candidates ()
    "Tree candidates as (SECTION-TAG . CAND), each fork filed under its root's tag."
    (let (tag)
      (mapcar (lambda (cand)
                (when (equal (car cand) (buffer-name (cdr cand)))
                  (setq tag (al/agents-panel--section-tag
                             (al/agents-panel--mux-session-tag
                              (map-nested-elt (buffer-local-value 'agent-shell--state
                                                                  (cdr cand))
                                              '(:session :id))))))
                (cons tag cand))
              (al/agent-shell--tree-candidates t))))

  (defun al/agents-panel--render (width)
    "Return the panel text for a window WIDTH columns wide."
    (let* ((active (when-let* ((win (al/agents-panel--main-window)))
                     (al/agents-panel--shell-of (window-buffer win))))
           (cands (al/agents-panel--tagged-tree-candidates))
           (detached (al/agents-panel--detached-sessions))
           (shells-in (lambda (tag)
                        (mapconcat (lambda (c) (al/agents-panel--shell-item (cdr c) width active))
                                   (seq-filter (lambda (c) (equal (car c) tag)) cands))))
           (sessions-in (lambda (tag)
                          (mapconcat (lambda (s) (al/agents-panel--session-item s width))
                                     (seq-filter (lambda (s)
                                                   (equal (al/agents-panel--section-tag
                                                           (alist-get 'tag s))
                                                          tag))
                                                 detached))))
           (section (lambda (title body)
                      (unless (string-empty-p body)
                        (concat (propertize (format "\n%s\n" title) 'face 'shadow) body)))))
      (concat
       (funcall shells-in nil)
       (mapconcat (lambda (tag)
                    (funcall section tag (concat (funcall shells-in tag)
                                                 (funcall sessions-in tag))))
                  (al/agents-panel--section-tags))
       (funcall section "Detached" (funcall sessions-in nil)))))

  (defun al/agents-panel--item-start (pos)
    "Start of the item at POS, or POS when it is not inside one."
    (let ((item (get-text-property pos 'al/item)))
      (if (and item (> pos (point-min))
               (equal item (get-text-property (1- pos) 'al/item)))
          (previous-single-property-change pos 'al/item nil (point-min))
        pos)))

  (defun al/agents-panel--item-starts ()
    "Positions where the panel's items start, in order."
    (let ((pos (point-min)) starts)
      (while pos
        (when (get-text-property pos 'al/item) (push pos starts))
        (setq pos (next-single-property-change pos 'al/item)))
      (nreverse starts)))

  (defun al/agents-panel--refresh ()
    "Redraw the panel if it is visible, keeping point on the same item."
    (with-demoted-errors "agents panel: %S"
      (when-let* (((not al/agents-panel--picking))
                  (buf (get-buffer al/agents-panel-buffer))
                  (win (get-buffer-window buf t)))
        (with-current-buffer buf
          (let ((text (al/agents-panel--render (1- (window-body-width win)))))
            (unless (equal-including-properties text (buffer-string))
              (let* ((inhibit-read-only t)
                     (pt (window-point win))
                     (item (get-text-property pt 'al/item))
                     (line (- (line-number-at-pos pt)
                              (line-number-at-pos (al/agents-panel--item-start pt))))
                     (start-item (get-text-property (window-start win) 'al/item)))
                (erase-buffer)
                (insert text)
                (cl-flet ((find (it)
                            (goto-char (point-min))
                            (when-let* ((m (text-property-search-forward
                                            'al/item it #'equal)))
                              (prop-match-beginning m))))
                  (let ((start (or (and start-item (find start-item)) (point-min)))
                        (new (or (and item (find item)) (point-min))))
                    (goto-char new)
                    (forward-line (if item line 0))
                    (set-window-point win (point))
                    (set-window-start win start t)))))))))
    (force-mode-line-update t))

  (defun al/agents-panel--tick ()
    "Redraw the visible panel and refresh its detached sessions."
    (when (get-buffer-window al/agents-panel-buffer t)
      (al/agents-panel--refresh)
      (al/agents-panel--fetch-mux-sessions)))

  (defun al/agents-panel--keep ()
    (not (equal (buffer-name) al/agents-panel-buffer)))
  (add-hook 'kill-buffer-query-functions #'al/agents-panel--keep)

  (defun al/delete-other-windows-beside-side-windows (orig &optional window interactive)
    "Make `delete-other-windows' work when the main area was split as siblings
of a side window, where Emacs takes one live window for the whole main area."
    (let* ((window (window-normalize-window window))
           (others (seq-remove (lambda (w) (or (eq w window)
                                               (window-parameter w 'window-side)))
                               (window-list (window-frame window) 'nomini window))))
      (if (and others (window-live-p (window-main-window (window-frame window))))
          (let ((ignore-window-parameters t))
            (mapc #'delete-window others))
        (funcall orig window interactive))))
  (advice-add 'delete-other-windows :around
              #'al/delete-other-windows-beside-side-windows)

  (defun al/agents-panel-next (n)
    "Move to the next item, or N items forward."
    (interactive "p")
    (when-let* ((starts (al/agents-panel--item-starts)))
      (let ((current (or (cl-position-if (lambda (s) (<= s (point))) starts
                                         :from-end t)
                         -1)))
        (goto-char (nth (max 0 (min (+ current n) (1- (length starts))))
                        starts)))))

  (defun al/agents-panel-previous (n)
    "Move to the previous item, or N items back."
    (interactive "p")
    (al/agents-panel-next (- n)))

  (defun al/agents-panel-leave ()
    "Go back to the window used before entering the panel."
    (interactive)
    (when-let* ((win (al/agents-panel--main-window)))
      (select-window win)))

  (defun al/agents-panel-visit (&optional event)
    "Show the shell at point (or clicked) in the main window.
On a detached session, attach a new shell to it."
    (interactive (list last-nonmenu-event))
    (when (mouse-event-p event) (posn-set-point (event-end event)))
    (let ((item (or (get-text-property (point) 'al/item)
                    (user-error "No agent here")))
          (session (get-text-property (point) 'al/session)))
      (al/agents-panel-leave)
      (if session
          (al/acp-mux--attach (alist-get 'remote session) item (alist-get 'cwd session))
        (al/agent-shell--visit item))
      (al/agents-panel--refresh)))

  (defun al/agents-panel-kill-session ()
    "Kill the detached acp-mux session at point."
    (interactive nil al/agents-panel-mode)
    (let ((session (or (get-text-property (point) 'al/session)
                       (user-error "Not on a detached session"))))
      (let-alist session
        (when (yes-or-no-p (format "Kill session %s? " (or .title .sessionId)))
          (message "%s" (string-trim (al/acp-mux--call .remote "kill" .sessionId)))
          (al/agents-panel--fetch-mux-sessions)))))

  (defun al/agents-panel ()
    "Toggle the agents side panel."
    (interactive)
    (let ((buf (get-buffer-create al/agents-panel-buffer)))
      (if-let* ((win (get-buffer-window buf)))
          (delete-window win)
        (with-current-buffer buf
          (unless (derived-mode-p 'al/agents-panel-mode)
            (al/agents-panel-mode)))
        (display-buffer-in-side-window
         buf '((side . right) (slot . 0) (window-width . 50) (dedicated . t)
               (window-parameters (no-delete-other-windows . t)
                                  (no-other-window . t))))
        (al/agents-panel--tick)
        (unless al/agents-panel--timer
          (setq al/agents-panel--timer
                (run-with-timer 2 2 #'al/agents-panel--tick))))))

  (defun al/agents-panel--quick (action)
    "Pick an item in the panel with avy and call ACTION at it.
Shows the panel first if hidden.  ACTION runs with the panel selected."
    (require 'avy)
    (unless (get-buffer-window al/agents-panel-buffer)
      (al/agents-panel))
    (al/agents-panel--refresh)
    (let* ((win (get-buffer-window al/agents-panel-buffer))
           (cands (with-current-buffer al/agents-panel-buffer
                    (mapcar (lambda (pos) (cons pos win))
                            (al/agents-panel--item-starts))))
           (avy-action (lambda (pt) (goto-char pt) (funcall action))))
      (unless cands (user-error "No agents"))
      (let ((al/agents-panel--picking t))
        (avy-process cands))
      (al/agents-panel--refresh)))

  (defun al/agents-panel-quick-exit ()
    "Pick an agent from the panel with avy and visit it."
    (interactive)
    (al/agents-panel--quick #'al/agents-panel-visit))

  (defun al/agents-panel-quick-jump ()
    "Pick an agent from the panel with avy and move to it in the panel."
    (interactive)
    (al/agents-panel--quick #'ignore))

  (defun al/agents-panel-select ()
    "Enter the agents panel, showing it if hidden; from the panel, leave it."
    (interactive)
    (let ((win (get-buffer-window al/agents-panel-buffer)))
      (cond ((and win (eq win (selected-window))) (al/agents-panel-leave))
            (t (unless win (al/agents-panel))
               (select-window (get-buffer-window al/agents-panel-buffer))))))

  (defun al/agent-shell--header-extend (orig state &rest args)
    (let* ((model (apply orig state args))
           (cell (assq :project-name model))
           (shell (map-elt state :buffer)))
      (when (and cell (buffer-live-p shell))
        (with-current-buffer shell
          (setcdr cell
                  (concat (cdr cell) "  "
                          (abbreviate-file-name
                           (directory-file-name (agent-shell-cwd)))
                          (when al/agent-shell-fork-info
                            (concat "  " (al/agent-shell--fork-summary
                                          al/agent-shell-fork-info)))))))
      model))
  (advice-add 'agent-shell--make-header-model
              :around #'al/agent-shell--header-extend)

  (defvar al/agent-latest-buffer-name "*Agent Latest*")
  (defvar al/agent-latest--key nil
    "(SHELL-BUFFER . MESSAGE-GROUP) of the message currently shown.")

  (defun al/agent-latest--buffer ()
    (or (get-buffer al/agent-latest-buffer-name)
        (with-current-buffer (get-buffer-create al/agent-latest-buffer-name)
          (if (fboundp 'gfm-mode) (gfm-mode) (text-mode))
          (visual-line-mode 1)
          (setq buffer-read-only t)
          (current-buffer))))

  (defun al/agent-latest--on-chunk (event)
    "Append the chunk in EVENT, starting over when a new message begins."
    (let ((text (map-nested-elt event '(:data :text-chunk)))
          (key (cons (current-buffer)
                     (map-elt agent-shell--state :chunked-group-count)))
          (shell-name (buffer-name)))
      (when text
        (unless (equal key al/agent-shell--last-message-key)
          (setq al/agent-shell--last-message-key key
                al/agent-shell--last-message ""))
        (setq al/agent-shell--last-message
              (concat al/agent-shell--last-message text))
        (with-current-buffer (al/agent-latest--buffer)
          (let ((inhibit-read-only t))
            (unless (equal key al/agent-latest--key)
              (setq al/agent-latest--key key)
              (erase-buffer)
              (setq header-line-format
                    (format " %s  %s" shell-name (format-time-string "%T"))))
            (save-excursion
              (goto-char (point-max))
              (insert text)))))))

  (defun al/agent-latest--subscribe ()
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer)
     :event 'agent-message-chunk
     :on-event #'al/agent-latest--on-chunk))
  (add-hook 'agent-shell-mode-hook #'al/agent-latest--subscribe)

  (defun al/agent-latest-show ()
    "Show the buffer with the latest agent message."
    (interactive)
    (display-buffer (al/agent-latest--buffer))))
