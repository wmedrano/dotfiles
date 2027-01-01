;;; init.el --- Personal Emacs configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;
;; Supported Emacs versions: 30 and 31 only.  Do not add compatibility
;; code for older releases; version-specific branches should only
;; distinguish between 30 and 31.
;;
;;; Code:

(when (< emacs-major-version 30)
  (error "This configuration requires Emacs 30 or newer"))

;;; ----------------------------------------------------------------------------
;;; Early Startup & Performance
;;; ----------------------------------------------------------------------------

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(ace-window agent-shell agent-shell-attention agent-shell-consult
                auto-highlight-symbol clang-format company consult
                consult-agent-shell corfu diff-hl doom-modeline dracula-theme
                eglot evil gdscript-mode gdshader-mode marginalia
                markdown-ts-mode nerd-icons nerd-icons-completion orderless
                posframe rg rust-mode ttx-mode vc-jj vertico vundo wgsl-mode))
 '(safe-local-variable-values
   '((compilation-scroll-output . first-error) (vc-handled-backends))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

(setq gc-cons-threshold (* 128 1024 1024)
      gc-cons-percentage 0.5)

;; Load a .el file instead of its stale .elc, e.g. in user-lisp/.
(setq load-prefer-newer t)

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

(use-package idle-gc-mode
  :defer 1
  :load-path "user-lisp"
  :commands (idle-gc-mode)
  :init
  (idle-gc-mode))

;;; ----------------------------------------------------------------------------
;;; Core Editor & Defaults
;;; ----------------------------------------------------------------------------

(use-package emacs
  :custom
  (tool-bar-mode nil)
  (menu-bar-mode nil)
  (scroll-bar-mode nil)
  (blink-cursor-mode nil)
  (use-short-answers t)
  (initial-frame-alist '((fullscreen . maximized)))
  (default-frame-alist '((fullscreen . maximized)))
  (inhibit-startup-screen t)
  (auto-save-default nil)
  (make-backup-files nil)
  (scroll-conservatively 101)
  (scroll-margin 8)
  (indent-tabs-mode nil)
  (tab-width 4)
  (fill-column 80)
  (ring-bell-function #'ignore)
  (read-process-output-max (* 1024 1024))
  :config
  (add-to-list 'exec-path (expand-file-name "~/.local/bin"))
  (add-hook 'before-save-hook #'delete-trailing-whitespace)
  (set-face-attribute 'default nil :family "Iosevka Term" :height 120 :width 'expanded))

;; `C-c e' is a shared prefix for code tooling, so it spans several
;; packages (flymake, xref, ...) rather than one.  Each tool also keeps its
;; own standard binding (`M-g d' for diagnostics, `M-.'/`M-?' for xref).
;; Eglot-only members live in `eglot-mode-map' (see `use-package eglot').
(defvar code-prefix-map (make-sparse-keymap)
  "Prefix map for code actions, diagnostics, and navigation.")
(define-key global-map (kbd "C-c e") code-prefix-map)
(define-key code-prefix-map (kbd "d") #'xref-find-definitions)
(define-key code-prefix-map (kbd "x") #'xref-find-references)

(use-package autorevert
  :init
  (global-auto-revert-mode))

(use-package recentf
  :custom
  (recentf-max-saved-items 200)
  :init
  (recentf-mode))

(use-package which-key
  :defer 2
  :custom
  (which-key-lighter "")
  (which-key-idle-delay 0.2)
  :init
  (which-key-mode)
  :config
  (which-key-add-key-based-replacements
    "C-c e" "code"
    "C-c a" "agent"
    "SPC a" "agent"
    "SPC e" "code"
    "SPC p" "project"
    "SPC s" "search"))

(use-package isearch
  :custom
  (isearch-allow-scroll t))

(defvar space-map
  (let ((map (define-keymap
               "SPC" 'project-find-file
               "b" 'consult-buffer
               "j" 'jj
               "w" 'ace-window
               "s l" 'consult-line
               "s r" 'rg
               "s s" 'consult-ripgrep
               "s o" 'occur)))
    ;; Look up each prefix in the current buffer to include mode-specific keys.
    (dolist (binding '(("a" . "C-c a") ("e" . "C-c e") ("p" . "C-x p")))
      (let ((source (kbd (cdr binding))))
        (keymap-set map (car binding)
                    (list 'menu-item "" nil :filter
                          (lambda (_binding) (key-binding source))))))
    map)
  "Leader keymap bound to SPC in motion, special, and Dired modes.")

;; `evil-1.15.0/evil.el' ships without a `lexical-binding' cookie.
(let ((warning-inhibit-types '((files missing-lexbind-cookie))))
  (use-package evil
    :ensure t
    :defines (evil-motion-state-map evil-normal-state-map
              evil-visual-state-map evil-operator-state-map
              evil-inner-text-objects-map
              evil-default-state evil-local-mode)
    :functions (evil-next-line evil-previous-line evil-forward-char
                evil-forward-word-end evil-insert evil-mode
                evil-set-initial-state evil-change-state
                jj-describe-empty-p consult-imenu)
    :preface
    (defun evil-jj-describe-setup ()
      "Start `jj-describe' in insert state when the description is empty."
      (let ((state (if (jj-describe-empty-p) 'insert 'normal)))
        (setq-local evil-default-state state)
        (when (bound-and-true-p evil-local-mode)
          (evil-change-state state))))
    :config
    ;; Colemak: h n e i move left, down, up, and right.
    (keymap-set evil-motion-state-map "j" (keymap-lookup evil-motion-state-map "n"))
    (keymap-set evil-motion-state-map "n" #'evil-next-line)
    (keymap-set evil-motion-state-map "e" #'evil-previous-line)
    (keymap-set evil-motion-state-map "i" #'evil-forward-char)
    (keymap-set evil-motion-state-map "k" #'evil-forward-word-end)
    (define-key evil-motion-state-map (kbd "gx") #'xref-find-references)
    (define-key evil-normal-state-map (kbd "gx") #'xref-find-references)
    (keymap-set evil-motion-state-map "SPC" space-map)
    (keymap-set special-mode-map "SPC" space-map)
    ;; Move insert and inner text objects off i so it can move in every state.
    (keymap-unset evil-normal-state-map "i")
    (keymap-set evil-normal-state-map "s" #'evil-insert)
    (dolist (map (list evil-visual-state-map evil-operator-state-map))
      (keymap-unset map "i")
      (keymap-set map "l" evil-inner-text-objects-map))
    ;; Use Emacs's F3 and F4 for keyboard macros.
    (keymap-unset evil-normal-state-map "q")
    ;; Let underlying mode bindings for RET (e.g., diff-goto-source) work in
    ;; motion state.
    (keymap-unset evil-motion-state-map "RET")
    (keymap-set evil-normal-state-map "RET" #'consult-imenu)
    (keymap-set evil-motion-state-map "/" #'consult-line)
    (keymap-set evil-motion-state-map "?" #'consult-line-multi)
    (evil-set-initial-state 'compilation-mode 'emacs)
    (evil-set-initial-state 'rg-mode 'emacs)
    (evil-set-initial-state 'jj-log-mode 'emacs)
    (evil-set-initial-state 'jj-diff-mode 'motion)
    (evil-set-initial-state 'xref--xref-buffer-mode 'emacs)
    (evil-set-initial-state 'godot-mode 'motion)
    (add-hook 'jj-describe-setup-hook #'evil-jj-describe-setup)
    (evil-mode 1)))

(use-package vundo
  :ensure t)

;;; ----------------------------------------------------------------------------
;;; Visuals & UI
;;; ----------------------------------------------------------------------------

(use-package dracula-theme
  :ensure t
  :config
  (load-theme 'dracula t)
  (set-face-attribute 'line-number-current-line nil
                      :inherit 'line-number
                      :weight 'bold
                      :slant 'normal
                      :foreground "#f1fa8c"
                      :background "#44475a"))

(use-package doom-modeline
  :ensure t
  :defer 2
  :commands (doom-modeline-mode)
  :functions (doom-modeline-remove-segment)
  :custom
  (doom-modeline-buffer-file-name-style 'relative-to-project)
  :init
  (doom-modeline-mode t)
  :config
  (doom-modeline-remove-segment 'vcs))

(use-package nerd-icons
  :ensure t)

(defun display-line-numbers-off ()
  "Disable `display-line-numbers' in the current buffer."
  (display-line-numbers-mode -1))

(use-package display-line-numbers
  :custom
  (display-line-numbers-width 3)
  :hook ((diff-mode . display-line-numbers-off)
         (jj-log-mode . display-line-numbers-off)
         (jj-describe-mode . display-line-numbers-off)
         (help-mode . display-line-numbers-off)
         (agent-shell-mode . display-line-numbers-off)
         (agent-shell-viewport-edit-mode . display-line-numbers-off)
         (dired-mode . display-line-numbers-off)
         (xref--xref-buffer-mode . display-line-numbers-off)
         (flymake-diagnostics-buffer-mode . display-line-numbers-off)
         (flymake-project-diagnostics-mode . display-line-numbers-off)
         (messages-buffer-mode . display-line-numbers-off)
         (profiler-report-mode . display-line-numbers-off))
  :init
  (global-display-line-numbers-mode))

(use-package auto-highlight-symbol
  :ensure t
  :commands (global-auto-highlight-symbol-mode auto-highlight-symbol-mode)
  :init
  (add-hook 'prog-mode-hook #'auto-highlight-symbol-mode))

;;; ----------------------------------------------------------------------------
;;; Window Management & Navigation
;;; ----------------------------------------------------------------------------

(use-package window
  :custom
  (split-width-threshold 220)
  :init
  (add-to-list 'display-buffer-alist
               '((derived-mode . (compilation-mode
                                  flymake-diagnostics-buffer-mode
                                  flymake-project-diagnostics-mode
                                  godot-mode))
                 (display-buffer-reuse-window
                  display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 0)
                 (window-height . 0.2)))
  (add-to-list 'display-buffer-alist
               '("\\`\\*build-cleaner\\*\\'"
                 (display-buffer-reuse-window
                  display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 0)
                 (window-height . 0.2)))
  (add-to-list 'display-buffer-alist
               '("\\`\\*\\(xref\\|Help\\|eldoc.*\\|jj-log\\|Warnings\\)\\*\\'"
                 (display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 1)
                 (window-height . 0.2)))
  (add-to-list 'display-buffer-alist
               '((derived-mode . agent-shell-mode)
                 (display-buffer-reuse-window
                  display-buffer-reuse-mode-window
                  display-buffer-in-side-window)
                 (side . right)
                 (slot . 0)
                 (window-width . 0.4)
                 (dedicated . t)
                 (window-parameters . ((no-delete-other-windows . t))))))

(use-package posframe
  :ensure t
  :functions (posframe-workable-p))

(use-package ace-window
  :ensure t
  :custom
  (aw-dispatch-always t)
  :custom-face
  (aw-leading-char-face
   ((t (:foreground "#ff5555"
        :background "#151515"
        :height 8.0
        :weight ultra-bold
        :family "Iosevka Term Extended"
        :box (:line-width 3 :color "white")))))
  :bind (("M-o" . ace-window)
         ("M-O" . delete-other-windows)
         ("C-c w" . ace-window)))

(use-package ace-window-posframe
  :after ace-window
  :functions (ace-window-posframe-mode)
  :config
  (when (posframe-workable-p)
    (ace-window-posframe-mode 1)))

;;; ----------------------------------------------------------------------------
;;; Completion Ecosystem
;;; ----------------------------------------------------------------------------

(use-package savehist
  :init
  (savehist-mode))

(use-package vertico
  :ensure t
  :commands (vertico-mode)
  :init
  (vertico-mode))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package marginalia
  :ensure t
  :defines marginalia-annotators
  :commands (marginalia-mode)
  :init
  (marginalia-mode)
  :config
  (setq marginalia-annotators
        (assq-delete-all 'project-file marginalia-annotators)))

(use-package nerd-icons-completion
  :ensure t
  :after marginalia
  :commands (nerd-icons-completion-mode)
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :init
  (nerd-icons-completion-mode))

(use-package consult
  :defer 1
  :ensure t
  :commands (consult-flymake consult-line consult-line-multi)
  :bind
  (("C-x b" . consult-buffer)
   ("C-x 4 b" . consult-buffer-other-window)
   ("C-x p b" . consult-project-buffer)
   ("C-x r b" . consult-bookmark)
   ("C-x C-r" . consult-recent-file)
   ("M-y" . consult-yank-pop)
   ("M-g g" . consult-goto-line)
   ("M-g M-g" . consult-goto-line)
   ("M-g i" . consult-imenu)
   ("M-s l" . consult-line)
   ("M-s r" . consult-ripgrep)))

(use-package corfu
  :ensure t
  :commands (global-corfu-mode)
  :custom
  (corfu-auto t)
  (corfu-cycle t)
  :init
  (global-corfu-mode))

;;; ----------------------------------------------------------------------------
;;; Project Management & Version Control
;;; ----------------------------------------------------------------------------

(use-package project)

(use-package file-extra
  :load-path "user-lisp"
  :commands (copy-filename copy-filename-absolute))

(use-package dired
  :defer t
  :defines (dired-mode-map)
  :config
  (keymap-set dired-mode-map "SPC" space-map))

(use-package monorepo
  :load-path "user-lisp"
  :after project
  :commands (monorepo-add-directory monorepo-remove-directory monorepo-find-file)
  :functions (monorepo-project-try)
  :init
  (autoload 'monorepo-project-try "monorepo")
  (add-to-list 'project-find-functions #'monorepo-project-try))

(use-package jj
  :load-path "user-lisp/jj"
  :commands (jj jj-log jj-abandon)
  :bind
  (("C-c j" . jj)))

(use-package vc-jj
  :ensure t
  :defer t
  :init
  (setq vc-handled-backends
        (cons 'JJ (remq 'JJ vc-handled-backends))))

(use-package diff-hl
  :ensure t
  :hook ((dired-mode . diff-hl-dired-mode)
         (jj-after-run . diff-hl-jj-post-refresh))
  :defines (diff-hl-mode-map diff-hl-disable-on-remote diff-hl-dired-mode)
  :commands (global-diff-hl-mode diff-hl-flydiff-mode diff-hl-show-hunk)
  :functions (diff-hl--buffer-file-name diff-hl-update diff-hl-dired-update)
  :preface
  (defun diff-hl-jj-post-refresh ()
    "Refresh `diff-hl' indicators in buffers inside `default-directory'."
    (when (featurep 'diff-hl)
      (unless (and diff-hl-disable-on-remote
                   (file-remote-p default-directory))
        (let ((root default-directory)
              (remote (file-remote-p default-directory)))
          (dolist (buf (buffer-list))
            (let ((file (diff-hl--buffer-file-name buf)))
              (cond
               ((and (buffer-local-value 'diff-hl-mode buf)
                     file
                     (equal (file-remote-p file) remote)
                     (file-in-directory-p file root)
                     (file-exists-p file))
                (with-current-buffer buf
                  (when-let* ((backend (vc-backend file)))
                    (vc-state-refresh file backend)
                    (vc-file-setprop file 'vc-working-revision nil)
                    (diff-hl-update))))
               ((and (boundp 'diff-hl-dired-mode)
                     (fboundp 'diff-hl-dired-update)
                     (buffer-local-value 'diff-hl-dired-mode buf)
                     (let ((dir (buffer-local-value 'default-directory buf)))
                       (and dir
                            (equal (file-remote-p dir) remote)
                            (file-in-directory-p dir root))))
                (with-current-buffer buf
                  (diff-hl-dired-update))))))))))
  :init
  (global-diff-hl-mode)
  (diff-hl-flydiff-mode)
  :bind (:map diff-hl-mode-map
              ("C-c v" . diff-hl-show-hunk)))

(use-package diff-mode
  :bind
  (:map diff-mode-map
        ("RET" . diff-goto-source)
        ("M-o" . nil)))

;;; ----------------------------------------------------------------------------
;;; Development & IDE Tooling
;;; ----------------------------------------------------------------------------

(use-package compile
  :custom
  (compilation-scroll-output 'first-error)
  (compilation-context-lines 3)
  :hook
  (compilation-mode . display-line-numbers-off)
  :bind
  (("<f5>" . recompile)
   ("M-g n" . next-error)
   ("M-g p" . previous-error)))

(use-package ansi-color
  :after compile
  :hook
  (compilation-filter . ansi-color-compilation-filter))

(use-package ansi-osc
  :after compile
  :custom
  (ansi-osc-for-compilation-buffer t)
  :hook
  (compilation-filter . ansi-osc-compilation-filter))

(use-package flymake
  :hook (emacs-lisp-mode . flymake-mode)
  :bind (:map flymake-mode-map
              ("C-c e e" . consult-flymake)
              ("C-c e f" . flymake-show-buffer-diagnostics)
              ("C-c e F" . flymake-show-project-diagnostics)))

(use-package eldoc
  :custom
  (eldoc-echo-area-prefer-doc-buffer t)
  (eldoc-minor-mode-string nil))

(use-package eldoc-extra
  :load-path "user-lisp"
  :bind ("<f1>" . eldoc-extra-toggle-buffer))

(use-package eglot
  :preface
  (defun eglot-inlay-hints-off ()
    "Disable Eglot inlay hints in the current buffer."
    (eglot-inlay-hints-mode -1))
  :hook (eglot-managed-mode . eglot-inlay-hints-off)
  :commands (eglot-inlay-hints-mode)
  ;; The eglot-only members of `C-c e': they are scoped to buffers a
  ;; language server manages.  `code-prefix-map' holds the rest.
  :bind (:map eglot-mode-map
              ("C-c e a" . eglot-code-actions)
              ("C-c e r" . eglot-rename)
              ("C-c e t" . eglot-momentary-inlay-hints))
  :custom (eglot-extend-to-xref t))

(use-package eglot-extras
  :load-path "user-lisp"
  :commands (eglot-format-on-save-mode)
  :hook ((rust-ts-mode typescript-ts-mode) . eglot-format-on-save-mode))

;;; ----------------------------------------------------------------------------
;;; Major Modes & Tools
;;; ----------------------------------------------------------------------------

(defun set-fill-column-100 ()
  "Set `fill-column' to 100 in the current buffer."
  (interactive)
  (setq fill-column 100))

(use-package gdscript-mode
  :ensure t
  :defines (gdscript-mode-map)
  :hook ((gdscript-mode . eglot-ensure))
  :bind (:map gdscript-mode-map
              ("C-c C-e" . gdscript-godot-run-project-debug)
              ("C-c C-h" . gdscript-docs-browse-symbol-at-point)))

(use-package gdtoolkit
  :load-path "user-lisp"
  :after gdscript-mode)

(use-package gdshader-mode
  :ensure t
  :defines (gdshader-mode-map)
  :bind (:map gdshader-mode-map
              ("C-c C-e" . gdscript-godot-run-project-debug)
              ("C-c C-h" . gdscript-docs-browse-symbol-at-point)))

;; Godot's .godot and .import files use a ConfigFile/INI-like syntax (with
;; `/` in keys and `null` values) that breaks strict `toml-ts-mode', so use
;; `conf-toml-mode' just like `gdscript-mode' does for .tscn and .tres.
(use-package conf-mode
  :mode ("\\.\\(godot\\|import\\)\\'" . conf-toml-mode))

(use-package rust-ts-mode
  :mode "\\.rs\\'"
  :hook ((rust-ts-mode . eglot-ensure)
         ((rust-ts-mode rust-mode) . set-fill-column-100)))

(use-package rust-mode
  :ensure t
  :after rust-ts-mode)

(use-package typescript-ts-mode
  :defines (evil-shift-width)
  :preface
  (defun typescript-ts-indent-setup ()
    "Use 2-space indentation for Eglot formatting and Evil shifting."
    (setq-local tab-width 2
                evil-shift-width 2))
  :mode "\\.ts\\'"
  :hook ((typescript-ts-mode . eglot-ensure)
         (typescript-ts-base-mode . typescript-ts-indent-setup)))

(use-package c-ts-mode
  :preface
  ;; Private to c-ts-mode.el, not autoloaded: declare them so the byte
  ;; compiler knows the calls below resolve once c-ts-mode is loaded.
  ;; `c-ts-mode--indent-styles' only exists up to Emacs 30.
  (declare-function c-ts-mode--simple-indent-rules "c-ts-mode" (lang style))
  (declare-function c-ts-mode--indent-styles "c-ts-mode" (lang))
  (defun c-ts-google-indent-style ()
    "Google-like indent rules: K&R plus 1-space access specifiers and
unindented namespace bodies."
    ;; Emacs 30 expects a flat list of rules for the current language;
    ;; Emacs 31 expects a full `treesit-simple-indent-rules' alist.
    (let* ((lang (if (derived-mode-p 'c++-ts-mode) 'cpp 'c))
           (emacs31 (fboundp 'c-ts-mode--simple-indent-rules))
           (k&r (if emacs31
                    (alist-get lang (c-ts-mode--simple-indent-rules lang 'k&r))
                  (alist-get 'k&r (c-ts-mode--indent-styles lang))))
           (rules (if (eq lang 'cpp)
                      (append '(((node-is "access_specifier") parent-bol 1)
                                ((parent-is "\\`declaration_list\\'") parent-bol 0))
                              k&r)
                    k&r)))
      (if emacs31 `((,lang . ,rules)) rules)))
  :custom
  (c-ts-mode-indent-offset 2)
  (c-ts-mode-indent-style #'c-ts-google-indent-style)
  :mode ("\\.\\(cc\\|cpp\\|cxx\\|hh\\|hpp\\|hxx\\|ipp\\|tpp\\)\\'" . c++-ts-mode)
  :init
  (add-to-list 'major-mode-remap-alist '(c-mode . c-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c-or-c++-mode . c-or-c++-ts-mode))
  :hook ((c-ts-mode c++-ts-mode) . eglot-ensure))

(use-package clang-format
  :ensure t
  :defer t)

(use-package toml-ts-mode
  :mode "\\.toml\\'")

(use-package js
  :mode ("\\.json5\\'" . js-json-mode))

(use-package cargo-minor-mode
  :load-path "user-lisp"
  :hook ((rust-ts-mode . cargo-minor-mode-maybe-enable)
         (toml-ts-mode . cargo-minor-mode-maybe-enable))
  :functions (monorepo-buffer-p)
  :config
  (autoload 'monorepo-buffer-p "monorepo")
  (add-hook 'cargo-minor-mode-inhibit-functions #'monorepo-buffer-p))

(use-package markdown-ts-mode
  :ensure t
  :mode ("\\.md\\'" "\\.markdown\\'"))

(use-package wgsl-mode
  :ensure t)

(use-package org
  :functions (org-link-preview-refresh)
  :custom
  (org-startup-with-inline-images t)
  (org-use-sub-superscripts '{})
  (org-export-with-sub-superscripts '{})
  (org-src-window-setup 'current-window)
  :hook (org-babel-after-execute . org-link-preview-refresh)
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (shell . t)
     (dot . t))))

(use-package ox
  :functions (org-export-derived-backend-p)
  :custom
  (org-export-use-babel nil))

(use-package ox-html
  :preface
  (defun org-html-src-block-data-lang (text backend _info)
    "Add a data-lang attribute to HTML src blocks so CSS can label them."
    (if (org-export-derived-backend-p backend 'html)
        (replace-regexp-in-string "<pre class=\"src src-\\([^\" ]+\\)\""
                                  "\\& data-lang=\"\\1\"" text)
      text))
  :custom
  (org-html-doctype "html5")
  (org-html-html5-fancy t)
  (org-html-validation-link nil)
  (org-html-head-include-default-style nil)
  (org-html-htmlize-output-type 'css)
  (org-html-postamble t)
  (org-html-postamble-format '(("en" "<p>%a · Updated %C</p>")))
  (org-html-metadata-timestamp-format "%Y-%m-%d")
  :config
  (setq org-html-head
        (concat "<style>\n"
                (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "org-export.css" user-emacs-directory))
                  (buffer-string))
                "</style>"))
  (add-to-list 'org-export-filter-src-block-functions
               #'org-html-src-block-data-lang))

(use-package htmlize
  :ensure t)

;;; ----------------------------------------------------------------------------
;;; Search
;;; ----------------------------------------------------------------------------
(use-package rg
  :ensure t
  :defer t
  :commands (rg))

;;; ----------------------------------------------------------------------------
;;; Agents
;;; ----------------------------------------------------------------------------

(use-package agent-shell
  :ensure t
  :custom
  (agent-shell-agent-configs
   '(agent-shell-antigravity-make-agent-config
     agent-shell-opencode-make-agent-config
     agent-shell-openai-make-codex-config))
  (agent-shell-antigravity-default-config-options
   '(("model" . "gemini-helium")
     ("thought_level" . "medium")))
  (agent-shell-display-action
   '((display-buffer-reuse-window
      display-buffer-reuse-mode-window
      display-buffer-in-side-window)
     (mode . agent-shell-mode)
     (side . right)
     (slot . 0)
     (window-width . 0.4)
     (dedicated . t)
     (window-parameters . ((no-delete-other-windows . t)))
     (inhibit-same-window . t)))
  (agent-shell-antigravity-acp-command '("agy" "acp"))
  (agent-shell-openai-codex-acp-command '("npx" "-y" "@agentclientprotocol/codex-acp"))
  :defines (agent-shell-mode-map)
  :bind
  (:prefix-map agent-shell-prefix-map
   :prefix "C-c a"
   ("a" . agent-shell)
   ("t" . agent-shell-toggle)
   ("n" . agent-shell-new-shell)
   ("b" . agent-shell-consult)
   ("r" . agent-shell-send-region)
   ("f" . agent-shell-send-file)
   ("d" . agent-shell-send-dwim)
   ("c" . agent-shell-prompt-compose)
   ("s" . agent-shell-send-screenshot)
   ("w" . agent-shell-new-worktree-shell)
   ("k" . agent-shell-fork)
   ("R" . agent-shell-restart))
  :bind
  (:map agent-shell-mode-map
   ("<remap> <kill-ring-save>" . agent-shell-copy-as-markdown)
   ("C-c !" . agent-shell-insert-shell-command-output)))

(use-package agent-shell-consult
  :ensure t
  :defer t
  :commands (agent-shell-consult))

;;; init.el ends here
