;;; -*- lexical-binding: t; -*-
;;; lopl's chaothic init.el

;; Optimization & Startup
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold 300000000
                  gc-cons-percentage 0.1)))

;; Variables
(defvar efs/default-font-size 115)

;; Use Stylix color scheme if on NixOs
(require 'base16-theme)
(load-theme 'base16-stylix t)

;; Basic UI
(setq inhibit-startup-message t
      visible-bell nil
      initial-scratch-message ""
      disabled-command-function nil)

(scroll-bar-mode -1)
(tool-bar-mode -1)
(tooltip-mode -1)
(menu-bar-mode -1)
(set-fringe-mode 10)
(column-number-mode)
(global-display-line-numbers-mode t)
(global-auto-revert-mode t)

(let ((dir (expand-file-name "emacs/" (or (getenv "XDG_CACHE_HOME") "~/.cache"))))
  (make-directory (expand-file-name "auto-save/" dir) t)
  (setq backup-directory-alist `(("." . ,(expand-file-name "backups/" dir)))
        auto-save-file-name-transforms `((".*" ,(expand-file-name "auto-save/" dir) t))
        lock-file-name-transforms `((".*" ,(expand-file-name "auto-save/" dir) t))))

;; Use system clipboard
(setq select-enable-clipboard t)
(setq select-enable-primary nil)
(setq select-active-regions nil)
(setq interprogram-cut-function #'gui-select-text)
(setq interprogram-paste-function #'gui-selection-value)

(use-package iedit
  :bind ("C-;" . iedit-mode))


;; Fonts
(set-face-attribute 'default nil :family lopl/font-mono :height efs/default-font-size)
(set-face-attribute 'fixed-pitch nil :family lopl/font-mono :height 1.0)
(set-face-attribute 'variable-pitch nil :family lopl/font-sans :height 1.2)

;; Icons
(use-package nerd-icons)

;; Modeline
(use-package doom-modeline
  :init (doom-modeline-mode 1)
  :custom (doom-modeline-height 15))

;; Visual Fill
(use-package visual-fill-column
  :custom
  (visual-fill-column-width 110)
  (visual-fill-column-center-text t)
  (visual-fill-column-adjust-for-text-scale nil)
  :config
  (advice-add 'text-scale-adjust :after #'visual-fill-column-adjust))

;; Dashboard
(use-package page-break-lines)

(set-face-attribute 'link nil :underline nil)
(set-face-attribute 'link-visited nil :underline nil)

(use-package dashboard
  :hook (dashboard-mode . (lambda () (display-line-numbers-mode -1)))
  :config
  (require 'projectile) 
  (setq initial-buffer-choice t)
  (dashboard-setup-startup-hook) 
  (setq dashboard-page-separator "\n\f\n"
        initial-buffer-choice (lambda () (get-buffer-create dashboard-buffer-name))
        dashboard-banner-logo-title "Welcome to Emacs Dashboard"
        dashboard-startup-banner (expand-file-name "logo.png" user-emacs-directory)
        dashboard-items '((recents   . 5)
                          (bookmarks . 10)
                          (projects  . 5))
        dashboard-display-icons-p t
        dashboard-vertically-center-content t
        dashboard-navigation-cycle t
        dashboard-icon-type 'nerd-icons
        dashboard-set-heading-icons nil
        dashboard-set-file-icons t))

;; Global Keybindings
(global-set-key (kbd "<escape>") 'keyboard-escape-quit)
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; Window Management
(winner-mode 1)
(repeat-mode 1)
(require 'windmove)

(defun lopl/other-window-mru ()
  "Select the most recently used window on this frame."
  (interactive)
  (when-let ((window (get-mru-window nil nil 'not-this-one-dummy)))
    (select-window window)))

(defun lopl/flycheck-enable ()
  "Enable Flycheck in programming buffers.
QuakeC uses its own Flymake backend, so leave it alone."
  (unless (derived-mode-p 'quakec-mode)
    (flycheck-mode 1)))

(use-package ace-window
  :bind (("C-x 4 o" . ace-window-prefix))
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (aw-scope 'frame)
  (aw-background nil))

(defvar lopl/window-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "h") #'windmove-left)
    (define-key map (kbd "j") #'windmove-down)
    (define-key map (kbd "k") #'windmove-up)
    (define-key map (kbd "l") #'windmove-right)
    (define-key map (kbd "<left>") #'windmove-left)
    (define-key map (kbd "<down>") #'windmove-down)
    (define-key map (kbd "<up>") #'windmove-up)
    (define-key map (kbd "<right>") #'windmove-right)
    (define-key map (kbd "a") #'ace-window)
    (define-key map (kbd "o") #'lopl/other-window-mru)
    (define-key map (kbd "b") #'balance-windows)
    (define-key map (kbd "s") #'window-toggle-side-windows)
    (define-key map (kbd "u") #'winner-undo)
    (define-key map (kbd "r") #'winner-redo)
    (define-key map (kbd "d") #'delete-window)
    (define-key map (kbd "D") #'delete-other-windows)
    map)
  "Prefix map for window commands, bound to C-c w.")

(global-set-key (kbd "C-c w") lopl/window-command-map)
(global-set-key (kbd "M-o") #'lopl/other-window-mru)

(defun lopl/display-buffer-right (buffer)
  "Display BUFFER in a reusable window on the right side of the frame."
  (interactive "bDisplay buffer on the right: ")
  (display-buffer
   buffer
   '((display-buffer-reuse-window display-buffer-in-side-window)
     (side . right)
     (slot . 0)
     (window-width . 0.42)
     (preserve-size . (t . nil))
     (reusable-frames . visible))))

(defun lopl/find-file-right (file)
  "Open FILE in the reusable right side window."
  (interactive "fOpen file on the right: ")
  (lopl/display-buffer-right (find-file-noselect file)))

(define-key lopl/window-command-map (kbd "p") #'lopl/display-buffer-right)
(define-key lopl/window-command-map (kbd "f") #'lopl/find-file-right)

(add-to-list 'display-buffer-alist
             '((or (derived-mode . help-mode)
                   (derived-mode . helpful-mode)
                   (derived-mode . info-mode)
                   (derived-mode . Man-mode))
               (display-buffer-reuse-window display-buffer-in-side-window)
               (side . right)
               (slot . 0)
               (window-width . 0.38)
               (preserve-size . (t . nil))
               (reusable-frames . visible)))

(add-to-list 'display-buffer-alist
             '((or (derived-mode . compilation-mode)
                   (derived-mode . grep-mode)
                   (derived-mode . occur-mode)
                   (derived-mode . xref--xref-buffer-mode)
                   (derived-mode . flycheck-error-list-mode)
                   (derived-mode . flymake-diagnostics-buffer-mode)
                   (derived-mode . inferior-python-mode)
                   (derived-mode . inferior-ess-mode)
                   (derived-mode . geiser-repl-mode)
                   (derived-mode . jupyter-repl-mode)
                   (derived-mode . cider-repl-mode)
                   (derived-mode . sly-mrepl-mode))
               (display-buffer-reuse-window display-buffer-at-bottom)
               (window-height . 0.30)
               (preserve-size . (nil . t))
               (reusable-frames . visible)))

(add-to-list 'display-buffer-alist
             '((derived-mode . messages-buffer-mode)
               (display-buffer-reuse-window display-buffer-at-bottom)
               (window-height . 0.20)
               (preserve-size . (nil . t))
               (reusable-frames . visible)))

(use-package popper
  :bind (("M-`" . popper-toggle)
         ("C-M-`" . popper-cycle)
         ("C-c w t" . popper-toggle-type))
  :init
  (setq popper-reference-buffers
        '(("\\*Messages\\*" . hide)
          ("\\*Compile-Log\\*" . hide)
          "\\*compilation\\*"
          "\\*grep\\*"
          "\\*xref\\*"
          "\\*Occur\\*"
          "\\*Man .*\\*"
          "\\*Help\\*"
          "\\*Apropos\\*"
          "\\*Warnings\\*"
          "\\*Backtrace\\*"
          "\\*Flycheck errors\\*"
          "\\*Flymake diagnostics.*\\*"
          "\\*Python\\*"
          "\\*Python Shell\\*"
          "\\*R\\*"
          "\\*R dired\\*"
          "\\*ielm\\*"
          "\\*Geiser.*\\*"
          "\\*cider-repl.*\\*"
          "\\*slime-repl.*\\*"
          "\\*jupyter.*\\*"
          help-mode
          helpful-mode
          compilation-mode
          grep-mode
          occur-mode
          xref--xref-buffer-mode
          flycheck-error-list-mode
          flymake-diagnostics-buffer-mode
          inferior-python-mode
          inferior-ess-mode
          geiser-repl-mode
          jupyter-repl-mode
          cider-repl-mode
          sly-mrepl-mode))
  (popper-mode +1)
  (popper-echo-mode +1)
  :config
  (setq popper-display-control nil
        popper-group-function #'popper-group-by-projectile))

;; General Editing

(setq-default indent-tabs-mode nil)
(show-paren-mode 1)
(setq-default tab-width 4)
(global-hl-line-mode +1)
(setq show-paren-delay 0)

(use-package smartparens
  :ensure nil
  :demand t
  :bind
  (:map prog-mode-map
        ("C-c s r"       . sp-raise-sexp)    
        ("C-c s s"       . sp-splice-sexp)   
        ("C-c s u"       . sp-unwrap-sexp)   
        ("C-c s k"       . sp-kill-sexp)     
        ("C-c s w"       . sp-rewrap-sexp)   
        ("C-c s ("       . sp-wrap-round)    
        ("C-c s {"       . sp-wrap-curly)    
        ("C-c s ["       . sp-wrap-square))
  :config
  (require 'smartparens-config)
  (dolist (brace '("(" "[" "{"))
    (sp-pair brace nil :post-handlers '(("||\n[i]" "RET"))))
  (smartparens-global-mode 1))

(setq lsp-format-buffer-on-save t)
(use-package apheleia
  :config
  (setf (alist-get 'alejandra apheleia-formatters) '("alejandra" "-q" "-")
        (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff)
        (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)
        (alist-get 'nix-ts-mode apheleia-mode-alist) 'alejandra)
  (apheleia-global-mode t))

(save-place-mode 1)

(use-package avy
  :bind (("M-j" . avy-goto-char-timer))
  :custom (avy-timeout-seconds 0.3))

(use-package goto-chg
  :bind (("C-." . goto-last-change)
         ("C-," . goto-last-change-reverse)))

(use-package mwim
  :bind (([remap move-beginning-of-line] . mwim-beginning-of-code-or-line)
         ([remap move-end-of-line] . mwim-end-of-code-or-line)))

(use-package crux
  :bind (("S-<return>" . crux-smart-open-line)
         ("C-S-<return>" . crux-smart-open-line-above)))

(global-set-key (kbd "C-S-d") #'duplicate-dwim)

(use-package move-text
  :config (move-text-default-bindings))

(use-package expreg
  :bind (("C-=" . expreg-expand)
         ("C-+" . expreg-contract)))

(defun lopl/indent-yanked (&rest _)
  (when (and (derived-mode-p 'prog-mode)
             (not (derived-mode-p 'python-base-mode)))
    (let ((mark-even-if-inactive t))
      (indent-region (min (point) (mark t)) (max (point) (mark t))))))
(advice-add 'yank :after #'lopl/indent-yanked)
(advice-add 'yank-pop :after #'lopl/indent-yanked)

(use-package exec-path-from-shell
  :config
  (exec-path-from-shell-initialize))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package which-key
  :init (which-key-mode)
  :diminish which-key-mode
  :config (setq which-key-idle-delay 1))

(use-package command-log-mode)
(use-package hydra)
(use-package general)

;; Nix direnv integration
(use-package envrc
  :hook (after-init . envrc-global-mode))

;; Helm
(use-package helm
  :init
  (helm-mode 1)  
  :bind
  (("C-c h" . helm-command-prefix)
   ("M-x" . helm-M-x)
   ("C-x C-f" . helm-find-files)
   ("C-x b" . helm-buffers-list)
   ("C-c b" . helm-bookmarks)
   ("C-c f" . helm-recentf)
   ("C-c g" . helm-grep-do-git-grep)
   ("C-s" . helm-occur)
   ("C-c o" . helm-occur-visible-buffers))
  :config
  (define-key isearch-mode-map (kbd "M-i") #'helm-occur-from-isearch)
  (with-eval-after-load 'helm-occur
    (define-key helm-occur-map (kbd "C-s") #'helm-next-line)
    (define-key helm-occur-map (kbd "C-r") #'helm-previous-line)))

(use-package helm-tramp)
(use-package helm-descbinds
  :bind ("C-h b" . helm-descbinds))

(use-package helpful
  :bind
  ([remap describe-function] . helpful-function)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))

(use-package projectile
  :diminish projectile-mode
  :init (projectile-mode 1)
  :custom
  (projectile-completion-system 'helm)
  (projectile-sort-order 'recentf)
  :bind-keymap ("C-c p" . projectile-command-map))

(use-package magit
  :bind ("C-x g" . magit-status))

(use-package dired
  :ensure nil
  :commands (dired dired-jump)
  :bind (("C-x C-j" . dired-jump)
         :map dired-mode-map
         ("RET" . dired-find-alternate-file)
         ("^"   . (lambda () (interactive) (find-alternate-file ".."))))
  :custom (dired-listing-switches "-agho --group-directories-first"))

(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package dired-open
  :config
  (setq dired-open-extensions '(("png" . "feh")
                                ("mkv" . "mpv"))))

(use-package ibuffer-project
  :hook (ibuffer-mode . (lambda ()
                          (ibuffer-project-mode)
                          (ibuffer-do-sort-by-project-file-relative))))

(use-package ligature
  :config
  (ligature-set-ligatures 't '("www"))
  (ligature-set-ligatures 'prog-mode '("www" "**" "***" "**/" "*>" "*/" "\\\\" "\\\\\\" "{-" "::"
                                       ":::" ":=" "!!" "!=" "!==" "-}" "----" "-->" "->" "->>"
                                       "-<" "-<<" "-~" "#{" "#[" "##" "###" "####" "#(" "#?" "#_"
                                       "#_(" ".-" ".=" ".." "..<" "..." "?=" "??" ";;" "/*" "/**"
                                       "/=" "/==" "/>" "//" "///" "&&" "||" "||=" "|=" "|>" "^=" "$>"
                                       "++" "+++" "+>" "=:=" "==" "===" "==>" "=>" "=>>" "<="
                                       "=<<" "=/=" ">-" ">=" ">=>" ">>" ">>-" ">>=" ">>>" "<*"
                                       "<*>" "<|" "<|>" "<$" "<$>" "<!--" "<-" "<--" "<->" "<+"
                                       "<+>" "<=" "<==" "<=>" "<=<" "<>" "<<" "<<-" "<<=" "<<<"
                                       "<~" "<~~" "</" "</>" "~@" "~-" "~>" "~~" "~~>"))
  (global-ligature-mode 't))

(use-package yasnippet
  :ensure nil
  :hook (prog-mode . yas-minor-mode)
  :config
  (unless noninteractive 
    (yas-global-mode 1)))

(use-package yasnippet-snippets
  :after yasnippet)


;; PDF Tools
(use-package pdf-tools
  :magic ("%PDF" . pdf-view-mode)
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook (pdf-view-mode . (lambda () (display-line-numbers-mode -1)))
  :config
  (pdf-tools-install :no-query)
  (setq-default pdf-view-display-size 'fit-page)
  (with-eval-after-load 'with-editor
    (add-to-list 'with-editor-file-name-history-exclude "%PDF")))

;; LaTeX
(use-package latex
  :ensure nil
  :mode ("\\.tex\\'" . LaTeX-mode)
  :hook ((LaTeX-mode . turn-on-cdlatex)
         (LaTeX-mode . xenops-mode)
         (LaTeX-mode . prettify-symbols-mode)
         (LaTeX-mode . TeX-fold-mode)
         (LaTeX-mode . TeX-source-correlate-mode)
         (LaTeX-mode . lsp-deferred))
  :init
  (setq TeX-auto-save t
        TeX-parse-self t
        TeX-electric-sub-and-superscript t
        TeX-source-correlate-start-server t)
  (setq-default TeX-master nil)
  :config
  (add-to-list 'TeX-command-list
               '("LatexMk" "latexmk -pdf -synctex=1 %s"
                 TeX-run-TeX nil t :help "Run latexmk"))
  (setq TeX-command-default "LatexMk"
        TeX-view-program-selection '((output-pdf "PDF Tools"))
        TeX-after-compilation-finished-functions #'TeX-revert-document-buffer))

(use-package cdlatex
  :ensure nil
  :after latex
  :bind (:map cdlatex-mode-map
              ("TAB" . cdlatex-tab)))

(use-package xenops
  :ensure nil
  :after latex
  :hook (xenops-mode . xenops-render)
  :config
  (setq xenops-math-latex-process 'dvisvgm
        xenops-math-image-scale-factor 1.5
        xenops-reveal-on-entry t))

(use-package lsp-latex
  :ensure nil
  :after lsp-mode
  :bind (:map LaTeX-mode-map
              ("C-c b" . lsp-latex-build)
              ("C-c v" . lsp-latex-forward-search))
  :init
  (setq lsp-latex-build-on-save t
        lsp-latex-build-forward-search-after t
        lsp-latex-forward-search-executable "emacsclient"
        lsp-latex-forward-search-args
        '("--eval" "(lsp-latex-forward-search-with-pdf-tools \"%f\" \"%p\" \"%l\")"))
  :config
  (defun lopl/ignore-unmapped-forward-search (orig &rest args)
    (condition-case err
        (apply orig args)
      (error
       (unless (string-prefix-p "No such page" (error-message-string err))
         (signal (car err) (cdr err))))))
  (advice-add 'lsp-latex-forward-search-with-pdf-tools
              :around #'lopl/ignore-unmapped-forward-search))

;; LSP
(defun lopl/lsp-deferred ()
  (unless (derived-mode-p 'quakec-mode)
    (lsp-deferred)))

(use-package lsp-mode
  :hook
  ((lsp-mode . lsp-enable-which-key-integration)
   (lsp-mode . yas-minor-mode)
   ((c-mode c++-mode objc-mode c-ts-base-mode
            java-mode java-ts-mode
            rust-ts-mode
            css-mode css-ts-mode
            csharp-mode csharp-ts-mode
            cmake-ts-mode
            gdscript-mode
            nix-ts-mode) . lopl/lsp-deferred))
  :bind (:map prog-mode-map
              ("M-RET" . lsp-execute-code-action))
  :init
  (setq lsp-keymap-prefix "C-c l"
        lsp-enable-file-watchers nil
        read-process-output-max (* 1024 1024)
        lsp-completion-provider :capf
        lsp-idle-delay 0.100
        lsp-inlay-hint-enable t
        lsp-headerline-breadcrumb-enable t
        lsp-semantic-tokens-enable t
        lsp-enable-snippet t)
  :config
  (add-to-list 'lsp-language-id-configuration '(nix-ts-mode . "nix"))
  (define-key lsp-mode-map (kbd "C-c l") lsp-command-map)
  (add-hook 'lsp-mode-hook #'lsp-inlay-hints-mode))


(use-package company
  :hook ((prog-mode geiser-repl-mode) . company-mode)
  :custom
  (company-minimum-prefix-length 1)   
  (company-idle-delay 0.0)            
  (company-selection-wrap-around t)
  (company-tooltip-align-annotations t)
  (company-show-quick-access t)
  :bind
  (:map company-active-map
        ("C-n" . company-select-next)
        ("C-p" . company-select-previous)
        ("<tab>" . company-complete-selection)))

(use-package company-box
  :hook (company-mode . company-box-mode))

(use-package flycheck
  :hook (prog-mode . lopl/flycheck-enable)
  :custom
  (flycheck-indication-mode 'right-fringe)
  (flycheck-display-errors-delay 0.3)
  :bind (:map flycheck-mode-map
              ("M-n" . flycheck-next-error)
              ("M-p" . flycheck-previous-error)))

(setq xref-auto-jump-to-first-definition t
      xref-show-definitions-function #'xref-show-definitions-completing-read
      xref-search-program 'ripgrep)

(use-package diff-hl
  :hook ((prog-mode . diff-hl-mode)
         (dired-mode . diff-hl-dired-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (diff-hl-flydiff-mode 1))

(use-package dap-mode
  :after (lsp-mode)
  :hook (dap-mode . dap-ui-mode)
  :bind (:map lsp-mode-map
              ("<f5>" . dap-debug)
              ("M-<f5>" . dap-hydra))
  :config
  (require 'dap-java)
  (require 'dap-lldb)
  (require 'dap-cpptools)
  (require 'dap-gdb-lldb)
  
  (require 'dap-python)
  (setq dap-python-debugger 'debugpy)
  (setq dap-python-executable "python3"))

(use-package lsp-ui
  :ensure nil
  :commands lsp-ui-mode
  :hook (lsp-mode . lsp-ui-mode)
  :custom
  (lsp-ui-sideline-show-code-actions t)
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-delay 0.5))

(use-package helm-lsp
  :after (lsp-mode)
  :commands (helm-lsp-workspace-symbol)
  :init (define-key lsp-mode-map [remap xref-find-apropos] #'helm-lsp-workspace-symbol))

(use-package helm-projectile
  :config (helm-projectile-on))

(use-package treemacs
  :commands (treemacs)
  :bind (("C-c e" . treemacs)
         ("C-c E" . treemacs-find-file))
  :hook (treemacs-mode . (lambda () (display-line-numbers-mode -1)))
  :custom
  (treemacs-position 'left)
  (treemacs-width 30)
  (treemacs-width-is-initially-locked t)
  (treemacs-is-never-other-window t)
  (treemacs-show-hidden-files nil)
  (treemacs-indentation 2)
  (treemacs-space-between-root-nodes nil)
  (treemacs-git-mode 'deferred)
  :config
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-fringe-indicator-mode 'always)
  (treemacs-project-follow-mode t))

(use-package treemacs-projectile :after (treemacs projectile))
(use-package treemacs-magit :after (treemacs magit))
(use-package treemacs-nerd-icons
  :after (treemacs)
  :config (treemacs-load-theme "nerd-icons"))
(use-package lsp-treemacs
  :after (lsp-mode treemacs)
  :commands lsp-treemacs-errors-list
  :init (lsp-treemacs-sync-mode 1)
  :bind (:map lsp-mode-map
              ("M-9" . lsp-treemacs-errors-list)))

;; Java
(use-package lsp-java
  :after lsp-mode)

;; Web
(use-package impatient-mode)
(use-package web-mode
  :hook (web-mode . impatient-mode))

;; Rust
(use-package rust-ts-mode
  :ensure nil
  :mode "\\.rs\\'")

(use-package cargo-mode)
(use-package cargo-transient)

;; Godot
(use-package gdscript-mode)

;; C/C++
(use-package cc-mode
  :ensure nil
  :config
  (setq c-basic-offset 4))

(use-package c-ts-mode
  :ensure nil
  :custom (c-ts-mode-indent-offset 4))

(use-package modern-cpp-font-lock
  :hook ((c++-mode . modern-c++-font-lock-mode)
         (c++-ts-mode . modern-c++-font-lock-mode)))

(use-package clang-format)

(use-package cmake-ts-mode
  :ensure nil
  :mode (("CMakeLists\\.txt\\'" . cmake-ts-mode)
         ("\\.cmake\\'"         . cmake-ts-mode)))

(defun lopl/cpp-configure ()
  "Configure the CMake project and export a compilation database."
  (interactive)
  (let ((default-directory (or (projectile-project-root) default-directory)))
    (compile "cmake -B build -S . -DCMAKE_EXPORT_COMPILE_COMMANDS=ON -DCMAKE_BUILD_TYPE=Debug")))

(defun lopl/cpp-build ()
  "Build the CMake project."
  (interactive)
  (let ((default-directory (or (projectile-project-root) default-directory)))
    (compile "cmake --build build --parallel")))

(defun lopl/c++-bind-keys (map)
  (define-key map (kbd "C-c C-f") #'clang-format-buffer)
  (define-key map (kbd "C-c C-h") #'ff-find-other-file)
  (define-key map (kbd "<f6>") #'lopl/cpp-configure)
  (define-key map (kbd "<f7>") #'lopl/cpp-build))

(with-eval-after-load 'cc-mode
  (lopl/c++-bind-keys c-mode-base-map))

(with-eval-after-load 'c-ts-mode
  (lopl/c++-bind-keys c-ts-base-mode-map))

(with-eval-after-load 'lsp-clangd
  (setq lsp-clients-clangd-args
        '("-j=4"
          "--background-index"
          "--clang-tidy"
          "--completion-style=detailed"
          "--header-insertion=iwyu"
          "--header-insertion-decorators=0"
          "--all-scopes-completion"
          "--pch-storage=memory")))

(use-package treesit-auto
  :config
  (setq treesit-auto-langs (delq 'latex treesit-auto-langs))
  (global-treesit-auto-mode))


(use-package python
  :ensure nil
  :mode ("\\.py\\'" . python-ts-mode)
  :config
  (setq python-indent-offset 4))

(use-package lsp-pyright
  :custom
  (lsp-pyright-auto-import-completions t)
  (lsp-pyright-typechecking-mode "strict") 
  :hook (python-base-mode . (lambda ()
                              (require 'lsp-pyright)
                              (lsp-deferred))))

(use-package pyvenv
  :config
  (pyvenv-mode t)
  (add-hook 'pyvenv-post-activate-hooks
            (lambda ()
              (setq python-shell-interpreter (concat pyvenv-virtual-env "bin/python")
                    org-babel-python-command (concat pyvenv-virtual-env "bin/python"))))
  (add-hook 'pyvenv-post-deactivate-hooks
            (lambda ()
              (setq python-shell-interpreter "python3"
                    org-babel-python-command "python3"))))

(use-package python-pytest
  :after python
  :config
  (dolist (map (list python-mode-map python-ts-mode-map))
    (keymap-set map "C-c t t" #'python-pytest)
    (keymap-set map "C-c t f" #'python-pytest-file)
    (keymap-set map "C-c t F" #'python-pytest-function)))

;; AMPL 
(use-package ampl-mode
  :config
  (add-to-list 'auto-mode-alist '("\\.mod$" . ampl-mode))
  (add-to-list 'auto-mode-alist '("\\.dat$" . ampl-mode))
  (add-to-list 'auto-mode-alist '("\\.run$" . ampl-mode))
  (add-to-list 'interpreter-mode-alist '("ampl" . ampl-mode)))

;; QuakeC
(use-package quakec-mode
  :hook (quakec-mode . (lambda ()
                         (setq-local indent-tabs-mode t
                                     tab-width 4)
                         (quakec-setup-flymake-fteqcc-backend)
                         (flymake-mode 1))))

;; Org
(use-package org
  :ensure nil
  :hook (org-mode . (lambda ()
                      (visual-line-mode 1)
                      (setq-local visual-fill-column-width 80)
                      (visual-fill-column-mode 1)
                      (variable-pitch-mode 1)
                      (display-line-numbers-mode -1)))
  :bind (("C-c a" . org-agenda)
         ("C-c c" . org-capture)
         ("C-c t" . org-todo)
         ("C-c d" . org-deadline)
         ("C-c s" . org-schedule))
  :config
  (setq org-ellipsis " ▾"
        org-hide-emphasis-markers t
        org-pretty-entities t
        org-startup-with-inline-images t
        org-image-actual-width '(600))
  (setq org-agenda-files '("~/Documents/todo.org" "~/Documents/agenda.org"))
  (setq org-capture-templates
        '(("t" "Todo" entry (file+headline "~/Documents/todo.org" "Inbox")
           "* TODO %?\n  %i\n  %a")
          ("a" "Agenda" entry (file+olp+datetree "~/Documents/agenda.org")
           "* %?\n  %i\n  %a")))
  (require 'org-faces)
  (require 'org-indent)
  (require 'ox-haunt)
  (set-face-attribute 'org-document-title nil :family lopl/font-serif :weight 'bold :height 1.8)
  (dolist (face '((org-level-1 . 1.5)
                  (org-level-2 . 1.3)
                  (org-level-3 . 1.15)
                  (org-level-4 . 1.05)
                  (org-level-5 . 1.0)
                  (org-level-6 . 1.0)
                  (org-level-7 . 1.0)
                  (org-level-8 . 1.0)))
    (set-face-attribute (car face) nil :family lopl/font-serif :weight 'bold
                        :height (cdr face)))
  (dolist (face '(org-block org-block-begin-line org-block-end-line org-code
                            org-verbatim org-table org-formula org-meta-line
                            org-special-keyword org-property-value org-drawer
                            org-checkbox org-date org-latex-and-related))
    (set-face-attribute face nil :family lopl/font-mono)))

(use-package org-modern
  :after org
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-star 'replace)
  (org-modern-replace-stars "◉○●○●○●"))

;; presentations
(use-package hide-mode-line)

(defvar-local lopl/present-remaps nil)

(defun lopl/present-start ()
  (setq lopl/present-remaps
        (list (face-remap-add-relative 'default :height 1.75)
              (face-remap-add-relative 'header-line :height 4.0
                                       :background (face-background 'default)
                                       :box nil)
              (face-remap-add-relative 'org-block-begin-line :height 0.7)
              (face-remap-add-relative 'org-block-end-line :height 0.7)))
  (setq header-line-format " ")
  (setq-local cursor-type nil
              global-hl-line-mode nil)
  (global-hl-line-unhighlight)
  (hide-mode-line-mode 1)
  (org-display-inline-images)
  (visual-fill-column-adjust))

(defun lopl/present-end ()
  (mapc #'face-remap-remove-relative lopl/present-remaps)
  (setq lopl/present-remaps nil
        header-line-format nil)
  (kill-local-variable 'cursor-type)
  (kill-local-variable 'global-hl-line-mode)
  (hide-mode-line-mode -1)
  (visual-fill-column-adjust))

(defun lopl/present-prepare-slide (_buffer _heading)
  (org-overview)
  (org-fold-show-entry)
  (org-fold-show-children))

(use-package org-present
  :after org
  :bind (:map org-mode-map
              ("<f8>" . org-present)
              :map org-present-mode-keymap
              ("<f8>" . org-present-quit))
  :hook ((org-present-mode . lopl/present-start)
         (org-present-mode-quit . lopl/present-end))
  :config
  (add-hook 'org-present-after-navigate-functions #'lopl/present-prepare-slide))

(with-eval-after-load 'ox-latex
  (setq org-latex-compiler "lualatex"
        org-latex-pdf-process
        '("latexmk -lualatex -interaction=nonstopmode -output-directory=%o %f")))

(with-eval-after-load 'ox-beamer
  (setf (alist-get "beamer" org-latex-classes nil nil #'equal)
        `(,(concat "\\documentclass[presentation,aspectratio=169]{beamer}
\\usetheme[progressbar=frametitle]{metropolis}
\\usepackage{fontspec}
\\setsansfont{" lopl/font-sans "}
\\setmainfont{" lopl/font-serif "}
\\setmonofont{" lopl/font-mono "}
\\definecolor{paper}{HTML}{FFFCF0}
\\definecolor{ink}{HTML}{100F0F}
\\definecolor{accent}{HTML}{205EA6}
\\definecolor{alert}{HTML}{AF3029}
\\AtBeginDocument{
\\setbeamercolor{normal text}{fg=ink,bg=paper}
\\setbeamercolor{frametitle}{fg=paper,bg=ink}
\\setbeamercolor{alerted text}{fg=alert}
\\setbeamercolor{progress bar}{fg=accent,bg=paper}
\\setbeamercolor{progress bar in head/foot}{fg=accent,bg=ink}
\\setbeamercolor{title separator}{fg=accent}
\\setbeamerfont{title}{family=\\rmfamily,series=\\bfseries}
\\setbeamerfont{frametitle}{family=\\rmfamily,series=\\bfseries}}")
          ("\\section{%s}" . "\\section*{%s}")
          ("\\subsection{%s}" . "\\subsection*{%s}")
          ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))))

(use-package ox-reveal
  :after org
  :custom
  (org-reveal-root "https://cdn.jsdelivr.net/npm/reveal.js@5.1.0")
  (org-reveal-theme "simple")
  (org-reveal-head-preamble
   (concat "<style>:root{--r-background-color:#FFFCF0;--r-main-color:#100F0F;"
           "--r-heading-color:#100F0F;--r-link-color:#205EA6;"
           "--r-main-font:'" lopl/font-sans "',sans-serif;"
           "--r-heading-font:'" lopl/font-serif "',serif;"
           "--r-code-font:'" lopl/font-mono "',monospace;}</style>")))

;; gpg/epa
(require 'epa-file)
(epa-file-enable)

(setq epa-pinentry-mode 'loopback)

(require 'ob-awk)
(require 'ob-calc)
(require 'ob-scheme)

(setq org-src-fontify-natively t)
(add-to-list 'org-src-lang-modes '("python" . python-ts))
(add-to-list 'org-src-lang-modes '("rust"   . rust-ts))
(add-to-list 'org-src-lang-modes '("nix"    . nix-ts))
(add-to-list 'org-src-lang-modes '("c"      . c-ts))
(add-to-list 'org-src-lang-modes '("cpp"    . c++-ts))

(use-package aggressive-indent
  :hook (emacs-lisp-mode . aggressive-indent-mode))

(use-package org
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (python     . t)
     (scheme     . t)
     (shell      . t)   
     (sql        . t)   
     (sqlite     . t)   
     (R          . t)   
     (C          . t)
     (nix        . t)
     (awk        . t)
     (calc       . t)
     (plantuml   . t)
     (jupyter    . t))))

(use-package org-journal
  :bind ("C-c j" . org-journal-new-entry)
  :custom
  (org-journal-dir "~/Documents/Journal/")
  (org-journal-file-format "%Y-%m-%d.org.gpg")
  (org-journal-date-prefix "#+TITLE: ")
  (org-journal-date-format "%A, %d %B %Y")
  (org-journal-encrypt-on-close t)
  (epa-file-encrypt-to '("lopl@lopl.dev")) 
  :config
  (unless (file-exists-p org-journal-dir)
    (make-directory org-journal-dir t))) 

(use-package org-roam
  :demand t
  :init
  (setq org-roam-v2-ack t)
  :custom
  (org-roam-directory "~/Documents/Notes/")
  (org-roam-db-location "~/Documents/org-roam.db")
  :bind (("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n l" . org-roam-buffer-toggle)
         ("C-c n c" . org-roam-capture)
         ("C-c n g" . org-roam-graph)
         ("C-c n a" . org-roam-alias-add)
         ("C-c n d" . org-roam-dailies-goto-today))
  :config
  (org-roam-db-autosync-mode))

(use-package nix-ts-mode
  :mode "\\.nix\\'")

;; Terminal
(use-package eterm-256color
  :hook ((term-mode . eterm-256color-mode)
         (term-mode . (lambda () (display-line-numbers-mode -1)))))

(use-package shell
  :ensure nil
  :hook (shell-mode . (lambda () (display-line-numbers-mode -1))))

(use-package eshell
  :ensure nil
  :hook (eshell-mode . (lambda () (display-line-numbers-mode -1))))

;; Vterm & toggle
(use-package vterm
  :hook (vterm-mode . (lambda () (display-line-numbers-mode -1))))

(use-package vterm-toggle
  :custom
  (vterm-toggle-fullscreen-p nil)
  (vterm-toggle-scope 'project)
  (vterm-toggle-project-root t)
  (vterm-toggle-hide-method 'delete-window)
  (vterm-toggle-reset-window-configration-after-exit 'kill-window-only)
  :config
  (global-set-key (kbd "C-`") #'vterm-toggle)
  (define-key vterm-mode-map (kbd "C-`") #'vterm-toggle)
  (add-to-list 'display-buffer-alist
               '((derived-mode . vterm-mode)
                 (display-buffer-reuse-window display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 0)
                 (window-height . 0.28)
                 (preserve-size . (nil . t))
                 (reusable-frames . visible))))
(use-package eshell-vterm)

(use-package quickrun
  :bind ("C-c r" . quickrun))

;; Guile
(use-package geiser-guile
  :defer t)

;; Typst
(use-package typst-ts-mode
  :hook (typst-ts-mode . lsp-deferred))

(use-package typst-preview
  :after typst-ts-mode
  :bind (:map typst-ts-mode-map
              ("C-c C-p" . typst-preview-start)))

(use-package websocket)

;; MATLAB
(use-package matlab-mode
  :ensure t
  :config
  (setq matlab-shell-command "matlab")
  (setq matlab-shell-command-switches (list "-nodesktop"))
  (setq matlab-show-mlint-warnings t)
  (add-hook 'matlab-mode-hook (lambda ()
                                (mlint-minor-mode 1))))

;; Jupyter
(use-package jupyter
  :ensure nil
  :demand t
  :config
  (setq jupyter-eval-use-overlays t))

(setq org-babel-python-command "python3")

(defun my-org-confirm-babel-evaluate (lang body)
  (not (member lang '("python" "jupyter" "jupyter-python"
                      "jupyter-julia" "jupyter-R"))))
(setq org-confirm-babel-evaluate #'my-org-confirm-babel-evaluate)

(use-package editorconfig
  :config (editorconfig-mode 1))

(put 'dired-find-alternate-file 'disabled nil)
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
