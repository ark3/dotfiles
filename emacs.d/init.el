;;; init.el -*- lexical-binding: t -*-

;;; Preamble

(message "Loading Emacs, pre-init...done (%ss)" (emacs-init-time "%.4f"))
(message "Loading %s..." user-init-file)


;;; Package management

;; Set up straight.el

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Use straight.el for use-package expressions
(straight-use-package 'use-package)
(setq straight-use-package-by-default t     ; Always use straight to install
      use-package-always-demand t           ; Don't defer loading by default
      straight-vc-git-default-clone-depth 1) ; Shallow clone

;; Prevent Emacs-provided packages from being loaded
(straight-register-package 'flymake)
(straight-register-package 'org)
(straight-register-package 'org-contrib)
(straight-register-package 'modus-themes)
;;(straight-register-package 'tramp)


;;; General stuff

(use-package emacs
  :bind (("s-<up>" . beginning-of-buffer)
         ("s-<down>" . end-of-buffer)
         ("M-<down>" . scroll-up-command)
         ("M-<up>" . scroll-down-command)
         ("C-<next>" . View-scroll-line-forward)
         ("C-<prior>" . View-scroll-line-backward)
         ("M-SPC" . cycle-spacing)
         ("M-o" . other-window)
         ("M-`" . bury-buffer)
         ("C-x j" . duplicate-dwim)
         ("C-x m" . execute-extended-command)
         ("C-x x r" . rename-visited-file)
         ("C-x C-b" . ibuffer)
         ("C-z" . undo)
         ("C-S-z" . undo-redo)
         ("C-x C-z" . undo-only))
  :init
  (setq inhibit-startup-screen t
        initial-scratch-message nil
        initial-major-mode 'text-mode
        sentence-end-double-space nil
        tab-always-indent 'complete
        ring-bell-function 'ignore)

  (setq-default require-final-newline t
                indent-tabs-mode nil)

  (setq user-full-name "Abhay Saxena"
        user-mail-address "ark3@email.com")

  ;; Allow 'y' instead of 'yes'.
  (setopt use-short-answers t)

  ;; Associate uv Python runner with python-mode
  (add-to-list 'interpreter-mode-alist '("uv" . python-mode))

  ;; default to utf-8 for all the things FIXME this breaks coterm :frown:
  ;; (set-charset-priority 'unicode)
  ;; (setq locale-coding-system 'utf-8
  ;;       coding-system-for-read 'utf-8
  ;;       coding-system-for-write 'utf-8)
  ;; (set-terminal-coding-system 'utf-8)
  ;; (set-keyboard-coding-system 'utf-8)
  ;; (set-selection-coding-system 'utf-8)
  ;; (prefer-coding-system 'utf-8)
  ;; (setq default-process-coding-system '(utf-8-unix . utf-8-unix))

  ;; write over selected text on input... like all modern editors do
  (delete-selection-mode t)

  ;; Don't quit w/o warning
  (setq confirm-kill-emacs 'y-or-n-p)

  (defun keyboard-escape-quit--around (orig-fun &rest args)
    "Don't mess up window layout on keyboard escape quit."
    (let ((buffer-quit-function (lambda () ())))
      (apply orig-fun args)))
  (advice-add 'keyboard-escape-quit :around #'keyboard-escape-quit--around)

  ;; Don't persist a custom file, this bites me more than it helps
  (setq custom-file (make-temp-file "")) ; use a temp file as a placeholder
  (setq custom-safe-themes t)            ; mark all themes as safe, since we can't persist now
  (setq enable-local-variables t)        ; was :all (fix =defvar= warnings)

  ;; stop emacs from littering the file system with backup files
  (setq make-backup-files nil
        auto-save-default nil
        create-lockfiles nil)

  ;; autosave files in-place regularly
  (auto-save-visited-mode t)
  (add-function :after after-focus-change-function (lambda () (save-some-buffers t)))

  (add-to-list 'save-some-buffers-action-alist
               (list "d"
                     (lambda (buffer) (diff-buffer-with-file (buffer-file-name buffer)))
                     "show diff between the buffer and its file"))

  ;; follow symlinks
  (setq vc-follow-symlinks t
        find-file-visit-truename t)

  ;; Buffer/window stuff
  (winner-mode t)   ;; enable winner mode globally for undo/redo window layout changes

  (customize-set-variable 'mouse-wheel-scroll-amount
                          '(1 ((shift) . hscroll) ((meta) . nil))
                          "Turn off mouse-wheel-text-scale")

  (show-paren-mode t)
  (setq show-paren-delay 0
        show-paren-style 'mixed         ; show paren if visible, expr otherwise
        show-paren-when-point-inside-paren t
        show-paren-when-point-in-periphery t)

  (global-auto-revert-mode 1)
  (setq global-auto-revert-non-file-buffers t)
  (add-to-list 'global-auto-revert-ignore-modes 'Buffer-menu-mode)
  (put 'narrow-to-region 'disabled nil)

  ;; less noise when compiling elisp
  (setq byte-compile-warnings '(not free-vars unresolved noruntime lexical make-local)
        native-comp-async-report-warnings-errors nil
        load-prefer-newer t)

  ;; Avoid "ls does not support --dired" message on MacOS
  (when (string= system-type "darwin")
    (require 'ls-lisp)
    (setq ls-lisp-use-insert-directory-program nil))

  (setq dired-dwim-target t
        dired-kill-when-opening-new-dired-buffer t
        delete-by-moving-to-trash t)
  (setq windmove-wrap-around t)
  (setq use-dialog-box nil)
  (setq window-min-width 40)

  ;; Performance: Turn off bidirectional text
  (setq bidi-inhibit-bpa t)
  (setq-default bidi-paragraph-direction 'left-to-right)

  ;; Performance: I/O-related tuning
  (setq read-process-output-max (* 1024 1024)) ; 1mb

  ;; Scrolling
  (setq scroll-conservatively 20
        scroll-margin 2
        scroll-preserve-screen-position nil  ; didn't like t, 1 maybe okay
        scroll-error-top-bottom t            ; move point when can't scroll
        comint-scroll-show-maximum-output nil)
  (setq compilation-scroll-output 'first-error)

  ;; Interactive search
  (setq isearch-lazy-count t
        isearch-lazy-highlight t)

  ;; Mode line
  (setq mode-line-compact 'long)
  (display-time-mode -1)
  (column-number-mode t))

(defun my/maximize-vertically ()
  (interactive)
  (set-frame-height nil (- (display-pixel-height) 96) nil t))


;; Packages

(use-package diminish)

(use-package mood-line
  :config
  (mood-line-mode))

(use-package lin
  :config
  (customize-set-variable 'lin-face 'lin-cyan)
  (global-hl-line-mode 1)
  (lin-global-mode 1))

;; Load a fully specified base theme first, then layer Alabaster on top for
;; its look without falling back to default Emacs faces where it is incomplete.
(use-package modus-themes
  :config
  (setq modus-themes-hl-line '(accented)
        modus-themes-completions '((t . (accented intense)))
        modus-themes-mixed-fonts t
        modus-themes-variable-pitch-ui t)
  (load-theme 'modus-vivendi :no-confirm))

(use-package alabaster-themes
  :after modus-themes
  :config
  (setopt alabaster-themes-dark-palette-overrides '((bg-hl-line bg-blue-subtle)))
  (load-theme 'alabaster-themes-dark :no-confirm)
  (custom-set-faces
   '(diff-hl-insert ((t :background "#060")))
   '(diff-hl-delete ((t :background "#600")))
   '(diff-hl-change ((t :background "#660")))))

(use-package tab-bar
  :config
  (defun my/tab-bar-tab-name-project ()
    "Name the tab after the project of the selected window's buffer.
Fall back to the buffer name outside of any project."
    (let ((buffer (window-buffer (or (minibuffer-selected-window)
                                     (and (window-minibuffer-p)
                                          (get-mru-window))))))
      (or (with-current-buffer buffer
            (when-let* ((project (project-current)))
              (project-name project)))
          (buffer-name buffer))))
  (setq tab-bar-tab-name-function #'my/tab-bar-tab-name-project)
  (set-face-attribute 'tab-bar-tab nil :box '(:line-width (8 . 6) :style flat-button)))

(use-package avy
  :bind
  (("C-c SPC" . avy-goto-char-timer)
   ("C-'" . avy-goto-char-timer))
  :config
  ;; https://karthinks.com/software/avy-can-do-anything/#avy-plus-embark-any-action-anywhere
  (defun avy-action-embark (pt)
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (embark-act))
      (select-window
       (cdr (ring-ref avy-ring 0))))
    t)
  (setf (alist-get ?. avy-dispatch-alist) 'avy-action-embark))

(use-package iedit)  ; Binds C-;

(use-package which-key
  :config
  (which-key-mode))

;; Use l/r to go back/forward in dired
;; https://github.com/karthink/dired-hist
(use-package dired-hist
  :straight (dired-hist
             :type git :host github :repo "karthink/dired-hist")
  :bind (:map dired-mode-map
              ("l" . dired-hist-go-back)
              ("r" . dired-hist-go-forward))
  :config
  (dired-hist-mode 1))

(use-package marginalia
  :config
  (marginalia-mode))

(use-package embark
  :after which-key
  :bind
  (("C-." . embark-act)
   ("s-." . embark-dwim)
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command))

(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package consult
  :bind (
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ("<help> a" . consult-apropos)            ;; orig. apropos-comman
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ("M-s f" . consult-find)
         ("M-s F" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s m" . consult-multi-occur)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi))           ;; needed by consult-line to detect isearch
  :init
  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)
  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (setq consult-preview-key "M-."
        consult-narrow-key "<"))

(use-package consult-dir
  :after (consult vertico)
  :bind (("C-x C-d" . consult-dir)
         :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package wgrep
  :config
  (setq wgrep-auto-save-buffer t))

(use-package key-chord
  :custom
  (key-chord-two-keys-delay 0.15)
  :config
  (key-chord-mode t))

(use-package devil
  :disabled
  :straight (devil
             :type git :host github :repo "fbrosda/devil" :branch "dev")
  :config
  (global-devil-mode))

(define-prefix-command 'my/leader-map)
(global-set-key (kbd "C-c") 'my/leader-map)
(global-set-key (kbd "M-m") 'my/leader-map)
(key-chord-define-global "dk" 'my/leader-map)

(define-key my/leader-map (kbd "x") 'execute-extended-command)

(define-prefix-command 'my/app-map)
(define-prefix-command 'my/shell-map)
(define-key my/leader-map (kbd "a") (cons "app" my/app-map))
(define-key my/app-map (kbd "a") 'async-shell-command)
(define-key my/app-map (kbd "s") my/shell-map)

(define-prefix-command 'my/buffer-map)
(define-key my/leader-map (kbd "b") (cons "buffer" my/buffer-map))
(define-key my/buffer-map (kbd "`") 'bury-buffer)
(define-key my/buffer-map (kbd "b") 'consult-buffer)
(define-key my/buffer-map (kbd "B") 'ibuffer)
(define-key my/buffer-map (kbd "d") 'kill-current-buffer)
(define-key my/buffer-map (kbd "k") 'kill-current-buffer)
(define-key my/buffer-map (kbd "v") 'revert-buffer)
(define-key my/buffer-map (kbd "x") 'kill-buffer-and-window)
(define-key my/buffer-map (kbd "s") 'save-buffer)
(define-key my/buffer-map (kbd "S") 'save-some-buffers)

(define-prefix-command 'my/code-map)
(define-prefix-command 'my/lsp-map)
(define-key my/leader-map (kbd "c") (cons "code" my/code-map))
(define-key my/code-map (kbd "f") 'apheleia-format-buffer)
(define-key my/code-map (kbd "n") 'flymake-goto-next-error)
(define-key my/code-map (kbd "p") 'flymake-goto-prev-error)
(define-key my/code-map (kbd "b") 'flymake-show-buffer-diagnostics)
(define-key my/code-map (kbd "B") 'flymake-show-project-diagnostics)
(define-key my/code-map (kbd "x") 'kill-compilation)
(define-key my/code-map (kbd "l") (cons "lsp" my/lsp-map))
(define-key my/lsp-map (kbd "a") 'lsp-execute-code-action)
(define-key my/lsp-map (kbd "h") 'lsp-describe-thing-at-point)
(define-key my/lsp-map (kbd "o") 'lsp-organize-imports)
(define-key my/lsp-map (kbd "r") 'lsp-rename)
(define-key my/lsp-map (kbd "w") 'lsp-workspace-restart)
(define-key my/lsp-map (kbd "=") 'lsp-format-buffer)
(define-key my/lsp-map (kbd "f") 'lsp-format-buffer)

(define-prefix-command 'my/file-map)
(define-key my/leader-map (kbd "f") (cons "file" my/file-map))
(define-key my/file-map (kbd "d") 'dired-jump)
(define-key my/file-map (kbd "D") 'dired)
(define-key my/file-map (kbd "f") 'find-file)
(define-key my/file-map (kbd "r") 'consult-recent-file)
(define-key my/file-map (kbd "R") 'rename-visited-file)
(define-key my/file-map (kbd "s") 'save-buffer)
(define-key my/file-map (kbd "v") 'find-alternate-file)
(define-key my/file-map (kbd "w") 'write-file)

(define-prefix-command 'my/go-map)
(define-key my/leader-map (kbd "g") (cons "go" my/go-map))
(define-key my/go-map (kbd "e") 'consult-compile-error)
(define-key my/go-map (kbd "f") 'consult-flymake)
(define-key my/go-map (kbd "g") 'consult-goto-line)
(define-key my/go-map (kbd "o") 'consult-outline)
(define-key my/go-map (kbd "m") 'consult-mark)
(define-key my/go-map (kbd "k") 'consult-global-mark)
(define-key my/go-map (kbd "i") 'consult-imenu)
(define-key my/go-map (kbd "I") 'consult-imenu-multi)

(define-key my/leader-map (kbd "h") (cons "help" help-map))

(define-prefix-command 'my/jump-map)
(define-key my/leader-map (kbd "j") (cons "jump" my/jump-map))
(define-key my/jump-map (kbd "j") 'avy-goto-char-timer)
(define-key my/jump-map (kbd "r") 'jump-to-register)
(define-key my/jump-map (kbd "s") 'scratch-buffer)
(define-key my/jump-map (kbd "t") 'scratch-buffer)


(define-key my/leader-map (kbd "p") (cons "project" project-prefix-map))

(define-prefix-command 'my/quit-map)
(define-key my/leader-map (kbd "q") (cons "quit" my/quit-map))
(define-key my/quit-map (kbd "d") 'restart-emacs-debug-init)
(define-key my/quit-map (kbd "r") 'restart-emacs)
(define-key my/quit-map (kbd "R") 'restart-emacs-without-desktop)
(define-key my/quit-map (kbd "f") 'delete-frame)
(define-key my/quit-map (kbd "q") 'save-buffers-kill-terminal)
(define-key my/quit-map (kbd "Q") 'save-buffers-kill-emacs)

(define-prefix-command 'my/search-map)
(define-key my/leader-map (kbd "s") (cons "search" my/search-map))
(define-key my/search-map (kbd "f") 'consult-find)
(define-key my/search-map (kbd "F") 'consult-locate)
(define-key my/search-map (kbd "g") 'consult-grep)
(define-key my/search-map (kbd "G") 'consult-git-grep)
(define-key my/search-map (kbd "r") 'consult-ripgrep)
(define-key my/search-map (kbd "h") 'consult-history)
(define-key my/search-map (kbd "l") 'consult-line)
(define-key my/search-map (kbd "L") 'consult-line-multi)
(define-key my/search-map (kbd "k") 'consult-keep-lines)
(define-key my/search-map (kbd "u") 'consult-focus-lines)
(define-key my/search-map (kbd "e") 'consult-isearch-history)
(define-key my/search-map (kbd "s") 'save-buffer)

(define-prefix-command 'my/toggle-map)
(define-key my/leader-map (kbd "t") (cons "toggle" my/toggle-map))
(define-key my/toggle-map (kbd "r") 'read-only-mode)
(define-key my/toggle-map (kbd "t") 'toggle-truncate-lines)
(define-key my/toggle-map (kbd "v") 'visual-line-mode)
(define-key my/toggle-map (kbd "V") 'visual-fill-column-mode)
(define-key my/toggle-map (kbd "w") 'whitespace-mode)

(define-prefix-command 'my/window-map)
(define-key my/leader-map (kbd "w") (cons "window" my/window-map))
(define-key my/window-map (kbd "=") 'window-swap-states)
(define-key my/window-map (kbd "0") 'delete-window)
(define-key my/window-map (kbd "1") 'delete-other-windows)
(define-key my/window-map (kbd "2") 'split-window-below)
(define-key my/window-map (kbd "3") 'split-window-right)
(define-key my/window-map (kbd "4") ctl-x-4-map)
(define-key my/window-map (kbd "5") ctl-x-5-map)
(define-key my/window-map (kbd "o") 'other-window-prefix)
(define-key my/window-map (kbd "t") 'toggle-window-split)
(define-key my/window-map (kbd "u") 'winner-undo)
(define-key my/window-map (kbd "U") 'winner-redo)
(define-key my/window-map (kbd "v") 'my/maximize-vertically)
(define-key my/window-map (kbd "w") 'ace-window)

(use-package flymake
  :bind (:map flymake-mode-map
              ("C-c f n" . flymake-goto-next-error)
              ("C-c f p" . flymake-goto-prev-error)
              ("C-c f b" . flymake-show-buffer-diagnostics)
              ("C-c f B" . flymake-show-project-diagnostics))
  :config
  (setq flymake-show-diagnostics-at-end-of-line nil))

(use-package vertico
  :bind (:map vertico-map
              ("DEL" . vertico-directory-delete-char))
  :config
  (vertico-mode)
  (setq vertico-resize 'grow-only))

(use-package cape
  :config
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-file))

(use-package corfu
  :config
  ;; (setq corfu-auto t
  ;;       corfu-quit-no-match t)
  ;; Use RET only in shell modes
  (keymap-set corfu-map "RET" `( menu-item "" nil :filter
                                 ,(lambda (&optional _)
                                    (and (derived-mode-p 'eshell-mode 'comint-mode)
                                         #'corfu-send))))
  (global-corfu-mode)
  (corfu-popupinfo-mode)
  (corfu-echo-mode))

(use-package orderless
  :init
  (setq orderless-matching-styles
        '(orderless-literal orderless-regexp orderless-prefixes))
  (setq completion-styles (append completion-styles '(orderless))
        ;;completion-category-overrides '((file (styles basic partial-completion)))
        completion-category-defaults nil))

;; A few more useful configurations...
(use-package emacs
  :init
  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Emacs 28: Hide commands in M-x which do not work in the current mode.
  ;; Vertico commands are hidden in normal buffers.
  (setq read-extended-command-predicate
        #'command-completion-default-include-p)

  ;; Add prompt indicator to `completing-read-multiple'. Propertize the
  ;; separator to make it stand out.
  (defun crm-indicator (args)
    (cons (format "[Multi: %s] %s"
                  (propertize
                   (replace-regexp-in-string
                    "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                    crm-separator)
                   'face 'error)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t)
  (minibuffer-depth-indicate-mode t))

(use-package edit-server
  :init
  (add-hook 'after-init-hook 'server-start t)
  (add-hook 'after-init-hook 'edit-server-start t)
  :config (setq edit-server-new-frame nil))

(use-package exec-path-from-shell
  :if (memq window-system '(mac ns))
  :init
  (setq exec-path-from-shell-variables '("PATH" "JAVA_HOME")
        exec-path-from-shell-arguments '("-l")
        ;; exec-path-from-shell-debug t
        exec-path-from-shell-warn-duration-millis 100)
  :config
  (setq ns-function-modifier 'control
        mac-function-modifier 'control
        mac-option-modifier 'meta
        mac-command-modifier 'super)
  (keymap-global-set "<home>" #'move-beginning-of-line)
  (keymap-global-set "<end>" #'move-end-of-line)
  (exec-path-from-shell-initialize))

(use-package tramp
  :straight nil
  :config
  ;;; include the remote PATH in tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  (setq tramp-histfile-override nil     ; Don't create .tramp_history
        tramp-default-method "scpx"
        tramp-copy-size-limit nil
        vc-handled-backends '(Git))
  ;;; Assume ControlPersist is set in ~/.ssh/config
  (customize-set-variable 'tramp-use-ssh-controlmaster-options nil))

(use-package helpful
  :bind (;; Remap standard commands.
         ([remap display-local-help] . helpful-at-point)
         ([remap describe-function]  . helpful-callable)
         ([remap describe-variable]  . helpful-variable)
         ([remap describe-symbol]    . helpful-symbol)
         ([remap describe-key]       . helpful-key)
         ([remap describe-command]   . helpful-command)
         :map help-map
         ("F" . #'helpful-function)
         ("M-f" . #'helpful-macro)
         ("C" . #'helpful-command))
  :config
  (setopt help-window-select t
          help-window-keep-selected t)
  ;; FIXME: Use display-buffer-alist to do this somehow?
  (setq helpful-switch-buffer-function #'my/helpful-switch-to-buffer)
  (defun my/helpful-switch-to-buffer (buffer-or-name)
    (if (eq major-mode 'helpful-mode)
        (switch-to-buffer buffer-or-name)
      (pop-to-buffer buffer-or-name))))


;;; Text stuff

(add-hook 'text-mode-hook
          (lambda ()
            (setq-local show-trailing-whitespace t)))

(use-package qrencode
  :bind (:map my/app-map ("q" . qrencode-region)))

(use-package flyspell
  :custom
  (ispell-program-name "aspell"))

(use-package visual-fill-column
  :hook ((visual-fill-column-mode . visual-line-mode)
         (visual-line-mode . visual-wrap-prefix-mode))
  :custom
  (visual-fill-column-center-text t)
  (visual-fill-column-enable-sensible-window-split t)
  (visual-fill-column-width 100))

(use-package org-appear :after org)

(use-package org
  :hook ((org-mode . visual-fill-column-mode)
         (org-mode . org-appear-mode))
  :bind (:map my/app-map ("x" . org-capture))
  :custom
  (org-export-backends '(md ascii html beamer odt latex org))
  (org-hide-emphasis-markers t)
  (org-startup-folded 'content)
  (org-startup-indented t)
  (org-support-shift-select 'always)
  (org-export-with-toc nil)
  (org-export-with-section-numbers nil)
  (org-export-initial-scope 'subtree)
  :config
  (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch)
  (setq org-capture-templates
        '(("t" "Task" entry (file+headline "" "Tasks") ; built-in template
           "* TODO %?\n  %u\n  %a")
          ("e" "Email" entry (file+headline "" "Emails")
           "* %?\n")
          ("n" "Note" entry (file+headline "" "Notes")
           "* %?\n\nEntered on %U\n  %i\n  %a"))
        org-default-notes-file (expand-file-name "~/notes.org")
        org-cycle-emulate-tab nil)
  )

(use-package markdown-mode
  :commands (markdown-mode gfm-mode)
  :hook (markdown-mode . visual-fill-column-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.mkdn\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init (setq markdown-command "pandoc")
  :config (setq markdown-fontify-code-blocks-natively t
                initial-major-mode 'markdown-mode))

(use-package unfill
  :bind (("M-q" . unfill-toggle)))

;;; Programming stuff

(use-package expand-region
  :bind (("C-," . er/expand-region)     ; overridden by puni in prog modes
         ("C-=" . er/expand-region)))

(use-package puni
  :hook ((prog-mode sgml-mode nxml-mode tex-mode eval-expression-minibuffer-setup) . puni-mode)
  :config
  (add-hook 'prog-mode-hook 'electric-pair-mode)
  :bind (:map puni-mode-map
              ("C-," . puni-expand-region))) ; Overrides er/expand-region

(defun prog-stuff ()
  (display-line-numbers-mode t)
  (display-fill-column-indicator-mode t)
  (setq-local fill-column (if (derived-mode-p '(java-mode c++-mode)) 100 80))
  (setq-local show-trailing-whitespace t))

;; Emacs 31+ ships built-in tree-sitter modes.  Remap the traditional modes
;; to their `*-ts-mode' variants wherever a grammar is available, installing
;; grammars on demand.  On older Emacs this block is skipped and the
;; third-party elisp-tree-sitter packages below are used instead.
(use-package emacs
  :if (boundp 'treesit-enabled-modes)
  :hook ((yaml-ts-mode . prog-stuff)
         (yaml-ts-mode . apheleia-mode))
  :config
  (setopt treesit-enabled-modes t
          treesit-auto-install-grammar 'always))

;; Switch to compilation buffer's window on compile/project-compile
(add-hook 'compilation-start-hook
          (lambda (proc)
            (pop-to-buffer (process-buffer proc))))

(add-hook 'prog-mode-hook 'prog-stuff)

(use-package aggressive-indent
  :hook ((emacs-lisp-mode . aggressive-indent-mode)))

(defun my/term-set-header-message (message)
  (setq-local my/term-header-message (base64-decode-string (or message ""))))

(defun my/term-setup ()
  (my/term-set-header-message (base64-encode-string ""))
  (setq-local global-hl-line-mode nil)
  (setq header-line-format
        '(" "
          (:eval (ansi-color-apply my/term-header-message))
          (:eval (string-trim (abbreviate-file-name default-directory) "" "/")))))

(defvar-local my/ghostel-term-header-state nil)

(defun my/ghostel-set-header-state (kctx venv branch dirty exit-code)
  (setq-local my/ghostel-term-header-state
              (list :kctx (string-trim-right (or kctx ""))
                    :venv (string-trim-right (or venv ""))
                    :branch (or branch "")
                    :dirty (string= dirty "1")
                    :exit (string-to-number (or exit-code "0")))))

;; Ghostel sends plain fields and Emacs renders faces here; reusing the old
;; ANSI-colored header-message path dropped colors in the header line.
(defun my/ghostel-render-header ()
  (let* ((state my/ghostel-term-header-state)
         (kctx (plist-get state :kctx))
         (venv (plist-get state :venv))
         (branch (plist-get state :branch))
         (dirty (plist-get state :dirty))
         (exit-code (plist-get state :exit)))
    (concat
     (propertize ">> " 'face 'bold)
     (unless (string-empty-p kctx)
       (concat (propertize kctx 'face 'font-lock-keyword-face) " "))
     (unless (string-empty-p venv)
       (concat (propertize venv 'face 'font-lock-string-face) " "))
     (unless (string-empty-p branch)
       (concat (propertize (format "(%s%s)" branch (if dirty "*" ""))
                           'face (if dirty 'warning 'success)) " "))
     (when (/= exit-code 0)
       (concat (propertize (format "(%d)" exit-code) 'face 'error) " ")))))

(defun my/ghostel-term-setup ()
  (setq-local my/ghostel-term-header-state
              '(:kctx "" :venv "" :branch "" :dirty nil :exit 0))
  (setq-local global-hl-line-mode nil)
  (setq header-line-format
        '(" "
          (:eval (my/ghostel-render-header))
          (:eval (string-trim (abbreviate-file-name default-directory) "" "/")))))

(use-package vterm
  :disabled
  :bind (
         :map project-prefix-map
         ("v" . project-vterm)
         :map my/app-map
         ("v" . vterm)
         :map vterm-copy-mode-map
         ("C-c C-c" . vterm-copy-mode)
         :map vterm-mode-map
         ("C-v" . vterm-yank)
         ("C-c C-v" . vterm-yank))
  :init
  (setq vterm-always-compile-module t)
  :config
  (defun project-vterm ()
    "Invoke `vterm' in the project's root.
Switch to the project specific term buffer if it already exists."
    (interactive)
    (let* ((default-directory (project-root (project-current t)))
           (project-vterm-name (project-prefixed-buffer-name "vterm")))
      (unless (buffer-live-p (get-buffer project-vterm-name))
        (vterm project-vterm-name)
        (vterm-send-string (concat "cd " default-directory))
        (vterm-send-return))
      (pop-to-buffer-same-window (get-buffer project-vterm-name))))
  (setq vterm-max-scrollback 99000
        vterm-copy-mode-remove-fake-newlines t
        vterm-tramp-shells '(("docker" "/bin/bash")
                             ("scpx" "/bin/bash")
                             ("sshx" "/bin/bash")))
  (add-to-list 'vterm-eval-cmds '("set" my/term-set-header-message))
  :hook (vterm-mode . my/term-setup))

(use-package eat                        ; https://codeberg.org/akib/emacs-eat
  :disabled
  ;; Make sure the terminfo and integration directories from the repository are
  ;; available in the build directory. Otherwise stuff won't work correctly.
  ;;  cd ~/.emacs.d/straight/repos/eat && cp -a terminfo integration ../../build/eat/
  :hook ((eat-mode . my/term-setup)
         (eshell-load . eat-eshell-mode))
  :bind (:map project-prefix-map
              ("e" . eat-project)
              ("E" . project-eshell))
  :config
  (setopt eat-term-scrollback-size nil))

(use-package coterm                     ; https://repo.or.cz/emacs-coterm.git
  :disabled
  :bind (:map shell-mode-map
              ("C-c C-j" . coterm-char-mode-cycle)
              ("C-c C-k" . coterm-char-mode-cycle))
  :config
  (coterm-mode))

;; Ghostel gets its own header-state path so it can render theme-aware faces
;; without depending on ANSI escape processing in the header line.
(use-package ghostel
  :bind (:map project-prefix-map
              ("g" . ghostel-project)
              ("G" . ghostel-project-list-buffers))
  :hook ((ghostel-mode . my/ghostel-term-setup)
         (eshell-load . ghostel-eshell-visual-command-mode)
         (after-init . ghostel-comint-global-mode)
         (after-init . ghostel-compile-global-mode))
  :config
  (add-to-list 'ghostel-eval-cmds '("set-header-state" my/ghostel-set-header-state))
  (setopt ghostel-module-auto-install 'download
          ghostel-max-scrollback (* 15 1024 1024)
          ghostel-enable-osc52 t
          ghostel-tramp-shells '(("docker" "/bin/bash")
                                 ("scpx" "/bin/bash")
                                 ("sshx" "/bin/bash"))))

;; async-shell-command: when the process is done
;; - switch to view-mode (for q to quit)
;; - set things up so revert re-runs the command
;; - bind g to revert-buffer
;; see
;; - https://emacs.stackexchange.com/a/41418 (sentinel for done, view mode)
;; - https://emacs.stackexchange.com/a/35638 (set up revert)

;; https://github.com/elizagamedev/shell-command-x.el
(use-package shell-command-x
  :custom
  (shell-command-x-buffer-name-format "*cmd:%n*" "not really shell-related")
  (shell-command-x-buffer-name-async-format "*cmd:%n*" "not really shell-related")
  :config
  (shell-command-x-mode 1))

;; `async-shell-command' starts its process, then runs
;; `async-shell-command-mode', and only then installs `shell-command-sentinel'
;; and `comint-output-filter' (simple.el).  Anything that yields to the event
;; loop during the mode setup lets a fast-exiting process be reaped by Emacs'
;; default sentinel/filter instead: the output still arrives, the buffer gets a
;; trailing "Process Shell finished", and `shell-command-sentinel' never runs --
;; so shell-command-x's exit hook never runs and the buffer stays writable, with
;; `q' self-inserting.  envrc does exactly that yield: with `envrc-async' nil,
;; `envrc--maybe-wait' blocks in a `sleep-for' loop whenever direnv has to
;; re-run, and `sleep-for' services other processes' sentinels.  Install the
;; sentinel and filter first, before anything can yield; Emacs installs the same
;; two values moments later, which is a no-op.
(when (boundp 'async-shell-command-mode)   ; Emacs 30+
  (defun my/async-shell-command-mode ()
    "Like `shell-command-mode', but wire up the process first.
Guards against the process exiting before `async-shell-command' has
installed its sentinel and filter."
    (when-let* ((proc (get-buffer-process (current-buffer))))
      (set-process-sentinel proc #'shell-command-sentinel)
      (set-process-filter proc #'comint-output-filter))
    (shell-command-mode))

  (setq async-shell-command-mode #'my/async-shell-command-mode))

(use-package shell
  :bind (:map shell-mode-map
              ("M-P" . comint-previous-matching-input-from-input)
              ("M-N" . comint-next-matching-input-from-input))
  :config
  (defun my/make-shell-in-dir (dir &optional buffer-base shell-file-name)
    (let* ((name (or buffer-base (file-name-nondirectory dir)))
           (function-name (intern (concat "shell-in-" name))))
      (fset function-name
            (lambda ()
              (:documentation
               (format "Create a shell in %s.\n\nRun the shell %s in the directory %s"
                       name shell-file-name dir))
              (interactive)
              (let* ((default-directory dir)
                     (buffer-name (format "*shell-%s*"
                                          name))
                     (buffer (get-buffer-create buffer-name)))
                (shell buffer shell-file-name))))
      function-name))
  (define-key my/shell-map (kbd "h") (my/make-shell-in-dir (getenv "HOME")))
  (define-key my/shell-map (kbd "s")
              (my/make-shell-in-dir "/scpx:strife:" "strife" "/bin/bash"))

  (defun my/cursor-at-shell-prompt-p ()
    "Return non-nil if the cursor is at or after the shell prompt."
    (>= (point) (marker-position (process-mark (get-buffer-process (current-buffer))))))
  (defun my/shell-up-key (n)
    "Move up in the history if at the shell prompt, otherwise move the cursor up."
    (interactive "p")
    (if (my/cursor-at-shell-prompt-p)
        (let ((last-command (if (memq last-command '(my/shell-up-key my/shell-down-key))
                                'comint-previous-matching-input-from-input
                              last-command)))
          (comint-previous-matching-input-from-input n))
      (previous-line n)))
  (defun my/shell-down-key (n)
    "Move down in the history if at the shell prompt, otherwise move the cursor down."
    (interactive "p")
    (if (my/cursor-at-shell-prompt-p)
        (let ((last-command (if (memq last-command '(my/shell-up-key my/shell-down-key))
                                'comint-previous-matching-input-from-input
                              last-command)))
          (comint-next-matching-input-from-input n))
      (next-line n)))
  (with-eval-after-load 'shell
    (define-key shell-mode-map (kbd "<up>") 'my/shell-up-key)
    (define-key shell-mode-map (kbd "<down>") 'my/shell-down-key))

  (setq comint-terminfo-terminal "ansi"
        comint-scroll-show-maximum-output nil ; to preserve C-l recentering
        comint-move-point-for-output nil
        comint-scroll-to-bottom-on-input t
        comint-prompt-read-only t
        comint-completion-addsuffix t
        comint-input-ignoredups t)
  (add-hook 'comint-output-filter-functions 'comint-osc-process-output)
  (add-hook 'shell-mode-hook
            (lambda ()
              (my/term-setup)
              (abbrev-mode 1)
              (setq-local scroll-margin 0
                          recenter-positions '(top bottom middle)))))

(use-package ansi-color
  :config
  (add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)
  (defun display-ansi-colors ()
    (interactive)
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region (point-min) (point-max)))))

(use-package agentpane
  :straight (agentpane :type git :host github :repo "ark3/agentpane"
                       :files ("emacs/agentpane.el"))
  :commands (agentpane-sessions agentpane-new-session agentpane-start-server
                                agentpane-restart-server))

(use-package magit
  :init (setq-default git-magit-status-fullscreen t)
  :bind (
         :map my/app-map
         ("g" . magit-file-dispatch)
         :map project-prefix-map
         ("m" . my/magit-project-status-expanded))
  :hook (git-commit-setup . (lambda ()
                              (setq-local fill-column 72)
                              (display-fill-column-indicator-mode 1)))
  :config
  (defun my/magit-project-status-expanded ()
    "Like `magit-project-status', but expand sections as if M-2 were pressed."
    (interactive)
    (magit-project-status)
    (magit-section-show-level-2-all))
  (magit-add-section-hook 'magit-status-sections-hook #'magit-insert-worktrees nil t)
  (setq magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1  ; fullscreen status
        magit-bury-buffer-function #'magit-restore-window-configuration  ; restore windows on quit
        magit-prefer-remote-upstream t
        magit-diff-refine-hunk t
        project-switch-commands '((project-find-file "Find file")
                                  (project-dired "Dired")
                                  (project-eshell "Eshell")
                                  (project-shell "Shell")
                                  ;; (project-vterm "Vterm")
                                  (ghostel-project "Ghostel")
                                  (my/magit-project-status-expanded "Magit"))))

(use-package diff-hl
  :hook (dired-mode . diff-hl-dired-mode)
  :config
  (global-diff-hl-mode)
  (unless (window-system) (diff-hl-margin-mode))
  (diff-hl-flydiff-mode)
  (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh))

(use-package yasnippet
  :diminish yas-minor-mode
  :hook (prog-mode . yas-minor-mode)
  :config
  (add-to-list 'hippie-expand-try-functions-list 'yas-hippie-try-expand)
  (unbind-key "<tab>" yas-minor-mode-map)
  (unbind-key "TAB" yas-minor-mode-map))

(use-package yasnippet-snippets
  :disabled
  :after yasnippet)

(use-package eglot
  :disabled
  :bind (:map eglot-mode-map
              ("C-c l a" . eglot-code-actions)
              ("C-c l r" . eglot-rename)
              ("C-c l =" . eglot-format-buffer)
              ("C-c l R" . eglot-reconnect)
              ("C-c l K" . eglot-shutdown-all))
  :hook ((python-mode . eglot-ensure) (python-ts-mode . eglot-ensure)
         (c++-mode . eglot-ensure)    (c++-ts-mode . eglot-ensure)
         (java-mode . eglot-ensure)   (java-ts-mode . eglot-ensure)
         (go-mode . eglot-ensure)     (go-ts-mode . eglot-ensure))
  :config
  (set-face-attribute 'eglot-highlight-symbol-face nil
                      :inherit 'match))

(use-package eglot-java
  :disabled
  :after eglot)

(use-package lsp-mode
  :init
  (setq lsp-keymap-prefix "C-c l"       ; prefix for lsp-command-map
        lsp-idle-delay 0.3              ; default 0.5
        lsp-completion-provider :none   ; don't fuss with company?
        lsp-keep-workspace-alive nil
        lsp-file-watch-threshold 20000
        lsp-warn-no-matched-clients nil ; quiet when a prog-mode has no LSP client
        ;; ...and don't offer to install one; use M-x lsp-install-server instead
        lsp-enable-suggest-server-download nil
        lsp-enable-dap-auto-configure nil)
  :hook ((prog-mode . my/lsp-for-project-file)
         (lsp-mode . lsp-enable-which-key-integration)
         (lsp-mode . lsp-lens-mode)
         (lsp-mode . lsp-ui-mode))
  :config
  (defun my/lsp-for-project-file ()
    "Start `lsp-deferred' if the current buffer belongs to a project."
    (when (project-current) (lsp-deferred)))

  (defun my/lsp-generate-prune-commands ()
    "Generate Elisp commands to remove non-existent LSP workspace folders.
This function will output a list of `lsp-workspace-folders-remove' calls
to the `*Messages*' buffer. You can then copy, edit, and execute these
commands to prune your LSP workspaces."
    (interactive)
    (unless (fboundp 'lsp-session)
      (error "lsp-mode not loaded or `lsp-session' not defined."))

    (let* ((current-session (lsp-session))
           (all-folders (lsp-session-folders current-session))
           (commands-to-remove-non-existent-folders '())
           (commands-for-existing-folders '()))

      (when (null all-folders)
        (message "No LSP workspace folders found in current session.")
        (ding)
        (cl-return-from zack/lsp-generate-prune-commands nil))

      (message "Generating prune commands for LSP workspaces...")

      ;; Iterate through all known folders
      (cl-loop for folder in all-folders
               do
               (if (file-exists-p folder)
                   ;; Folder exists, so we would *keep* it, but user wants to prune.
                   ;; We generate a removal command for *all* folders, so the user can filter.
                   (push (format "(lsp-workspace-folders-remove \"%s\")" (string-replace "\\" "\\\\" folder))
                         commands-for-existing-folders)
                 ;; Folder does not exist, definitely a candidate for removal
                 (push (format "(lsp-workspace-folders-remove \"%s\")" (string-replace "\\" "\\\\" folder))
                       commands-to-remove-non-existent-folders)))

      ;; Reverse the lists to maintain original order (or close to it)
      (setq commands-to-remove-non-existent-folders (nreverse commands-to-remove-non-existent-folders))
      (setq commands-for-existing-folders (nreverse commands-for-existing-folders))

      (with-current-buffer (get-buffer-create "*LSP Prune Commands*")
        (erase-buffer)
        (insert ";; Generated LSP Pruning Commands\n")
        (insert ";; Review these commands. Lines starting with ';;' are comments.\n")
        (insert ";; To remove a workspace, ensure its line is NOT commented out.\n")
        (insert ";; To keep a workspace, comment out its line.\n")
        (insert ";; Use `M-x eval-buffer' to apply these changes.\n\n")

        (insert ";; --- Commands for NON-EXISTENT folders (candidates for removal) ---\n")
        (insert ";; These are likely the ones you want to keep uncommented:\n")
        (if commands-to-remove-non-existent-folders
            (insert (string-join commands-to-remove-non-existent-folders "\n") "\n\n")
          (insert ";; No non-existent folders found.\n\n"))

        (insert ";; --- Commands for EXISTING folders (uncomment to remove) ---\n")
        (insert ";; These are probably the ones you want to comment OUT:\n")
        (if commands-for-existing-folders
            (progn
              ;; Pre-comment out existing folders, as the goal is to remove non-existent ones.
              (insert (string-join (mapcar (lambda (cmd) (concat ";; " cmd)) commands-for-existing-folders) "\n") "\n")
              (insert ";; You can uncomment specific lines if you wish to remove an existing workspace.\n"))
          (insert ";; No existing folders found.\n"))

        (goto-char (point-min))
        (display-buffer (current-buffer))
        (message "LSP prune commands generated in buffer *LSP Prune Commands*. Review and execute.")))))

(use-package lsp-ui
  :config
  (setq lsp-ui-doc-enable t
        lsp-ui-doc-position 'at-point
        lsp-ui-doc-delay 0.5
        lsp-ui-doc-show-with-cursor t
        lsp-ui-doc-show-with-mouse nil
        lsp-ui-sideline-diagnostic-max-lines 10))

(use-package lsp-java
  :config
  (defun my/lsp-java-delete-workspace-cache ()
    "Delete the workspace cache so JDTLS has a chance to start successfully."
    (interactive)
    (message "Deleting %s..." lsp-java-workspace-cache-dir)
    (delete-directory lsp-java-workspace-cache-dir t)
    (message "Deleted %s" lsp-java-workspace-cache-dir))
  (let* ((lombok (substitute-in-file-name "$HOME/.m2/repository/org/projectlombok/lombok/1.18.30/lombok-1.18.30.jar"))
         (extra-arg (concat "-javaagent:" lombok)))
    (add-to-list 'lsp-java-vmargs extra-arg))
  (setq lsp-java-maven-download-sources t
        lsp-java-format-settings-url "https://raw.githubusercontent.com/google/styleguide/gh-pages/eclipse-java-google-style.xml"
        ;; lsp-java-java-path "java-for-jdt.sh"
        lsp-java-compile-null-analysis-mode "automatic"
        lsp-java-content-provider-preferred "fernflower"))

(use-package lsp-jedi)

(use-package eldoc
  :diminish "doc"
  :config
  (setq eldoc-echo-area-use-multiline-p 0.5))

(use-package protobuf-mode)
(use-package go-mode
  ;; Emacs 31+ has built-in go-ts-mode; its extra commands (gofmt, godoc,
  ;; go-import-add, ...) are covered by lsp/gopls, so skip the package there.
  :if (not (boundp 'treesit-enabled-modes)))
(use-package graphql-mode)

(use-package scala-mode
  :interpreter ("scala" . scala-mode))
(use-package lsp-metals)

(use-package sbt-mode
  :config
  ;; WORKAROUND: https://github.com/ensime/emacs-sbt-mode/issues/31
  ;; allows using SPACE when in the minibuffer
  (substitute-key-definition
   'minibuffer-complete-word
   'self-insert-command
   minibuffer-local-completion-map)
  ;; sbt-supershell kills sbt-mode:  https://github.com/hvesalai/emacs-sbt-mode/issues/152
  (setq sbt:program-options '("-Dsbt.supershell=false")))

;; Third-party elisp-tree-sitter, for Emacs <31 (superseded by built-in
;; tree-sitter above on 31+).
(use-package tree-sitter-langs
  :if (not (boundp 'treesit-enabled-modes))
  :hook
  (tree-sitter-after-on . tree-sitter-hl-mode))

(use-package tree-sitter
  :if (not (boundp 'treesit-enabled-modes))
  :diminish
  :config
  (global-tree-sitter-mode)
  :after (tree-sitter-langs))

(use-package cmake-mode
  ;; Emacs 31+ has built-in cmake-ts-mode.
  :if (not (boundp 'treesit-enabled-modes)))

(use-package yaml-mode
  ;; Emacs 31+ uses built-in yaml-ts-mode (hooked above); this is the <31 path.
  :if (not (boundp 'treesit-enabled-modes))
  :hook ((yaml-mode . prog-stuff)
         (yaml-mode . apheleia-mode)))

(use-package dumb-jump
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  (setq dumb-jump-prefer-searcher 'rg))

(use-package ws-butler
  :diminish
  :hook ((prog-mode . ws-butler-mode)))

(use-package dockerfile-mode
  ;; Emacs 31+ uses built-in dockerfile-ts-mode, which indents from the syntax
  ;; tree rather than the 'face property, so the workaround below is moot there.
  :if (not (boundp 'treesit-enabled-modes))
  :config
  ;; Dockerfile mode uses the 'face text property of the text at the beginning
  ;; of the line to compute the correct indentation. Unfortunately lsp-mode and
  ;; tree-sitter-hl-mode both change the 'face property, thus breaking
  ;; indentation.
  (add-hook 'dockerfile-mode-hook (lambda() (tree-sitter-hl-mode -1))))

(use-package apheleia
  :config
  (setq apheleia-mode-lighter " fmt"
        apheleia-remote-algorithm 'remote)
  (push '(elisp-mode . lisp-indent) apheleia-mode-alist)
  ;; ; Don't turn on automatically because I spend so much time editing other
  ;; ; people's code, or AI-generated code, that format-on-save just creates
  ;; ; annoying unintentional diffs. Use `LEADER c f' to format buffer.
  ;; :hook
  ;; (prog-mode . apheleia-mode)
  )

;; Inert once `java-ts-mode' takes over: `google-set-c-style' configures
;; cc-mode via `c-add-style', which java-ts-mode ignores (it indents with
;; `java-ts-indent-offset').  Remove when the -ts transition is done.
(use-package google-c-style
  :hook
  (java-mode . google-set-c-style))

(use-package mu4e
  :disabled
  :config
  (setq
   mu4e-search-skip-duplicates  t
   mu4e-view-show-images t
   mu4e-view-show-addresses t
   mu4e-compose-format-flowed nil
   mu4e-date-format "%y-%m-%d"
   mu4e-headers-date-format "%Y-%m-%d"
   mu4e-change-filenames-when-moving t
   mu4e-attachments-dir "~/Downloads"

   mu4e-maildir       "~/Maildir"   ;; top-level Maildir
   ;; note that these folders below must start with /
   ;; the paths are relative to maildir root
   mu4e-refile-folder "/Archive"
   mu4e-sent-folder   "/Sent"
   mu4e-drafts-folder "/Drafts"
   mu4e-trash-folder  "/Trash")

  ;; this setting allows to re-sync and re-index mail
  ;; by pressing U
  (setq mu4e-get-mail-command  "mbsync -a")
  (fset 'my-move-to-trash "mTrash")
  (define-key mu4e-headers-mode-map (kbd "d") 'my-move-to-trash)
  (define-key mu4e-view-mode-map (kbd "d") 'my-move-to-trash)
  )

;; WSL-specific setup

(when (and (eq system-type 'gnu/linux)
           (getenv "WSLENV"))
  ;; WSL clipboard fix
  (setq select-active-regions nil
        select-enable-clipboard 't
        select-enable-primary nil
        interprogram-cut-function #'gui-select-text)

  ;; Open links in the default Windows browser
  (let ((cmd-exe "/mnt/c/Windows/System32/cmd.exe")
        (cmd-args '("/c" "start")))
    (when (file-exists-p cmd-exe)
      (setq browse-url-generic-program  cmd-exe
            browse-url-generic-args     cmd-args
            browse-url-browser-function 'browse-url-generic
            search-web-default-browser  'browse-url-generic))))

;; direnv support using https://github.com/purcell/envrc
;;
;; It's probably wise to do this late in your startup sequence: you normally
;; want envrc-mode to be initialized in each buffer before other minor modes
;; like flycheck-mode which might look for executables. Counter-intuitively,
;; this means that envrc-global-mode should be enabled after other global minor
;; modes, since each prepends itself to various hooks.
(use-package envrc
  :if (executable-find "direnv")
  :bind (:map envrc-mode-map
              ("C-c E" . envrc-command-map))
  :config
  (setq envrc-none-lighter
        '(" env[" (:propertize "-" face envrc-mode-line-none-face) "]")
        envrc-on-lighter
        '(" env[" (:propertize "+" face envrc-mode-line-on-face) "]")
        envrc-error-lighter
        '(" env[" (:propertize "!" face envrc-mode-line-error-face) "]"))
  (envrc-global-mode))

;; Load optional local configuration
(load "~/.local/emacs/config" t)  ; NOERROR if file does not exist

;;; Wrap-up

;; Save state between sessions
(setopt recentf-exclude `(".gz" ".xz" ".zip" "/elpa/" "/ssh:" "/sudo:"
                          ,(expand-file-name "straight/build/" user-emacs-directory)
                          ,(expand-file-name "eln-cache/" user-emacs-directory)
                          ,(expand-file-name "etc/" user-emacs-directory)
                          ,(expand-file-name "var/" user-emacs-directory))
        recentf-max-saved-items 250
        history-length 10000
        history-delete-duplicates t
        savehist-additional-variables '(kill-ring log-edit-comment-ring command-history)
        savehist-save-minibuffer-history t)

(savehist-mode 1)                       ; minibuffer history and extra state above
(recentf-mode 1)                        ; recently-edited files
(save-place-mode 1)                     ; cursor location in visited files

(message "Loading init file...done (%ss)" (emacs-init-time "%.4f"))

;;; End of init.el
