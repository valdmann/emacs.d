;; -*- lexical-binding: t -*-

(defconst jv/spc-menu
  '(("k" "kill"
     ("f" "file (project)"  jv/kill-project-file)
     ("F" "file (absolute)" jv/kill-file)
     ("l" "line (project)"  jv/kill-project-line)
     ("L" "line (absolute)" jv/kill-line))
    ("l" "lsp"
     ("d" "definition"     xref-find-definitions)
     ("r" "references"     xref-find-references)
     ("h" "declaration"    eglot-find-declaration)
     ("i" "implementation" eglot-find-implementation)
     ("t" "typedef"        eglot-find-typeDefinition)
     ("f" "format"         eglot-format)
     ("m" "rename"         eglot-rename)
     ("a" "actions"        eglot-code-actions))
    ("n" "note"
     ("n" "new"       denote)
     ("r" "rename"    denote-rename-file)
     ("l" "link"      denote-link)
     ("b" "backlinks" denote-backlinks)
     ("d" "dired"     denote-dired)
     ("j" "recent"    jv/jump-to-recent)
     ("f" "find"      consult-denote-find)
     ("g" "grep"      consult-denote-grep))
    ("t" "terminal" jv/terminal)
    ("p" "pi"       jv/pi)))

(defun jv/install-spc-menu (map entries)
  (dolist (entry entries)
    (pcase-let ((`(,key ,label . ,rest) entry))
      (if (and (null (cdr rest)) (symbolp (car rest)))
          (keymap-set map key (cons label (car rest)))
        (let ((sub (make-sparse-keymap)))
          (keymap-set map key (cons label sub))
          (jv/install-spc-menu sub rest))))))

(define-prefix-command 'spc-map)
(jv/install-spc-menu spc-map jv/spc-menu)

(defun jv/native-recompile ()
  "Prune eln cache and native recompile everything on `package-user-dir'."
  (interactive)
  (native-compile-prune-cache)
  (native-compile-async package-user-dir 'recursively))

(defun jv/buffer-path ()
  (or (buffer-file-name)
      dired-directory
      (user-error "Buffer is not visiting a file")))

(defun jv/project-buffer-path ()
  (file-relative-name (jv/buffer-path)
                      (or (project-root (project-current))
                          (user-error "Not in a project"))))

(defun jv/kill (str)
  (kill-new str) (message "%s" str))

(defun jv/kill-location (file)
  (jv/kill (if-let* (((use-region-p))
                     (beg (line-number-at-pos (region-beginning)))
                     (end (line-number-at-pos (region-end)))
                     ((< beg end)))
               (format "%s:%d-%d" file beg end)
             (format "%s:%d" file (line-number-at-pos)))))

(defun jv/kill-file ()
  (interactive)
  (jv/kill (jv/buffer-path)))

(defun jv/kill-project-file ()
  (interactive)
  (jv/kill (jv/project-buffer-path)))

(defun jv/kill-line ()
  (interactive)
  (jv/kill-location (jv/buffer-path)))

(defun jv/kill-project-line ()
  (interactive)
  (jv/kill-location (jv/project-buffer-path)))

(defun jv/blamer-show-commit ()
  "Visit in Magit the revision that blamer annotates at point."
  (interactive)
  (require 'magit)
  (let* ((file (jv/buffer-path))
         (line (line-number-at-pos))
         (res (magit-with-toplevel
               (magit-git-string "blame" "-L" (format "%d,%d" line line)
                                 "--porcelain" "--" file)))
         (hash (and res (save-match-data
                          (and (string-match (rx line-start (= 40 hex)) res)
                               (match-string 0 res))))))
    (unless hash
      (user-error "No blame info for line %d" line))
    (when (string= hash (make-string 40 ?0))
      (user-error "Line %d is not committed yet" line))
    (magit-show-commit hash)))

(defun jv/terminal ()
  (interactive)
  (let ((ghostel-buffer-name
         (format "*ghostel: %s*"
                 (abbreviate-file-name default-directory))))
    (call-interactively #'ghostel)))

(defun jv/run-in-new-terminal (program &optional args)
  (let ((buf (generate-new-buffer (format "*%s*" program))))
    (pop-to-buffer buf)
    (ghostel-exec buf program args)))

(defun jv/pi ()
  (interactive)
  (jv/run-in-new-terminal "pi"))

(use-package atomic-chrome
  :commands (atomic-chrome-start-server)
  :config (atomic-chrome-start-server))

(use-package avy
  :general
  (:states '(normal motion)
   "gc" '("go to char" . evil-avy-goto-char-timer)
   "gw" '("go to word" . evil-avy-goto-word-1)
   "gl" '("go to line" . evil-avy-goto-line)))

(use-package blamer
  :hook (after-init . global-blamer-mode))

(use-package cape
  :commands (cape-dabbrev cape-elisp-symbol cape-dict cape-file cape-emoji)
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-elisp-symbol)
  (add-hook 'completion-at-point-functions #'cape-dict)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-emoji)
  )

(use-package chezmoi
  :demand t
  :bind ("C-x C-f" . jv/find-file)
  :config
  (defvar jv/chezmoi--source-dir-cache 'unknown
    "Cached chezmoi source directory, or nil if chezmoi cannot report it.")

  (defun jv/chezmoi--source-dir ()
    "Return the chezmoi source directory, querying chezmoi at most once."
    (when (eq jv/chezmoi--source-dir-cache 'unknown)
      (setq jv/chezmoi--source-dir-cache
            (car (ignore-errors (chezmoi--dispatch "source-path")))))
    jv/chezmoi--source-dir-cache)

  (defun jv/chezmoi--source-file-p (file)
    "Return non-nil when FILE is a file in the chezmoi source directory."
    (and file
         (when-let* ((dir (jv/chezmoi--source-dir)))
           (file-in-directory-p file dir))))

  (defvar jv/chezmoi--managed-cache nil
    "Cons of a timestamp and a hash table of managed target paths.")

  (defconst jv/chezmoi--managed-cache-ttl 60
    "Seconds for which the managed target paths are reused.")

  (defun jv/chezmoi--managed-targets ()
    "Return a hash table of the target paths currently managed by chezmoi."
    (let ((now (float-time)))
      (unless (and jv/chezmoi--managed-cache
                   (< (- now (car jv/chezmoi--managed-cache))
                      jv/chezmoi--managed-cache-ttl))
        (setq jv/chezmoi--managed-cache
              (cons now
                    (let ((table (make-hash-table :test #'equal)))
                      (dolist (file (ignore-errors (chezmoi-managed-files)))
                        (puthash (expand-file-name file) t table))
                      table))))
      (cdr jv/chezmoi--managed-cache)))

  (defun jv/find-file (file)
    "Visit FILE, opening the chezmoi source file when it is managed."
    (interactive (list (car (find-file-read-args "Find file: "
                            (confirm-nonexistent-file-or-buffer)))))
    (if (gethash (expand-file-name file) (jv/chezmoi--managed-targets))
        (chezmoi-find file)
      (find-file file)))

  (defun jv/chezmoi-enable-mode ()
    "Enable `chezmoi-mode' in buffers visiting chezmoi source files."
    (when (and (not chezmoi-mode)
               (jv/chezmoi--source-file-p (buffer-file-name)))
      (chezmoi-mode 1)))

  (defun jv/chezmoi--target-drifted-p (target)
    "Return non-nil when TARGET changed after chezmoi wrote it.
Only the first column of =chezmoi status= counts, because that column
reports changes made to the target outside of chezmoi."
    (let ((output (chezmoi--locally
                   (chezmoi--command-result-output
                    (chezmoi--run-command
                     (chezmoi--command-line
                      (concat "status " (shell-quote-argument target))))))))
      (seq-some (lambda (line) (string-match-p "\\`[ADM]" line))
                (split-string output "\r?\n" t))))

  (defun jv/chezmoi--write-source ()
    "Apply the saved source buffer, asking first about a drifted target."
    (when-let* ((target (chezmoi-target-file (buffer-file-name))))
      (if (and (jv/chezmoi--target-drifted-p target)
               (not (yes-or-no-p
                     (format "Target %s changed outside chezmoi; apply anyway? "
                             (abbreviate-file-name target)))))
          (message "Left %s untouched; merge it with `chezmoi-ediff'"
                   (abbreviate-file-name target))
        ;; `chezmoi apply' prompts about the drift itself, which fails
        ;; without a TTY, hence the forced write.
        (chezmoi-write (buffer-file-name) t))))

  (defun jv/chezmoi--set-save-behaviour ()
    "Apply source buffers on save through `jv/chezmoi--write-source'."
    (remove-hook 'after-save-hook #'chezmoi-write t)
    (if chezmoi-mode
        (add-hook 'after-save-hook #'jv/chezmoi--write-source nil t)
      (remove-hook 'after-save-hook #'jv/chezmoi--write-source t)))

  (add-hook 'find-file-hook #'jv/chezmoi-enable-mode)
  (add-hook 'chezmoi-mode-hook #'jv/chezmoi--set-save-behaviour))

(use-package clipetty
  :hook (after-init . global-clipetty-mode))

(use-package cmake-ts-mode
  :ensure nil
  :defer t
  :custom
  (cmake-ts-indent-offset 4))

(use-package consult
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-fd)                    ;; Alternative: consult-find
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history)                 ;; orig. previous-matching-history-element
         )

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  :custom
  (completion-in-region-function 'consult-completion-in-region)

  :init
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  (advice-add #'register-preview :override #'consult-register-window)
  ;; (setq xref-show-xrefs-function #'consult-xref
  ;;       xref-show-definitions-function #'consult-xref)
  :config
  (setq consult-narrow-key "<")
  )

(use-package corfu
  :custom
  (completion-preview-sort-function #'corfu-sort-length-alpha)
  :init
  (global-corfu-mode))

(use-package c-ts-mode
  :ensure nil
  :mode ("\\.cppm\\'" . c++-ts-mode)
  :custom
  (c-ts-indent-offset 4))

(use-package dash
  :config (global-dash-fontify-mode 1))

(use-package denote
  :hook (dired-mode . denote-dired-mode)
  :custom
  (denote-directory (expand-file-name "~/Documents/Notes/"))
  (denote-file-type 'markdown-yaml)
  :config
  (denote-rename-buffer-mode 1)

  (defun jv/browse-denote-url (_url &rest _)
    "Open the Denote note linked at point."
    (denote-link-open-at-point))

  (add-to-list 'browse-url-handlers '("\\`denote:" . jv/browse-denote-url))

  (defun jv/jump-to-recent ()
    "Jump to one of the recently modified Denote notes."
    (interactive)
    (find-file
     (consult--read
      (denote-sort-get-directory-files "" 'last-modified)
      :prompt "Recent note: "
      :sort nil
      :require-match t
      :category 'file
      :state (consult--file-preview)
      :history 'file-name-history))))

(use-package consult-denote
  :init
  (with-eval-after-load 'denote
    (consult-denote-mode 1))
  :custom
  (consult-denote-grep-command #'consult-ripgrep)
  (consult-denote-find-command #'consult-fd)
  :config
  (consult-denote-mode 1))

(use-package diff-hl
  :hook (after-init . global-diff-hl-mode)
  :config
  (setq diff-hl-draw-borders nil)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh t))

(use-package diff-mode
  :defer t
  :config
  (set-face-attribute 'diff-refine-changed nil :extend t)
  (set-face-attribute 'diff-refine-removed nil :extend t)
  (set-face-attribute 'diff-refine-added   nil :extend t))

(use-package dimmer
  :hook (after-init . dimmer-mode))

(use-package dirvish
  :defer t
  :general
  ("C-x d" #'dirvish)
  ("M-s D" #'dirvish-fd)
  (:states 'normal
   :keymaps 'dirvish-mode-map
   :packages '(dired dirvish)
   "q" #'dirvish-quit)
  :custom
  (dirvish-attributes
   '(subtree-state nerd-icons collapse git-msg vc-state file-time file-size))
  :config
  (require 'dirvish-fd)
  (dirvish-override-dired-mode))

(use-package display-line-numbers
  :hook (prog-mode . display-line-numbers-mode)
  :custom
  (display-line-numbers-width-start 't))

(use-package doom-modeline
  :custom
  (doom-modeline-buffer-file-name-style 'truncate-except-project)
  (doom-modeline-column-zero-based nil)
  (doom-modeline-percent-position '(-3 "%o"))
  (doom-modeline-enable-word-count t)
  (doom-modeline-continuous-word-count-modes '(markdown-ts-mode org-mode))
  (doom-modeline-buffer-encoding nil)
  (doom-modeline-total-line-number t)
  (doom-modeline-vcs-max-length 32)
  :hook (after-init . doom-modeline-mode)
  :config
  (add-to-list 'nerd-icons-mode-icon-alist
               '(ghostel-mode nerd-icons-faicon "nf-fa-terminal" :face nerd-icons-lblue)))

(use-package dtrt-indent
  :hook (after-init . dtrt-indent-global-mode))

(use-package dumb-jump
  :defer t
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  :custom
  (dumb-jump-prefer-searcher 'rg)
  (xref-show-definitions-function #'consult-xref))

(use-package easy-kill
  :bind
  ([remap kill-ring-save] . easy-kill)
  ([remap mark-sexp] . easy-mark))

(use-package ediff
  :defer t
  :custom
  (ediff-keep-variants nil)
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-window-setup-function 'ediff-setup-windows-plain))

(use-package editorconfig
  :ensure nil
  :hook (after-init . editorconfig-mode))

(use-package eglot
  :commands (eglot-find-declaration eglot-find-implementation
             eglot-find-typeDefinition eglot-format eglot-rename
             eglot-code-actions)
  :hook ((python-base-mode . eglot-ensure)
         (typst-ts-mode . eglot-ensure))
  :config
  ;; (add-hook 'after-save-hook 'eglot-format)
  (add-to-list 'eglot-server-programs
               '(python-base-mode . ("uvx" "--with" "ruff" "--with" "ty" "--from" "rassumfrassum" "rass" "python")))
  (add-to-list 'eglot-server-programs
               '(ruby-base-mode . ("solargraph" "stdio")))
  (add-to-list 'eglot-server-programs
               '(typst-ts-mode . ("tinymist" "lsp"))))

(use-package emacs
  :bind
  (("C-<down-mouse-3>" . ignore)
   ("C-<mouse-3>" . evil-jump-backward)
   ("C-s" . save-buffer)
   ("C-<return>" . completion-at-point))
  :custom
  ;; Disable Ispell completion function.
  (text-mode-ispell-word-completion nil)
  ;; Filtering M-x commands.
  (read-extended-command-predicate #'command-completion-default-include-p)
  ;; Nil means single space.
  (sentence-end-double-space nil)
  ;; No backups on save.
  (make-backup-files nil)
  ;; No auto save.
  (auto-save-default nil)
  ;; No locks (symlinks starting with ".#").
  (create-lockfiles nil)
  ;; Permit minibuffer commands while in minibuffer.
  (enable-recursive-minibuffers t)
  ;; Longer lines (default: 70).
  (fill-column 80)
  ;; Use spaces for indentation
  (indent-tabs-mode nil)
  ;; Refuse cursor in minibuffer prompt.
  (minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))
  ;; Use English month and day-of-week names in org-mode.
  (system-time-locale "C")
  ;; Semantic highlighting in Emacs Lisp.
  (elisp-fontify-semantically t)
  ;; Trust config files for macro expansion and Flymake byte-compilation.
  (trusted-content '("~/.config/emacs/"))
  ;; Update terminal cursor shape and color (e.g. for Evil states).
  (xterm-update-cursor t)
  :hook
  ((minibuffer-setup-hook . cursor-intangible-mode)
   (emacs-lisp-mode-hook . cursor-sensor-mode)
   (emacs-lisp-mode-hook . (lambda () (setq-local lisp-indent-function
                                                  #'emacs-lisp-indent-function))))
  :init
  (global-completion-preview-mode 1)
  (global-xref-mouse-mode 1))

(use-package embark
  :bind
  (("C-." . embark-act)
   ("M-." . embark-dwim)
   ("C-h B" . embark-bindings))

  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :after (embark consult)
  :demand t ; only necessary if you have the hook below
  ;; if you want to have consult previews as you move around an
  ;; auto-updating embark collect buffer
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package evil
  :init
  (setq evil-want-keybinding nil)
  (setq evil-respect-visual-line-mode 't)
  :config
  (evil-define-key '(emacs normal visual) 'global (kbd "SPC") 'spc-map)
  (evil-define-key '(insert visual motion) 'global (kbd "C-SPC") 'spc-map)
  (evil-set-undo-system 'undo-redo)
  (evil-mode 1))

(use-package evil-args
  :bind (:map evil-inner-text-objects-map
         ("a" . evil-inner-arg)
         :map evil-outer-text-objects-map
         ("a" . evil-outer-arg)
         :map evil-normal-state-map
         ("L" . evil-forward-arg)
         ("H" . evil-backward-arg)
         :map evil-motion-state-map
         ("L" . evil-forward-arg)
         ("H" . evil-backward-arg)))

(use-package evil-collection
  :after evil
  :hook (after-init . evil-collection-init)
  :custom
  (evil-collection-setup-minibuffer t))

(use-package evil-ghostel
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode))

(use-package find-file
  :general (:states 'normal
            "C-w e" #'ff-find-other-file
            "C-w E" #'ff-find-other-file-other-window))

(use-package flymake
  :ensure nil
  :defer t
  :custom
  (flymake-show-diagnostics-at-end-of-line 'fancy))

(use-package ghostel
  :commands (ghostel-exec))

(use-package git-auto-commit-mode
  :defer t)

(use-package grep
  :ensure nil
  :defer t
  :custom
  (grep-use-headings t))

;; (use-package groovy-ts-mode
;;   :ensure nil)

(use-package indent-bars
  :hook (prog-mode . indent-bars-mode)
  :config
  (require 'indent-bars-ts))

(use-package jinja-ts-mode
  :ensure nil
  :mode "\\.jinja\\'")

(use-package jinx
  :defer t)

(use-package magit
  :defer t
  :commands (magit-add-section-hook)
  :bind
  (:map evil-normal-state-map
   ("g m m" . magit)
   ("g m b" . magit-blame)
   ("g m s" . jv/blamer-show-commit))
  :config
  (setopt magit-format-file-function #'magit-format-file-nerd-icons)
  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-modules
                          'magit-insert-stashes
                          'append))

(use-package marginalia
  :bind (:map minibuffer-local-map
         ("M-A" . marginalia-cycle))
  :init (marginalia-mode 1))

(use-package markdown-ts-appear
  :hook (markdown-ts-mode . markdown-ts-appear-mode)
  :custom
  (markdown-ts-appear-diagram-renderers
   '(("mermaid" . markdown-ts-appear-diagram-mmdc)))
  :config
  (set-face-attribute 'markdown-ts-appear-table nil :inherit 'fixed-pitch))

(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'" . markdown-ts-mode)
  :mode ("\\.markdown\\'" . markdown-ts-mode)
  :hook (markdown-ts-mode . variable-pitch-mode)
  :config
  (set-face-attribute 'markdown-ts-code-block-markup-hidden nil
                      :inherit 'markdown-ts-code-block)
  (require 'yaml-ts-mode)
  (treesit-ensure-installed 'yaml))

(use-package mixed-pitch
  :hook
  (text-mode . mixed-pitch-mode)
  :config
  ;; Keep rendered Markdown tables fixed-pitch; their layout is column-based.
  (add-to-list 'mixed-pitch-fixed-pitch-faces 'markdown-ts-appear-table))

(use-package orderless
  :init
  (setq completion-styles '(orderless)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

(use-package pdf-tools
  :defer t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook (pdf-view-mode . (lambda ()
                           (setq-local evil-emacs-state-cursor (list nil))))
  :config
  (pdf-loader-install))

(use-package poly-erb
  :defer t
  :mode ("\\.json.erb\\'" . poly-json+erb-mode)
  :config
  (define-hostmode poly-json-hostmode :mode 'json-ts-mode)
  (defvar poly-json-root-polymode
    (pm-polymode :name "json-root" :hostmode 'poly-json-hostmode)
    "JSON root configuration.")
  (define-polymode poly-json+erb-mode poly-json-root-polymode
    :innermodes '(poly-erb-innermode)))

(use-package project
  :ensure nil
  :custom
  (project-file-history-behavior 'relativize)
  (project-list-exclude '("/elpa/")))

(use-package project-x
  :after project
  :config
  (add-hook 'project-find-functions 'project-x-try-local 90))

(use-package protobuf-mode
  :mode "\\.proto\\'")

(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 1024)
  (recentf-autosave-interval 300)
  (recentf-show-messages nil)
  :hook (after-init . recentf-mode)
  :config
  (add-to-list 'recentf-exclude "^/\\(?:su\\|sudo\\)?:"))

(use-package review-captions
  :ensure nil
  :bind (("C-c c" . review-captions)))

(use-package savehist
  :hook (after-init . savehist-mode))

(use-package server
  :config (unless (server-running-p) (server-mode)))

(use-package shortdoc
  :ensure nil
  :hook (help-fns-describe-function-functions . shortdoc-help-fns-examples-function))

(use-package tramp
  :ensure nil
  :defer t
  :custom
  (tramp-use-connection-share nil))

(use-package treesit
  :ensure nil
  :custom
  (treesit-auto-install-grammar 'always)
  (treesit-enabled-modes t))

(use-package typst-ts-mode
  :defer t)

(use-package vertico
  :init (vertico-mode 1))

(use-package visual-fill-column
  :custom
  (visual-fill-column-center-text t)
  :init
  (defun soft-wrap-mode ()
    (interactive)
    (visual-line-mode 'toggle)
    (visual-fill-column-mode 'toggle)
    (visual-wrap-prefix-mode 'toggle))
  :hook (text-mode . soft-wrap-mode))

(use-package welcome
  :ensure nil
  :defer t
  :init
  (setq initial-buffer-choice #'welcome-buffer))

(use-package which-key
  :ensure nil
  :custom
  (which-key-add-column-padding 1)
  (which-key-dont-use-unicode 't)
  (which-key-idle-delay 0.5)
  (which-key-prefix-prefix "")
  (which-key-separator " ")
  (which-key-sort-order 'which-key-key-order-alpha)
  (which-key-sort-uppercase-first nil)
  :hook (after-init . which-key-mode))

(use-package ws-butler
  :hook (prog-mode . ws-butler-mode))

(add-hook 'after-init-hook
          (lambda ()
            (message "Loading Emacs...done (%.3fs)"
                     (float-time (time-subtract (current-time)
                                                before-init-time))))
          t)
