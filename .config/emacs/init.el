;; -*- lexical-binding: t; -*-

;; ░██████████ ░███     ░███    ░███      ░██████    ░██████
;; ░██         ░████   ░████   ░██░██    ░██   ░██  ░██   ░██
;; ░██         ░██░██ ░██░██  ░██  ░██  ░██        ░██
;; ░█████████  ░██ ░████ ░██ ░█████████ ░██         ░████████
;; ░██         ░██  ░██  ░██ ░██    ░██ ░██                ░██
;; ░██         ░██       ░██ ░██    ░██  ░██   ░██  ░██   ░██
;; ░██████████ ░██       ░██ ░██    ░██   ░██████    ░██████
;;
;; github.com/ch1ebak

;;; Code:
(setq gc-cons-threshold #x40000000)
(setq read-process-output-max (* 1024 1024 4))

;;; Use Package:
(require 'use-package-ensure)

(setq use-package-always-ensure t
			package-enable-at-startup nil
			package-archives '(("melpa" . "https://melpa.org/packages/")
												 ("org" . "https://orgmode.org/elpa/")
												 ("elpa" . "https://elpa.gnu.org/packages/")
												 ("nongnu" . "https://elpa.nongnu.org/nongnu/")))

(setq package-quickstart t)

;;; Settings:
(use-package emacs
  :ensure nil

  :custom
  (global-visual-line-mode 1)
  (delete-selection-mode 1)
  (electric-indent-mode -1)
  (electric-pair-mode 1)
  (global-auto-revert-mode t)
  (set-fringe-mode 5)
  (blink-cursor-mode 0)
  (display-line-numbers-type 'relative)
  (global-display-line-numbers-mode 1)
  (tab-width 2)
  (inhibit-startup-message t)
  (initial-scratch-message "")
  (vc-follow-symlinks t)
  (use-short-answers t)
  (use-dialog-box nil)
  (conf-unix-mode t)
  (bidi-display-reordering 'left-to-right)
  (bidi-paragraph-direction 'left-to-right)
  (bidi-inhibit-bpa t)
  (cursor-in-non-selected-windows nil)
  (highlight-nonselected-windows nil)
  
  :config
  (set-face-attribute 'default nil :font "JetBrainsMono NF" :height 105)
  (set-face-attribute 'fixed-pitch nil :family "JetBrainsMono NF" :height 105)
  (set-face-attribute 'variable-pitch nil :family "JetBrainsMono NF" :height 105)
  
  (setq backup-directory-alist `(("." . ,(expand-file-name "tmp/backups/" user-emacs-directory)))
  			auto-save-list-file-prefix (expand-file-name "tmp/auto-saves/sessions/" user-emacs-directory)
  			auto-save-file-name-transforms `((".*" ,(expand-file-name "tmp/auto-saves/" user-emacs-directory) t))
  			backup-directory-alist '((".*" . "~/.local/share/Trash/files"))
  			user-emacs-directory "~/.config/emacs"
  			bookmark-default-file "~/.config/emacs/files/bookmarks"
  			auth-sources '("~/Dokumenty/tajne/.authinfo.gpg")
  			custom-file (locate-user-emacs-file "files/custom-vars.el"))
  
  :init
  (indent-tabs-mode -1)
  (menu-bar-mode -1)
  (scroll-bar-mode -1)
  (tool-bar-mode -1))

;;; Keymaps:
(keymap-global-set "C-c p" #'(lambda () (interactive) (find-file "~/.config/emacs/init.el")))
(keymap-global-set "C-c n" #'(lambda () (interactive) (counsel-find-file "~/Dokumenty/notatki")))
(keymap-global-set "C-c RET" 'counsel-bookmark)
(keymap-global-set "C-c ." 'find-file)
(keymap-global-set "C-c >" 'dired-jump)
(keymap-global-set "C-c ," 'counsel-ibuffer)
(keymap-global-set "C-c ?" 'counsel-rg)

(use-package which-key
	:ensure nil
	:init
	(which-key-mode 1)
	:diminish
	:config
	(setq which-key-side-window-location 'bottom
		which-key-sort-order #'which-key-key-order-alpha
		which-key-allow-imprecise-window-fit nil
		which-key-sort-uppercase-first nil
		which-key-add-column-padding 1
		which-key-max-display-columns nil
		which-key-min-display-lines 6
		which-key-side-window-slot -10
		which-key-side-window-max-height 0.25
		which-key-idle-delay 0
		which-key-max-description-length 25
		which-key-allow-imprecise-window-fit nil
		which-key-separator " → " ))

;;; Completion:
(use-package ivy
	:diminish
	:bind (("C-c l" . swiper)
				 :map ivy-minibuffer-map
				 ("TAB" . ivy-alt-done))
	:custom
	(setq ivy-use-virtual-buffers t)
	(setq ivy-count-format "(%d/%d) ")
	(setq enable-recursive-minibuffers t)
	:config
	(ivy-mode 1))

(use-package counsel
	:bind (("C-M-j" . 'counsel-switch-buffer)
				 :map minibuffer-local-map
				 ("C-r" . 'counsel-minibuffer-history))
	:custom
	(counsel-linux-app-format-function #'counsel-linux-app-format-function-name-only)
	:config
	(counsel-mode 1)
	(setq ivy-initial-inputs-alist nil))

(use-package ivy-rich
	:after ivy
	:init
	(ivy-rich-mode 1)
	:custom
	(ivy-virtual-abbreviate 'full
	 ivy-rich-switch-buffer-align-virtual-buffer t
	 ivy-rich-path-style 'abbrev)
	:config
	(ivy-set-display-transformer 'ivy-switch-buffer
															 'ivy-rich-switch-buffer-transformer))

(use-package ivy-prescient
	:after counsel
	:custom
	(ivy-prescient-enable-filtering nil)
	:config
	(prescient-persist-mode 1)
	(ivy-prescient-mode 1))


(use-package ivy-posframe
	:config
	(setq ivy-posframe-display-functions-alist '((t . ivy-posframe-display)))
	(ivy-posframe-mode 1))

(use-package company
  :custom
  (company-begin-commands '(self-insert-command))
  (company-minimum-prefix-length 2)
  (company-show-numbers t)
  (company-tooltip-align-annotations 't)
  (global-company-mode t))

(use-package nerd-icons-completion
	:config
	(nerd-icons-completion-mode))


;;; Theme:
(use-package doom-themes
	:config
	(setq doom-themes-enable-bold t
				doom-themes-enable-italic t)
	(doom-themes-org-config))

(load-theme 'doom-spacegrey :no-confirm)

;; Transparency (On NixOS, it only works with the "emacs-gtk" package.)
(add-to-list 'default-frame-alist '(alpha-background . 80))

;;; Packages:
(use-package beacon
	:init
	(beacon-mode 1))

(use-package dired
	:ensure nil
	:defer
	:hook
	(dired-mode . hl-line-mode)
	(dired-mode . auto-revert-mode)
	:config
	(setq dired-listing-switches
			"-AGFhlv --group-directories-first")
	:custom
	(dired-do-revert-buffer t)
	(dired-auto-revert-buffer t)
	(delete-by-moving-to-trash t)
	(dired-dwim-target t))

(defun dired-copy-path-at-point ()
		(interactive)
		(dired-copy-filename-as-kill 0))

(defun dired-copy-dirname-as-kill ()
	"Copy the current directory into the kill ring."
	(interactive)
	(kill-new default-directory))

(use-package dired-clipboard
  :load-path "~/.config/emacs/lisp/dired-clipboard"
  :hook (dired-mode . dired-clipboard-mode))

(use-package dired-open
	:config
	(setq dired-open-extensions '(("gif" . "feh")
																("jpg" . "feh")
																("png" . "feh")
																("mkv" . "mpv")
																("mp4" . "mpv")
																("flac" . "mpv")
																("mp3" . "mpv")
																("pdf" . "zen-browser"))))

(use-package image-dired)

(use-package eglot
	:ensure nil
	:custom
	(eglot-events-buffer-size 0)
	(eglot-autoshutdown t)
	(eglot-report-progress nil)
  (eglot-confirm-server-initiated-edits nil)
  :config
  (add-to-list 'eglot-server-programs '(bash-ts-mode . ("bash-language-server" "start")))
  (add-to-list 'eglot-server-programs '(json-ts-mode . ("jqls")))
  (add-to-list 'eglot-server-programs '(lua-mode . ("lua-language-server")))
	(add-to-list 'eglot-server-programs '(markdown-mode . ("harper-ls" "--stdio")))
	(add-to-list 'eglot-server-programs '(markdown-ts-mode . ("harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs '(nix-mode . ("nixd")))
	(add-to-list 'eglot-server-programs '(org-mode . ("harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs '(sh-mode . ("bash-language-server" "start")))
	:hook
	(bash-ts-mode . eglot-ensure)
	(json-ts-mode . eglot-ensure)
	(lua-mode . eglot-ensure)
	(nix-mode . eglot-ensure)
	(sh-mode . eglot-ensure))

(setq-default eglot-workspace-configuration
							'(:harper-ls (:userDictPath ""
														:fileDictPath ""
														:linters (:SpellCheck t
																			:SpelledNumbers :json-false
																			:AnA t
																			:SentenceCapitalization t
																			:UnclosedQuotes t
																			:WrongQuotes :json-false
																			:LongSentences t
																			:RepeatedWords t
																			:Spaces t
																			:Matcher t
																			:CorrectNumberSuffix t)
														:codeActions (:ForceStable :json-false)
														:markdown (:IgnoreLinkTitle :json-false)
														:diagnosticSeverity "hint"
														:isolateEnglish :json-false
														:dialect "American"
														:maxFileLength 120000)))

(use-package elfeed
	:config
	(setq elfeed-search-feed-face ":foreground #b3b8c3 :weight bold")
	(setq elfeed-db-directory "~/.config/emacs/files/elfeed/database"))

(defun elfeed-mark-all-as-read ()
	(interactive)
	(elfeed-untag elfeed-search-entries 'unread)
	(elfeed-search-update :force))

(use-package elfeed-goodies
	:init
	(elfeed-goodies/setup)
	:config
	(setq elfeed-goodies/entry-pane-size 0.5))

(use-package elfeed-org
	:config
	(setq rmh-elfeed-org-files (list "~/.config/emacs/files/elfeed/elfeed.org"))
	(elfeed-org))

(use-package eww
	:ensure nil
	:config
	(setq
	browse-url-browser-function 'eww-browse-url
	browse-url-secondary-browser-function 'browse-url-xdg-open
	shr-use-fonts nil
	shr-indentation 2
	shr-width 100
	eww-auto-rename-buffer 'title
	eww-download-directory "~/Pobrane"
	eww-bookmarks-directory "~/.config/emacs/files/"
	eww-search-prefix "https://frogfind.com/?q=")
	:hook
	(eww-after-render-hook . eww-readable))

(defun eww-new ()
	(interactive)
	(let ((url (read-from-minibuffer "Enter URL or keywords: ")))
		(switch-to-buffer (generate-new-buffer "eww"))
		(eww-mode)
		(eww url)))

(use-package flycheck
  :ensure t
  :hook ((after-init . global-flycheck-mode)
         (after-init . global-flycheck-annotate-mode))
  :config
  (global-flycheck-eglot-mode 1))

(use-package flyspell
	:ensure nil
	:config
	(setq ispell-program-name "hunspell"
				ispell-dictionary "en_US"
				ispell-personal-dictionary "~/.config/emacs/files/hunspell_personal"
				ispell-silently-savep t)
	:custom
	(ispell-set-spellchecker-params)
	(ispell-hunspell-add-multi-dic "pl_PL,en_US"))

(use-package ghostel
  :hook (after-init . ghostel-status-indicator-mode)
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl"))))
  :config
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(use-package hl-todo
	:hook ((org-mode . hl-todo-mode)
				 (markdown-mode . hl-todo-mode)
				 (markdown-ts-mode . hl-todo-mode)
				 (prog-mode . hl-todo-mode))
	:config
	(setq hl-todo-highlight-punctuation ":"
				hl-todo-keyword-faces
				'(("TODO" . (:foreground "#20242d" :background "#b04b57" :weight bold))
					("WAIT" . (:foreground "#20242d" :background "#e5c179" :weight bold))
					("FIXME" . (:foreground "#20242d" :background "#7d8fa4" :weight bold))
					("CANCELED" . (:foreground "#20242d" :background "#a47996" :weight bold))
					("DONE" . (:foreground "#20242d" :background "#87b379" :weight bold)))))

(use-package indent-guide
	:hook
	(prog-mode . indent-guide-mode)
	:config
	(setq indent-guide-char "│"))

(defun kill-other-buffers ()
	"Kill all other buffers."
	(interactive)
	(mapc 'kill-buffer (delq (current-buffer) (buffer-list))))

(use-package lua-mode
	:ensure nil
  :mode "\\.lua\\'")

(use-package magit)

(use-package markdown-mode
	:commands gfm-mode markdown-mode
	:mode
	("README\\.md\\'" . gfm-mode)
	("\\.md\\'" . markdown-mode)
	("\\.markdown\\'" . markdown-mode)
	:init
	(setq markdown-unordered-list-item-prefix "  -"
				markdown-hide-urls t
				markdown-hide-markup t
				markdown-list-indent-width 2
				markdown-display-remote-images t
				markdown-enable-highlighting-syntax t
				markdown-max-image-size '( 600 . 600)
				markdown-command (concat "pandoc" " --from=markdown --to=html")))

(use-package markdown-indent-mode
  :hook ((markdown-mode markdown-ts-mode) . markdown-indent-mode))

(setq-default mode-line-format
              '("  "
                "file: %f"
                "    "
                "status: "
                mode-line-modified
                "  "))

(defvar my-min-max-window nil)
(defun my-min-max-window()
	(interactive)
	(if (and (one-window-p) my-min-max-window)
			(window-state-put my-min-max-window)
		(setq my-min-max-window (window-state-get))
		(visual-fill-column-mode)
		(global-visual-line-mode)
		(delete-other-windows)))

(use-package nerd-icons)

(use-package nerd-icons-dired
	:hook
	(dired-mode . nerd-icons-dired-mode))

(use-package nix-mode
  :mode "\\.nix\\'"
  :config
  (setq nix-indent-function 'nix-indent-line))

(use-package org
	:ensure nil
	:config
	(setq org-ellipsis " ▾")
	(setq org-src-preserve-indentation t)
	(setq calendar-week-start-day 1)
	(setq org-log-done 'time)
	(setq org-log-into-drawer t)
	(setq org-hide-emphasis-markers t)
	(setq org-deadline-warning-days 5)
	(customize-set-variable 'org-blank-before-new-entry
													'((heading . nil)
													(plain-list-item . nil)))
	(setq org-agenda-start-with-log-mode t)
	(setq org-agenda-files
				'("~/Dokumenty/notatki/agenda/agenda-taski.org"
					"~/Dokumenty/notatki/agenda/agenda-powtarzalne.org"
			"~/Dokumenty/notatki/agenda/agenda-daty.org"))
	(setq org-agenda-span 10
			org-agenda-start-on-weekday nil
			org-agenda-start-day "-2d")
	(setq org-agenda-prefix-format
			(quote
			((agenda . "%-20c%?-12t% s")
					(timeline . "% s")
					(todo . "%-12c")
					(tags . "%-12c")
					(search . "%-12c"))))
	(setq org-agenda-deadline-leaders (quote (":" "D%2d: " "")))
	(setq org-agenda-scheduled-leaders (quote ("" "S%3d: ")))
	(setq org-agenda-current-time-string "← now")
	(setq org-agenda-time-grid '((daily today require-timed) (800 1000 1200 1400 1600 1800 2000)
															" ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄"))
	(add-hook 'org-mode-hook 'org-indent-mode)
	(setq org-capture-templates
			'(("t" "Todo" entry (file+headline "~/Dokumenty/notatki/agenda/agenda-taski.org" "ZADANIA")
					"* TODO %?\n  %i\n ")))
	(setq org-refile-targets
	'(("agenda-archiwum.org" :maxlevel . 1)))
	(advice-add 'org-refile :after 'org-save-all-org-buffers)
	(setq org-todo-keywords
	'((sequence "TODO(t)" "WAIT(w)" "FIXME(f)" "|" "CANCELED(c)" "DONE(d)"))))

(use-package org-habit
	:ensure nil
	:config
	(setq org-habit-graph-column 60))

(use-package org-bullets
	:config
	(add-hook 'org-mode-hook (lambda () (org-bullets-mode 1))))

(use-package org-tempo
	:ensure nil)

(use-package popper
	:init
	(setq popper-reference-buffers
				'("\\*Messages\\*"
					"Output\\*$"
					"\\*Async Shell Command\\*"
					ghostel-mode
					help-mode
					compilation-mode))
	(popper-mode +1)
	(popper-echo-mode +1))                ; For echo area hints

(use-package rainbow-delimiters
	:hook ((emacs-lisp-mode . rainbow-delimiters-mode)
				 (clojure-mode . rainbow-delimiters-mode)))

(use-package rainbow-mode
	:ensure t
	:hook prog-mode org-mode markdown-mode)

(use-package recentf
	:ensure nil
	:hook (after-init . recentf-mode)
	:config
	(setq recentf-max-menu-items 25
				recentf-max-saved-items 25
				recentf-save-file "~/.config/emacs/files/recentf"))

(use-package savehist
	:ensure nil
	:hook (after-init . savehist-mode)
	:config
	(setq savehist-file "~/.config/emacs/files/savehist")
	(setq history-length 100)
	(setq history-delete-duplicates t)
	(setq savehist-save-minibuffer-history t)
	(add-to-list 'savehist-additional-variables 'kill-ring))

(use-package solaire-mode
	:init
	(solaire-mode 1))

(use-package sh-script
  :ensure nil
  :mode (("\\.sh\\'" . sh-mode)
         ("\\.bashrc\\'" . sh-mode))
  :config
  (setq sh-basic-offset 2
        sh-indentation 2))

(use-package sudo-edit)

(use-package tab-bar
	:ensure nil
	:defer t
	:custom
	(tab-bar-new-tab-choice "*scratch*")
	(tab-bar-close-button-show nil)
	(tab-bar-new-button-show nil)
	(tab-bar-tab-hints t)
	(tab-bar-auto-width nil)
	(tab-bar-separator "  ")
	(tab-bar-format '(tab-bar-format-tabs-groups
										tab-bar-separator))
	:init
	(defun tab-bar-tab-name-format-hints (name _tab i)
		(if tab-bar-tab-hints (concat (format "»%d«" i) "") name))
	(defun tab-bar-tab-group-format-default (tab _i &optional current-p)
		(propertize
		 (concat (funcall tab-bar-tab-group-function tab))
		 'face (if current-p 'tab-bar-tab-group-current 'tab-bar-tab-group-inactive)))
	(defun emacs-solo/tab-group-from-project ()
		"Call `tab-group` with the current project name as the group."
		(interactive)
		(when-let* ((proj (project-current))
								(name (file-name-nondirectory
											 (directory-file-name (project-root proj)))))
			(tab-group (format "[%s]" name))))
	(defun emacs-solo/tab-switch-to-group ()
		(interactive)
		(let* ((tabs (funcall tab-bar-tabs-function)))
			(let* ((groups (delete-dups (mapcar (lambda (tab)
																						(funcall tab-bar-tab-group-function tab))
																					tabs)))
						 (group (completing-read "Switch to group: " groups nil t)))
				(let ((i 1) (found nil))
					(dolist (tab tabs)
						(let ((tab-group (funcall tab-bar-tab-group-function tab)))
							(when (and (not found)
												 (string= tab-group group))
								(setq found t)
								(tab-bar-select-tab i)))
						(setq i (1+ i)))))))
	(tab-bar-mode 1)
	(tab-bar-history-mode 1))

(use-package treesit-auto
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

(use-package typopunct
	:load-path "~/.config/emacs/lisp/typopunct"
	:custom
	(typopunct-buffer-language 'english))

(use-package undo-tree
	:defer t
	:hook
	(after-init . global-undo-tree-mode)
	:init
	(setq undo-tree-visualizer-timestamps t
				undo-tree-visualizer-diff t
				undo-limit 800000
				undo-strong-limit 12000000
				undo-outer-limit 120000000)
	:config
	(setq undo-tree-history-directory-alist '(("." . "~/.config/emacs/tmp/undo"))))

(use-package visual-fill-column
	:custom
	(visual-fill-column-width 120)
	(visual-fill-column-center-text t))

(use-package wdired
	:ensure nil
	:commands (wdired-change-to-wdired-mode)
	:config
	(setq wdired-allow-to-change-permissions t)
	(setq wdired-create-parent-directories t))

(use-package workgroups2
	:config
	(setq wg-session-file "~/.config/emacs/files/emacs_workgroups")
	:init
	(workgroups-mode 1))

(use-package zoxide)

(use-package emureader)

(setq gc-cons-threshold (* 2 1000 1000))

(provide 'init)
;;; init.el ends here
