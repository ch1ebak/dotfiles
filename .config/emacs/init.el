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
  (set-face-attribute 'default nil :font "JetBrainsMono Nerd Font" :height 105)
  (set-face-attribute 'fixed-pitch nil :family "JetBrainsMono Nerd Font" :height 105)
  (set-face-attribute 'variable-pitch nil :family "JetBrainsMono Nerd Font" :height 105)
  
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
(use-package evil
  :init
  (setq evil-want-integration t
  			evil-want-keybinding nil
  			evil-want-Y-yank-to-eol t
  			evil-vsplit-window-right t
  			evil-split-window-below t
  			evil-shift-width 2
  			evil-undo-system 'undo-tree)
  :config
  (evil-mode 1)
  (define-key evil-motion-state-map (kbd "SPC") nil)
  (define-key evil-motion-state-map (kbd "RET") nil)
  (define-key evil-motion-state-map (kbd "TAB") nil)
  ;; line movement
  (define-key evil-normal-state-map (kbd "<remap> <evil-next-line>") 'evil-next-visual-line)
  (define-key evil-normal-state-map (kbd "<remap> <evil-previous-line>") 'evil-previous-visual-line)
  (define-key evil-motion-state-map (kbd "<remap> <evil-next-line>") 'evil-next-visual-line)
  (define-key evil-motion-state-map (kbd "<remap> <evil-previous-line>") 'evil-previous-visual-line)
  ;; other
  (define-key evil-visual-state-map (kbd "J") 'evil-collection-unimpaired-move-text-down)
  (define-key evil-visual-state-map (kbd "K") 'evil-collection-unimpaired-move-text-up)
  (define-key evil-normal-state-map (kbd "gh") 'evil-beginning-of-line)
  (define-key evil-normal-state-map (kbd "gl") 'evil-end-of-line)
  (define-key evil-normal-state-map (kbd "gra") 'eglot-code-actions)
  (define-key evil-normal-state-map (kbd "C-.") 'zoxide-travel)
  ;; frames/tabs/windows/buffers
  (define-key evil-normal-state-map (kbd "C-n") 'split-window-right)
  (define-key evil-normal-state-map (kbd "C-h") 'evil-window-left)
  (define-key evil-normal-state-map (kbd "C-l") 'evil-window-right)
  (define-key evil-normal-state-map (kbd "C-t") 'tab-new)
  (define-key evil-normal-state-map (kbd "C-k") 'tab-next)
  (define-key evil-normal-state-map (kbd "C-j") 'tab-previous)
  (define-key evil-normal-state-map (kbd "C-w") 'evil-window-delete)
  (define-key evil-normal-state-map (kbd "C-o") 'my-min-max-window)
  (define-key evil-insert-state-map (kbd "C-n") 'evil-window-vnew)
  (define-key evil-insert-state-map (kbd "C-h") 'evil-window-left)
  (define-key evil-insert-state-map (kbd "C-l") 'evil-window-right)
  (define-key evil-insert-state-map (kbd "C-t") 'tab-new)
  (define-key evil-insert-state-map (kbd "C-k") 'tab-next)
  (define-key evil-insert-state-map (kbd "C-j") 'tab-previous)
  (define-key evil-insert-state-map (kbd "C-w") 'evil-window-delete)
  (define-key evil-insert-state-map (kbd "C-o") 'my-min-max-window)
  (define-key evil-normal-state-map (kbd "C-S-J") 'evil-window-move-far-left)
  (define-key evil-normal-state-map (kbd "C-S-K") 'evil-window-move-far-right)
  (define-key evil-normal-state-map (kbd "C-S-H") 'previous-buffer)
  (define-key evil-normal-state-map (kbd "C-S-L") 'next-buffer))

(setq-default evil-cross-lines t)
(setq org-return-follows-link t)

(use-package evil-collection
  :after evil
  :ensure t
  :config
  (evil-collection-init))

(use-package evil-commentary
  :config
  (evil-commentary-mode))

(use-package evil-org
  :after org
  :hook (org-mode . (lambda () evil-org-mode))
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

(use-package evil-surround
  :config
  (global-evil-surround-mode 1))

(use-package general
  :config
  (general-evil-setup)
  
  (general-create-definer me/leader-keys
  	:states '(normal insert visual emacs)
  	:keymaps 'override
  	:prefix "SPC"
  	:global-prefix "M-SPC")

	(me/leader-keys
		"SPC" '(execute-extended-command :wk "M-x")
		"RET" '(counsel-bookmark :wk "Bookmarks")
		"." '(counsel-fzf :wk "FZF")
		">" '(dired-jump :wk "Dired")
		"," '(counsel-ibuffer :wk "Buffers")
		"<" '(kill-buffer :wk "Kill Buffers")
		"?" '(counsel-rg :wk "Grep")
		"/" '(swiper :wk "Search line")
  
  	"b" '(:ignore t :wk "Bookmarks")
  	"b m" '(bookmark-set :wk "Add to bookmarks")
  	"b s" '(bookmark-save :wk "Save bookmarks")

		"e" '(:ignore t :wk "[Eglot]")
		"e h" '(eglot :wk "[Eglot] Launch")
		"e l" '(eglot-shutdown :wk "[Eglot] Shutdown")
		"e w" '(eglot-code-actions :wk "[Eglot] Code Actions")

  	"f" '(:ignore t :wk "Files")
		"f p" '((lambda () (interactive) (find-file "~/.config/emacs/init.el")) :wk "Emacs Config")
		"f P" '((lambda () (interactive) (counsel-find-file "~/.config/emacs/")) :wk "Emacs Folder")
		"f n" '((lambda () (interactive) (counsel-find-file "~/Dokumenty/notatki/")) :wk "Notes")
		"f N" '((lambda () (interactive) (dired "~/Dokumenty/notatki/")) :wk "Notes")
		"f r" '(counsel-recentf :wk "Recent files")
  
  	"h" '(:ignore t :wk "Emacs")
  	"h d" '(redraw-display :wk "Redraw display (some issues on wayland)")
  	"h l" '(package-upgrade-all :wk "Update packages")
    "h r" '((lambda () (interactive)
                (load-file (expand-file-name "init.el" user-emacs-directory)))
              :wk "Reload emacs config")
  	"h R" '(restart-emacs :wk "Restart Emacs")

		"m" '(:ignore t :wk "Magit")
		"m m" '(magit-status :wk "[Magit] Status")
		"m d" '(magit-diff :wk "[Magit] Diff")
		"m l" '(magit-log-current :wk "[Magit] Log")
		"m b" '(magit-blame :wk "[Magit] Blame")

		"p" '(:ignore t :wk "Packages")
		"p e" '(elfeed :wk "Elfeed")
		"p w" '(eww :wk "EWW")
		"t u" '(undo-tree-visualize :wk "Undo Tree")
		"p t" '(ghostel :wk "[Terminal] Ghostel")
		"p a" '(org-agenda :wk "Org Agenda")
		"p x" '(org-capture :wk "Org Capture")

		"s" '(:ignore t :wk "Sessions")
		"s s" '(wg-create-workgroup :wk "Create new session from open frames")
		"s l" '(wg-open-workgroup :wk "Load session")
  
  	"t" '(:ignore t :wk "Toggles")
  	"t l" '(toggle-truncate-lines :wk "Line wrapping")
  	"t x" '(executable-set-magic :wk "Set interpreter")
  	"t v" '(visual-fill-column-mode :wk "Visual fill column")
  	"t r" '(rainbow-mode :wk "Rainbow mode")

		"w" '(:ignore t :wk "Writing")
		"w c" '(org-timer-set-timer :wk "Timer")
		"w s" '(ispell :wk "iSpell")
		"w t" '(typopunct-mode :wk "Typopunct"))

	(general-nmap
		:keymaps 'dired-mode-map
		"y d" 'dired-copy-dirname-as-kill
		"y c" 'dired-copy-path-at-point
		"a a" 'find-file
		"a A" 'mkdir
		"p i" 'image-dired
		"h" 'dired-up-directory
		"l" 'dired-open-file

		:keymaps 'elfeed-search-mode-map
		"W" 'elfeed-search-browse-url
		"A" 'elfeed-mark-all-as-read
		"R" 'elfeed-update

		:keymaps 'markdown-mode-map
		"m h" 'markdown-ts-toggle-hide-markup
		"m i" 'markdown-ts-toggle-inline-images

		:keymaps 'org-mode-map
		"C-RET" 'org-meta-return
		"C-SPC" 'org-toggle-checkbox
		"C-k" 'tab-next
		"C-j" 'tab-previous
		"m" '(:ignore t :wk "Org")
		"m a" 'org-insert-link
		"m A" 'link-hint-copy-link-at-point
		"m t" 'org-todo
		"m d" 'org-deadline
		"m s" 'org-schedule
		"m r" 'org-refile
		"m p" 'org-priority
		"m n" 'org-add-note
		"m l" 'org-cycle-list-bullet
		"m J" 'org-metadown
		"m K" 'org-metaup))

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
	:bind (("C-s" . swiper)
				 :map ivy-minibuffer-map
				 ("y" . self-insert-command)
				 ("TAB" . ivy-alt-done)
				 ("C-l" . ivy-alt-done)
				 ("C-j" . ivy-next-line)
				 ("C-k" . ivy-previous-line)
				 :map ivy-switch-buffer-map
				 ("C-k" . ivy-previous-line)
				 ("C-j" . ivy-next-line)
				 ("C-l" . ivy-done)
				 ("C-d" . ivy-switch-buffer-kill)
				 :map ivy-reverse-i-search-map
				 ("C-k" . ivy-previous-line)
				 ("C-j" . ivy-next-line)
				 ("C-d" . ivy-reverse-i-search-kill))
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

(use-package company
  :custom
  (company-begin-commands '(self-insert-command))
  (company-idle-delay .1)
  (company-minimum-prefix-length 2)
  (company-show-numbers t)
  (company-tooltip-align-annotations 't)
  (global-company-mode t))

(use-package nerd-icons-completion
	:config
	(nerd-icons-completion-mode))

;;; Packages:
(use-package beacon
	:init
	(beacon-mode 1))

(use-package buffer-guardian
  :custom
  (buffer-guardian-inhibit-saving-remote-files t)
  (buffer-guardian-inhibit-saving-nonexistent-files t)
  (buffer-guardian-save-on-same-buffer-window-change nil)
  (buffer-guardian-verbose nil)
  (buffer-guardian-override-save-some-buffers nil)
  :init
  (buffer-guardian-mode 1))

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

(use-package doom-modeline
	:init (doom-modeline-mode 1)
	:config
	(setq doom-modeline-height 25
				doom-modeline-bar-width 5
				doom-modeline-major-mode-icon nil
				doom-modeline-window-width-limit 85
				doom-modeline-spc-face-overrides nil
				doom-modeline-buffer-file-name-style 'truncate-all
				doom-modeline-buffer-state-icon nil
				doom-modeline-buffer-modification-icon nil
				doom-modeline-highlight-modified-buffer-name t
				doom-modeline-minor-modes nil
				doom-modeline-enable-word-count t
				doom-modeline-buffer-encoding nil
				doom-modeline-modal-modern-icon nil
				doom-modeline-continuous-word-count-modes '(markdown-mode gfm-mode org-mode)))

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
	(lua-mode . eglot-ensure)
	(markdown-mode . eglot-ensure)
	(markdown-ts-mode . eglot-ensure)
	(nix-mode . eglot-ensure)
	(org-mode . eglot-ensure)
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
	:ensure t)

(use-package evil-ghostel
	:after (ghostel evil)
	:hook (ghostel-mode . evil-ghostel-mode))

(use-package hl-todo
	:hook ((org-mode . hl-todo-mode)
				 (markdown-mode . hl-todo-mode)
				 (markdown-ts-mode . hl-todo-mode)
				 (prog-mode . hl-todo-mode))
	:config
	(setq hl-todo-highlight-punctuation ":"
				hl-todo-keyword-faces
				'(("TODO" . (:foreground "#1a1b26" :background "#f7768e" :weight bold))
					("WAIT" . (:foreground "#1a1b26" :background "#e0af68" :weight bold))
					("FIXME" . (:foreground "#1a1b26" :background "#7aa2f7" :weight bold))
					("CANCELED" . (:foreground "#1a1b26" :background "#bb9af7" :weight bold))
					("DONE" . (:foreground "#1a1b26" :background "#9ece6a" :weight bold)))))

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
  :mode "\\.lua\\'")

(use-package magit)

(use-package markdown-ts-mode
	:ensure nil
  :mode ("\\.md\\'" . markdown-ts-mode)
  :defer 't
  :config
	;; (setq markdown-ts-image-max-width "600")
	(setq markdown-ts-display-remote-inline-images t)
	(setq markdown-ts-display-inline-images t)
  (add-to-list 'treesit-language-source-alist '(markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src"))
  (add-to-list 'treesit-language-source-alist '(markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")))

(use-package markdown-ts-appear
  :ensure t
  :hook (markdown-ts-mode . markdown-ts-appear-mode))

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
		'("~/Dokumenty/notatki/agenda-taski.org"
			"~/Dokumenty/notatki/agenda-daty.org"))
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
			'(("t" "Todo" entry (file+headline "~/Dokumenty/notatki/agenda-taski.org" "ZADANIA")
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

(add-to-list 'custom-theme-load-path "~/.config/emacs/lisp/everforest-theme/")

(use-package catppuccin-theme)

(use-package doom-themes
	:config
	(setq doom-themes-enable-bold t
				doom-themes-enable-italic t)
	(doom-themes-org-config))

(load-theme 'doom-tokyo-night :no-confirm)

;; Transparency (On NixOS, it only works with the "emacs-gtk" package.)
;; (add-to-list 'default-frame-alist '(alpha-background . 80))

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

(setq gc-cons-threshold (* 2 1000 1000))

(provide 'init)
;;; init.el ends here
