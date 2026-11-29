;; -*- lexical-binding: t; -*-


(me/leader-keys
	"p" '(:ignore t :wk "Packages")
	"p a" '(org-agenda :wk "Org Agenda")
	"p x" '(org-capture :wk "Org Capture")
	"s" '(:ignore t :wk "Sessions")
	"s s" '(wg-create-workgroup :wk "Create new session from open frames")
	"s l" '(wg-open-workgroup :wk "Load session")
  "w" '(:ignore t :wk "Writing")
  "w c" '(org-timer-set-timer :wk "Timer")
  "w s" '(ispell :wk "iSpell")
  "w t" '(typopunct-mode :wk "Typopunct"))

(general-nmap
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
	"m K" 'org-metaup)

(general-nmap
	:keymaps 'markdown-mode-map
	"m h" 'markdown-ts-toggle-hide-markup
	"m i" 'markdown-ts-toggle-inline-images)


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

(use-package org-tempo
	:ensure nil)

(use-package org-habit
	:ensure nil
	:config
	(setq org-habit-graph-column 60))

(set-face-attribute 'org-level-1 nil
										:background "#b04b57"
                    :foreground "#1a1b26")

(use-package typopunct
	:load-path "~/.config/emacs/lisp/typopunct"
	:custom
	(typopunct-buffer-language 'english))


(provide 'xd-writing)
