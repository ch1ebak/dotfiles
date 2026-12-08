;; -*- lexical-binding: t; -*-

;;; Code:
(me/leader-keys
	"p" '(:ignore t :wk "Packages")
	"p t" '(ghostel :wk "[Terminal] Ghostel")
	"m" '(:ignore t :wk "Magit")
	"m m" '(magit-status :wk "[Magit] Status")
  "m d" '(magit-diff :wk "[Magit] Diff")
  "m l" '(magit-log-current :wk "[Magit] Log")
  "m b" '(magit-blame :wk "[Magit] Blame")
	"e" '(:ignore t :wk "[Eglot]")
	"e h" '(eglot :wk "[Eglot] Launch")
	"e l" '(eglot-shutdown :wk "[Eglot] Shutdown")
	"e w" '(eglot-code-actions :wk "[Eglot] Code Actions"))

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
  (add-to-list 'eglot-server-programs '(sh-mode . ("bash-language-server" "start")))
	:hook
	(markdown-mode . eglot-ensure)
	(markdown-ts-mode . eglot-ensure)
	(sh-mode . eglot-ensure)
	(bash-ts-mode . eglot-ensure)
	(nix-mode . eglot-ensure)
	(lua-mode . eglot-ensure))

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

(use-package flycheck
  :ensure t
  :hook ((after-init . global-flycheck-mode)
         ;; Show diagnostics inline, next to the code (Error Lens style)
         (after-init . global-flycheck-annotate-mode))
  :config
  ;; Report Eglot's LSP diagnostics through Flycheck
  (global-flycheck-eglot-mode 1))

(use-package ghostel
	:ensure t)

(use-package evil-ghostel
	:after (ghostel evil)
	:hook (ghostel-mode . evil-ghostel-mode))

(use-package lua-mode
  :mode "\\.lua\\'")

(use-package magit)

(use-package nix-mode
  :mode "\\.nix\\'"
  :config
  (setq nix-indent-function 'nix-indent-line))

(use-package sh-script
  :ensure nil
  :mode (("\\.sh\\'" . sh-mode)
         ("\\.bashrc\\'" . sh-mode))
  :config
  (setq sh-basic-offset 2
        sh-indentation 2))

(use-package treesit-auto
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

(provide 'xd-dev)
;;; xd-dev.el ends here
