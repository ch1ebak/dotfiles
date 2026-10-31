;; -*- lexical-binding: t; -*-

  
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

(use-package eglot
	:ensure nil
	:custom
	(eglot-events-buffer-size 0)
	(eglot-autoshutdown t)
	(eglot-report-progress nil)
  (eglot-confirm-server-initiated-edits nil)
  :config
	(add-to-list 'eglot-server-programs '(markdown-mode . ("harper-ls" "--stdio")))
	(add-to-list 'eglot-server-programs '(markdown-ts-mode . ("harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs '((sh-mode) . ("bash-language-server" "start")))
  (add-to-list 'eglot-server-programs '(lua-mode . ("lua-language-server"))))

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


(use-package flycheck)

(use-package flycheck-eglot
  :after (flycheck eglot))

(use-package treesit-auto
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

;; (use-package treesit
;; 	:ensure nil
;;   :commands (treesit-install-language-grammar nf/treesit-install-all-languages)
;;   :init
;;   (setq treesit-language-source-alist
;;    '((bash . ("https://github.com/tree-sitter/tree-sitter-bash"))
;;      (css . ("https://github.com/tree-sitter/tree-sitter-css"))
;;      (html . ("https://github.com/tree-sitter/tree-sitter-html"))
;;      (json . ("https://github.com/tree-sitter/tree-sitter-json"))
;;      (lua . ("https://github.com/Azganoth/tree-sitter-lua"))
;;      (nix . ("https://github.com/nix-community/tree-sitter-nix"))
;;      (python . ("https://github.com/tree-sitter/tree-sitter-python"))
;;      (toml . ("https://github.com/tree-sitter/tree-sitter-toml"))))
;;   :config
;;   (defun nf/treesit-install-all-languages ()
;;     "Install all languages specified by `treesit-language-source-alist'."
;;     (interactive)
;;     (let ((languages (mapcar 'car treesit-language-source-alist)))
;;       (dolist (lang languages)
;; 	      (treesit-install-language-grammar lang)
;; 	      (message "`%s' parser was installed." lang)
;; 	      (sit-for 0.75)))))

(provide 'xd-dev)
