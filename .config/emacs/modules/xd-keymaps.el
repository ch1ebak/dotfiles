;; -*- lexical-binding: t; -*-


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
  	"b" '(:ignore t :wk "Bookmarks")
  	"b m" '(bookmark-set :wk "Add to bookmarks")
  	"b s" '(bookmark-save :wk "Save bookmarks"))
  
  (me/leader-keys
  	"h" '(:ignore t :wk "Emacs")
  	"h d" '(redraw-display :wk "Redraw display (some issues on wayland)")
  	"h l" '(package-upgrade-all :wk "Update packages")
    "h r" '((lambda () (interactive)
                (load-file (expand-file-name "init.el" user-emacs-directory)))
              :wk "Reload emacs config")
  	"h R" '(restart-emacs :wk "Restart Emacs"))
  
  (me/leader-keys
  	"t" '(:ignore t :wk "Toggles")
  	"t l" '(toggle-truncate-lines :wk "Line wrapping")
  	"t x" '(executable-set-magic :wk "Set interpreter")
  	"t v" '(visual-fill-column-mode :wk "Visual fill column")
  	"t r" '(rainbow-mode :wk "Rainbow mode")))
  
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


(provide 'xd-keymaps)
