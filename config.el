;;; config.el --- Tangled from config.org  -*- lexical-binding: t; -*-

(defun config ()
    "Find the config file."
    (interactive)
    (find-file "~/.emacs.d/config.org"))

(setq custom-file "~/.emacs.d/custom.el")
(load custom-file 'noerror)

(load "~/.emacs.d/my-project-manager.el")
(load "~/.emacs.d/my-delete.el")

(setq mac-command-modifier 'control)
(setq mac-control-modifier 'super)

(defmacro append-to-list (target suffix)
    "Append SUFFIX to TARGET in place."
    `(setq ,target (append ,target ,suffix)))

(require 'package)

(append-to-list package-archives
    '(("melpa" . "http://melpa.org/packages/")
         ("melpa-stable" . "http://stable.melpa.org/packages/")
         ("org-elpa" . "https://orgmode.org/elpa/")))

;; TEMPORARY: Org 10.0 pre-release from GNU-devel ELPA. Remove when Org 10.0 ships.
(add-to-list 'package-archives '("gnu-devel" . "https://elpa.gnu.org/devel/") t)
(add-to-list 'package-archive-priorities '("gnu-devel" . -1))
(add-to-list 'package-pinned-packages '(org . "gnu-devel"))

(package-initialize)

(unless (package-installed-p 'use-package)
    (package-refresh-contents)
    (package-install 'use-package))

(setq
    use-package-always-ensure t
    use-package-verbose t)

(use-package ultra-scroll
  :ensure t
  :init
  (setq scroll-conservatively 3 ; or whatever value you prefer, since v0.4
	scroll-margin 0)        ; important: scroll-margin>0 not yet supported
  :config
  (ultra-scroll-mode 1))

(use-package nerd-icons
    :custom
    (nerd-icons-font-family "Symbols Nerd Font Mono")
    )

(defvar bendomine/nerd-icons-enabled (display-graphic-p)
  "Non-nil to show nerd-icons glyphs in the modeline, dirvish, and dashboard.")

(defun bendomine/apply-nerd-icons-setting ()
  "Re-apply the current value of `bendomine/nerd-icons-enabled' to all consumers."
  (setq doom-modeline-icon bendomine/nerd-icons-enabled)
  (setq dirvish-attributes
        (if bendomine/nerd-icons-enabled
            '(vc-state subtree-state nerd-icons collapse git-msg file-time file-size)
          '(vc-state subtree-state collapse git-msg file-time file-size)))
  (setq dirvish-side-attributes
        (if bendomine/nerd-icons-enabled
            '(vc-state nerd-icons collapse file-size)
          '(vc-state collapse file-size)))
  (setq dashboard-set-heading-icons bendomine/nerd-icons-enabled)
  (setq dashboard-set-file-icons bendomine/nerd-icons-enabled)
  (when (fboundp 'bendomine/dashboard-navigator-buttons)
    (setq dashboard-navigator-buttons (bendomine/dashboard-navigator-buttons)))
  (force-mode-line-update t)
  (when (and (fboundp 'dashboard-insert-startupify-lists) (get-buffer dashboard-buffer-name))
    (dashboard-insert-startupify-lists t)))

  (defun bendomine/toggle-nerd-icons (&optional enable)
    "Toggle nerd-icons glyphs in the modeline, dirvish, and dashboard.
With a positive prefix arg, force on; with a non-positive prefix arg, force off."
    (interactive "P")
    (setq bendomine/nerd-icons-enabled
          (if enable (> (prefix-numeric-value enable) 0) (not bendomine/nerd-icons-enabled)))
    (bendomine/apply-nerd-icons-setting)
    (message "Nerd icons %s" (if bendomine/nerd-icons-enabled "enabled" "disabled")))

(if (daemonp)
    (add-hook 'server-after-make-frame-hook
              (lambda ()
                (setq bendomine/nerd-icons-enabled (display-graphic-p))
                (bendomine/apply-nerd-icons-setting)))
  nil)

(use-package doom-themes
  :ensure t
    :init
    (load-theme 'doom-dracula))

(set-face-attribute 'line-number-current-line nil
    :foreground (face-attribute 'highlight :background))

(use-package doom-modeline
    :ensure t
    :init (doom-modeline-mode 1))

(setq inhibit-compacting-font-caches t)

(setq doom-modeline-icon bendomine/nerd-icons-enabled)

(setq display-time-default-load-average nil)
(setq doom-modeline-time-icon t)
(setq doom-modeline-time t)
(display-time)

(setq battery-update-interval 30)
(setq doom-modeline-battery t)
(display-battery-mode +1)

(setq doom-modeline-buffer-encoding nil)

;; (let ((color (face-attribute 'highlight :background)))
;; 	(set-face-attribute 'tab-bar-tab nil :box '(:line-width 10 :style flat-button) :underline `(:color ,color :style line :position t)
;; 	))
(defun my-setup-tab-bar-faces ()
  "Apply GUI-specific faces for the tab bar."
  ;; Optional: Ensure we are in a GUI before setting GUI attributes
  (when (display-graphic-p)
    (let ((color (face-attribute 'highlight :background nil t)))
      ;; Only apply if a valid color was actually returned
      (when (and color (not (eq color 'unspecified)))
        (set-face-attribute 'tab-bar-tab nil 
                            :box '(:line-width 10 :style flat-button) 
                            :underline `(:color ,color :style line :position t))))))

;; If starting as a daemon, wait for the frame. 
;; If starting normally (standalone app), run it immediately.
(if (daemonp)
    (add-hook 'server-after-make-frame-hook #'my-setup-tab-bar-faces)
  (my-setup-tab-bar-faces))

(add-hook 'tab-bar-mode-hook
	  (lambda()
	    (let ((new-button (copy-sequence tab-bar-close-button)))
	      (put-text-property 0 (length new-button)
				 'face
				 '(:box nil) new-button)
	      (setq tab-bar-close-button new-button))))

(setq tab-bar-new-tab-choice "*dashboard*")

(use-package vertico-posframe
    :after vertico
    :config
    (setq vertico-posframe-handler
        'posframe-poshandler-frame-center)
    (vertico-posframe-mode 1))

(setq use-dialog-box nil)

(setq window-divider-default-bottom-width 2)
(setq window-divider-default-right-width 2)
(set-face-attribute 'window-divider nil :inherit 'highlight)
(window-divider-mode t)

(use-package projectile
    :ensure t
    :init
    (setq projectile-project-search-path '("~/Coding"))
    :config
    (projectile-mode +1))

(use-package avy
    :ensure t
    :commands (avy-goto-char)
    :config
    (setq avy-timeout-seconds 0.15))

(defun pulse-symbol-at-point ()
    "Briefly pulse the symbol under the current point."
    (interactive)
    (let* ((bounds (bounds-of-thing-at-point 'symbol))
              (first (car bounds))
              (last (cdr bounds)))
        (pulse-momentary-highlight-region first last)))

(use-package ace-window :commands (ace-window))
(setq aw-dispatch-always t)

(defun my/comment-uncomment ()
	"Runs comment-uncomment on the region if active, or the current line if not."
	(interactive)
    (if (region-active-p)
		(progn (comment-or-uncomment-region (region-beginning) (region-end)))
		(progn (push-mark)
			(beginning-of-line)
			(push-mark)
			(end-of-line)
			(comment-or-uncomment-region (region-beginning) (region-end))
			(set-mark-command t)
			(set-mark-command t))))

;; (global-set-key (kbd "C-/") 'my/comment-uncomment)

(use-package pulsar
  :ensure t
  :init
  (pulsar-global-mode 1)
  :config
  (setq pulsar-face 'highlight
	pulsar-region-face 'highlight
	pulsar-region-change-face 'highlight
	pulsar-highlight-face 'highlight
	pulsar-window-change-face 'highlight
	;; pulsar-pulse-functions (add-to-list 'pulsar-pulse-functions 'evil-avy-goto-char)
	;; pulsar-pulse-functions (add-to-list 'pulsar-pulse-functions 'evil-search-next)
	;; pulsar-pulse-functions (add-to-list 'pulsar-pulse-functions 'evil-search-previous)
	;; pulsar-pulse-functions (add-to-list 'pulsar-pulse-functions 'evil-window-right)
	pulsar-pulse-functions (append pulsar-pulse-functions
				       '(evil-avy-goto-char
					 evil-search-next
					 evil-search-previous
					 evil-window-right
					 evil-window-left
					 evil-window-up
					 evil-window-down
					 delete-window))))

(with-eval-after-load 'consult
(require 'consult)
(add-hook 'consult-after-jump-hook #'pulsar-recenter-top)
(add-hook 'consult-after-jump-hook #'pulsar-reveal-entry))

(defun pulsar-high-quality (enable)
  "Set high quality pulsar pulses.
Enable if ENABLE is greater than 0."
  (interactive)
  (if (> enable 0)
      (setq pulsar-iterations 15
	    pulsar-delay 0.02)
    (setq pulsar-iterations 1
	  pulsar-delay 0.2)))

(if (display-graphic-p)
    (pulsar-high-quality 1)
    (pulsar-high-quality -1))

(use-package scroll-restore :defer t)

(defun swap-line-up ()
    "Swap the current line with the one above it, retaining cursor position."
    (interactive)
    (if (/= (line-number-at-pos) 1)
        (let ((col (current-column)) (line (line-number-at-pos)))
            (transpose-lines 1)
            (goto-line (- line 1))
            (move-to-column col)
            )))

(defun swap-line-down ()
    "Swap the current line with the one below it, retaining cursor position."
    (interactive)
    (if (/= (line-number-at-pos) (count-lines (point-min) (point-max)))
        (let ((col (current-column)) (line (line-number-at-pos)))
            (forward-line 1)
            (transpose-lines 1)
            (goto-line (+ line 1))
            (move-to-column col)
            )))

(add-hook 'text-mode-hook 'visual-line-mode)

(use-package yasnippet
	:hook (prog-mode . yas-minor-mode)
	:config
	(yas-reload-all))
(yas-global-mode 1)

(setq require-final-newline nil)
(setq mode-require-final-newline nil)

(defalias 'yes-or-no-p 'y-or-n-p)

(setq confirm-kill-emacs 'yes-or-no-p)

(global-auto-revert-mode 1)

(setq make-backup-files nil)
(setq auto-save-default nil)

(defun smarter-move-beginning-of-line (arg)
  "Move point back to indentation of beginning of line.

Move point to the first non-whitespace character on this line.
If point is already there, move to the beginning of the line.
Effectively toggle between the first non-whitespace character and
the beginning of the line.

If ARG is not nil or 1, move forward ARG - 1 lines first.  If
point reaches the beginning or end of the buffer, stop there."
  (interactive "^p")
  (setq arg (or arg 1))

  ;; Move lines first
  (when (/= arg 1)
    (let ((line-move-visual nil))
      (forward-line (1- arg))))

  (let ((orig-point (point)))
    (back-to-indentation)
    (when (= orig-point (point))
      (move-beginning-of-line 1))))

;; remap C-a to `smarter-move-beginning-of-line'
;;(global-set-key [remap move-beginning-of-line]
               ;; 'smarter-move-beginning-of-line)

(add-hook 'tty-setup-hook #'xterm-mouse-mode)
(add-hook 'tty-setup-hook (lambda () (menu-bar-mode -1)))

(setq xterm-set-window-title t)

(use-package vterm
  :ensure t
  :commands (vterm vterm-other-window))

(setq dired-use-ls-dired t)
(if (eq system-type 'darwin) (setq insert-directory-program "gls"))
(setq dired-listing-switches
      "-l --almost-all --human-readable --group-directories-first --no-group")
;; this command is useful when you want to close the window of `dirvish-side'
;; automatically when opening a file
(put 'dired-find-alternate-file 'disabled nil)

(use-package dirvish
  :ensure t
  :init
  (dirvish-override-dired-mode)
  :custom
  (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/"                          "Home")
     ("D" "~/Downloads/"                "Downloads")
     ("d" "~/Documents/"                "Documents")
     ("m" "/mnt/"                       "Drives")
     ("t" "~/.local/share/Trash/files/" "TrashCan")))
  :config
  ;; (dirvish-peek-mode)             ; Preview files in minibuffer
  ;; (dirvish-side-follow-mode)      ; similar to `treemacs-follow-mode'
  (setq dirvish-mode-line-format
        '(:left (sort symlink) :right (omit yank index)))
  (setq dirvish-attributes           ; The order *MATTERS* for some attributes
        (if bendomine/nerd-icons-enabled
            '(vc-state subtree-state nerd-icons collapse git-msg file-time file-size)
          '(vc-state subtree-state collapse git-msg file-time file-size))
        dirvish-side-attributes
        (if bendomine/nerd-icons-enabled
            '(vc-state nerd-icons collapse file-size)
          '(vc-state collapse file-size)))
  ;; open large directory (over 20000 files) asynchronously with `fd' command
  (setq dirvish-large-directory-threshold 20000)

  ;; (setq insert-directory-program "gls")
  ;; Prevent buffers from lying around
  ;; (setq dirvish-reuse-session nil)
  ;; Delete by moving to trash
  (setq delete-by-moving-to-trash t)
  :commands (dirvish))

(defun unbind-buffer ()
  "Unbind the current buffer from whatever file it may be visiting."
  (interactive)
  (set-visited-file-name nil)
  (set-buffer-modified-p nil))

(use-package pdf-tools
  :ensure t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :config
  (add-hook 'pdf-view-mode #'pdf-view-roll-minor-mode))

(use-package which-key
    :ensure t
    :config
    (which-key-mode +1))

(use-package vertico
    :init
    (vertico-mode))

(use-package emacs
    :custom
    (read-extended-command-predicate #'command-completion-default-include-p))

(use-package marginalia
    :init
    (marginalia-mode))

(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-cycle t) ;; Enable cycling for `corfu-next/previous'
  :hook ((prog-mode . corfu-mode)
	 (shell-mode . corfu-mode)
	 (eshell-mode . corfu-mode)))

(setq corfu-auto-delay 0)
(setq corfu-auto-prefix 2)

(use-package orderless
    :custom
    (completion-styles '(orderless basic))
    (completion-category-defaults nil)
    (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package consult)
(use-package consult-projectile
  :after (consult projectile))

(use-package prescient
  :config
  (prescient-persist-mode 1))

(use-package vertico-prescient
  :after vertico
  :config
  (setq vertico-prescient-enable-filtering nil)
  (vertico-prescient-mode 1))

(use-package corfu-prescient
  :after corfu
  :config
  (setq corfu-prescient-enable-filtering nil)
  (corfu-prescient-mode 1))

(package-install 'org-modern)
(with-eval-after-load 'org (global-org-modern-mode))

(setq org-modern-table nil)

(with-eval-after-load 'org-faces
  (face-spec-set 'org-document-title '((t :weight bold :height 1.6 :underline nil)))
  (face-spec-set 'org-level-1 '((t :weight bold :height 1.5)))
  (face-spec-set 'org-level-2 '((t :weight bold :height 1.3)))
  (face-spec-set 'org-level-3 '((t :weight bold :height 1.2)))
  (face-spec-set 'org-level-4 '((t :weight bold :height 1.1)))
  (dolist (face '(org-level-5 org-level-6 org-level-7 org-level-8))
    (face-spec-set face '((t :weight bold)))))

(package-install 'olivetti)
(setq olivetti-body-width 0.6)
(setq olivetti-minimum-body-width 100)
(add-hook 'org-mode-hook #'olivetti-mode)

(add-hook 'org-mode-hook 'org-indent-mode)
(add-hook 'org-mode-hook 'visual-line-mode)

(package-install 'cdlatex)
(require 'cdlatex)

(setq cdlatex-command-alist
    '(("lap" "Insert Laplace transform" "\\mathcal L {" cdlatex-lr-pair nil nil t)
         ("ilap" "Insert inverse Laplace transform" "\\mathcal L^{-1} {" cdlatex-lr-pair nil nil t)
         ("lim" "Insert limit" "\\lim\\limits_{?}" cdlatex-position-cursor nil nil t)
         ("()" "Insert inline math" "\\(?\\)" cdlatex-position-cursor nil t nil)
	 ("tt" "Insert \\text{}" "\\text{?}" cdlatex-position-cursor nil nil t)
         ("hb" "Insert \\hbar" "\\hbar" nil nil nil t)
	 ("on" "Insert \\operatorname{}" "\\operatorname{?}" cdlatex-position-cursor nil nil t)
	 ("dv" "Insert \\dv{}{}" "\\dv{?}{}" cdlatex-position-cursor nil nil t)
	 ("pdv" "Insert \\pdv{}{}" "\\pdv{?}{}" cdlatex-position-cursor nil nil t)
	 ("bb" "Insert \\mathbb" "\\mathbb " nil nil nil t)))

(setq cdlatex-math-modify-alist
      '((118 "\\vb*" nil t nil nil)))
;; 6 items: key, mathcmd, textcmd, type (t if has argument, nil if style), rmdot (for if the dot on i and j should be removed idk), and t if italic correction is required.

(defun begin-inline-math ()
    "Begins an inline math environment with \\(\\).  Requires cdlatex."
    (interactive)
    (insert "\\(?\\)")
    (cdlatex-position-cursor))

(add-hook 'org-mode-hook #'turn-on-org-cdlatex)

(package-install 'auctex)
(setq TeX-auto-save t)
(setq TeX-parse-self t)
(setq-default TeX-master nil)

(with-eval-after-load 'org-latex-preview
  (plist-put org-latex-preview-appearance-options :zoom 1.3)
  (add-hook 'org-mode-hook #'org-latex-preview-mode))

(require 'org-crypt)
(org-crypt-use-before-save-magic)
(setq org-crypt-key nil)

(setq org-crypt-tag-matcher "crypt")
(setq org-tags-exclude-from-inheritance '("crypt"))

(use-package org-roam
	:ensure t
	:custom
	(org-roam-directory "~/org-roam")
	:commands (org-roam-buffer-toggle org-roam-node-find org-roam-node-insert)
	:config
	(require 'org-roam-dailies)
	(org-roam-setup))

(add-to-list 'display-buffer-alist
	'("\\*org-roam\\*"
		 (display-buffer-in-direction)
		 (direction . right)
		 (window-width . 0.33)
		 (window-height . fit-window-to-buffer)))

(setq org-roam-capture-templates
      '(("d" "default" plain "%?"
	 :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
			    "#+title: ${title}\n#+author: Ben Domine\n")
	 :unnarrowed t
	 :empty-lines 1
	 )
	("p" "physics" plain "%?"
	 :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
			    "#+startup: latexpreview\n#+latex_header: \\usepackage{physics}\n#+filetags: :physics:\n#+title: ${title}\n#+author: Ben Domine")
	 :unnarrowed t
	 )
	("s" "statistics" plan "%?"
	 :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
			    "#+startup: latexpreview\n#+latex_header: \\usepackage{physics}\n#+filetags: :statistics:\n#+title: ${title}\n#+author: Ben Domine")
	 :unnarrowed t
	 )
	("m" "math" plain "%?"
	 :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
			    "#+startup: latexpreview\n#+filetags: :math:\n#+title: ${title}\n#+author: Ben Domine")
	 :unnarrowed t
	 )))

(setq org-roam-node-display-template
      (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))

(setq org-roam-dailies-directory "daily/")

(setq org-roam-dailies-capture-templates
    '(("d" "default" plain
          "* %?"
          :target (file+head "%<%Y-%m-%d>.org"
                      "#+title: %<%Y-%m-%d>\n")
		  :empty-lines 1)
		 ("j" "journal" entry
			 "* Journal: %^{Title}\n\n%?"
			 :target (file+head "%<%Y-%m-%d>.org"
						 "#+title: %<%Y-%m-%d>\n")
			 :empty-lines 1)
		 ))

(use-package org-roam-ui
    :after org-roam
	;;         normally we'd recommend hooking orui after org-roam, but since org-roam does not have
	;;         a hookable mode anymore, you're advised to pick something yourself
	;;         if you don't care about startup time, use
	;;  :hook (after-init . org-roam-ui-mode)
    :config
    (setq org-roam-ui-sync-theme t
        org-roam-ui-follow t
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start t))

(defun org-fold-all-reveal ()
	"Cycle global visibility, then reveal."
	(interactive)
	(org-shifttab 1)
	(org-fold-reveal)
	(message "")
	)

(use-package valign
	:hook (org-mode . valign-mode)
	:config (setq valign-fancy-bar t))

(org-babel-do-load-languages
 'org-babel-load-languages '((python . t)
			     (R . t)))

(use-package eglot
  :ensure t
  :hook ((python-ts-mode . eglot-ensure)
         (c-ts-mode      . eglot-ensure)
         (c++-ts-mode    . eglot-ensure)
	 (rust-ts-mode   . eglot-ensure)
         (js-ts-mode     . eglot-ensure)
         (java-ts-mode   . eglot-ensure))
  :config
  (add-to-list 'eglot-server-programs
	       '(ruby-mode . ("ruby-lsp")))
  (add-to-list 'eglot-server-programs
               '(html-mode . ("vscode-html-language-server" "--stdio"))))

(setq eldoc-idle-delay 0.0)

;; (if (eq system-type 'darwin)
;; 	(setq lsp-clients-clangd-executable "/opt/homebrew/bin/clangd"))

(use-package emmet-mode
	:hook (html-mode css-mode web-mode))

;; (add-hook 'mhtml-mode-hook (lambda ()
;; 			     (run-hooks 'prog-mode-hook)))
(derived-mode-add-parents 'mhtml-mode '(prog-mode))

(use-package treesit
  ;; No :ensure t because it's built into Emacs 30
  :ensure nil
  :config
  (setq treesit-language-source-alist
        '((python "https://github.com/tree-sitter/tree-sitter-python")
	  (nix "https://github.com/nix-community/tree-sitter-nix")
	  (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua.git")
	  (qml "https://github.com/yuja/tree-sitter-qmljs")
	  (json "https://github.com/tree-sitter/tree-sitter-json")
          (Javascript "https://github.com/tree-sitter/tree-sitter-javascript")
          (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
          (c "https://github.com/tree-sitter/tree-sitter-c")
	  (rust "https://github.com/tree-sitter/tree-sitter-rust")
	  (glsl "https://github.com/tree-sitter-grammars/tree-sitter-glsl")
          (java "https://github.com/tree-sitter/tree-sitter-java")
          (css "https://github.com/tree-sitter/tree-sitter-css")
          (html "https://github.com/tree-sitter/tree-sitter-html"))))

(setq treesit-extra-load-path '("~/.emacs.d/tree-sitter-gdscript/src"))

;; Remap standard modes to Tree-sitter modes
(setq major-mode-remap-alist
      '((python-mode     . python-ts-mode)
        (c-mode          . c-ts-mode)
        (c++-mode        . c++-ts-mode)
	(nix-mode        . nix-ts-mode)
	;; (qml-mode        . qml-ts-mode)
        (js-mode         . js-ts-mode)
	(javascript-mode . js-ts-mode)
        (java-mode       . java-ts-mode)
        (css-mode        . css-ts-mode)
        (html-mode       . html-ts-mode)
	(lua-mode        . lua-ts-mode)
	(json-mode       . json-ts-mode)
        (typescript-mode . typescript-ts-mode)))

(add-hook 'prog-mode-hook #'hl-line-mode)

(use-package flymake
  :commands (flymake-goto-next-error flymake-goto-prev-error)
  :hook (prog-mode . flymake-mode))

(setq flymake-no-changes-timeout 0.0)

(use-package magit :commands (magit-status))

(use-package forge
  :after magit)

(use-package diff-hl
  :ensure t)
(global-diff-hl-mode)
(diff-hl-flydiff-mode t)

(use-package indent-bars
  :ensure t
  :hook ((prog-mode . indent-bars-mode))
  :config
  (setq 
        indent-bars-prefer-character t

        ;; Show indent guides starting from the first column.
        indent-bars-starting-column 0
        ;; Make indent guides subtle; the default is too distractingly colorful.
        indent-bars-width-frac 0.15  ; make bitmaps thinner
        indent-bars-color-by-depth nil
        indent-bars-color '(font-lock-comment-face :face-bg nil :blend 0.425)
        ;; Don't highlight current level indentation; it's distracting and is
        ;; unnecessary overhead for little benefit.
        indent-bars-highlight-current-depth nil
        ;; The default is `t', which shows indent-bars even on blank lines
        ;; beyond the end of an indented block. Setting it to `nil' will cause
        ;; gaps in the indent guides, which looks odd. `least' is a good
        ;; compromise, and doesn't suffer the scrolling issue.
        indent-bars-display-on-blank-lines t))

(add-hook 'prog-mode-hook 'display-line-numbers-mode)
(setq display-line-numbers-width-start t)
(setq display-line-numbers-type 'relative)
(setq display-line-numbers-grow-only t)

(electric-pair-mode -1)

(use-package smartparens
  :ensure smartparens
  :hook (prog-mode org-mode)
  :config
  (require 'smartparens-config))

(defun my/newline-and-indent-handler (&rest _ignored)
  "Vertically split an expression inside of a pair."
  (newline-and-indent)
  (forward-line -1)
  (indent-according-to-mode))

(require 'smartparens)
(sp-local-pair 'prog-mode "{" nil :post-handlers '((my/newline-and-indent-handler "RET")))

(add-hook 'prog-mode-hook #'prettify-symbols-mode)

(defun my/org-babel-get-session ()
"Return the name of the current Babel source block session."
(interactive)
(cdr (assoc :session (nth 2 (org-babel-get-src-block-info)))))

(defun my/org-babel-execute-session (&optional arg)
  "Execute all source blocks in the buffer, belonging to the current session."
  (interactive)
  (let ((current-session (my/org-babel-get-session)))
    (org-babel-eval-wipe-error-buffer)
    (org-save-outline-visibility t
      (org-babel-map-executables nil
	(if (and
	     (my/org-babel-get-session)
	     (string= current-session (my/org-babel-get-session))
	     (not (string= (my/org-babel-get-session) "none")))
	    (if (org-element-type-p
		 (org-element-context) '(babel-call inline-babel-call))
		(org-babel-lob-execute-maybe)
              (org-babel-execute-src-block arg))))))
  (org-display-inline-images))

(use-package ox-ipynb
  :ensure t
  :commands (ox-ipynb-export-to-ipynb-file
             ox-ipynb-export-to-ipynb-file-and-open
             ox-ipynb-export-to-buffer
             ox-ipynb-export-org-file-to-ipynb-file)
  :vc (:url "https://github.com/jkitchin/ox-ipynb"
	    :rev :newest))

(use-package gdscript-mode :mode "\\.gd\\'")

(use-package nix-mode :ensure t :mode "\\.nix\\'")
(use-package nix-ts-mode :ensure t :mode "\\.nix\\'")

(use-package lua-mode
  :ensure t
  :mode "\\.lua\\'")

(use-package qml-mode
  :ensure t
  :mode "\\.qml\\'")

(use-package glsl-mode
  :ensure t
  :mode "\\.glsl\\'")

(use-package sml-mode
  :ensure t
  :mode "\\.sml\\'")

(use-package rust-mode
  :ensure t
  :mode "\\.rs\\'"
  :init
  (setq rust-mode-treesitter-derive t))
(setq rust-format-on-save t)

(use-package racket-mode
  :ensure t
  :mode "\\.rkt\\'"
  :hook (racket-mode . racket-xp-mode))

(setq auth-sources '("~/.authinfo.gpg"))

(add-hook 'prog-mode-hook 'hs-minor-mode)

(use-package rainbow-delimiters
  :ensure t
  :hook 'prog-mode-hook)

(require 'projectile)
(defun start-web-server-in-project ()
    "Start a simple Python web server in root directory of current project."
    (interactive)
    (projectile-run-async-shell-command-in-root "python3 -m http.server"))

(use-package treemacs
    :ensure t
    :defer t
    :commands (treemacs))

(use-package treemacs-projectile
	:after (treemacs projectile)
	:ensure t)

(define-minor-mode writing-mode
	"Minor mode for writing text in a distraction-free environment."
	:lighter "Writing"
	:init-value nil
	(if writing-mode
		(progn
			(if (member "Domine" (font-family-list))
				(setq-local writing--family "Domine")
				(setq-local writing--family "Times New Roman"))
			(setq-local face-remapping-alist
				`((default
					  :background "#ffffff"
					  :foreground "#000000"
					  :family ,writing--family
					  :height 140)))
			;; (setq-local face-remapping-alist
			;; 	(append face-remapping-alist
			;; 		 '((mode-line (:height 1))
			;; 		 (mode-line-inactive (:height 1)))))
			(olivetti-mode 1)
			(line-number-mode -1)
			(setq-local writing--mode-line-format mode-line-format)
			(setq-local mode-line-format nil)
			(when (bound-and-true-p centaur-tabs-mode)
				(centaur-tabs-local-mode)
				(message "toggled")))
		(buffer-face-mode -1)
		(kill-local-variable 'face-remapping-alist)
		(olivetti-mode -1)
		(setq-local mode-line-format writing--mode-line-format)))

(use-package markdown-mode
  :mode ("\\.md\\'" . markdown-mode)
  :init (setq markdown-command "pandoc"))

(use-package exec-path-from-shell
    :init
    ;; Login, non-interactive: skips interactive-only setup (prompt theme,
    ;; completion, etc.) that isn't needed just to read PATH/MANPATH.
    ;; PATH-affecting exports therefore live in ~/.zprofile, not ~/.zshrc.
    (setq exec-path-from-shell-arguments '("-l"))
    :config
    (exec-path-from-shell-initialize))

(use-package envrc
:hook (after-init . envrc-global-mode))

(defun center-and-newline (text)
      "Insert the provided TEXT, center and newline."
      (insert text)
      (center-line)
      (insert "\n"))

(defun bendomine/create-splash-screen()
	(read-only-mode -1)
	(erase-buffer)

	(set-fill-column (window-body-width nil))

	(let* (
              (height (- (window-body-height nil) 1))
              (offset 10)
              (vertical-padding (- (/ height 2) offset)))
		(insert-char ?\n vertical-padding))

	(center-and-newline "+---------------------------------------------------------+")
	(center-and-newline "| 8888888888888b     d888       d8888 .d8888b.  .d8888b.  |")
	(center-and-newline "| 888       8888b   d8888      d88888d88P  Y88bd88P  Y88b |")
	(center-and-newline "| 888       88888b.d88888     d88P888888    888Y88b.      |")
	(center-and-newline "| 8888888   888Y88888P888    d88P 888888        \"Y888b.   |")
	(center-and-newline "| 888       888 Y888P 888   d88P  888888           \"Y88b. |")
	(center-and-newline "| 888       888  Y8P  888  d88P   888888    888      \"888 |")
	(center-and-newline "| 888       888   \"   888 d8888888888Y88b  d88PY88b  d88P |")
	(center-and-newline "| 8888888888888       888d88P     888 \"Y8888P\"  \"Y8888P\"  |")
	(center-and-newline "+---------------------------------------------------------+")

	(insert "\n")

	(center-and-newline "Customized by Ben Domine")
	(insert "\n\n")

	(insert-text-button "Open config file" 'action (lambda (_) (config)) 'follow-link t)
	(center-line) (insert "\n\n")
	;; (local-set-key (kbd "c") (lambda (_) (config)))

	(insert-text-button "Create org document" 'action (lambda (_)
                                                          (let ((buffer (generate-new-buffer "New org document")))
                                                              (switch-to-buffer buffer)
                                                              (org-mode))) 'follow-link t)
	(center-line) (insert "\n\n")
	(insert-text-button "New journal entry" 'action (lambda (_) (org-roam-dailies-capture-today nil "j")) 'follow-link t)
	;; (local-set-key (kbd "j") (lambda (_) (org-roam-dailies-capture-today nil "j")))
	
	(center-line) (insert "\n")

	(setq mode-line-format nil)
	(setq cursor-type nil)
	(setq horizontal-scroll-bar nil)
	(setq vertical-scroll-bar nil)

	(read-only-mode 1)
	(buffer-disable-undo))

(defun bendomine/splash-screen ()
    "Display my custom splash screen."
    (interactive)

    (let ((new-buffer (get-buffer-create "*Splash Screen*")))
        (with-current-buffer new-buffer
            (bendomine/create-splash-screen))

        (switch-to-buffer new-buffer)
        (when (bound-and-true-p centaur-tabs-mode) (if (or centaur-tabs-mode centaur-tabs-local-mode) (centaur-tabs-local-mode)))
        (message "")))

(use-package dashboard
  :ensure t
  :config
  (dashboard-setup-startup-hook)
  (setq dashboard-center-content t
	dashboard-vertically-center-content t
	dashboard-icon-type 'nerd-icons
	dashboard-startup-banner 'logo-braille
	dashboard-set-heading-icons bendomine/nerd-icons-enabled
	dashboard-set-file-icons bendomine/nerd-icons-enabled
	dashboard-navigation-cycle t
	dashboard-banner-ascii (propertize "+---------------------------------------------------------+\n| 8888888888888b     d888       d8888 .d8888b.  .d8888b.  |\n| 888       8888b   d8888      d88888d88P  Y88bd88P  Y88b |\n| 888       88888b.d88888     d88P888888    888Y88b.      |\n| 8888888   888Y88888P888    d88P 888888        \"Y888b.   |\n| 888       888 Y888P 888   d88P  888888           \"Y88b. |\n| 888       888  Y8P  888  d88P   888888    888      \"888 |\n| 888       888   \"   888 d8888888888Y88b  d88PY88b  d88P |\n| 8888888888888       888d88P     888 \"Y8888P\"  \"Y8888P\"  |\n+---------------------------------------------------------+" 'face '(:foreground black))
	dashboard-startup-banner 'ascii
	dashboard-items '((projects . 8)
			  (recents  . 5))
	dashboard-startupify-list '(dashboard-insert-banner
				    dashboard-insert-newline
				    dashboard-insert-banner-title
				    dashboard-insert-newline
				    dashboard-insert-navigator
				    dashboard-insert-newline
				    dashboard-insert-init-info
				    dashboard-insert-newline
				    dashboard-insert-items)
	initial-buffer-choice (lambda () (get-buffer-create dashboard-buffer-name))))

  ;; Format: "(icon title help action face prefix suffix)"
  (defun bendomine/dashboard-navigator-buttons ()
    "Build `dashboard-navigator-buttons', using nerd-icons glyphs only
when `bendomine/nerd-icons-enabled' is non-nil."
    `(;; First line
      ((,(if bendomine/nerd-icons-enabled
             (nerd-icons-faicon "nf-fa-gears" :height 1.1 :v-adjust 0.0)
           "")
        "Config"
        "Open config"
        (lambda (&rest _) (config))
        nil
        ""
        "")
       (,(if bendomine/nerd-icons-enabled
             (nerd-icons-mdicon "nf-md-backup_restore" :height 1.1 :v-adjust 0.0)
           "")
        "Restore"
        "Restore session"
        (lambda (&rest _) (desktop-read))
        nil
        ""
        ""))))
  (setq dashboard-navigator-buttons (bendomine/dashboard-navigator-buttons))

(defun bendomine/dashboard-resize (frame)
  "Redraw the dashboard so it stays centered when FRAME is resized."
  (when (string= (buffer-name (window-buffer (frame-selected-window frame)))
                 dashboard-buffer-name)
    (dashboard-open)))

(add-hook 'window-size-change-functions #'bendomine/dashboard-resize)

(use-package emacs-everywhere
  :ensure t
  :defer t)

(use-package helpful
  :ensure t
  :commands (helpful-callable helpful-variable helpful-key))

(use-package ess
  :ensure t
  :mode (("\\.R\\'" . R-mode) ("\\.r\\'" . R-mode)))

(defun xkcd ()
  "Get the latest xkcd comic and insert at point."
  (interactive)
  (let* ((data (with-current-buffer (url-retrieve-synchronously "https://xkcd.com/info.0.json")
		 ;; Get response from xkcd info page
		 (goto-char (point-min))
		 (re-search-forward "\n\n")
		 (prog1
	    (buffer-substring (point) (point-max))
	(kill-buffer (current-buffer)))))

	 ;; Extract url of latest comic’s image
	 (url (alist-get 'img (json-parse-string data :object-type 'alist)))

	 ;; Request and extract image data, trying with _2x
	 (url-2x (s-replace ".png" "_2x.png" url))
	 (image-data (with-current-buffer (url-retrieve-synchronously url-2x)
		       (goto-char (point-min))
		       (re-search-forward "\n\n")
		       (prog1
			 (buffer-substring (point) (point-max))
		       (kill-buffer (current-buffer)))))

	 (image (create-image image-data 'png t)))
    (insert-image image)))

;; Enable Evil
(use-package evil
  :init
  (setq evil-want-integration t) ;; This is optional since it's already set to t by default.
  (setq evil-want-keybinding nil) ;; Required for evil-collection to work properly
  (setq evil-want-C-u-scroll t)   ;; Allow C-u to scroll up like in Vim
  (setq evil-want-C-i-jump t)     ;; Allow C-i to jump forward like in Vim
  :config
  (evil-mode 1))

(use-package evil-collection
  :after evil
  :ensure t
  :config
  (evil-collection-init))

(use-package evil-commentary
  :config
  (evil-commentary-mode))

(use-package general
  :ensure t
  :config
  ;; Tell general to integrate with Evil
  (general-evil-setup t)

  ;; Create a custom definer for your leader keys
  (general-create-definer my-leader-def
			  :states '(normal visual insert emacs)
			  :keymaps 'override
			  :prefix "SPC"
			  ;; This allows you to use Alt+Space as the leader in insert mode
			  :non-normal-prefix "M-SPC") 

  ;; Now define your keybindings using your new definer
  (my-leader-def
   "SPC" 'execute-extended-command ;; SPC SPC for M-x
   "."   'find-file
   ","   'consult-buffer
   "s"   'save-buffer
   "c"   '(:ignore t :which-key "code")
   "cc"  'compile

   ;; Latex commands
   "l"   '(:ignore t :which-key "latex")
   "lx"  'org-latex-preview
   "lv"  'org-toggle-inline-images

   ;; File commands
   "f"   '(:ignore t :which-key "file")
   "ff"  'find-file
   "fs"  'save-buffer

   ;; Editing commands
   "xh"  'mark-whole-buffer

   ;; Buffer commands
   "b"   '(:ignore t :which-key "buffer")
   "bb"  'consult-buffer
   "bi"  'ibuffer-other-window
   "bk"  'kill-buffer
   "bd"  'evil-delete-buffer
   "br"  'revert-buffer-quick
   "bR"  'rename-buffer

   ;; Help commands
   "h"   '(:ignore t :which-key "describe")
   "hf"  'helpful-callable
   "hv"  'helpful-variable
   "hm"  'describe-mode
   "hk"  'helpful-key

   ;; Window commands
   "w"   '(:ignore t :which-key "window")
   "wc"  'delete-window
   "ww"  'delete-other-windows
   "wr"  'split-window-right
   "wd"  'split-window-below
   "wh"  'evil-window-left
   "wj"  'evil-window-down
   "wk"  'evil-window-up
   "wl"  'evil-window-right

   ;; Quit commands
   "q"   '(:ignore t :which-key "quit")
   "qr"  'restart-emacs
   "qq"  'save-buffers-kill-terminal

   ;; Magit commands
   "g"   '(:ignore t :which-key "magit")
   "gg"  'magit-status

   ;; Projectile commands
   "p"   '(:ignore t :which-key "projectile")
   "pp"  'projectile-switch-project
   "pf"  'projectile-find-file
   "pa"  'projectile-add-known-project
   "pw"  'start-web-server-in-project

   ;; Open commands
   "o"   '(:ignore t :which-key "open")
   "od"  'dirvish
   "ot"  'treemacs
   "oc"  'claude-code-ide-menu

   ;; Note commands
   "n"   '(:ignore t :which-key "notes")
   "nl"  'org-roam-buffer-toggle
   "nf"  'org-roam-node-find
   "ni"  'org-roam-node-insert
   "nd"  '(:keymap org-roam-dailies-map :package org-roam-dailies :which-key "dailies")

   ;; Tab commands
   "t"   '(:ignore t :which-key "tabs")
   "tt"  'tab-new
   "tc"  'tab-close
   "tr"  'tab-rename
   "tl"  'tab-next
   "th"  'tab-previous
   "tm" 'tab-move
   "t SPC" 'tab-switch))


(defmacro bendomine/override-def (&rest bindings)
  "Bind BINDINGS (alternating keys and definitions) above every other keymap.
Covers non-evil buffers via `general-override-mode-map' and every evil state
via its intercept maps, so evil-collection bindings cannot shadow them."
  `(progn
     (general-define-key :keymaps 'override ,@bindings)
     (general-define-key :keymaps 'override
                         :states '(normal visual insert emacs motion)
                         ,@bindings)))

(bendomine/override-def
 "M-j" #'avy-goto-char
 "M-o" #'ace-window)

(general-define-key
 "M-F" #'sp-forward-sexp
 "M-B" #'sp-backward-sexp)

(general-define-key
 "M-<up>"     #'swap-line-up
 "M-<down>"   #'swap-line-down
 "M-S-<up>"   #'duplicate-line
 "M-S-<down>" (lambda ()
                (interactive)
                (let ((col (current-column)))
                  (duplicate-line)
                  (forward-line 1)
                  (move-to-column col))))

(general-define-key "C-x C-b" #'ibuffer-other-window)

(general-define-key
 "C-s"   #'consult-line
 "C-x b" #'consult-buffer
 "C-M-l" #'consult-imenu
 "M-y"   #'consult-yank-pop)

(general-define-key
 "M-n" #'flymake-goto-next-error
 "M-p" #'flymake-goto-prev-error)

(general-define-key
 "C-<wheel-up>"   nil
 "C-<wheel-down>" nil)

(general-define-key :keymaps 'projectile-mode-map "C-c p" 'projectile-command-map)
(general-define-key :keymaps 'projectile-command-map "w" #'start-web-server-in-project)

(general-define-key
 :keymaps 'dirvish-mode-map
 "h"   #'dired-up-directory        ; So you can adjust `dired' bindings here
 "?"   #'dirvish-dispatch          ; [?] a helpful cheatsheet
 "a"   #'dirvish-setup-menu        ; [a]ttributes settings:`t' toggles mtime, `f' toggles fullframe, etc.
 "f"   #'dirvish-file-info-menu    ; [f]ile info
 "o"   #'dirvish-quick-access      ; [o]pen `dirvish-quick-access-entries'
 "s"   #'dirvish-quicksort         ; [s]ort flie list
 "r"   #'dirvish-history-jump      ; [r]ecent visited
 "l"   #'dired-find-file           ; [l]s command flags
 "v"   #'dirvish-vc-menu           ; [v]ersion control commands
 "*"   #'dirvish-mark-menu
 "y"   #'dirvish-yank-menu
 "N"   #'dirvish-narrow
 "^"   #'dirvish-history-last
 "TAB" #'dirvish-subtree-toggle
 "M-f" #'dirvish-history-go-forward
 "M-b" #'dirvish-history-go-backward
 "M-e" #'dirvish-emerge-menu)

;; Fix for dirvish-mode-map not being loaded
(require 'dirvish)
(evil-make-overriding-map dirvish-mode-map 'normal)

(general-define-key
 :keymaps 'vertico-map
 "C-j" #'vertico-next
 "C-k" #'vertico-previous)

(general-define-key
 :keymaps 'corfu-map
 ;; "TAB" #'corfu-next
 ;; "C-n" #'corfu-next
 ;; [tab] #'corfu-next
 ;; "C-p" #'corfu-previous
 ;; "S-TAB" #'corfu-previous
 ;; [backtab] #'corfu-previous
 "M-<backspace>" #'backward-kill-word
 "C-<backspace>" #'backward-kill-word
 ;; "ESC" #'corfu-quit
 )

(general-define-key :keymaps 'org-mode-map "C-c C-h" #'org-fold-all-reveal)
(my-leader-def :keymaps 'org-mode-map "ch" #'org-fold-all-reveal)
(general-define-key :keymaps 'org-babel-map "C-v" #'my/org-babel-execute-session)
(general-define-key :keymaps 'org-cdlatex-mode-map "C-(" #'begin-inline-math)
(general-define-key :keymaps 'org-cdlatex-mode-map "M-E" #'begin-inline-math)

(with-eval-after-load 'org-roam-dailies
  (general-define-key
   :keymaps 'org-roam-dailies-map
   "Y" #'org-roam-dailies-capture-yesterday
   "T" #'org-roam-dailies-capture-tomorrow))

(general-define-key :keymaps 'emmet-mode-keymap "TAB" #'emmet-expand-line)

(general-define-key
 :states 'normal
 "j"  #'evil-next-visual-line
 "k"  #'evil-previous-visual-line
 "gj" #'evil-next-line
 "gk" #'evil-previous-line)

(general-create-definer my-sexp-def
  :states '(normal visual)
  :prefix "-")

(my-sexp-def
 "f"  'sp-forward-sexp
 "b"  'sp-backward-sexp
 "u"  'sp-backward-up-sexp
 "d"  'sp-down-sexp
 "s"  'sp-forward-slurp-sexp
 "S"  'sp-backward-slurp-sexp
 "x"  'sp-forward-barf-sexp
 "X"  'sp-backward-barf-sexp
 "("  'sp-wrap-round
 "["  'sp-wrap-square
 "{"  'sp-wrap-curly
 "r"  'sp-rewrap-sexp
 "U"  'sp-splice-sexp
 "k"  'sp-kill-sexp)

(which-key-add-key-based-replacements "-" "sexp")
