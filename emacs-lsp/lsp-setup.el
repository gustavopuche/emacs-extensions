;; -*- lexical-binding: nil; -*-
;;;;;;;;;;;;;;;;;;;
;; LSP Mode      ;;
;;;;;;;;;;;;;;;;;;;
(use-package irony :delight :ensure t)
(use-package dap-mode :delight :ensure t)
(use-package yasnippet :delight yas-minor-mode :ensure t)
(use-package flycheck :delight :ensure t)
(use-package flycheck-irony :delight :ensure t)
(use-package drag-stuff :delight :ensure t)
(use-package which-key :delight :ensure t)
(use-package js2-mode :delight :ensure t)

(require 'cl-lib)

(use-package lsp-mode
  :ensure t
  :hook ((perl-mode . lsp-deferred)
         (cperl-mode . lsp-deferred)
         (js-mode . lsp-deferred)
         (js2-mode . lsp-deferred)
         (js-ts-mode . lsp-deferred)
         (typescript-mode . lsp-deferred)
         (typescript-ts-mode . lsp-deferred)
         (tsx-ts-mode . lsp-deferred))
  :commands (lsp lsp-deferred)
  :custom
  ;; Explicitly point to your pnpm perlnavigator binary
  (lsp-perlnavigator-executable (expand-file-name "~/.local/share/pnpm/perlnavigator"))
  ;; Disable legacy JS/TS and Perl servers so ts7-native and PerlNavigator take over
  (lsp-disabled-clients '(ts-ls volar-api volar-doc volar-html perl-ls jsts-ls))
  ;; Enable Perl::Critic and Perl::Tidy
  (lsp-perlnavigator-perlcritic-enabled t)
  (lsp-perlnavigator-perltidy-enabled t)
  (lsp-perlnavigator-perlcritic-profile (expand-file-name "~/.perlcriticrc"))
  (lsp-perlnavigator-perltidy-profile (expand-file-name "~/.perltidyrc"))
  ;; Map Perl::Critic severity levels to Emacs diagnostics
  (lsp-perlnavigator-severity1 "error")
  (lsp-perlnavigator-severity2 "warning")
  (lsp-perlnavigator-severity3 "warning")
  (lsp-perlnavigator-severity4 "info")
  (lsp-perlnavigator-severity5 "hint")

  :config
  ;; Strip :inlineCompletion nil so TypeScript 7's Go LSP doesn't reject initialize
  (define-advice lsp--client-capabilities (:filter-return (caps) fix-ts7-inline-completion)
    "Remove (inlineCompletion . nil) from the textDocument alist for TypeScript 7."
    (let ((td (alist-get 'textDocument caps)))
      (when td
        (setf (alist-get 'textDocument caps)
              (assq-delete-all 'inlineCompletion (copy-alist td)))))
    caps)
  
  ;; Emmet add-on server
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection
                     (list (expand-file-name "~/.local/share/pnpm/emmet-ls") "--stdio"))
    :activation-fn (lsp-activate-on "html" "css" "scss" "less" "javascriptreact" "typescriptreact" "vue")
    :priority -1
    :add-on? t
    :server-id 'emmet-ls))

  ;; TypeScript 7's native Go LSP server
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection
                     (list (expand-file-name "~/.local/share/pnpm/tsc") "--lsp" "--stdio"))
    :activation-fn (lsp-activate-on "typescript" "typescriptreact" "javascript" "javascriptreact")
    :major-modes '(js-mode js2-mode js-ts-mode typescript-mode typescript-ts-mode tsx-ts-mode)
    :priority 10
    :server-id 'ts7-native)))

;; Optional, can run M-x lsp to start LSP manually
(use-package js2-mode
  :ensure t
  :mode "\\.js\\'"
  :hook ((js2-mode . subword-mode)
         (js2-mode . electric-pair-mode)
         (js2-mode . completion-preview-mode)))

;; Ensure Emacs can find pnpm binaries (needed if you launch GUI Emacs)
(let ((pnpm-bin (expand-file-name "~/.local/share/pnpm")))
  (setenv "PATH" (concat pnpm-bin path-separator (getenv "PATH")))
  (add-to-list 'exec-path pnpm-bin))

;; Start lsp-mode automatically in your web buffers
(add-hook 'html-mode-hook #'lsp-deferred)
(add-hook 'css-mode-hook #'lsp-deferred)
(add-hook 'web-mode-hook #'lsp-deferred)

(use-package lsp-ui :ensure t)
(use-package typescript-mode :ensure t)

;; Enable yasnippet
(yas-global-mode 1)

(setq gc-cons-threshold (* 100 1024 1024)
      read-process-output-max (* 1024 1024)
      treemacs-space-between-root-nodes nil
      company-idle-delay 0.0
      company-minimum-prefix-length 1
      lsp-idle-delay 0.1)  ;; clangd is fast

(with-eval-after-load 'lsp-mode
  (add-hook 'lsp-mode-hook #'lsp-enable-which-key-integration)
  (add-hook 'lsp-mode-hook (lambda()(toggle-truncate-lines 1)))
  (require 'dap-cpptools)
  (require 'helm-lsp)
  (yas-global-mode)
  (setq lsp-ui-doc-enable nil)
  (setq lsp-enable-on-type-formatting nil)
  (setq read-process-output-max (* 1024 1024)) ;; 1mb
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\Q5\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\W2\\'")
  (add-to-list 'lsp-file-watch-ignored-files "[/\\\\]\\.o\\'")
  (add-to-list 'lsp-file-watch-ignored-files "[/\\\\]\\.d\\'")
  (add-to-list 'lsp-file-watch-ignored-files "[/\\\\]\\.dt\\'")
  (add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
  )

(with-eval-after-load 'lsp-treemacs
  ;; Set to 'right if your main treemacs is 'left, or 'left if it is 'right
  (setq lsp-treemacs-symbols-position-params
        '((side . right) (slot . 2) (window-width . 35))))

(use-package dap-mode
  :after lsp-mode
  :config
  (dap-auto-configure-mode 1)

  ;; Load the JavaScript/Node.js debug adapter module
  (require 'dap-node)
  ;; Optional: uncomment below if you also want browser debugging
  ;; (require 'dap-chrome)
  (require 'dap-firefox)
  (setq dap-firefox-debug-program
	`("node" ,(expand-file-name "~/.emacs.d/.extension/vscode/firefox-devtools.vscode-firefox-debug/extension/dist/adapter.bundle.js")))

  ;; Automatically open the dap-hydra control menu when a breakpoint is hit
  (add-hook 'dap-stopped-hook
            (lambda (_arg) (call-interactively #'dap-hydra)))


  (dap-register-debug-template
   "Firefox::Debug Local HTML"
   (list :type "firefox"
	 :request "launch"
	 :reAttach t
	 :firefoxExecutable "/usr/bin/firefox-esr"
	 :file "/home/gus/dev/javascript/square/index.html"
	 :name "Firefox::Debug Local HTML")))

(add-hook 'c-mode-hook 'lsp)
(add-hook 'c++-mode-hook 'lsp)
(add-hook 'sh-mode-hook 'lsp)
(add-hook 'perl-mode-hook 'lsp)
(add-hook 'js-mode-hook 'lsp)

(setq lsp-clangd-binary-path "/usr/bin/clangd-20")
(setq lsp-clients-clangd-args '("--background-index" "--clang-tidy"))

(eval-after-load 'flycheck
  '(add-hook 'flycheck-mode-hook #'flycheck-irony-setup))
;;------------------------------------------------------------------------------
;; Auto insertion of headers
(autoload 'cpp-auto-include/namespace-qualify-file "cpp-auto-include"
  "Explicitly qualify uses of the standard library with their namespace(s)." t)
(autoload 'cpp-auto-include/ensure-includes-for-file "cpp-auto-include"
  "Auto-insert #include line(s) required for the current buffer." t)
(autoload 'cpp-auto-include/ensure-includes-for-current-line "cpp-auto-include"
  "Auto-insert #include line(s) required for the current line." t)
(eval-after-load 'cc-mode
  '(bind-keys :map c++-mode-map
              ("C-c q" . cpp-auto-include/namespace-qualify-file)
              ("C-c i" . cpp-auto-include/ensure-includes-for-file)
              ("C-c o" . cpp-auto-include/ensure-includes-for-current-line)))

;;------------------------------------------------------------------------------

;; Fixes isearch mode cancelled when moving mouse.
(put 'dap-tooltip-mouse-motion 'isearch-scroll t)
(put 'handle-switch-frame 'isearch-scroll t)

(setq lsp-ui-doc-enable nil
      lsp-ui-sideline-enable nil)

;; Disable incons in header line.
(setq lsp-headerline-breadcrumb-icons-enable nil)

(provide 'lsp-setup)
