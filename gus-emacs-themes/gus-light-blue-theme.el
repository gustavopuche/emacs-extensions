;;; gus-light-blue-theme.el --- Custom theme for faces -*- lexical-binding: nil; -*-

;; Copyright (C) 2011-2020 Free Software Foundation, Inc.

;; Author: Gustavo Puche <gustavo.puche@gmail.com>

;; This file is part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Extracted from the settings in oneonone.el by Drew Adams.

;;; Code:

(deftheme gus-light-blue
  "Face colors utilizing a light blue background.")

(let* ((class '((class color) (min-colors 89)))
       (256color (eq (display-color-cells (selected-frame)) 256))
       (background          "LightBlue")
       (current-line (if 256color "#121212" "#14151E"))
       (block-background (if 256color "#262626" "#1F2232"))
       (aqua		    "#00ecff")
       (black		    "#000000")
       (blue		    "#4f97d7")
       (coral		    "coral")
       (cyan		    "cyan")
       (green		    "ForestGreen")
       (lime		    "lime green")
       (magenta		    "#a31db1")
       (orange		    "#ffbb88")
       (pink		    "#ffd2ff")
       (purple		    "#c397d8")
       (red		    "#f2241f")
       (sandy		    "sandy brown")
       (violet		    "#b9c6ff")
       (yellow		    "#ffff33")
       (yellow-dark	    "yellow")
       (white		    "#ffffff")
       (selection	    "#ffaa00")
       (foreground	    "#eaeaea")
       (comment		    "Firebrick")
       (executable	    "#ffa0aa")
       (directory	    yellow)
       (modified	    "gold")
       (alert		    "light pink")
       (constant	    "lightyellow")
       (keyword		    "tomato")
       (inactive	    "navajo white")
       (function	    "purple")
       (string              "orange red")
       (current-line-number keyword)
       (type pink)
       (variable            "dodger blue")
       (mode-line-bg "light salmon")
       (mode-line-fg "dark green")
       (mode-line-buffer-fg "blue4")
       (mode-line-inactive-bg "gray90")
       (powerline-inactive1-fg "gray11")
       (powerline-inactive2-fg "gray20")
       (section-highlight      aqua)
       (warning pink)

       ;; Ediff colors.
       (bg1		    "#292b2e")
       (bg2		    "#212026")
       (bg3		    "#100a14")
       (bg4		    "#0a0814")
       (aqua-bg		    "#293235")
       (green-bg	    "#293235")
       (red-bg		    "#3c2a2c")
       (blue-bg		    "#293239")
       (yellow-bg	    "#32322c"))

  (custom-theme-set-faces
   'gus-light-blue

   ;; rainbow-delimiters
   `(rainbow-delimiters-depth-1-face ((,class(:foreground ,red))))
   `(rainbow-delimiters-depth-2-face ((,class(:foreground ,orange))))
   `(rainbow-delimiters-depth-3-face ((,class(:foreground ,yellow))))
   `(rainbow-delimiters-depth-4-face ((,class(:foreground ,cyan))))
   `(rainbow-delimiters-depth-5-face ((,class(:foreground ,green))))
   `(rainbow-delimiters-depth-6-face ((,class(:foreground "magenta"))))
   `(rainbow-delimiters-depth-7-face ((,class(:foreground ,coral))))
   `(rainbow-delimiters-depth-8-face ((,class(:foreground ,violet))))
   `(rainbow-delimiters-depth-9-face ((,class(:foreground "wheat"))))
   `(rainbow-delimiters-base-error-face ((,class(:weight bold :foreground ,red))))
   `(rainbow-delimiters-unmatched-face  ((,class(:foreground ,red :weight bold :inverse-video t))))
   `(rainbow-delimiters-mismatched-face ((,class(:weight bold))))
   ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
   
   `(default ((,class (:background ,background :foreground "black"))))
   `(cursor ((,class (:background "red"))))
   `(fringe ((,class (:background ,background))))
   ;; Highlighting faces
   `(highlight ((,class (:background ,section-highlight :foreground "black"))))
   `(highlight-numbers-number ((,class (:foreground ,white))))
   `(region ((,class (:background "MediumAquamarine"))))
   `(secondary-selection ((,class (:background ,white :foreground "black"))))
   `(isearch ((,class (:background "green" :foreground "Black"))))
   `(lazy-highlight ((,class (:background "dark turquoise"))))
   `(query-replace ((,class (:inherit isearch :background ,white :foreground "black"))))
   `(match ((,class (:background "SkyBlue"))))
   `(header-line ((,class (:foreground ,keyword :background nil))))
   ;; Escape and prompt faces
   `(escape-glyph ((,class (:background "gold" :foreground "blue" :box (:line-width 1 :color "blue" :style released-button)))))
   `(homoglyph ((,class (:background "gold" :foreground "blue" :box (:line-width 1 :color "blue" :style released-button)))))
   ;; Font lock faces
   `(font-lock-builtin-face ((,class (:foreground "#b35caf"))))
   `(font-lock-commen-face ((,class (:foreground ,comment))))
   `(font-lock-commen-delimiter-face ((,class (:foreground ,comment))))
   `(font-lock-doc-face ((,class (:foreground ,comment))))
   `(font-lock-constant-face ((,class (:foreground "deep pink"))))
   `(font-lock-function-name-face ((,class (:foreground ,function))))
   `(font-lock-keyword-face ((,class (:foreground ,keyword))))
   `(font-lock-punctuation-face ((,class (:foreground "magenta"))))
   `(font-lock-string-face ((,class (:foreground ,string))))
   `(font-lock-type-face ((,class (:foreground "#ffff33"))))
   `(font-lock-variable-name-face ((,class (:foreground ,variable))))
   `(font-lock-warning-face ((,class (:foreground "orange red" :weight bold))))
   '(hi-yellow ((t (:background "yellow" :foreground "black"))))
   '(hi-pink ((t (:background "pink" :foreground "black"))))
   '(hi-green ((t (:background "green" :foreground "black"))))
   '(hi-blue ((t (:background "DeepSkyBlue" :foreground "black"))))
   '(lsp-face-highlight-read ((t (:background "green" :foreground "black"))))
   '(lsp-face-highlight-textual ((t (:background "yellow" :foreground "black"))))
   '(lsp-face-highlight-write ((t (:background "red" :foreground "black"))))


   ;; dired.
   `(dired-directory ((t (:bold t :foreground ,directory :weight bold))))
   `(dired-header ((t (:bold t :foreground ,yellow-dark :weight bold))))
   `(diredp-dir-name ((t (:bold t :background nil :foreground ,directory :weight bold))))
   `(diredp-dir-priv ((t (:bold t :background nil :foreground ,directory :weight bold))))

   ;; helm.
   `(helm-lsp-diag-warning ((t (:foreground ,warning :weight bold))))
   `(helm-source-header ((t (:foreground ,keyword))))
   `(helm-swoop-line-number-face ((t (:foreground ,green))))
   `(helm-etags-file ((t (:foreground ,cyan))))
   `(helm-gtags-file ((t (:foreground ,cyan))))
   `(helm-selection ((t (:background ,orange :foreground ,white))))
   `(helm-selection-line ((t (:background ,yellow :foreground ,black))))
   `(helm-buffer-size ((,class (:foreground ,pink))))
   `(helm-buffer-process ((,class (:foreground ,directory))))
   `(helm-buffer-file ((,class (:foreground ,directory))))
   `(helm-ff-executable ((,class (:foreground ,executable))))
   `(helm-ff-file-extension ((,class (:foreground ,yellow))))
   `(helm-ff-directory ((,class (:foreground ,directory))))
   `(helm-ff-dotted-directory ((,class (:foreground ,directory))))
   `(helm-moccur-buffer ((,class (:foreground ,function))))
   `(helm-swoop-target-line-block-face ((,class (:foreground ,"black" :background ,"yellow"))))
   `(helm-swoop-target-line-face ((,class (:background ,"yellow" :foreground ,"black"))))
   `(helm-swoop-target-word-face ((,class (:background ,"yellow" :foreground ,"black"))))

   ;; js2-mode
   `(js2-external-variable ((,class (:foreground ,yellow))))
   `(js2-private-function-call ((,class (:foreground ,variable))))
   `(js2-private-member ((,class (:foreground ,alert))))
   
   ;; magit.
   `(magit-diff-file-heading-selection ((,class (:foreground ,yellow))))
   `(magit-diff-hunk-heading ((,class (:foreground ,white))))
   `(magit-diff-hunk-heading-selection ((,class (:foreground ,yellow))))
   `(magit-diffstat-removed ((,class (:foreground ,pink))))
   `(magit-filename ((,class (:foreground ,yellow))))
   `(magit-header-line ((,class (:foreground ,white))))
   `(magit-branch-local ((,class (:foreground ,variable))))
   `(magit-branch-remote ((,class (:foreground ,green))))
   `(magit-section-heading ((,class (:foreground ,yellow))))
   `(magit-tag ((,class (:foreground ,keyword))))
   `(magit-section-highlight ((,class (:background ,section-highlight))))

   ;; treemacs.
   `(treemacs-git-modified-face ((,class (:foreground ,modified))))
   `(treemacs-git-ignored-face ((,class (:foreground ,pink))))
   `(treemacs-fringe-indicator-face ((,class (:foreground ,directory))))
   `(treemacs-directory-face ((,class (:foreground ,directory))))
   `(treemacs-all-the-icons-file-face ((,class (:foreground ,keyword))))
   `(treemacs-all-the-icons-root-face ((,class (:foreground ,green))))
   `(treemacs-root-face ((,class (:foreground ,black))))

   `(error ((,class (:foreground ,alert))))

   ;; lsp
   `(lsp-ui-peek-highlight ((,class (:foreground ,white :background ,selection))))
   `(lsp-face-highlight-read ((,class (:foreground ,white :background ,coral))))
   `(lsp-face-highlight-write ((,class (:foreground ,white :background ,sandy))))
   `(lsp-face-highlight-textual ((,class (:foreground ,white :background ,orange))))
   `(lsp-headerline ((,class (:inherit mode-line :foreground ,orange :background,black))))
   `(lsp-headerline-breadcrumb-deprecated-face ((,class (:inherit lsp-headerline :foreground ,keyword :bold t :weight bold :height 1.20))))
   `(lsp-headerline-breadcrumb-path-error-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-path-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-path-hint-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-path-info-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-path-warning-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-project-prefix-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face))))
   `(lsp-headerline-breadcrumb-separator-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face :foreground ,green))))
   `(lsp-headerline-breadcrumb-symbols-error-face ((,class (:inherit lsp-headerline-breadcrumb-deprecated-face :foreground ,variable))))
   `(lsp-headerline-breadcrumb-symbols-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-error-face))))
   `(lsp-headerline-breadcrumb-symbols-hint-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-error-face))))
   `(lsp-headerline-breadcrumb-symbols-info-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-error-face))))
   `(lsp-headerline-breadcrumb-symbols-warning-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-error-face))))
   `(lsp-headerline-breadcrumb-unknown-project-prefix-face ((,class (:inherit lsp-headerline-breadcrumb-symbols-error-face))))
   
   ;;flycheck.
   `(flycheck-fringe-warning ((t (:foreground ,yellow :weight bold))))
   `(flycheck-error ((t (:underline (:color ,red :style wave :position wave) :background ,background))))
   `(flycheck-info ((t (:underline (:color ,green :style wave :position wave) :background ,background))))
   `(flycheck-warning ((t (:underline (:color ,warning :style wave :position wave) :background ,background))))

   ;; compilation colors.
   `(compilation-error ((t (:foreground ,warning :weight bold))))
   `(compilation-warning ((t (:foreground ,warning :weight bold))))

   ;; line number colors
   `(line-number ((t (:family "CPMono_v07" :98 height))))
   `(line-number-current-line ((,class (:foreground ,current-line-number))))
   
   ;; mode & power line
   `(mode-line ((t (:bold t :background ,mode-line-bg :foreground ,mode-line-fg box: nil))))
   `(mode-line-active ((t (:bold t :background ,mode-line-bg  :box nil))))
   `(mode-line-buffer-id ((t (:bold t :foreground ,mode-line-buffer-fg :box nil))))
   `(mode-line-inactive ((t (:bold t :background ,mode-line-inactive-bg :foreground ,powerline-inactive1-fg : :box nil))))
   `(powerline-active1 ((t (:background ,powerline-inactive1-fg :foreground ,white))))
   `(powerline-active2 ((t (:background ,powerline-inactive2-fg :foreground ,white))))
   `(powerline-inactive1 ((t (:background ,powerline-inactive1-fg :foreground ,background))))
   `(powerline-inactive2 ((t (:background ,powerline-inactive2-fg :foreground ,background))))

   ;; Compilation faces
   `(next-error ((,class (:inherit region :background "SkyBlue"))))

   ;; which-hey.
   `(which-key-group-description-face ((t (:foreground ,yellow :weight bold))))

   '(vc-annotate-face-383a42 ((t (:background "gray" :foreground "black"))))))
   
(provide-theme 'gus-light-blue)

;;; gus-light-blue-theme.el ends here
