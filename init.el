;; Editor: Richard Jaeho Hur

;; Tokyo night color codes
;;---------
;; #1a1b26
;; #71799d
;; #a9b1d6
;; #9099c0
;; #b4f9f8
;; #73daca
;; #ff9e64
;; #bb9af7
;; #9aa5ce
;; #f7768e
;; #e0af68
;;---------
;; #13141c
;; #232434
;; #454b63
;; #5a4a78
;; #2f5953
;; #587a7a
;;---------

;; Dracula color codes (https://draculatheme.com/contribute)
;;----------------------------------------------------------
;; Background   | #1e1f29 | hsl(235,27%,16%)  | 30 31 41
;; Current Line | #44475a | hsl(232,14%,31%)  | 68 71 90
;; Foreground   | #f8f8f2 | hsl(60,30%,96%)   | 248 248 242
;; Comment      | #6272a4 | hsl(225,27%,51%)  | 98 114 164
;; Cyan         | #8be9fd | hsl(191,97%,77%)  | 139 233 253
;; Green        | #50fa7b | hsl(135,94%,65%)  | 80 250 123
;; Orange       | #ffb86c | hsl(31,100%,71%)  | 255 184 108
;; Pink         | #ff79c6 | hsl(326,100%,74%) | 255 121 198
;; Purple       | #bd93f9 | hsl(265,89%,78%)  | 189 147 249
;; Red          | #ff5555 | hsl(0,100%,67%)   | 255 85 85
;; Yellow       | #f1fa8c | hsl(65,92%,76%)   | 241 250 140
;;----------------------------------------------------------
;; #16171d
;; #23242f
;; #455073
;; #803c62
;; #277a3c
;; #45737d
;;----------------------------------------------------------

;; My favorite special characters: 🔥 🚀 ⚡ 🌙 🪐 ⭐ 👍 🦊 🐳 🌈 🍭
;; https://unicode-table.com/en/sets/top-emoji/

(setq with-pgtk (string-equal window-system "pgtk"))

(defun daftemacs/display-startup-time ()
  (message "Emacs loaded in %s with %d garbage collections."
           (format "%.2f seconds"
                   (float-time
                    (time-subtract after-init-time before-init-time)))
           gcs-done))
(add-hook 'emacs-startup-hook #'daftemacs/display-startup-time)

;;==============================================================================
;; Setup Frame and Font
;;==============================================================================

(defun setup-frame ()
  (menu-bar-mode -1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (set-frame-position (selected-frame) 0 0))

(defun setup-font ()
  ;; Input (https://input.djr.com/)
  ;; JetBrainsMono (https://www.jetbrains.com/lp/mono/, https://fonts.google.com/specimen/JetBrains+Mono)
  ;; Source Code Pro (https://github.com/adobe-fonts/source-code-pro)
  ;; Office Code Pro (https://github.com/nathco/Office-Code-Pro)
  ;; Menlo (https://github.com/hbin/top-programming-fonts)
  ;; IBM 3270 (https://github.com/rbanffy/3270font)
  ;; Hack (https://github.com/source-foundry/Hack)
  ;; Plus Jakarta Sans (https://github.com/tokotype/PlusJakartaSans)
  ;; D2Coding (https://github.com/naver/d2codingfont)
  ;; NanumGothicCoding (https://github.com/naver/nanumfont/blob/master/README.md)
  ;;(print (font-family-list))
  (cond
   ((string-equal system-type "gnu/linux") ;; Font path: ~/.local/share/fonts
    (progn
      ;; default
      (if with-pgtk
          (set-face-attribute 'default nil :width 'normal :height 100 :family "JetBrains Mono")
        (set-face-attribute 'default nil :width 'normal :height 102 :family "JetBrains Mono"))
      ;;(if with-pgtk
      ;;    (set-face-attribute 'default nil :height 100 :family "Input Mono Narrow")
      ;;  (set-face-attribute 'default nil :height 102 :family "Input Mono Narrow"))
      ;;(if with-pgtk
      ;;    (set-face-attribute 'default nil :height 94 :family "Source Code Pro")
      ;;  (set-face-attribute 'default nil :height 95 :family "Source Code Pro"))
      ;;(set-face-attribute 'default nil :height 95 :family "Office Code Pro")
      ;;(set-face-attribute 'default nil :height 95 :family "Office Code Pro D")
      ;;(set-face-attribute 'default nil :height 95 :family "Menlo")
      ;;(set-face-attribute 'default nil :height 95 :family "Hack")
      ;;(set-face-attribute 'default nil :height 95 :family "FiraCode")
      ;;(set-face-attribute 'default nil :height 100 :family "monospace")
      ;;(set-face-attribute 'default nil :height 95 :family "D2Coding")
      ;;(set-face-attribute 'default nil :height 105 :family "IBM 3270")
      ;;(set-face-attribute 'default nil :height 100 :family "Inconsolata")
      ;;(set-face-attribute 'default nil :height 95 :family "FreeMono")
      ;;(set-face-attribute 'default nil :height 115 :family "Ubuntu Mono")

      ;; variable-pitch
      (if with-pgtk
          (set-face-attribute 'variable-pitch nil :height 100 :family "JetBrains Mono")
        (set-face-attribute 'variable-pitch nil :height 102 :family "JetBrains Mono"))
      ;;(if with-pgtk
      ;;    (set-face-attribute 'variable-pitch nil :height 100 :family "Input Sans Narrow")
      ;;  (set-face-attribute 'variable-pitch nil :height 102 :family "Input Sans Narrow"))
      ;;(if with-pgtk
      ;;    (set-face-attribute 'variable-pitch nil :height 100 :family "Plus Jakarta Sans")
      ;;  (set-face-attribute 'variable-pitch nil :height 102 :family "Plus Jakarta Sans"))
      ;;
      ))
   ((string-equal system-type "darwin") ;; Font path: ~/Library/Fonts
    (progn
      ;; default
      (set-face-attribute 'default nil :width 'normal :height 120 :family "JetBrains Mono")
      ;;(set-face-attribute 'default nil :height 120 :family "Input Mono Narrow")
      ;;(set-face-attribute 'default nil :height 120 :family "Source Code Pro")
      ;;(set-face-attribute 'default nil :height 120 :family "Office Code Pro")
      ;;(set-face-attribute 'default nil :height 120 :family "Office Code Pro D")
      ;;(set-face-attribute 'default nil :height 115 :family "Menlo")
      ;;(set-face-attribute 'default nil :height 115 :family "Hack")
      ;;(set-face-attribute 'default nil :height 115 :family "FiraCode")
      ;;(set-face-attribute 'default nil :height 115 :family "monospace")
      ;;(set-face-attribute 'default nil :height 115 :family "D2Coding")
      ;;(set-face-attribute 'default nil :height 125 :family "IBM 3270")

      ;; variable-pitch
      (set-face-attribute 'variable-pitch nil :height 120 :family "JetBrains Mono")
      ;;(set-face-attribute 'variable-pitch nil :height 120 :family "Input Sans Narrow")
      ;;(set-face-attribute 'variable-pitch nil :height 120 :family "Plus Jakarta Sans")
      )))

  ;; To resolve the problem that cells of a table on Org mode containing Hangul are broken
  ;; https://crazia.tistory.com/entry/Emacs-24x-%EB%B2%84%EC%A0%BC-%ED%95%9C%EA%B8%80-%ED%8F%B0%ED%8A%B8-%EC%84%A4%EC%A0%95-orgmode-%EC%9D%98-%ED%95%9C%EA%B8%80-%ED%85%8C%EC%9D%B4%EB%B8%94-%EA%B9%A8%EC%A7%80%EC%A7%80-%EC%95%8A%EA%B2%8C-%EB%B3%B4%EC%9D%B4%EA%B8%B0
  (set-fontset-font t 'hangul (font-spec :name "D2Coding"))
  ;;(set-fontset-font t 'hangul (font-spec :name "NanumGothicCoding"))
  (cond
   ((string-equal system-name "DaftZ13-KJP-CachyOS")
    (setq face-font-rescale-alist
          '((".*hiragino.*" . 1.2)
            ("D2Coding" . 1.2)
            ("NanumGothicCoding" . 1.2))))
   ((string-equal system-name "a17962")
    (setq face-font-rescale-alist
          '((".*hiragino.*" . 1.24)
            ("D2Coding" . 1.24)
            ("NanumGothicCoding" . 1.24))))
   (t
    (setq face-font-rescale-alist
          '((".*hiragino.*" . 1.2)
            ("D2Coding" . 1.2)
            ("NanumGothicCoding" . 1.2)))))
  )

(when (display-graphic-p)
  (setup-frame)
  (setup-font))

;;==============================================================================
;; Info Messages
;;==============================================================================

(message "      _        __ _")
(message "     | |      / _| |")
(message "   __| | __ _| |_| |_ ___ _ __ ___   __ _  ___ ___ ")
(message "  / _` |/ _` |  _| __/ _ \\ '_ ` _ \\ / _` |/ __/ __|")
(message " | (_| | (_| | | | ||  __/ | | | | | (_| | (__\\__ \\")
(message "  \\__,_|\\__,_|_|  \\__\\___|_| |_| |_|\\__,_|\\___|___/\n")
(message "Version: %s" (replace-regexp-in-string "\n" "" (emacs-version)))
(message "Repository: %s %s" emacs-repository-version emacs-repository-branch)

(if (and (fboundp 'native-comp-available-p)
         (native-comp-available-p))
    (message "Native compilation: Enabled")
  (message "Native compilation: Disabled"))

(if with-pgtk
    (message "PGTK: Enabled")
  (message "PGTK: Disabled"))

(message "GDK_SCALE: %s" (getenv "GDK_SCALE"))

(if (functionp 'json-serialize)
    (message "Native JSON: Enabled")
  (message "Native JSON: Disabled"))

(message "system-type: %s" system-type)
(message "system-name: %s" system-name)
(message "window-system: %s" window-system)
(message "user-login-name: %s" user-login-name)
(message "user-init-file: %s" user-init-file)
(message "user-emacs-directory: %s" user-emacs-directory)

;;==============================================================================
;; init-base
;;==============================================================================

(load-file "~/.emacs.d/init-base.el")
(require 'init-base)

(setq default-input-method "korean-hangul")
(setq desktop-save-mode t)

;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Uniquify.html
;;(setq uniquify-separator "/")
(setq uniquify-buffer-name-style 'post-forward)

(setenv "MANWIDTH" "72")

;;==============================================================================
;; Packages
;;==============================================================================

(require 'package)
(setq package-archives `(("gnu" . "http://elpa.gnu.org/packages/")
                         ("nongnu" . "http://elpa.nongnu.org/nongnu/")
                         ("melpa" . "http://melpa.org/packages/")))

;; Added by Package.el.  This must come before configurations of
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; You may delete these explanatory comments.
(package-initialize)

(message "package-archives: %s" package-archives)

;; Install use-package
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
(require 'use-package)
(setq use-package-always-ensure t)

;; Ahead-of-time native compilation when installing a package
(when (and (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (setq package-native-compile t))

;;==============================================================================
;; Custom Set Variables
;;==============================================================================

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(inhibit-startup-screen t)
 '(initial-frame-alist '((fullscreen . maximized)))
 '(org-file-apps
   '((auto-mode . emacs) ("\\.mm\\'" . default)
     ("\\.x?html?\\'" . default) ("\\.pdf\\'" . emacs)))
 '(package-selected-packages
   '(ag all-the-icons arxiv-mode auto-complete biblio burly centaur-tabs
        centered-cursor-mode cmake-mode command-log-mode company-box
        company-fuzzy company-restclient company-statistics
        consult-gumshoe counsel-at-point counsel-projectile cuda-mode
        dap-mode dashboard deadgrep devdocs devdocs-browser diff-hl
        dim-line-numbers dir-treeview-themes dirvish disk-usage docker
        docker-compose-mode dockerfile-mode doom-modeline doom-themes
        dumb-jump ein elfeed-tube-mpv elisp-demos emeld emureader
        exec-path-from-shell filldent find-file-in-project fish-mode
        flash flx flycheck focus fretboard fzf gnu-indent
        google-c-style gptel gptel-magit graphviz-dot-mode gt
        hackernews-modern haskell-mode helm-ag helm-company helm-emoji
        helm-lsp helm-rg helpful hide-mode-line
        highlight-indent-guides highlight-indentation howdoyou
        i3wm-config-mode ibuffer-projectile ibuffer-vc imenu-list
        importmagic json-mode json-reformat keyfreq ligature lsp-ivy
        lsp-pyright lsp-ui lua-mode magic-latex-buffer magit-popup magit-stats
        markdown-mode md4rd minibar mixed-pitch multi-vterm
        neato-graph-bar neotree nerd-icons-completion nerd-icons-dired
        nerd-icons-ibuffer nerd-icons-ivy-rich nov nyan-mode
        objc-font-lock obsidian occurx-mode openwith org-autolist
        org-bullets org-present org-re-reveal org-table-highlight
        org-tree-slide page-break-lines pdf-tools peep-dired
        persp-gumshoe pip-requirements pretty-hydra proced-narrow
        py-autopep8 pyvenv qml-mode rainbow-delimiters redacted rg
        rich-minority ripgrep rust-mode selected-window-contrast
        spell-fu string-utils swift-mode texfrag
        trailing-newline-indicator treemacs-magit treemacs-nerd-icons
        treemacs-perspective treemacs-projectile typescript-mode
        ultra-scroll undo-tree vdiff-magit vlf vundo wgrep-ag
        wgrep-deadgrep yasnippet yeetube ztree))
 '(package-vc-selected-packages
   '((helm-ag :url "https://github.com/emacsattic/helm-ag.git"))))

;;==============================================================================
;; Custom faces for Tokyo night theme
;;==============================================================================

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(centaur-tabs-default ((t (:background "#13141c" :foreground "#a9b1d6"))))
 '(centaur-tabs-selected ((t (:background "#454b63" :foreground "#a9b1d6"))))
 '(centaur-tabs-selected-modified ((t (:background "#454b63" :foreground "#f7768e"))))
 '(centaur-tabs-unselected ((t (:background "#13141c" :foreground "#9099c0"))))
 '(centaur-tabs-unselected-modified ((t (:background "#13141c" :foreground "#b33939"))))
 '(diff-hl-change ((t (:foreground "#b4f9f8" :background "#b4f9f8"))))
 '(diff-hl-delete ((t (:foreground "#f7768e" :background "#f7768e"))))
 '(diff-hl-insert ((t (:foreground "#73daca" :background "#73daca"))))
 '(dir-treeview-control-mouse-face ((t (:foreground "#1a1b26" :background "#9aa5ce"))))
 '(dir-treeview-label-mouse-face ((t (:foreground "#1a1b26" :background "#73daca"))))
 '(dir-treeview-select-face ((t (:background "#9099c0"))))
 '(dir-treeview-start-dir-face ((t (:foreground "#1a1b26" :background "#bb9af7"))))
 '(doom-modeline-buffer-modified ((t (:inherit (warning bold) :foreground "#f7768e" :background unspecified))))
 '(ediff-current-diff-A ((t (:background "#5a4a78"))))
 '(ediff-current-diff-B ((t (:background "#2f5953"))))
 '(ediff-current-diff-C ((t (:background "#587a7a"))))
 '(ediff-even-diff-A ((t (:background "#454b63"))))
 '(ediff-even-diff-B ((t (:background "#454b63"))))
 '(ediff-even-diff-C ((t (:background "#454b63"))))
 '(ediff-fine-diff-A ((t (:foreground "#1a1b26" :background "#bb9af7"))))
 '(ediff-fine-diff-B ((t (:foreground "#1a1b26" :background "#73daca"))))
 '(ediff-fine-diff-C ((t (:foreground "#1a1b26" :background "#b4f9f8"))))
 '(ediff-odd-diff-A ((t (:background "#454b63"))))
 '(ediff-odd-diff-B ((t (:background "#454b63"))))
 '(ediff-odd-diff-C ((t (:background "#454b63"))))
 '(ein:basecell-input-area-face ((t (:extend t :background "#232434"))))
 '(fringe ((t (:background "#1a1b26"))))
 '(header-line ((t (:background "#232434"))))
 '(markdown-bold-face ((t (:foreground "#7dcfff" :inherit bold))))
 '(markdown-header-delimiter-face ((t (:foreground "#616161" :height 0.9))))
 '(markdown-header-face-1 ((t (:height 1.6 :foreground "#ff757f" :weight extra-bold :inherit markdown-header-face))))
 '(markdown-header-face-2 ((t (:height 1.4 :foreground "#e0af67" :weight extra-bold :inherit markdown-header-face))))
 '(markdown-header-face-3 ((t (:height 1.2 :foreground "#9ece6a" :weight extra-bold :inherit markdown-header-face))))
 '(markdown-header-face-4 ((t (:height 1.15 :foreground "#7dcfff" :weight bold :inherit markdown-header-face))))
 '(markdown-header-face-5 ((t (:height 1.1 :foreground "#7aa2f7" :weight bold :inherit markdown-header-face))))
 '(markdown-header-face-6 ((t (:height 1.05 :foreground "#bb9af7" :weight semi-bold :inherit markdown-header-face))))
 '(markdown-link-face ((t (:foreground "#bb9af7" :inherit link))))
 '(markdown-list-face ((t (:foreground "#a9b1d6" :inherit markdown-markup-face))))
 '(md4rd--greentext-face ((((type graphic) (background dark)) :background unspecified :foreground "#73daca") (((type graphic) (background light)) :background unspecified :foreground "#73daca") (t :background unspecified :foreground "#73daca")))
 '(minimap-active-region-background ((t (:background "#13141c" :extend t))))
 '(minimap-current-line-face ((t (:background "#0189cc" :extend t))))
 '(minimap-font-face ((default :family "JetBrains Mono" :height 30)))
 '(mode-line ((t (:background "#454b63"))))
 '(org-level-1 ((t (:inherit outline-1 :height 1.25))))
 '(org-level-2 ((t (:inherit outline-2 :height 1.15))))
 '(org-level-3 ((t (:inherit outline-3 :height 1.1))))
 '(org-level-4 ((t (:inherit outline-4 :height 1.05))))
 '(org-tree-slide-heading-level-1-init ((t (:inherit outline-1 :height 1.25))))
 '(org-tree-slide-heading-level-2-init ((t (:inherit outline-2 :height 1.15))))
 '(org-tree-slide-heading-level-3-init ((t (:inherit outline-3 :height 1.1))))
 '(org-tree-slide-heading-level-4-init ((t (:inherit outline-4 :height 1.05))))
 '(show-paren-match ((((class color)) :foreground unspecified :background "#454b63" :weight bold) (t :weight bold))))
(setq daftemacs/color--ring-bell "#f7768e")

;;;;==============================================================================
;;;; Custom faces for Dracula theme
;;;;==============================================================================
;;
;;(custom-set-faces
;; ;; custom-set-faces was added by Custom.
;; ;; If you edit it by hand, you could mess it up, so be careful.
;; ;; Your init file should contain only one such instance.
;; ;; If there is more than one, they won't work right.
;; '(centaur-tabs-default ((t (:background "#16171d" :foreground "#f8f8f2"))))
;; '(centaur-tabs-selected ((t (:background "#455073" :foreground "#f8f8f2"))))
;; '(centaur-tabs-selected-modified ((t (:background "#455073" :foreground "#ff5555"))))
;; '(centaur-tabs-unselected ((t (:background "#16171d" :foreground "#6272a4"))))
;; '(centaur-tabs-unselected-modified ((t (:background "#16171d" :foreground "#b33939"))))
;; '(diff-hl-change ((t (:foreground "#8be9fd" :background "#8be9fd"))))
;; '(diff-hl-delete ((t (:foreground "#ff5555" :background "#ff5555"))))
;; '(diff-hl-insert ((t (:foreground "#50fa7b" :background "#50fa7b"))))
;; '(dir-treeview-control-mouse-face ((t (:foreground "#1e1f29" :background "#bd93f9"))))
;; '(dir-treeview-label-mouse-face ((t (:foreground "#1e1f29" :background "#50fa7b"))))
;; '(dir-treeview-select-face ((t (:background "#6272a4"))))
;; '(dir-treeview-start-dir-face ((t (:foreground "#1e1f29" :background "#ff79c6"))))
;; '(doom-modeline-buffer-modified ((t (:inherit (warning bold) :foreground "#ff5555" :background unspecified))))
;; '(ediff-current-diff-A ((t (:background "#803c62"))))
;; '(ediff-current-diff-B ((t (:background "#277a3c"))))
;; '(ediff-current-diff-C ((t (:background "#45737d"))))
;; '(ediff-even-diff-A ((t (:background "#455073"))))
;; '(ediff-even-diff-B ((t (:background "#455073"))))
;; '(ediff-even-diff-C ((t (:background "#455073"))))
;; '(ediff-fine-diff-A ((t (:foreground "#1e1f29" :background "#ff79c6"))))
;; '(ediff-fine-diff-B ((t (:foreground "#1e1f29" :background "#50fa7b"))))
;; '(ediff-fine-diff-C ((t (:foreground "#1e1f29" :background "#8be9fd"))))
;; '(ediff-odd-diff-A ((t (:background "#455073"))))
;; '(ediff-odd-diff-B ((t (:background "#455073"))))
;; '(ediff-odd-diff-C ((t (:background "#455073"))))
;; '(ein:basecell-input-area-face ((t (:extend t :background "#23242f"))) t)
;; '(fringe ((t (:background "#1e1f29"))))
;; '(header-line ((t (:background "#23242f"))))
;; '(markdown-bold-face  ((t (:foreground "#7dcfff" :inherit bold))))
;; '(markdown-header-delimiter-face ((t (:foreground "#616161" :height 0.9))))
;; '(markdown-header-face-1 ((t (:height 1.6  :foreground "#ff757f" :weight extra-bold :inherit markdown-header-face))))
;; '(markdown-header-face-2 ((t (:height 1.4  :foreground "#e0af67" :weight extra-bold :inherit markdown-header-face))))
;; '(markdown-header-face-3 ((t (:height 1.2  :foreground "#9ece6a" :weight extra-bold :inherit markdown-header-face))))
;; '(markdown-header-face-4 ((t (:height 1.15 :foreground "#7dcfff" :weight bold :inherit markdown-header-face))))
;; '(markdown-header-face-5 ((t (:height 1.1  :foreground "#7aa2f7" :weight bold :inherit markdown-header-face))))
;; '(markdown-header-face-6 ((t (:height 1.05 :foreground "#bb9af7" :weight semi-bold :inherit markdown-header-face))))
;; '(markdown-list-face ((t (:foreground "#a9b1d6" :inherit markdown-markup-face))))
;; '(markdown-link-face ((t (:foreground "#bb9af7" :inherit link))))
;; '(md4rd--greentext-face ((((type graphic) (background dark)) :background unspecified :foreground "#50fa7b") (((type graphic) (background light)) :background unspecified :foreground "#50fa7b") (t :background unspecified :foreground "#50fa7b")))
;; '(minimap-active-region-background ((t (:background "#16171d" :extend t))))
;; '(minimap-current-line-face ((t (:background "#0189cc" :extend t))))
;; '(minimap-font-face ((default :family "JetBrains Mono" :height 30)))
;; '(mode-line ((t (:background "#455073"))))
;; '(org-level-1 ((t (:inherit outline-1 :height 1.25))))
;; '(org-level-2 ((t (:inherit outline-2 :height 1.15))))
;; '(org-level-3 ((t (:inherit outline-3 :height 1.1))))
;; '(org-level-4 ((t (:inherit outline-4 :height 1.05))))
;; '(org-tree-slide-heading-level-1-init ((t (:inherit outline-1 :height 1.25))))
;; '(org-tree-slide-heading-level-2-init ((t (:inherit outline-2 :height 1.15))))
;; '(org-tree-slide-heading-level-3-init ((t (:inherit outline-3 :height 1.1))))
;; '(org-tree-slide-heading-level-4-init ((t (:inherit outline-4 :height 1.05))))
;;(setq daftemacs/color--ring-bell "#ff5555")

;;==============================================================================
;; tramp
;;==============================================================================

(require 'tramp)

;; How to speed up TRAMP?
;; https://www.gnu.org/software/emacs/manual/html_node/tramp/Frequently-Asked-Questions.html
(setq remote-file-name-inhibit-cache nil) ;; Set remote-file-name-inhibit-cache to nil if remote files are not independently updated outside TRAMP’s control.
(setq vc-ignore-dir-regexp
      (format "\\(%s\\)\\|\\(%s\\)"
              vc-ignore-dir-regexp
              tramp-file-name-regexp))
(setq vc-handled-backends '(SVN Git))
(setq tramp-verbose 2)

;;==============================================================================
;; string-utils
;;==============================================================================

(use-package string-utils)

;;==============================================================================
;; transient
;;==============================================================================

(use-package transient)

;;==============================================================================
;; flx
;;==============================================================================

(use-package flx)

;;==============================================================================
;; visual-fill-column
;;
;; https://github.com/joostkremers/visual-fill-column
;;==============================================================================

(use-package visual-fill-column)

;;==============================================================================
;; trailing-newline-indicator
;;
;; https://github.com/saulotoledo/trailing-newline-indicator
;;==============================================================================

(use-package trailing-newline-indicator
  :init
  (global-trailing-newline-indicator-mode 1))

;;==============================================================================
;; helpful
;;
;; https://github.com/Wilfred/helpful
;;==============================================================================

(use-package helpful
  :config
  (setq counsel-describe-function-function #'helpful-callable)
  (setq counsel-describe-variable-function #'helpful-variable))

;;==============================================================================
;; elisp-demos
;;
;; https://github.com/xuchunyang/elisp-demos
;;==============================================================================

(use-package elisp-demos
  :config
  (advice-add 'describe-function-1 :after #'elisp-demos-advice-describe-function-1)
  (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update))

;;==============================================================================
;; buffer-focus-hook
;;
;; https://github.com/mschuldt/buffer-focus-hook
;;==============================================================================

(use-package buffer-focus-hook
  :load-path "custom-packages/buffer-focus-hook")

;;==============================================================================
;; buffer-focus
;;==============================================================================

(use-package buffer-focus
  :load-path "custom-packages/buffer-focus")

;;==============================================================================
;; buffer-move
;;==============================================================================

(use-package buffer-move
  :load-path "custom-packages/buffer-move")

;;==============================================================================
;; ace-window
;;==============================================================================

(use-package ace-window
  :config
  (setq aw-dispatch-when-more-than 4
        aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))

  (defun aw-select-previous (mode-line &optional action)
    "Return a selected other window.
Amend MODE-LINE to the mode line for the duration of the selection."
    (setq aw-action action)
    (let ((start-window (selected-window))
          (previous-window-scope (cl-case aw-scope
                                   (visible 'visible)
                                   (global 'visible)
                                   (frame 'frame)))
          (wnd-list (aw-window-list))
          window)
      (setq window
            (cond ((<= (length wnd-list) 1)
                   (when aw-dispatch-always
                     (setq aw-action
                           (unwind-protect
                               (catch 'done
                                 (funcall aw-dispatch-function (read-char)))
                             (aw--done)))
                     (when (eq aw-action 'exit)
                       (setq aw-action nil)))
                   (or (car wnd-list) start-window))
                  ((and (<= (+ (length wnd-list) (if (aw-ignored-p start-window) 1 0))
                            aw-dispatch-when-more-than)
                        (not aw-dispatch-always)
                        (not aw-ignore-current))
                   (let ((wnd (previous-window nil nil previous-window-scope)))
                     (while (and (or (not (memq wnd wnd-list))
                                     (aw-ignored-p wnd))
                                 (not (equal wnd start-window)))
                       (setq wnd (previous-window wnd nil previous-window-scope)))
                     wnd))
                  (t
                   (let ((candidate-list
                          (mapcar (lambda (wnd)
                                    (cons (aw-offset wnd) wnd))
                                  wnd-list)))
                     (aw--make-backgrounds wnd-list)
                     (aw-set-mode-line mode-line)
                     ;; turn off helm transient map
                     (remove-hook 'post-command-hook 'helm--maybe-update-keymap)
                     (unwind-protect
                         (let* ((avy-handler-function aw-dispatch-function)
                                (avy-translate-char-function aw-translate-char-function)
                                (transient-mark-mode nil)
                                (res (avy-read (avy-tree candidate-list aw-keys)
                                               (if (and ace-window-display-mode
                                                        (null aw-display-mode-overlay))
                                                   (lambda (_path _leaf))
                                                 aw--lead-overlay-fn)
                                               aw--remove-leading-chars-fn)))
                           (if (eq res 'exit)
                               (setq aw-action nil)
                             (or (cdr res)
                                 start-window)))
                       (aw--done))))))
      (if aw-action
          (funcall aw-action window)
        window)))

  (defun ace-select-previous-window ()
    "Ace select window."
    (interactive)
    (aw-select-previous " Ace - Window"
                        #'aw-switch-to-window)))

;;==============================================================================
;; undo-tree
;;
;; https://www.emacswiki.org/emacs/UndoTree
;;==============================================================================

(use-package undo-tree
  :config
  (global-undo-tree-mode)
  (setq undo-tree-visualizer-timestamps t)
  (setq undo-tree-visualizer-diff t)
  ;; Prevent undo tree files from polluting your git repo
  ;; https://www.reddit.com/r/emacs/comments/tejte0/undotree_bug_undotree_files_scattering_everywhere/
  (setq undo-tree-auto-save-history nil)
  ;;(setq undo-tree-history-directory-alist
  ;;      `((".*" . ,(concat user-emacs-directory "undo-tree-history"))))
  )

;;==============================================================================
;; vundo
;;
;; https://github.com/casouri/vundo
;;==============================================================================

(use-package vundo
  :config
  (setq vundo-glyph-alist vundo-unicode-symbols))

;;==============================================================================
;; ultra-scroll
;;
;; https://github.com/jdtsmith/ultra-scroll
;;==============================================================================

(use-package ultra-scroll
  :vc (:url "https://github.com/jdtsmith/ultra-scroll") ; if desired (emacs>=v30)
  :init
  (setq scroll-conservatively 3 ; or whatever value you prefer, since v0.4
        scroll-margin 0)        ; important: scroll-margin>0 not yet supported
  :config
  (ultra-scroll-mode 1))

;;==============================================================================
;; exec-path-from-shell
;;
;; https://github.com/purcell/exec-path-from-shell
;;==============================================================================

(use-package exec-path-from-shell
  :config
  (when (memq window-system '(mac ns x pgtk))
    (exec-path-from-shell-initialize))
  (when (daemonp)
    (exec-path-from-shell-initialize)))

;;==============================================================================
;; Setting the default web browser
;;
;; http://ergoemacs.org/emacs/emacs_set_default_browser.html
;;==============================================================================

(defun browse-url-qutebrowser (url &optional new-window)
  "Ask the qutebrowser to load URL."
  (interactive (browse-url-interactive-arg "URL (qutebrowser): "))
  (setq url (browse-url-encode-url url))
  (let* ((process-environment (browse-url-process-environment)))
    (apply #'start-process
           (concat "qutebrowser " url) nil
           "qutebrowser"
           (list url))))

(when (string-equal system-type "gnu/linux")
  (defun browse-url-surf (url &optional new-window)
    "Ask the Surf web browser to load URL."
    (interactive (browse-url-interactive-arg "URL (Surf): "))
    (setq url (browse-url-encode-url url))
    (let* ((process-environment (browse-url-process-environment)))
      (apply #'start-process
             (concat "surf " url) nil
             "surf"
             (list url))))

  (defun browse-url-nyxt (url &optional new-window)
    "Ask the Nyxt web browser to load URL."
    (interactive (browse-url-interactive-arg "URL (Nyxt): "))
    (setq url (browse-url-encode-url url))
    (let* ((process-environment (browse-url-process-environment)))
      (apply #'start-process
             (concat "nyxt " url) nil
             "nyxt"
             (list url)))))

(if (string-equal system-type "gnu/linux")
    (setq browse-url-browser-function 'browse-url-qutebrowser))

;;==============================================================================
;; Setting the default app with an association
;;==============================================================================

(use-package openwith
  :config
  (openwith-mode t)
  (setq openwith-associations '(("\\.\\(?:ts\\|mxf\\|mpe?g\\|mov\\|mp4\\|avi\\|mkv\\|wmv\\)\\'" "mpv" (file))))

  ;; https://emacs.stackexchange.com/questions/17095/how-supress-dired-confirmation-of-large-file-for-specific-extensions
  (defvar daftemacs/ok-large-file-types
    (mapconcat 'car openwith-associations "\\|")
    "Regexp matching filenames which are definitely ok to visit,
even when the file is larger than `large-file-warning-threshold'.")
  (defun daftemacs/abort-if-file-too-large--check-ok-large-file-types (orig-fun size op-type filename &rest args)
    "If FILENAME matches `daftemacs/ok-large-file-types', do not abort."
    (unless (string-match-p daftemacs/ok-large-file-types filename)
      (apply orig-fun size op-type filename args)))
  (advice-add 'abort-if-file-too-large :around #'daftemacs/abort-if-file-too-large--check-ok-large-file-types))

;;==============================================================================
;; magit
;;==============================================================================

(use-package magit)

(use-package magit-popup)

(use-package magit-stats)

;; https://emacs.stackexchange.com/questions/3108/git-stage-the-current-file-visiting-buffer
(defun git-add-current-buffer ()
  "Call 'git add [current-buffer]'"
  (interactive)
  (let* ((buffile (buffer-file-name))
         (output (shell-command-to-string
                  (concat "git add " (buffer-file-name)))))
    (message (if (not (string= output ""))
                 output
               (concat "Added " buffile)))))

;;==============================================================================
;; all-the-icons
;;==============================================================================

(use-package all-the-icons
  :config
  (setq all-the-icons-scale-factor 1.0))

;;==============================================================================
;; nerd-icons
;;
;; https://github.com/ryanoasis/nerd-fonts
;;
;; Run 'nerd-icons-install-fonts' to install Nerd fonts.
;;==============================================================================

(use-package nerd-icons)

(use-package nerd-icons-completion
  :config
  (nerd-icons-completion-mode))

(use-package nerd-icons-dired
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-ibuffer
  :hook
  (ibuffer-mode . nerd-icons-ibuffer-mode))

;;==============================================================================
;; flash
;;
;; https://github.com/Prgebish/flash
;;==============================================================================

(use-package flash
  :commands (flash-jump flash-jump-continue
                        flash-treesitter)
  :bind ("s-j" . flash-jump)
  :custom
  (flash-multi-window t)
  :init
  ;; Evil integration (simple setup)
  (with-eval-after-load 'evil
    (require 'flash-evil)
    (flash-evil-setup t))  ; t = also set up f/t/F/T char motions
  :config
  ;; Search integration (labels during C-s, /, ?)
  (require 'flash-isearch)
  (flash-isearch-mode 1))

;;==============================================================================
;; page-break-lines
;;
;; https://github.com/purcell/page-break-lines
;;==============================================================================

(use-package page-break-lines)

;;==============================================================================
;; redacted
;;
;; https://github.com/bkaestner/redacted.el
;;==============================================================================

(use-package redacted)

;;==============================================================================
;; dim-line-numbers
;;
;; https://github.com/mkleehammer/dim-line-numbers
;;==============================================================================

(use-package dim-line-numbers
  :config
  (dim-line-numbers-mode 1))

;;==============================================================================
;; doom-themes
;;==============================================================================

(use-package doom-themes
  :custom
  ;; Global settings (defaults)
  (doom-themes-enable-bold t)   ; if nil, bold is universally disabled
  (doom-themes-enable-italic t) ; if nil, italics is universally disabled
  ;; for treemacs users
  (doom-themes-treemacs-theme "doom-atom") ; use "doom-colors" for less minimal icon theme
  ;; for neotree users
  (doom-themes-neotree-file-icons t)
  :config
  ;; Temporary solution: When trying to change the file name by pressing R
  ;; on a file in Emacs' treemacs, the message "face-spec-set-2: Face
  ;; inheritance results in inheritance cycle: gnus-group-news-low" appears
  ;; and does not work properly.
  (setcdr (assoc 'gnus-group-news-low-empty doom-themes-base-faces)
          '(:inherit 'gnus-group-mail-1-empty :weight 'normal))

  (load-file "~/.emacs.d/daft-doom-dracula-theme.el")
  (register-definition-prefixes "daft-doom-dracula-theme" '("daft-doom-dracula"))
  ;;(load-theme 'daft-doom-dracula t)
  (load-theme 'doom-tokyo-night t)

  ;; Enable flashing mode-line on errors
  (doom-themes-visual-bell-config)
  ;; Enable custom neotree theme (nerd-icons must be installed!)
  (doom-themes-neotree-config)
  ;; or for treemacs users
  (doom-themes-treemacs-config)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))

;; https://draculatheme.com/emacs/
;;(load-file "~/.emacs.d/dracula-theme.el")
;;(load-theme 'dracula t)

;;==============================================================================
;; Modeline
;;==============================================================================

(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :init
  ;; If non-nil, cause imenu to see `doom-modeline' declarations.
  ;; This is done by adjusting `lisp-imenu-generic-expression' to
  ;; include support for finding `doom-modeline-def-*' forms.
  ;; Must be set before loading doom-modeline.
  (setq doom-modeline-support-imenu t)

  ;; How tall the mode-line should be. It's only respected in GUI.
  ;; If the actual char height is larger, it respects the actual height.
  (cond
   ((string-equal system-type "darwin")
    (setq doom-modeline-height 25))
   ((string-equal system-type "gnu/linux")
    (cond
     ((string-equal system-name "DaftZ13-KJP-CachyOS")
      (setq doom-modeline-height 50))
     ((string-equal system-name "a17962")
      (setq doom-modeline-height 25))
     (t
      (if (string-equal (getenv "GDK_SCALE") "2")
          (if with-pgtk
              (setq doom-modeline-height 25)
            (setq doom-modeline-height 50))
        (setq doom-modeline-height 25))))))

  ;; How wide the mode-line bar should be. It's only respected in GUI.
  (setq doom-modeline-bar-width 4)

  ;; Whether to use hud instead of default bar. It's only respected in GUI.
  (setq doom-modeline-hud nil)

  ;; The limit of the window width.
  ;; If `window-width' is smaller than the limit, some information won't be
  ;; displayed. It can be an integer or a float number. `nil' means no limit."
  (setq doom-modeline-window-width-limit 85)

  ;; Override attributes of the face used for padding.
  ;; If the space character is very thin in the modeline, for example if a
  ;; variable pitch font is used there, then segments may appear unusually close.
  ;; To use the space character from the `fixed-pitch' font family instead, set
  ;; this variable to `(list :family (face-attribute 'fixed-pitch :family))'.
  (setq doom-modeline-spc-face-overrides nil)

  ;; How to detect the project root.
  ;; nil means to use `default-directory'.
  ;; The project management packages have some issues on detecting project root.
  ;; e.g. `projectile' doesn't handle symlink folders well, while `project' is unable
  ;; to handle sub-projects.
  ;; You can specify one if you encounter the issue.
  (setq doom-modeline-project-detection 'auto)

  ;; Determines the style used by `doom-modeline-buffer-file-name'.
  ;;
  ;; Given ~/Projects/FOSS/emacs/lisp/comint.el
  ;;   auto => emacs/l/comint.el (in a project) or comint.el
  ;;   truncate-upto-project => ~/P/F/emacs/lisp/comint.el
  ;;   truncate-from-project => ~/Projects/FOSS/emacs/l/comint.el
  ;;   truncate-with-project => emacs/l/comint.el
  ;;   truncate-except-project => ~/P/F/emacs/l/comint.el
  ;;   truncate-upto-root => ~/P/F/e/lisp/comint.el
  ;;   truncate-all => ~/P/F/e/l/comint.el
  ;;   truncate-nil => ~/Projects/FOSS/emacs/lisp/comint.el
  ;;   relative-from-project => emacs/lisp/comint.el
  ;;   relative-to-project => lisp/comint.el
  ;;   file-name => comint.el
  ;;   file-name-with-project => FOSS|comint.el
  ;;   buffer-name => comint.el<2> (uniquify buffer name)
  ;;
  ;; If you are experiencing the laggy issue, especially while editing remote files
  ;; with tramp, please try `file-name' style.
  ;; Please refer to https://github.com/bbatsov/projectile/issues/657.
  (setq doom-modeline-buffer-file-name-style 'auto)

  ;; Whether display icons in the mode-line.
  ;; While using the server mode in GUI, should set the value explicitly.
  (setq doom-modeline-icon t)

  ;; Whether display the icon for `major-mode'. It respects option `doom-modeline-icon'.
  (setq doom-modeline-major-mode-icon t)

  ;; Whether display the colorful icon for `major-mode'.
  ;; It respects `nerd-icons-color-icons'.
  (setq doom-modeline-major-mode-color-icon t)

  ;; Whether display the icon for the buffer state. It respects option `doom-modeline-icon'.
  (setq doom-modeline-buffer-state-icon t)

  ;; Whether display the modification icon for the buffer.
  ;; It respects option `doom-modeline-icon' and option `doom-modeline-buffer-state-icon'.
  (setq doom-modeline-buffer-modification-icon t)

  ;; Whether display the lsp icon. It respects option `doom-modeline-icon'.
  (setq doom-modeline-lsp-icon t)

  ;; Whether display the time icon. It respects option `doom-modeline-icon'.
  (setq doom-modeline-time-icon t)

  ;; Whether display the live icons of time.
  ;; It respects option `doom-modeline-icon' and option `doom-modeline-time-icon'.
  (setq doom-modeline-time-live-icon t)

  ;; Whether to use an analogue clock svg as the live time icon.
  ;; It respects options `doom-modeline-icon', `doom-modeline-time-icon', and `doom-modeline-time-live-icon'.
  (setq doom-modeline-time-analogue-clock t)

  ;; The scaling factor used when drawing the analogue clock.
  (setq doom-modeline-time-clock-size 0.7)

  ;; Whether to use unicode as a fallback (instead of ASCII) when not using icons.
  (setq doom-modeline-unicode-fallback nil)

  ;; Whether display the buffer name.
  (setq doom-modeline-buffer-name t)

  ;; Whether highlight the modified buffer name.
  (setq doom-modeline-highlight-modified-buffer-name t)

  ;; When non-nil, mode line displays column numbers zero-based.
  ;; See `column-number-indicator-zero-based'.
  (setq doom-modeline-column-zero-based t)

  ;; Specification of \"percentage offset\" of window through buffer.
  ;; See `mode-line-percent-position'.
  (setq doom-modeline-percent-position '(-3 "%p"))

  ;; Format used to display line numbers in the mode line.
  ;; See `mode-line-position-line-format'.
  (setq doom-modeline-position-line-format '("L%l"))

  ;; Format used to display column numbers in the mode line.
  ;; See `mode-line-position-column-format'.
  (setq doom-modeline-position-column-format '("C%c"))

  ;; Format used to display combined line/column numbers in the mode line. See `mode-line-position-column-line-format'.
  (setq doom-modeline-position-column-line-format '("%l:%c"))

  ;; Whether display the minor modes in the mode-line.
  (setq doom-modeline-minor-modes nil)

  ;; Whether display the selection information.
  (setq doom-modeline-selection-info t)

  ;; If non-nil, a word count will be added to the selection-info modeline segment.
  (setq doom-modeline-enable-word-count nil)

  ;; Major modes in which to display word count continuously.
  ;; Also applies to any derived modes. Respects `doom-modeline-enable-word-count'.
  ;; If it brings the sluggish issue, disable `doom-modeline-enable-word-count' or
  ;; remove the modes from `doom-modeline-continuous-word-count-modes'.
  (setq doom-modeline-continuous-word-count-modes '(markdown-mode gfm-mode org-mode))

  ;; Whether display the buffer position information.
  (setq doom-modeline-enable-buffer-position t)

  ;; Whether display the buffer encoding.
  (setq doom-modeline-buffer-encoding t)

  ;; Whether display the indentation information.
  (setq doom-modeline-indent-info nil)

  ;; Whether display the total line number。
  (setq doom-modeline-total-line-number nil)

  ;; Whether display the icon of vcs segment. It respects option `doom-modeline-icon'."
  (setq doom-modeline-vcs-icon t)

  ;; The maximum displayed length of the branch name of version control.
  (setq doom-modeline-vcs-max-length 15)

  ;; The function to display the branch name.
  (setq doom-modeline-vcs-display-function #'doom-modeline-vcs-name)

  ;; Alist mapping VCS states to their corresponding faces.
  ;; See `vc-state' for possible values of the state.
  ;; For states not explicitly listed, the `doom-modeline-vcs-default' face is used.
  (setq doom-modeline-vcs-state-faces-alist
        '((needs-update . (doom-modeline-warning bold))
          (removed . (doom-modeline-urgent bold))
          (conflict . (doom-modeline-urgent bold))
          (unregistered . (doom-modeline-urgent bold))))

  ;; Whether display the icon of check segment. It respects option `doom-modeline-icon'.
  (setq doom-modeline-check-icon t)

  ;; If non-nil, only display one number for check information if applicable.
  (setq doom-modeline-check-simple-format nil)

  ;; The maximum number displayed for notifications.
  (setq doom-modeline-number-limit 99)

  ;; Whether display the project name. Non-nil to display in the mode-line.
  (setq doom-modeline-project-name t)

  ;; Whether display the workspace name. Non-nil to display in the mode-line.
  (setq doom-modeline-workspace-name t)

  ;; Whether display the perspective name. Non-nil to display in the mode-line.
  (setq doom-modeline-persp-name t)

  ;; If non nil the default perspective name is displayed in the mode-line.
  (setq doom-modeline-display-default-persp-name nil)

  ;; If non nil the perspective name is displayed alongside a folder icon.
  (setq doom-modeline-persp-icon t)

  ;; Whether display the `lsp' state. Non-nil to display in the mode-line.
  (setq doom-modeline-lsp t)

  ;; Whether display the GitHub notifications. It requires `ghub' package.
  (setq doom-modeline-github nil)

  ;; The interval of checking GitHub.
  (setq doom-modeline-github-interval (* 30 60))

  ;; Whether display the modal state.
  ;; Including `evil', `overwrite', `god', `ryo' and `xah-fly-keys', etc.
  (setq doom-modeline-modal t)

  ;; Whether display the modal state icon.
  ;; Including `evil', `overwrite', `god', `ryo' and `xah-fly-keys', etc.
  (setq doom-modeline-modal-icon t)

  ;; Whether display the modern icons for modals.
  (setq doom-modeline-modal-modern-icon t)

  ;; When non-nil, always show the register name when recording an evil macro.
  (setq doom-modeline-always-show-macro-register nil)

  ;; Whether display the mu4e notifications. It requires `mu4e-alert' package.
  (setq doom-modeline-mu4e nil)
  ;; also enable the start of mu4e-alert
  ;;(mu4e-alert-enable-mode-line-display)

  ;; Whether display the gnus notifications.
  (setq doom-modeline-gnus t)

  ;; Whether gnus should automatically be updated and how often (set to 0 or smaller than 0 to disable)
  (setq doom-modeline-gnus-timer 2)

  ;; Wheter groups should be excludede when gnus automatically being updated.
  (setq doom-modeline-gnus-excluded-groups '("dummy.group"))

  ;; Whether display the IRC notifications. It requires `circe' or `erc' package.
  (setq doom-modeline-irc t)

  ;; Function to stylize the irc buffer names.
  (setq doom-modeline-irc-stylize 'identity)

  ;; Whether display the battery status. It respects `display-battery-mode'.
  (setq doom-modeline-battery t)

  ;; Whether display the time. It respects `display-time-mode'.
  (setq doom-modeline-time t)

  ;; Whether display the misc segment on all mode lines.
  ;; If nil, display only if the mode line is active.
  (setq doom-modeline-display-misc-in-all-mode-lines t)

  ;; Whether to display the remote host information.
  (setq doom-modeline-remote-host t)

  ;; The function to handle `buffer-file-name'.
  (setq doom-modeline-buffer-file-name-function #'identity)

  ;; The function to handle `buffer-file-truename'.
  (setq doom-modeline-buffer-file-truename-function #'identity)

  ;; Whether display the environment version.
  (setq doom-modeline-env-version t)
  ;; Or for individual languages
  (setq doom-modeline-env-enable-python t)
  (setq doom-modeline-env-enable-ruby t)
  (setq doom-modeline-env-enable-perl t)
  (setq doom-modeline-env-enable-go t)
  (setq doom-modeline-env-enable-elixir t)
  (setq doom-modeline-env-enable-rust t)

  ;; Change the executables to use for the language version string
  (setq doom-modeline-env-python-executable "python") ; or `python-shell-interpreter'
  (setq doom-modeline-env-ruby-executable "ruby")
  (setq doom-modeline-env-perl-executable "perl")
  (setq doom-modeline-env-go-executable "go")
  (setq doom-modeline-env-elixir-executable "iex")
  (setq doom-modeline-env-rust-executable "rustc")

  ;; What to display as the version while a new one is being loaded
  (setq doom-modeline-env-load-string "...")

  ;; By default, almost all segments are displayed only in the active window. To
  ;; display such segments in all windows, specify e.g.
  ;;(setq doom-modeline-always-visible-segments '(mu4e irc))

  ;; Hooks that run before/after the modeline version string is updated
  (setq doom-modeline-before-update-env-hook nil)
  (setq doom-modeline-after-update-env-hook nil))

;;(dracula-setup-modeline-format)

;; Custom visible bell
;; https://www.emacswiki.org/emacs/AlarmBell
(setq ring-bell-function
      (lambda ()
        (let ((orig-bg (face-background 'mode-line)))
          (set-face-background 'mode-line daftemacs/color--ring-bell)
          (run-with-idle-timer 0.1 nil
                               (lambda (bg) (set-face-background 'mode-line bg))
                               orig-bg))))

;;==============================================================================
;; nyan-mode
;;
;; https://github.com/TeMPOraL/nyan-mode
;;==============================================================================

(use-package nyan-mode
  :config
  (setq nyan-animate-nyancat nil
        nyan-wavy-trail nil
        nyan-bar-length 40)
  (nyan-mode 1))

;;==============================================================================
;; hide-mode-line
;;==============================================================================

(use-package hide-mode-line)

;;==============================================================================
;; minibar
;;
;; https://codeberg.org/akib/emacs-minibar
;;==============================================================================

(use-package minibar
  :config
  (minibar-mode +1)
  (cond
   ((string-equal system-type "darwin")
    (setq minibar-group-middle '(minibar-module-battery minibar-module-time)))
   ((string-equal system-type "gnu/linux")
    (defun daftemacs/minibar-module-temperature-on-ubuntu ()
      "Module for showing CPU temperature."
      (when (or (not minibar--module-temperature-cache)
                (>= (float-time
                     (time-since (cdr minibar--module-temperature-cache)))
                    minibar-module-temperature-cache-for))
        (setq
         minibar--module-temperature-cache
         (cons
          (let ((zone 1))
            (with-temp-buffer
              (insert-file-contents
               (car (file-expand-wildcards (format "/sys/devices/platform/coretemp.0/hwmon/hwmon*/temp%i_input" zone))))
              (let* ((temp (/ (string-to-number (buffer-string)) 1000))
                     (str (concat (int-to-string temp)
                                  (if (char-displayable-p ?°) "°" " ")
                                  "C")))
                (if (>= temp minibar-module-temperature-high-threshold)
                    (propertize
                     str 'face
                     (if (>=
                          temp
                          minibar-module-temperature-very-high-threshold)
                         'minibar-module-temperature-high-face
                       'minibar-module-temperature-very-high-face))
                  str))))
          (current-time))))
      (car minibar--module-temperature-cache))
    (cond
     ((string-equal system-name "DaftZ13-KJP-CachyOS")
      (setq minibar-group-middle '(minibar-module-cpu minibar-module-network-speeds minibar-module-battery minibar-module-time)))
     ((string-equal system-name "a17962")
      (setq minibar-group-middle '(minibar-module-cpu daftemacs/minibar-module-temperature-on-ubuntu minibar-module-network-speeds minibar-module-battery)))
     ((string-equal system-name "DaftUTM")
      (setq minibar-group-middle '(minibar-module-cpu minibar-module-network-speeds minibar-module-time)))))))

;;==============================================================================
;; selected-window-contrast
;;
;; https://codeberg.org/Anoncheg/selected-window-contrast
;;==============================================================================

(use-package selected-window-contrast
  :config
  (setopt selected-window-contrast-text-selected 0.7)
  (setopt selected-window-contrast-bg-selected nil)
  (setopt selected-window-contrast-text-others 0.35)
  (setopt selected-window-contrast-bg-others 0.7)

  ;;
  ;; Overriding 'selected-window-contrast-highlight-selected-window' in 'selected-window-contrast.el'
  ;;
  (defun selected-window-contrast-highlight-selected-window ()
    "Highlight not selected windows with a different background color."
    (let ((cbn (buffer-name (current-buffer)))
          (sw (selected-window)))
      ;; - not selected:
      (when selected-window-contrast-flag
        (walk-windows (lambda (w)
                        (unless (or (eq sw w)
                                    (eq cbn (buffer-name (window-buffer w))))
                          (with-selected-window w
                            (buffer-face-set 'default)
                            (selected-window-contrast-change-window
                             selected-window-contrast-bg-others
                             selected-window-contrast-text-others))))
                      -1)) ; -1 means to not include minibuffer

      ;; - selected:
      (when selected-window-contrast-flag
        (selected-window-contrast-change-window selected-window-contrast-bg-selected
                                                selected-window-contrast-text-selected))
      (if selected-window-contrast-cursor-flag
          (add-hook 'window-selection-change-functions
                    #'selected-window-contrast-mark-small-rectangle-temporary nil t)
        ;; else
        (remove-hook 'window-selection-change-functions
                     #'selected-window-contrast-mark-small-rectangle-temporary t))))

  (add-hook 'buffer-list-update-hook #'selected-window-contrast-highlight-selected-window)
  ;; - for case of call: $ emacsclient -c ~/file
  (add-hook 'server-after-make-frame-hook #'selected-window-contrast-highlight-selected-window))

;;==============================================================================
;; minimap
;;
;; https://github.com/dengste/minimap
;;==============================================================================

(use-package minimap
  :load-path "custom-packages/minimap"
  :config
  (setq minimap-window-location 'right
        minimap-update-delay 0.2
        minimap-enlarge-certain-faces 'always
        minimap-major-modes '(prog-mode
                              yaml-mode
                              org-mode
                              markdown-mode))

  (defun minimap-ignore-specific-buffers ()
    (or (string-match "*scratch" (buffer-name))
        (string-match "\s?\*ein" (buffer-name))))

  (when (boundp 'aw-ignored-buffers)
    (push minimap-buffer-name aw-ignored-buffers)))

;;==============================================================================
;; centaur-tabs
;;
;; https://github.com/ema2159/centaur-tabs
;;==============================================================================

(use-package centaur-tabs
  :demand
  :config
  (setq centaur-tabs-style "bar"
        centaur-tabs-set-bar 'under
        x-underline-at-descent-line t
        centaur-tabs-set-icons t
        centaur-tabs-icon-type 'nerd-icons
        centaur-tabs-gray-out-icons 'buffer
        centaur-tabs-set-modified-marker t
        centaur-tabs-modified-marker "🔥"
        centaur-tabs-set-close-button nil
        centaur-tabs-cycle-scope 'tabs
        centaur-tabs-show-navigation-buttons t
        centaur-tabs-down-tab-text " 🚀 "
        centaur-tabs-backward-tab-text ""
        centaur-tabs-forward-tab-text ""
        centaur-tabs-show-count t
        centaur-tabs-new-tab-text " ⭐ "
        ;; Workaround to avoid the malfunction in which the 'mouse-2' event was incorrectly fired when the left button of the mouse is clicked while using centaur-tabs with org-mouse.
        centaur-tabs-default-map
        (let ((map (make-sparse-keymap)))
          (define-key map (vector centaur-tabs-display-line 'mouse-1) 'centaur-tabs-do-select)
          (define-key map (vector centaur-tabs-display-line 'mouse-2) 'centaur-tabs-do-select)
          map))
  (cond
   ((string-equal system-type "darwin")
    (setq centaur-tabs-height 25)
    (setq centaur-tabs-bar-height 25))
   ((string-equal system-type "gnu/linux")
    (cond
     ((string-equal system-name "DaftZ13-KJP-CachyOS")
      (setq centaur-tabs-height 50)
      (setq centaur-tabs-bar-height 34))
     ((string-equal system-name "a17962")
      (setq centaur-tabs-height 25)
      (setq centaur-tabs-bar-height 25))
     (t
      (if (string-equal (getenv "GDK_SCALE") "2")
          (if with-pgtk
              (progn
                (setq centaur-tabs-height 25)
                (setq centaur-tabs-bar-height 25))
            (progn
              (setq centaur-tabs-height 50)
              (setq centaur-tabs-bar-height 34)))
        (progn
          (setq centaur-tabs-height 25)
          (setq centaur-tabs-bar-height 25)))))))
  (setq centaur-tabs-active-bar
        (centaur-tabs--make-xpm 'centaur-tabs-active-bar-face
                                2
                                centaur-tabs-bar-height))

  (centaur-tabs-headline-match)
  (centaur-tabs-mode t)

  ;; Projectile integration
  (centaur-tabs-group-by-projectile-project)

  (defun centaur-tabs-toggle-group-by ()
    "Toggle centaur tabs group by 'projectile project' or 'buffer group'."
    (interactive)
    (if (eq centaur-tabs-buffer-groups-function 'centaur-tabs-buffer-groups)
        (progn
          (message "Centaur tabs group by 'projectile project'.")
          (centaur-tabs-group-by-projectile-project))
      (progn
        (message "Centaur tabs group by 'buffer group'.")
        (centaur-tabs-group-buffer-groups))))

  ;;
  ;; A workaround to solve the problem of centaur-tabs bar disappearing in magit-status.
  ;;
  (defun daftemacs/magit-centaur-tabs-fix ()
    "Forces centaur-tabs to be visible in magit buffers by toggling local mode asynchronously."
    (centaur-tabs-local-mode -1)
    (centaur-tabs-buffer-update-groups))
  (add-hook 'magit-refresh-buffer-hook #'daftemacs/magit-centaur-tabs-fix)
  (add-hook 'magit-setup-buffer-hook #'daftemacs/magit-centaur-tabs-fix)

  ;;
  ;; Overriding 'centaur-tabs-buffer-tab-label' in 'centaur-tabs-functions.el'
  ;; Customize tabs label width with 'centaur-tabs-label-max-length'.
  ;;
  (setq centaur-tabs-label-max-length 30)
  (defun centaur-tabs-buffer-tab-label (tab)
    "Return a label for TAB.
That is, a string used to represent it on the tab bar."
    ;; Init tab style.
    ;; Render tab.
    (format " %s"
            (let ((bufname (if centaur-tabs--buffer-show-groups
                               (centaur-tabs-tab-tabset tab)
                             (buffer-name (car tab)))))
              (if (> centaur-tabs-label-fixed-length 0)
                  (centaur-tabs-truncate-string  centaur-tabs-label-fixed-length bufname)
                (if (and (> centaur-tabs-label-max-length 0) (< centaur-tabs-label-max-length (string-width bufname)))
                    (centaur-tabs-truncate-string centaur-tabs-label-max-length bufname)
                  bufname)))))

  ;;
  ;; Overriding 'centaur-tabs-buffer-groups' in 'centaur-tabs-functions.el'
  ;; Customize buffer groups.
  ;;
  (defun centaur-tabs-buffer-groups ()
    "`centaur-tabs-buffer-groups' control buffers' group rules.

    Group centaur-tabs with mode if buffer is derived from `eshell-mode' `emacs-lisp-mode' `dired-mode' `org-mode' `magit-mode'.
    All buffer name start with * will group to \"Emacs\".
    Other buffer group by `centaur-tabs-get-group-name' with project name."
    (list
     (cond
      ((string-equal "*" (substring (buffer-name) 0 1))
       "Emacs")
      ((or (string-match "magit-?[0-9a-zA-Z]*?: " (buffer-name))
           (string-match "COMMIT_EDITMSG" (buffer-name))
           (memq major-mode '(magit-process-mode
                              magit-status-mode
                              magit-diff-mode
                              magit-log-mode
                              magit-file-mode
                              magit-blob-mode
                              magit-blame-mode)))
       "Magit")
      ((derived-mode-p 'prog-mode)
       "Editing")
      ((derived-mode-p 'dired-mode)
       "Dired")
      ((memq major-mode '(helpful-mode
                          help-mode))
       "Help")
      ((memq major-mode '(org-mode
                          org-agenda-clockreport-mode
                          org-src-mode
                          org-agenda-mode
                          org-beamer-mode
                          org-indent-mode
                          org-bullets-mode
                          org-cdlatex-mode
                          org-agenda-log-mode
                          diary-mode))
       "OrgMode")
      (t
       (centaur-tabs-get-group-name (current-buffer))))))

  ;;
  ;; Overriding 'centaur-tabs-hide-tab' in 'centaur-tabs-functions.el'
  ;; Prevent the access to specified buffers.
  ;;
  (defun centaur-tabs-hide-tab (x)
    "Do no to show buffer X in tabs."
    (let ((name (format "%s" x)))
      (or
       ;; Current window is not dedicated window.
       (window-dedicated-p (selected-window))

       ;; Buffer name not match below blacklist.
       (string-prefix-p " *which-key" name)
       (string-prefix-p "*epc" name)
       (string-prefix-p "*helm" name)
       (string-prefix-p "*Helm" name)
       (string-prefix-p "*Compile-Log*" name)
       (string-prefix-p "*Backtrace*" name)
       (string-prefix-p "*Bufler*" name)
       (string-prefix-p "*Ibuffer*" name)
       (string-prefix-p "*lsp" name)
       (string-prefix-p "*LSP" name)
       (string-prefix-p "*company" name)
       (string-prefix-p "*Flycheck" name)
       (string-prefix-p "*tramp" name)
       (string-prefix-p " *Mini" name)
       (string-prefix-p "*help" name)
       (string-prefix-p "*straight" name)
       (string-prefix-p " *temp" name)
       (string-prefix-p "*Help" name)
       (string-prefix-p "*Process List" name)
       (string-prefix-p "*Register Preview" name)
       (string-prefix-p "*Calc" name)
       (string-prefix-p "*calculator" name)
       (string-prefix-p "*Ilist" name)
       (string-prefix-p "*Ediff" name)
       (string-prefix-p "*vterminal - dedicated" name)
       (string-match "\s?\*ein" (buffer-name)))))
  :hook
  (term-mode . centaur-tabs-local-mode)
  (calendar-mode . centaur-tabs-local-mode)
  (org-agenda-mode . centaur-tabs-local-mode)
  (helpful-mode . centaur-tabs-local-mode)
  :bind
  ("M-[" . centaur-tabs-backward)
  ("M-]" . centaur-tabs-forward)
  ("C-M-{" . centaur-tabs-move-current-tab-to-left)
  ("C-M-}" . centaur-tabs-move-current-tab-to-right)
  ("C-c t s" . centaur-tabs-counsel-switch-group)
  ("C-c t g" . centaur-tabs-toggle-group-by)
  ("C-c t k" . centaur-tabs-kill-all-buffers-in-current-group))

;;==============================================================================
;; dashboard
;;
;; https://github.com/emacs-dashboard/emacs-dashboard
;;==============================================================================

(use-package dashboard
  :config
  (setq initial-buffer-choice (lambda () (get-buffer-create "*dashboard*")))
  (setq dashboard-center-content t)
  (setq dashboard-set-heading-icons t)
  (setq dashboard-set-file-icons t)
  (setq dashboard-items '((recents . 10)
                          (bookmarks . 10)
                          (projects . 10)
                          (agenda . 10)
                          (registers . 10)))
  (setq dashboard-page-separator "\n\f\n") ;; This depends on page-break-lines.
  (dashboard-setup-startup-hook)
  (when (< (length command-line-args) 2)
    (add-hook 'emacs-startup-hook (lambda ()
                                    (switch-to-buffer dashboard-buffer-name)
                                    (set-buffer-modified-p nil)))))

;;==============================================================================
;; centered-window (The customized version)
;;
;; Based on https://github.com/anler/centered-window-mode
;;==============================================================================

(use-package centered-window
  :load-path "custom-packages/centered-window"
  :config
  (if with-pgtk
      (setq-default cwm-centered-window-width 200)
    (setq-default cwm-centered-window-width 180))

  (add-hook 'dashboard-after-initialize-hook #'(lambda ()
                                                 (centered-window-mode))))

;;==============================================================================
;; centered-cursor-mode
;;
;; https://github.com/andre-r/centered-cursor-mode.el
;;==============================================================================

(use-package centered-cursor-mode)

;;==============================================================================
;; which-key
;;
;; https://github.com/justbur/emacs-which-key
;;
;; 'which-key' should be loaded after loading 'centaur-tabs' in order to hide
;; centaur-tabs in which-key buffer.
;;==============================================================================

(use-package which-key
  :config
  (setq which-key-idle-delay 0.5)
  (which-key-mode))

;;==============================================================================
;; hydra
;;
;; https://github.com/abo-abo/hydra
;; https://github.com/jerrypnz/major-mode-hydra.el
;;==============================================================================

(use-package hydra)

(use-package pretty-hydra)

;;==============================================================================
;; flycheck
;;==============================================================================

(use-package flycheck)
;;(add-hook 'after-init-hook #'global-flycheck-mode)

;;==============================================================================
;; auto-complete
;;
;; https://github.com/auto-complete/auto-complete
;;==============================================================================

(use-package auto-complete)

;;==============================================================================
;; org
;;
;; https://zzamboni.org/post/beautifying-org-mode-in-emacs/
;;==============================================================================

(require 'org)
(require 'org-mouse)

(setq org-hide-emphasis-markers t) ;; Hide the markup for /italic/, *bold*, _underline_
(setq org-startup-with-inline-images t)
(setq org-image-actual-width nil)
(setq org-imenu-depth 4) ;; Show up to 4 levels in the imenu and imenu-list
(setq org-todo-keywords '((sequence "TODO" "BLOCKED" "|" "DONE" ))) ;; 3 States for TODO

;;TODO(daftcoder)
;;
;;(setq org-startup-indented t)
;;
;;;; set the org-agenda prefix to skip printing the source files
;;(setq org-agenda-prefix-format '(
;;  ;; (agenda  . " %i %-12:c%?-12t% s") ;; file name + org-agenda-entry-type
;;  (agenda  . " %-12t ")
;;  (timeline  . "  % s")
;;  (todo  . " %i %-12:c")
;;  (tags  . " %i %-12:c")
;;  (search . " %i %-12:c")))
;;
;;;; Setup capture templates
;;;; currently only have one for standup summaries
;;(setq org-capture-templates
;;  '(    ;; ... other templates
;;    ("s" "Standup Entry"
;;         entry (file+datetree "~/org/standup.org")
;;         "* %?"
;;         :empty-lines 1)
;;
;;        ;; ... other templates
;;    ))

(defun daftemacs/org-style ()
  (visual-line-mode)
  (org-indent-mode)

  (mapc
   (lambda (face)
     (set-face-attribute face nil :height 0.75))
   (list 'org-document-info-keyword
         'org-meta-line
         'org-block-begin-line
         'org-drawer
         'org-property-value))

  ;;;; Beautify Org Checkbox Symbol: Prettify check boxes to use Unicode characters.
  ;;(push '("[ ]" . "☐") prettify-symbols-alist)
  ;;(push '("[X]" . "☑" ) prettify-symbols-alist)
  ;;(push '("[-]" . "❍" ) prettify-symbols-alist)
  ;;(prettify-symbols-mode)
  )

(add-hook 'org-mode-hook 'daftemacs/org-style)

;; Change size of the inline image for LaTeX fragment in org-mode
;; https://tex.stackexchange.com/questions/78501/change-size-of-the-inline-image-for-latex-fragment-in-emacs-org-mode
(plist-put org-format-latex-options :scale 2)

;; Better Bullets
(font-lock-add-keywords 'org-mode
                        '(("^ +\\([-*]\\) "
                           (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

;; Better Header Bullets
(use-package org-bullets
  :hook (org-mode . org-bullets-mode))

;; set org-mode to use variable width fonts smartly
(use-package mixed-pitch
  :hook (org-mode . mixed-pitch-mode)
  :config
  (setq mixed-pitch-set-height t))

;; org-autolist
(use-package org-autolist
  :hook (org-mode . org-autolist-mode))

;; org-pretty-table
;; https://github.com/Fuco1/org-pretty-table
(use-package org-pretty-table
  :load-path "custom-packages/org-pretty-table"
  :hook (org-mode . org-pretty-table-mode))

;; org-table-highlight
;; https://github.com/llcc/org-table-highlight
(use-package org-table-highlight
  :hook (org-mode . org-table-highlight-mode))

;; org-present
(use-package org-present
  :config
  (add-hook 'org-present-mode-hook
            (lambda ()
              (org-present-big)
              (org-display-inline-images)))

  (add-hook 'org-present-mode-quit-hook
            (lambda ()
              (org-present-small)
              (org-remove-inline-images))))

;; org-tree-slide
(use-package org-tree-slide
  :config
  (define-key org-mode-map (kbd "<f12>") 'org-tree-slide-mode)
  (define-key org-mode-map (kbd "S-<f12>") 'org-tree-slide-skip-done-toggle)
  (define-key org-tree-slide-mode-map (kbd "<f9>") 'org-tree-slide-move-previous-tree)
  (define-key org-tree-slide-mode-map (kbd "<f10>") 'org-tree-slide-move-next-tree)
  (define-key org-tree-slide-mode-map (kbd "<f11>") 'org-tree-slide-content)

  (defun daftemacs/ots-presentation-start ()
    (setq org-tree-slide-skip-outline-level 4)
    (org-tree-slide-presentation-profile)
    (setq org-tree-slide-heading-emphasis t)
    (setq org-tree-slide-skip-done nil)
    (view-mode-enter)
    (text-scale-set 5)
    (set-window-margins (selected-window) 12 12)
    (hide-mode-line-mode)
    (centaur-tabs-local-mode nil))

  (defun daftemacs/ots-presentation-end ()
    (View-exit-and-edit)
    (text-scale-set 0)
    (set-window-margins (selected-window) 0 0)
    (hide-mode-line-mode -1)
    (centaur-tabs-local-mode 0))

  (add-hook 'org-tree-slide-play-hook 'daftemacs/ots-presentation-start)
  (add-hook 'org-tree-slide-stop-hook 'daftemacs/ots-presentation-end))

;; org-re-reveal
;; https://gitlab.com/oer/org-re-reveal
;; https://github.com/hakimel/reveal.js
(use-package org-re-reveal
  :config
  (setq org-re-reveal-root (concat (getenv "HOME") "/.emacs.d/reveal.js")))

;; Embedding YouTube videos with org-mode links
;;
;; Based on http://endlessparentheses.com/embedding-youtube-videos-with-org-mode-links.html
;;
;; - Examples
;;   [[YouTube:KJritAFWnUM]]
;;   [[YouTube:KJritAFWnUM/640x360]]
(defun org-youtube-link-parse-path (path default-width default-height)
  (if (string-match "/" path)
      (let* ((split-path (split-string path "/"))
             (real-path (car split-path))
             (resolution (car (cdr split-path))))
        (if (string-match "x" resolution)
            (let ((split-resolution (split-string resolution "x")))
              (if (and split-resolution (= (length split-resolution) 2))
                  (let ((w (string-to-number (car split-resolution)))
                        (h (string-to-number (car (cdr split-resolution)))))
                    (if (and (> w 0) (> h 0))
                        (values real-path w h)
                      (values real-path default-width default-height)))
                (values real-path default-width default-height)))
          (values real-path default-width default-height)))
    (values path default-width default-height)))

(defvar org-youtube-link-iframe-format
  (concat "<iframe width=\"%d\""
          " height=\"%d\""
          " src=\"https://www.youtube.com/embed/%s\""
          " frameborder=\"0\""
          " allowfullscreen>%s</iframe><br>"))

(org-add-link-type
 "YouTube"
 (lambda (handle)
   (let ((parsed-path (org-youtube-link-parse-path handle 640 360)))
     (browse-url
      (concat "https://www.youtube.com/embed/"
              (car parsed-path)))))
 (lambda (path desc backend)
   (let ((parsed-path (org-youtube-link-parse-path path 640 360)))
     (cl-case backend
       (html
        (format org-youtube-link-iframe-format
                (nth 1 parsed-path)
                (nth 2 parsed-path)
                (nth 0 parsed-path)
                (or desc "")))
       (latex
        (format "\href{%s}{%s}"
                (nth 1 parsed-path)
                (nth 2 parsed-path)
                (nth 0 parsed-path)
                (or desc "video")))))))

;;==============================================================================
;; markdown
;;
;; https://github.com/jrblevin/markdown-mode
;;==============================================================================

(use-package markdown-mode
  :hook
  (markdown-mode . daftemacs/markdown-style)
  :mode ("README\\.md\\'" . gfm-mode)
  :config
  (setq markdown-command "pandoc"
        markdown-enable-math t
        markdown-header-scaling t
        markdown-hide-urls t
        markdown-fontify-code-blocks-natively t
        markdown-list-indent-width 1
        markdown-list-item-bullets '("●" "○" "◆" "◇" "►" "•" "."))
  (defun daftemacs/markdown-style ()
    (visual-line-mode)
    (abbrev-mode)
    (setq indent-tabs-mode t)
    (setq tab-width 4)
    (texfrag-mode +1))

  ;; 'C-M-{' and 'C-M-}' are used for 'centaur-tabs'.
  (define-key markdown-mode-map (kbd "C-M-{") nil)
  (define-key markdown-mode-map (kbd "C-M-}") nil)
  :bind
  ("M-+" . markdown-backward-block)
  ("M-\"" . markdown-forward-block))

;;==============================================================================
;; obsidian
;;
;; https://github.com/licht1stein/obsidian.el
;;==============================================================================

(use-package obsidian
  :config
  (global-obsidian-mode t)
  (obsidian-backlinks-mode t)
  :custom
  ;; location of obsidian vault
  (obsidian-directory "~/Workspace/daftvaults")
  ;; Default location for new notes from `obsidian-capture'
  (obsidian-inbox-directory "Inbox")
  ;; Useful if you're going to be using wiki links
  (markdown-enable-wiki-links t)

  ;; These bindings are only suggestions; it's okay to use other bindings
  :bind (:map obsidian-mode-map
              ;; Create note
              ("C-c C-n" . obsidian-capture)
              ;; If you prefer you can use `obsidian-insert-wikilink'
              ("C-c C-l" . obsidian-insert-link)
              ;; Open file pointed to by link at point
              ("C-c C-o" . obsidian-follow-link-at-point)
              ;; Open a different note from vault
              ("C-c C-p" . obsidian-jump)
              ;; Follow a backlink for the current file
              ("C-c C-b" . obsidian-backlink-jump)))

;;==============================================================================
;; LaTeX Preview
;;==============================================================================

;; https://github.com/TobiasZawada/texfrag
(use-package texfrag)

;; https://github.com/zk-phi/magic-latex-buffer
(use-package magic-latex-buffer
  :config
  ;;(add-hook 'latex-mode-hook 'magic-latex-buffer)
  (setq magic-latex-enable-block-highlight nil
        magic-latex-enable-suscript        t
        magic-latex-enable-pretty-symbols  t
        magic-latex-enable-block-align     nil
        magic-latex-enable-inline-image    nil
        magic-latex-enable-minibuffer-echo nil))

;;==============================================================================
;; grep variants
;;==============================================================================

(use-package ag
  :config
  (setq ag-arguments (list "--smart-case" "--stats" "-a" "--hidden")))

(use-package wgrep-ag)

(use-package rg
  :config
  (setq rg-command-line-flags '("--no-ignore" "--hidden" "--unrestricted")))

(use-package ripgrep
  :config
  (setq ripgrep-executable "noglob rg")
  (setq ripgrep-arguments (list "--no-ignore" "--hidden" "--unrestricted")))

(use-package deadgrep
  :config
  (defun deadgrep--arguments (search-term search-type case context)
    "Return a list of command line arguments that we can execute in a shell
to obtain ripgrep results."
    (let (args)
      (push "--hidden" args)
      (push "--no-ignore" args)
      (push "--unrestricted" args)

      (push "--color=ansi" args)
      (push "--line-number" args)
      (push "--no-heading" args)
      (push "--no-column" args)
      (push "--with-filename" args)
      (push "--no-config" args)

      (cond
       ((eq search-type 'string)
        (push "--fixed-strings" args))
       ((eq search-type 'words)
        (push "--fixed-strings" args)
        (push "--word-regexp" args))
       ((eq search-type 'regexp))
       (t
        (error "Unknown search type: %s" search-type)))

      (cond
       ((eq case 'smart)
        (push "--smart-case" args))
       ((eq case 'sensitive)
        (push "--case-sensitive" args))
       ((eq case 'ignore)
        (push "--ignore-case" args))
       (t
        (error "Unknown case: %s" case)))

      (cond
       ((eq deadgrep--file-type 'all))
       ((eq (car-safe deadgrep--file-type) 'type)
        (push (format "--type=%s" (cdr deadgrep--file-type)) args))
       ((eq (car-safe deadgrep--file-type) 'glob)
        (push (format "--type-add=custom:%s" (cdr deadgrep--file-type)) args)
        (push "--type=custom" args))
       (t
        (error "Unknown file-type: %S" deadgrep--file-type)))

      (when context
        (push (format "--before-context=%s" (car context)) args)
        (push (format "--after-context=%s" (cdr context)) args))

      (push "--" args)
      (push search-term args)
      (push "." args)

      (nreverse args))))

(use-package wgrep-deadgrep)

(use-package dumb-jump
  :config
  (dumb-jump-mode))

;;==============================================================================
;; occurx-mode
;;
;; https://github.com/k32/occurx-mode
;;==============================================================================

(use-package occurx-mode)

;;==============================================================================
;; dired
;;==============================================================================

;; peep-dired: preview files in dired
(use-package peep-dired
  :defer t ; don't access `dired-mode-map' until `peep-dired' is loaded
  :bind (:map dired-mode-map
              ("P" . peep-dired)))

;;==============================================================================
;; dirvish
;;
;; https://github.com/alexluigit/dirvish
;;==============================================================================

(use-package dirvish
  :init
  ;; Let Dirvish take over Dired globally
  (dirvish-override-dired-mode)
  :custom
  (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/"           "Home")
     ("d" "~/Downloads/" "Downloads")
     ("c" "~/Documents/" "Documents")))
  :config
  ;; Placement
  ;;(setq dirvish-use-header-line nil)     ; hide header line (show the classic dired header)
  ;;(setq dirvish-use-mode-line nil)       ; hide mode line
  ;;(setq dirvish-use-header-line 'global) ; make header line span all panes

  ;; Height
  ;;; '(25 . 35) means
  ;;;   - height in single window sessions is 25
  ;;;   - height in full-frame sessions is 35
  (setq dirvish-header-line-height '(34 . 34))
  (setq dirvish-mode-line-height 34) ; shorthand for '(34 . 34)

  ;; Segments
  ;;; 1. the order of segments *matters* here
  ;;; 2. it's ok to place raw string inside
  (setq dirvish-header-line-format
        '(:left (path) :right (free-space))
        dirvish-mode-line-format
        '(:left (sort file-time " " file-size symlink) :right (omit yank index)))

  (setq dirvish-mode-line-format
        '(:left (sort symlink) :right (omit yank index)))

  (setq dirvish-attributes
        '(;;all-the-icons
          file-time file-size collapse subtree-state vc-state git-msg))
  (setq delete-by-moving-to-trash t)
  (when (eq system-type 'darwin)
    (setq insert-directory-program "gls" dired-use-ls-dired t))
  (setq dired-listing-switches
        "-l --almost-all --human-readable --group-directories-first --no-group")
  :bind ; Bind `dirvish|dirvish-side|dirvish-dwim' as you see fit
  (:map dirvish-mode-map ; Dirvish inherits `dired-mode-map'
        ("a"   . dirvish-quick-access)
        ("f"   . dirvish-file-info-menu)
        ("y"   . dirvish-yank-menu)
        ("N"   . dirvish-narrow)
        ("^"   . dirvish-history-last)
        ("h"   . dirvish-history-jump) ; remapped `describe-mode'
        ("s"   . dirvish-quicksort)    ; remapped `dired-sort-toggle-or-edit'
        ("v"   . dirvish-vc-menu)      ; remapped `dired-view-file'
        ("TAB" . dirvish-subtree-toggle)
        ("M-f" . dirvish-history-go-forward)
        ("M-b" . dirvish-history-go-backward)
        ("M-l" . dirvish-ls-switches-menu)
        ("M-m" . dirvish-mark-menu)
        ("M-t" . dirvish-layout-toggle)
        ("M-s" . dirvish-setup-menu)
        ("M-e" . dirvish-emerge-menu)
        ("M-j" . dirvish-fd-jump))
  :hook
  (dirvish-mode . centaur-tabs-local-mode))

;;==============================================================================
;; helm
;;==============================================================================

(use-package helm)

(use-package helm-ag
  :vc (:url "https://github.com/emacsattic/helm-ag.git"))

(use-package helm-rg)

(use-package helm-company
  :config
  (eval-after-load 'company
    '(progn
       (define-key company-mode-map (kbd "C-:") 'helm-company)
       (define-key company-active-map (kbd "C-:") 'helm-company))))

(use-package helm-emoji)

;;==============================================================================
;; projectile
;;
;; https://projectile.mx/
;;==============================================================================

(use-package projectile
  :config
  (setq projectile-enable-caching t)

  ;; Remote projects can be excluded from Projectile by uncommenting the following.
  ;(defun projectile-project-root--ignore-remote (orig-fun &rest args)
  ;  (unless (file-remote-p default-directory)
  ;    (apply orig-fun args)))
  ;(advice-add 'projectile-project-root :around #'projectile-project-root--ignore-remote)

  (message "projectile-globally-ignored-directories: %s" projectile-globally-ignored-directories)

  (projectile-mode +1)
  (define-key projectile-mode-map (kbd "C-c j") 'projectile-command-map))

;;==============================================================================
;; restclient
;;
;; https://github.com/pashky/restclient.el
;;==============================================================================

(use-package restclient
  :mode ("\\.http" . restclient-mode))

;;==============================================================================
;; company
;;==============================================================================

;; http://company-mode.github.io/
(use-package company
  :diminish company-mode
  :commands (company-complete company-mode)
  :bind
  (;([remap dabbrev-expand] . company-complete)
   ("C-." . company-complete)
   ("C-c c ." . counsel-company)
   :map prog-mode-map
   ([tab] . company-indent-or-complete-common))
  :init
  (if (fboundp 'evil-declare-change-repeat)
      (mapc #'evil-declare-change-repeat
            '(company-complete-common
              company-select-next
              company-select-previous
              company-complete-selection
              company-complete-number)))
  (setq company-require-match nil            ; Don't require match, so you can still move your cursor as expected.
        company-tooltip-align-annotations t  ; Align annotation to the right side.
        company-eclim-auto-save nil          ; Stop eclim auto save.
        company-dabbrev-downcase nil         ; No downcase when completion.
        company-idle-delay 0.5
        company-minimum-prefix-length 1
        company-show-numbers "on")
  :config
  ;; Enable downcase only when completing the completion.
  (defun jcs--company-complete-selection--advice-around (fn)
    "Advice execute around `company-complete-selection' command."
    (let ((company-dabbrev-downcase t))
      (call-interactively fn)))
  (advice-add 'company-complete-selection :around #'jcs--company-complete-selection--advice-around)

  (global-company-mode 1))

;; https://github.com/company-mode/company-statistics
(use-package company-statistics
  :hook (company-mode . company-statistics-mode))

;; https://github.com/sebastiencs/company-box
(use-package company-box
  :hook (company-mode . company-box-mode))

(use-package company-restclient
  :init
  (with-eval-after-load 'company
    (add-to-list 'company-backends 'company-restclient)))

;; https://github.com/jcs-elpa/company-fuzzy
(use-package company-fuzzy
  :hook (company-mode . company-fuzzy-mode)
  :init
  (setq company-fuzzy-sorting-backend 'alphabetic
        company-fuzzy-reset-selection t
        company-fuzzy-prefix-on-top nil
        company-fuzzy-trigger-symbols '("." "->" "<" "\"" "'" "@"))
  (setq company-fuzzy-passthrough-backends '(company-files))
  :config
  (global-company-fuzzy-mode 1))

(with-eval-after-load 'company
  (message "company-backends: %s" company-backends))

(with-eval-after-load 'company-fuzzy
  (message "company-fuzzy--backends: %s" company-fuzzy--backends))

;;==============================================================================
;; yasnippet
;;==============================================================================

(use-package yasnippet
  :config
  (yas-global-mode 1))

;;==============================================================================
;; ivy, counsel, swiper
;;==============================================================================

(use-package ivy
  :diminish
  :hook (after-init . ivy-mode)
  :config
  (define-key ivy-minibuffer-map (kbd "RET") #'ivy-alt-done)
  (define-key ivy-minibuffer-map (kbd "<escape>") #'minibuffer-keyboard-quit)
  (setq ivy-re-builders-alist
        '((counsel-rg . ivy--regex-plus)
          (counsel-projectile-rg . ivy--regex-plus)
          (counsel-ag . ivy--regex-plus)
          (counsel-projectile-ag . ivy--regex-plus)
          (swiper . ivy--regex-plus)
          (t . ivy--regex-fuzzy)))
  (setq ivy-use-virtual-buffers t
        ivy-count-format "[%d/%d] "
        ivy-initial-inputs-alist nil))

;;(use-package all-the-icons-ivy
;;  :hook (after-init . all-the-icons-ivy-setup))

(use-package counsel
  :diminish
  :hook (ivy-mode . counsel-mode)
  :config
  (setq counsel-rg-base-command "rg --vimgrep %s"))

(use-package counsel-projectile
  :config
  ;; The original keymaps for projectile are overrided.
  (setq counsel-projectile-key-bindings
        '((projectile-find-file        . counsel-projectile-find-file)
          (projectile-find-file-dwim   . counsel-projectile-find-file-dwim)
          (projectile-find-dir         . counsel-projectile-find-dir)
          (projectile-switch-to-buffer . counsel-projectile-switch-to-buffer)
          (projectile-switch-project   . counsel-projectile-switch-project)
          (" "                         . counsel-projectile)
          ("si"                        . counsel-projectile-git-grep)
          ("Oc"                        . counsel-projectile-org-capture)
          ("Oa"                        . counsel-projectile-org-agenda)))
  (counsel-projectile-mode +1)

  (global-set-key (kbd "C-c j s G") #'counsel-projectile-grep)
  (global-set-key (kbd "C-c j s R") #'counsel-projectile-rg)
  (global-set-key (kbd "C-c j s S") #'counsel-projectile-ag))

(use-package counsel-at-point)

(use-package swiper
  :after ivy
  :config
  (setq swiper-action-recenter t)
  (setq swiper-goto-start-of-match t))

(use-package ivy-rich
  :preface
  (defun ivy-rich-switch-buffer-icon (candidate)
    (with-current-buffer
        (get-buffer candidate)
      (let ((icon (all-the-icons-icon-for-mode major-mode)))
        (if (symbolp icon)
            (all-the-icons-icon-for-mode 'fundamental-mode)
          icon))))
  :init
  ;;(use-package all-the-icons-ivy-rich
  ;;  :init (all-the-icons-ivy-rich-mode 1))
  (use-package nerd-icons-ivy-rich
    :init (nerd-icons-ivy-rich-mode 1))
  (setq ivy-rich-display-transformers-list ; max column width sum = (ivy-posframe-width - 1)
        '(ivy-switch-buffer
          (:columns
           ((ivy-rich-switch-buffer-icon (:width 2))
            (ivy-rich-candidate (:width 100))
            (ivy-rich-switch-buffer-size (:width 7))
            (ivy-rich-switch-buffer-indicators (:width 4 :face error :align right))
            (ivy-rich-switch-buffer-major-mode (:width 16 :face warning))
            (ivy-rich-switch-buffer-project (:width 16 :face success))
            (ivy-rich-switch-buffer-path (:width (lambda (x) (ivy-rich-switch-buffer-shorten-path x (ivy-rich-minibuffer-width 0.3))))))
           :predicate
           (lambda (cand) (get-buffer cand)))
          counsel-projectile-switch-to-buffer
          (:columns
           ((ivy-rich-switch-buffer-icon (:width 2))
            (ivy-rich-candidate (:width 100))
            (ivy-rich-switch-buffer-size (:width 7))
            (ivy-rich-switch-buffer-indicators (:width 4 :face error :align right))
            (ivy-rich-switch-buffer-major-mode (:width 16 :face warning))
            (ivy-rich-switch-buffer-path (:width (lambda (x) (ivy-rich-switch-buffer-shorten-path x (ivy-rich-minibuffer-width 0.3))))))
           :predicate
           (lambda (cand) (get-buffer cand)))
          counsel-M-x
          (:columns
           ((counsel-M-x-transformer (:width 60))
            (ivy-rich-counsel-function-docstring (:face font-lock-doc-face))))
          counsel-describe-function
          (:columns
           ((counsel-describe-function-transformer (:width 60))
            (ivy-rich-counsel-function-docstring (:face font-lock-doc-face))))
          counsel-describe-variable
          (:columns
           ((counsel-describe-variable-transformer (:width 60))
            (ivy-rich-counsel-variable-docstring (:face font-lock-doc-face))))
          counsel-recentf
          (:columns
           ((ivy-rich-candidate (:width 160))
            (ivy-rich-file-last-modified-time (:face font-lock-comment-face))))
          counsel-bookmark
          (:columns
           ((ivy-rich-bookmark-type (:width 8))
            (ivy-rich-candidate (:width 60))
            (ivy-rich-bookmark-info)))
          package-install
          (:columns
           ((ivy-rich-candidate (:width 60))
            (ivy-rich-package-version (:width 12 :face font-lock-comment-face))
            (ivy-rich-package-archive-summary (:width 7 :face font-lock-builtin-face))
            (ivy-rich-package-install-summary (:width 55 :face font-lock-doc-face))))))
  (setq ivy-rich-path-style 'abbrev)
  :config
  (setcdr (assq t ivy-format-functions-alist) #'ivy-format-function-line)
  ;; In order to make the changes of ivy-rich-display-transformers-list take effect,
  ;; ivy-rich-mode should be activated after emacs-startup.
  (add-hook 'emacs-startup-hook (lambda () (ivy-rich-mode +1))))

;;(use-package ivy-posframe
;;  :after ivy
;;  :diminish
;;  :config
;;  (setq ivy-posframe-display-functions-alist '((t . ivy-posframe-display-at-frame-top-center))
;;        ivy-posframe-height-alist '((t . 30))
;;        ivy-posframe-parameters '((internal-border-width . 10)))
;;  (setq ivy-posframe-width 150)
;;  (ivy-posframe-mode +1))

;;==============================================================================
;; avy
;;==============================================================================

(use-package avy)

;;==============================================================================
;; find-file-in-project
;;
;; https://github.com/technomancy/find-file-in-project
;;==============================================================================

(use-package find-file-in-project)

;;==============================================================================
;; spell-fu
;;
;; https://gitlab.com/ideasman42/emacs-spell-fu
;;==============================================================================

(use-package spell-fu
  :config
  (defun daftemacs/spell-fu ()
    (setq ispell-personal-dictionary "~/.emacs.d/spell-fu/personal_dictionary.txt")
    (setq spell-fu-faces-exclude '(org-meta-line org-link org-code))
    (spell-fu-mode))

  (add-hook 'org-mode-hook 'daftemacs/spell-fu)
  (add-hook 'markdown-mode-hook 'daftemacs/spell-fu))

;;==============================================================================
;; perspective
;;
;; https://github.com/nex3/perspective-el
;;==============================================================================

(use-package perspective
  :init
  (setq persp-modestring-dividers '("<" ">" "|")
        persp-modestring-short t
        persp-mode-prefix-key (kbd "C-c p")
        persp-avoid-killing-last-buffer-in-perspective nil)
  :config
  (persp-mode)
  (setq persp-sort 'access)

  (defun persp-buffer-list ()
    "Return a list of buffers of all living buffers in the current perspective."
    (cl-loop for buf in (persp-current-buffers)
             if (and (buffer-live-p buf)
                     (not (persp--ignore-buffer-p (buffer-name buf))))
             collect buf))

  (setq persp-state-default-file "~/.emacs.d/persp-state-default")
  (setq persp-state-default-file-loaded nil)

  (message "persp-state-default-file: %s (%s)" persp-state-default-file (file-exists-p persp-state-default-file))

  (defun persp-state-load-default ()
    "Restore the perspective state saved in the default file."
    (interactive)
    (if (file-exists-p persp-state-default-file)
        (if persp-state-default-file-loaded
            (message "The default perspective state has been already restored.")
          (progn
            (message "Restoring the default perspective state...")
            (persp-state-load persp-state-default-file)
            (message "The default perspective state has been restored.")
            (setq persp-state-default-file-loaded t)))
      (message "There is no saved file for the default perspective state.")))

  (add-hook 'persp-before-switch-hook #'(lambda ()
                                          (kill-side-windows)
                                          (ibuffer-close)))

  (add-hook 'kill-emacs-hook #'(lambda ()
                                 (kill-side-windows)
                                 (when (or (not (file-exists-p persp-state-default-file)) persp-state-default-file-loaded)
                                   (persp-state-save))))

  ;;
  ;; Overriding 'centaur-tabs-buffer-list' in 'centaur-tabs-functions.el'
  ;; For smooth work with 'perspective', '(buffer-list)' is replaced with '(persp-buffer-list)'.
  ;;
  (defun centaur-tabs-filter-out (condp lst)
    "Filter list LST with using CONDP as the filtering condition."
    (delq nil (mapcar (lambda (x) (if (funcall condp x) nil x)) lst)))

  (defun centaur-tabs-buffer-list ()
    "Return the list of buffers to show in tabs.
Exclude buffers whose name starts with a space, when they are not
visiting a file."
    (let* ((bufs (persp-buffer-list)))
      (centaur-tabs-filter-out
       'centaur-tabs-hide-tab-cached
       (delq nil
             (seq-filter (lambda (b)
                           (cond ((eq (current-buffer) b) b)
                                 ((buffer-file-name b) b)
                                 ((char-equal ?\  (aref (buffer-name b) 0)) nil)
                                 ((buffer-live-p b) b)))
                         bufs ;; modified by daftcoder
                         )))))

  ;;
  ;; Overriding 'ibuffer-update' in 'ibuffer.el'
  ;; For smooth work with 'ibuffer', '(buffer-list)' is replaced with '(persp-buffer-list)'.
  ;;
  (defun ibuffer-update (arg &optional silent)
    "Regenerate the list of all buffers.

Prefix arg non-nil means to toggle whether buffers that match
`ibuffer-maybe-show-predicates' should be displayed.

If optional arg SILENT is non-nil, do not display progress messages."
    (interactive "P")
    (if arg
        (setq ibuffer-display-maybe-show-predicates
              (not ibuffer-display-maybe-show-predicates)))
    (ibuffer-forward-line 0)
    (let* ((bufs (persp-buffer-list)) ;; modified by daftcoder
           (blist (ibuffer-filter-buffers
                   (current-buffer)
                   (if (and
                        (cadr bufs)
                        (eq ibuffer-always-show-last-buffer
                            :nomini)
                        (minibufferp (cadr bufs)))
                       (nth 2 bufs)
                     (cadr bufs))
                   (ibuffer-current-buffers-with-marks bufs)
                   ibuffer-display-maybe-show-predicates)))
      (and (null blist)
           (featurep 'ibuf-ext)
           ibuffer-filtering-qualifiers
           (message "No buffers! (note: filtering in effect)"))
      (unless silent
        (message "Updating buffer list..."))
      (ibuffer-redisplay-engine blist arg)
      (unless silent
        (message "Updating buffer list...done")))
    (if (eq ibuffer-shrink-to-minimum-size 'onewindow)
        (ibuffer-shrink-to-fit t)
      (when ibuffer-shrink-to-minimum-size
        (ibuffer-shrink-to-fit)))
    (ibuffer-forward-line 0)
    ;; I tried to update this automatically from the mode-line-process format,
    ;; but changing nil-ness of header-line-format while computing
    ;; mode-line-format is asking a bit too much it seems.  --Stef
    (unless (eq ibuffer-use-header-line 'title)
      (setq header-line-format
            (and ibuffer-use-header-line
                 ibuffer-filtering-qualifiers
                 ibuffer-header-line-format))))
  )

;;==============================================================================
;; File Tree
;;
;; treemacs (https://github.com/Alexander-Miller/treemacs)
;; neotree (https://github.com/jaypei/emacs-neotree)
;; dir-treeview (https://github.com/tilmanrassy/emacs-dir-treeview)
;; ztree (https://github.com/fourier/ztree)
;;==============================================================================

(use-package treemacs
  :defer t
  :config
  (progn
    (setq treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
          treemacs-directory-name-transformer      #'identity
          treemacs-display-in-side-window          t
          treemacs-eldoc-display                   'simple
          treemacs-file-event-delay                2000
          treemacs-file-extension-regex            treemacs-last-period-regex-value
          treemacs-file-follow-delay               0.2
          treemacs-file-name-transformer           #'identity
          treemacs-follow-after-init               t
          treemacs-expand-after-init               t
          treemacs-find-workspace-method           'find-for-file-or-pick-first
          treemacs-goto-tag-strategy               'refetch-index
          treemacs-header-scroll-indicators        '(nil . "^^^^^^")
          treemacs-indentation                     2
          treemacs-indentation-string              " "
          treemacs-is-never-other-window           nil
          treemacs-missing-project-action          'ask
          treemacs-move-files-by-mouse-dragging    t
          treemacs-move-forward-on-expand          nil
          treemacs-no-png-images                   nil
          treemacs-no-delete-other-windows         t
          treemacs-project-follow-cleanup          nil
          treemacs-persist-file                    (expand-file-name ".cache/treemacs-persist" user-emacs-directory)
          treemacs-position                        'left
          treemacs-read-string-input               'from-child-frame
          treemacs-recenter-distance               0.1
          treemacs-recenter-after-file-follow      nil
          treemacs-recenter-after-tag-follow       nil
          treemacs-recenter-after-project-jump     'always
          treemacs-recenter-after-project-expand   'on-distance
          treemacs-litter-directories              '("/node_modules" "/.venv" "/.cask")
          treemacs-project-follow-into-home        nil
          treemacs-show-cursor                     t
          treemacs-show-hidden-files               t
          treemacs-silent-filewatch                nil
          treemacs-silent-refresh                  nil
          treemacs-sorting                         'alphabetic-asc
          treemacs-select-when-already-in-treemacs 'move-back
          treemacs-space-between-root-nodes        t
          treemacs-tag-follow-cleanup              t
          treemacs-tag-follow-delay                1.5
          treemacs-text-scale                      nil
          treemacs-user-mode-line-format           nil
          treemacs-user-header-line-format         nil
          treemacs-wide-toggle-width               70
          treemacs-width                           35
          treemacs-width-increment                 1
          treemacs-width-is-initially-locked       t
          treemacs-workspace-switch-cleanup        nil)

    ;; The default width and height of the icons is 22 pixels. If you are
    ;; using a Hi-DPI display, uncomment this to double the icon size.
    ;;(treemacs-resize-icons 44)

    (treemacs-follow-mode t)
    (treemacs-filewatch-mode t)
    (treemacs-fringe-indicator-mode 'always)

    (setq treemacs-deferred-git-apply-delay        0.5
          treemacs-git-command-pipe                ""
          treemacs-hide-dot-git-directory          t
          treemacs-hide-gitignored-files-mode t
          treemacs-max-git-entries                 5000)
    (when treemacs-python-executable
      (treemacs-git-commit-diff-mode t))
    (pcase (cons (not (null (executable-find "git")))
                 (not (null treemacs-python-executable)))
      (`(t . t)
       (treemacs-git-mode 'deferred))
      (`(t . _)
       (treemacs-git-mode 'simple)))

    (defun treemacs-hide ()
      (interactive)
      (dolist (frame (frame-list))
        (dolist (window (window-list frame))
          (when (treemacs-is-treemacs-window? window)
            (delete-window window)))))

    (defun treemacs-kill ()
      (interactive)
      (dolist (buffer (buffer-list))
        (when (s-starts-with? treemacs-buffer-name-prefix (buffer-name buffer))
          (kill-buffer buffer)))))
  :bind
  (:map global-map
        ("C-c f 1"   . treemacs-delete-other-windows)
        ("C-c f t"   . treemacs)
        ("C-c f d"   . treemacs-select-directory)
        ("C-c f B"   . treemacs-bookmark)
        ("C-c f C-t" . treemacs-find-file)
        ("C-c f M-t" . treemacs-find-tag)))

(use-package treemacs-projectile
  :after (treemacs projectile))

(use-package treemacs-magit
  :after (treemacs magit))

(use-package treemacs-perspective ;;treemacs-perspective if you use perspective.el vs. persp-mode
  :after (treemacs perspective) ;;or perspective vs. persp-mode
  :config
  (treemacs-set-scope-type 'Perspectives))

(use-package treemacs-nerd-icons
  :config
  (treemacs-load-theme "nerd-icons"))

(use-package neotree
  :config
  (if (and (fboundp 'doom-themes-neotree-config)
           nil) ;; Currently not used because doom-themes-neotree-config doesn't support neo-vc-integration.
      (progn
        ;; Enable custom neotree theme (all-the-icons must be installed!)
        (doom-themes-neotree-config)
        (setq doom-themes-neotree-file-icons t))
    (setq neo-theme (if (display-graphic-p) 'icons 'arrow)))

  (setq neo-window-width 40
        neo-window-fixed-size t
        neo-show-hidden-files t
        neo-smart-open t
        neo-vc-integration (quote (face char)) ;; https://github.com/jaypei/emacs-neotree/issues/166
        projectile-switch-project-action 'neotree-projectile-action) ;; To open neotree when projectile project is opend.

  (when (boundp 'aw-ignored-buffers)
    (push neo-buffer-name aw-ignored-buffers))

  (defun neotree-show-project-root-dir ()
    "Show NeoTree using the project root using projectile."
    (interactive)
    (let ((project-dir (ignore-errors (projectile-project-root)))
          (file-name (buffer-file-name)))
      (neotree-show)
      (when project-dir
        (neotree-dir project-dir))
      (when file-name
        (neotree-find file-name))))

  (defun neotree-toggle-project-root-dir-or-current-dir ()
    "Open NeoTree using the project root, using projectile, or the current buffer directory."
    (interactive)
    (let ((project-dir (ignore-errors (projectile-project-root)))
          (file-name (buffer-file-name)))
      (if (neo-global--window-exists-p)
          (neotree-hide)
        (progn
          (neotree-show)
          (when project-dir
            (neotree-dir project-dir))
          (when file-name
            (neotree-find file-name))))))

  (defun neotree-show-project-root-dir-or-find-file-in-project-dir-or-current-dir ()
    "Show NeoTree using the project root, using projectile, find-file-in-project or the current buffer directory."
    (interactive)
    (let* ((filepath (buffer-file-name))
           (project-dir (ignore-errors
                          (cond
                           ((featurep 'projectile)
                            (projectile-project-root))
                           ((featurep 'find-file-in-project)
                            (ffip-project-root))
                           (t ;; Fall back to version control root.
                            (if filepath
                                (vc-call-backend
                                 (vc-responsible-backend filepath) 'root filepath)
                              nil)))))
           (neo-smart-open t))
      (neotree-show)
      (when project-dir
        (neotree-dir project-dir))
      (when filepath
        (neotree-find filepath))))

  (defun neotree-toggle-project-root-dir-or-find-file-in-project-dir-or-current-dir ()
    "Open NeoTree using the project root, using projectile, find-file-in-project or the current buffer directory."
    (interactive)
    (let* ((filepath (buffer-file-name))
           (project-dir (ignore-errors
                          (cond
                           ((featurep 'projectile)
                            (projectile-project-root))
                           ((featurep 'find-file-in-project)
                            (ffip-project-root))
                           (t ;; Fall back to version control root.
                            (if filepath
                                (vc-call-backend
                                 (vc-responsible-backend filepath) 'root filepath)
                              nil)))))
           (neo-smart-open t))
      (if (neo-global--window-exists-p)
          (neotree-hide)
        (progn
          (neotree-show)
          (when project-dir
            (neotree-dir project-dir))
          (when filepath
            (neotree-find filepath))))))

  (defun neotree-select-window ()
    "Select the neotree window if it is visible."
    (interactive)
    (let ((neotree-buffer (get-buffer neo-buffer-name)))
      (if neotree-buffer
          (let ((p (with-current-buffer neotree-buffer (point))))
            (neotree-show-project-root-dir-or-find-file-in-project-dir-or-current-dir)
            (goto-char p))
        (neotree-show-project-root-dir-or-find-file-in-project-dir-or-current-dir))))

  (defun neotree-kill ()
    (interactive)
    (when (and neo-global--buffer (buffer-name neo-global--buffer))
      (kill-buffer (buffer-name neo-global--buffer)))))

(defun treemacs-or-neotree-select-window ()
  (interactive)
  (if (neo-global--window-exists-p)
      (neotree-select-window)
    (treemacs-select-window)))

(defun neotree-or-treemacs-select-window ()
  (interactive)
  (if (neo-global--window-exists-p)
      (neotree-select-window)
    (pcase (treemacs-current-visibility)
      ('visible (treemacs--select-visible-window))
      (code (neotree-select-window)))))

(use-package dir-treeview
  :config
  (setq dir-treeview-control-keymap
        '(("<mouse-1>" . treeview-toggle-node-state-at-event)
          ("<mouse-2>" . treeview-toggle-node-state-at-event)
          ("<mouse-3>" . dir-treeview-popup-node-menu-at-mouse)
          ("RET" . treeview-toggle-node-state-at-point)
          ("SPC" . dir-treeview-open-file-at-point)
          ("e" . dir-treeview-popup-node-menu-at-point)))
  (setq dir-treeview-label-keymap
        '(("<mouse-1>" . treeview-toggle-node-state-at-event)
          ("<mouse-2>" . dir-treeview-open-file-at-event)
          ("<mouse-3>" . dir-treeview-popup-node-menu-at-mouse)
          ("RET" . treeview-toggle-node-state-at-point)
          ("SPC" . dir-treeview-open-file-at-point)
          ("e" . dir-treeview-popup-node-menu-at-point)
          ("<C-down-mouse-1>" . ignore)
          ("<C-mouse-1>" . treeview-toggle-select-node-at-event)
          ("<S-down-mouse-1>" . ignore)
          ("<S-mouse-1>" . treeview-select-gap-above-node-at-event)))
  (setq dir-treeview-parent-dir-control-keymap
        '(("<mouse-1>" . dir-treeview-to-parent-dir)
          ("<mouse-2>" . dir-treeview-to-parent-dir)
          ("RET" . dir-treeview-to-parent-dir))))

(use-package dir-treeview-themes)

(use-package ztree)

;;==============================================================================
;; burly
;;
;; https://github.com/alphapapa/burly.el
;;==============================================================================

(use-package burly)

;;==============================================================================
;; Bufler
;;
;; https://github.com/alphapapa/bufler.el
;;==============================================================================

(use-package bufler
  :load-path "custom-packages/bufler"
  :config
  (setq bufler-show-header-string t
        bufler-use-header-line-format nil
        bufler-delete-bufler-window-when-switching-to-buffer t)
  (setq bufler-filter-buffer-modes
        '(bufler-list-mode special-mode timer-list-mode))

  (defun bufler-refresh-when-visible (frame)
    (when (string-prefix-p "*Bufler" (buffer-name (window-buffer (selected-window))))
      (bufler-list)))
  (add-hook 'window-buffer-change-functions 'bufler-refresh-when-visible)

  (add-hook 'bufler-list-mode-hook (lambda ()
                                     (local-set-key (kbd "C-g C-g") 'bufler-sidebar-close)
                                     (let ((buffer (current-buffer)))
                                       (when (string-prefix-p "*Bufler" (buffer-name buffer))
                                         (setq mode-line-format nil)
                                         (buffer-focus-out-callback 'bufler-sidebar-close buffer))))))

;;==============================================================================
;; ibuffer stuffs
;;
;; https://github.com/purcell/ibuffer-projectile
;; https://github.com/purcell/ibuffer-vc
;;==============================================================================

(setq ibuffer-formats '((mark modified read-only locked
                              " " (name 24 24 :left :elide)
				              " " (size 9 -1 :right)
				              " " (mode 16 16 :left :elide) " " filename-and-process)
			            (mark " " (name 16 -1) " " filename)))

(defun ibuffer-close ()
  (interactive)
  (when (get-buffer "*Ibuffer*")
    (kill-buffer "*Ibuffer*")))

(add-hook 'ibuffer-mode-hook (lambda ()
                               (local-set-key (kbd "C-g C-g") 'ibuffer-close)
                               (let ((buffer (current-buffer)))
                                 (when (string-prefix-p "*Ibuffer" (buffer-name buffer))
                                   (setq mode-line-format nil)))))

(use-package ibuffer-projectile
  :config
  (add-hook 'ibuffer-hook
            (lambda ()
              (setq ibuffer-show-empty-filter-groups nil)
              (ibuffer-projectile-set-filter-groups)
              (unless (eq ibuffer-sorting-mode 'alphabetic)
                (ibuffer-do-sort-by-alphabetic)))))

(use-package ibuffer-vc)

;;==============================================================================
;; Gumshoe: a smart POINT tracker
;;
;; https://github.com/Overdr0ne/gumshoe
;;==============================================================================

(use-package gumshoe
  :init
  (global-gumshoe-mode +1)
  (setf gumshoe-slot-schema '(perspective buffer position line time))
  (setf gumshoe-auto-cancel-backtracking-p nil))

(use-package persp-gumshoe)
(use-package consult-gumshoe)

;;==============================================================================
;; Code Style
;;==============================================================================

(setq-default indent-tabs-mode nil)
(setq default-tab-width 2)

(use-package google-c-style
  :config
  (add-hook 'c-mode-common-hook 'google-set-c-style)
  (add-hook 'c-mode-common-hook 'google-make-newline-indent))

(add-hook 'c-mode-hook
          (lambda ()
            (setq c-basic-offset 2)
            (c-set-offset 'substatement-open 0)))

(add-hook 'c++-mode-hook
          (lambda ()
            (setq c-basic-offset 2)
            (c-set-offset 'substatement-open 0)))

(add-hook 'java-mode-hook
          (lambda ()
            (setq c-basic-offset 2)
            (c-set-offset 'substatement-open 0)))

(add-hook 'js-mode-hook
          (lambda ()
            (setq js-indent-level 2)))

;;==============================================================================
;; highlight-indent-guides
;;
;; https://github.com/DarthFennec/highlight-indent-guides
;;==============================================================================

(use-package highlight-indent-guides
  :config
  (setq highlight-indent-guides-method 'character
        highlight-indent-guides-responsive 'top)
  (add-hook 'prog-mode-hook 'highlight-indent-guides-mode))

;;==============================================================================
;; highlight-indentation
;;==============================================================================

(use-package highlight-indentation)

;;==============================================================================
;; filldent
;;
;; https://github.com/duckwork/filldent.el
;;==============================================================================

(use-package filldent)

;;==============================================================================
;; gnu-indent
;;
;; https://codeberg.org/akib/emacs-gnu-indent
;;==============================================================================

(use-package gnu-indent
  :config
  (if (string-equal system-type "darwin")
      (setq gnu-indent-program "gindent")))

;;==============================================================================
;; rainbow-delimiters
;;
;; https://github.com/Fanael/rainbow-delimiters
;;==============================================================================

(use-package rainbow-delimiters
  :hook ((prog-mode . rainbow-delimiters-mode)))

;;==============================================================================
;; tree-sitter
;;
;; https://emacs-tree-sitter.github.io/
;; https://tree-sitter.github.io/tree-sitter/
;; https://github.com/tree-sitter/tree-sitter
;; https://www.masteringemacs.org/article/how-to-get-started-tree-sitter
;;==============================================================================

(setq treesit-language-source-alist
      '((bash "https://github.com/tree-sitter/tree-sitter-bash")
        (cmake "https://github.com/uyha/tree-sitter-cmake")
        (css "https://github.com/tree-sitter/tree-sitter-css")
        (elisp "https://github.com/Wilfred/tree-sitter-elisp")
        (c "https://github.com/tree-sitter/tree-sitter-c")
        (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
        (rust "https://github.com/tree-sitter/tree-sitter-rust")
        (go "https://github.com/tree-sitter/tree-sitter-go")
        (html "https://github.com/tree-sitter/tree-sitter-html")
        (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (make "https://github.com/alemuller/tree-sitter-make")
        (markdown "https://github.com/ikatyang/tree-sitter-markdown")
        (python "https://github.com/tree-sitter/tree-sitter-python")
        (toml "https://github.com/tree-sitter/tree-sitter-toml")
        (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (yaml "https://github.com/ikatyang/tree-sitter-yaml")))

(setq major-mode-remap-alist
      '((yaml-mode . yaml-ts-mode)
        (bash-mode . bash-ts-mode)
        (js2-mode . js-ts-mode)
        (typescript-mode . typescript-ts-mode)
        (json-mode . json-ts-mode)
        (css-mode . css-ts-mode)
        (python-mode . python-ts-mode)))

;;(use-package tree-sitter
;;  :hook
;;  ((c-mode
;;    c++-mode
;;    python-mode
;;    css-mode
;;    js-mode
;;    json-mode
;;    php-mode
;;    ruby-mode
;;    rust-mode
;;    sh-mode
;;    terraform-mode
;;    typescript-mode
;;    yaml-mode) . daftemacs/tree-sitter-mode-enable)
;;  :preface
;;  (defun daftemacs/tree-sitter-mode-enable ()
;;    (tree-sitter-mode t))
;;  :defer t)
;;
;;(defun daftemacs/clone-tree-sitter-langs ()
;;  "Clone the tree-sitter-langs repository if the target directory doesn't exist.
;;The repository will be cloned into '~/.emacs.d/cloned-packages/tree-sitter-langs/'."
;;  (interactive)
;;  (let* ((target-dir (expand-file-name "~/.emacs.d/cloned-packages/tree-sitter-langs"))
;;         (git-url "https://github.com/emacs-tree-sitter/tree-sitter-langs.git"))
;;
;;    ;; Check if directory exists
;;    (if (not (file-exists-p target-dir))
;;        (progn
;;          ;; Create parent directory if it doesn't exist
;;          (make-directory target-dir t)
;;
;;          ;; Execute git clone
;;          (let ((default-directory (file-name-directory target-dir)))
;;            (shell-command
;;             (format "git clone %s %s" git-url (file-name-nondirectory target-dir))
;;             "*Tree-sitter Clone Output*"))
;;
;;          (message "tree-sitter-langs repository cloned successfully to %s" target-dir))
;;
;;      ;; If directory already exists
;;      (message "Directory %s already exists. Skipping clone." target-dir))))
;;
;;(daftemacs/clone-tree-sitter-langs)
;;
;;(use-package tree-sitter-langs
;;  :load-path "cloned-packages/tree-sitter-langs"
;;  :init
;;  (require 'tree-sitter-langs)
;;  :hook
;;  (tree-sitter-after-on . tree-sitter-hl-mode))

;;==============================================================================
;; cc-search-directories
;;==============================================================================

(setq cc-search-directories '("." "../include" "/usr/include" "/usr/local/include/*"
                              "/System/Library/Frameworks" "/Library/Frameworks"
                              "/opt/homebrew/include"))

;;==============================================================================
;; Language Server Protocol (LSP)
;;
;; https://github.com/emacs-lsp/lsp-mode
;; https://github.com/Microsoft/language-server-protocol/
;; https://emacs-lsp.github.io/lsp-mode/page/performance/
;;==============================================================================

(setenv "LSP_USE_PLISTS" "true")

(use-package lsp-mode
  :init
  (message "LSP_USE_PLISTS: %s" (getenv "LSP_USE_PLISTS"))
  (setq lsp-use-plists t)
  ;;(setq lsp-enable-file-watchers nil)
  (setq lsp-file-watch-threshold 2000)
  (setq lsp-idle-delay 0.5)
  :hook ((lsp-mode . (lambda ()
                       (lsp-enable-which-key-integration)
                       (define-key lsp-mode-map "\M-." 'lsp-find-definition)
                       (define-key lsp-mode-map (kbd "s-l 0") 'lsp-treemacs-symbols))))
  :config
  (setq lsp-log-io t)

  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.cache\\'")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.libs\\'")
  ;; [daft-hard-coded] lsp-file-watch-ignored-directories for spnv-sr
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]build_ffmpeg_on_macos_m1")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]build_ffmpeg_on_ubuntu")
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]build_standalone_ffmpeg_on_ubuntu")

  (message "lsp-file-watch-ignored-directories: %s" lsp-file-watch-ignored-directories)
  (message "lsp-file-watch-ignored-files: %s" lsp-file-watch-ignored-files))

(use-package lsp-ui)

(use-package helm-lsp)

(use-package lsp-ivy)

;; https://github.com/emacs-lsp/lsp-treemacs
(use-package lsp-treemacs
  :config
  (lsp-treemacs-sync-mode 1))

;;==============================================================================
;; Debug Adapter Protocol (DAP)
;;
;; https://github.com/emacs-lsp/dap-mode
;; https://microsoft.github.io/debug-adapter-protocol/
;;==============================================================================

(use-package dap-mode)

;;==============================================================================
;; C/C++
;;
;; - bear
;; https://github.com/rizsotto/Bear
;;
;; 1) Installing
;;   Ubuntu: $ sudo apt-get install bear
;;   MacOS brew: $ brew install bear
;;
;; 2) Usage
;;   Ubuntu: $ bear make
;;   MacOS brew: $ bear -- make
;;
;; - clangd
;; https://clangd.llvm.org/
;;
;; 1) Installing
;;   Ubuntu: $ sudo apt-get install clangd-12
;;   MacOS brew: $ brew install llvm
;;
;; - ccls
;; https://github.com/MaskRay/ccls
;; https://github.com/MaskRay/emacs-ccls
;;
;; 1) Dependencies
;;   RapidJSON: https://rapidjson.org/
;;     Ubuntu: $ sudo apt install rapidjson-dev
;;     MacOS brew: $ brew install rapidjson
;; 2) Building ccls
;;   $ git clone --depth=1 --recursive https://github.com/MaskRay/ccls
;;   $ cd ccls
;;   Ubuntu: $ cmake -H. -BRelease -DCMAKE_BUILD_TYPE=Release -DCMAKE_PREFIX_PATH=/usr/lib/llvm-7
;;   MacOS brew: $ cmake -H. -BRelease -DCMAKE_BUILD_TYPE=Release -DCMAKE_PREFIX_PATH=/usr/local/opt/llvm
;;   $ cmake --build Release
;; 3) Installing ccls on MacOS brew (https://github.com/twlz0ne/homebrew-ccls)
;;   $ brew tap twlz0ne/homebrew-ccls
;;   $ brew install ccls
;;==============================================================================

(add-hook 'c-mode-hook 'lsp-deferred)
(add-hook 'c++-mode-hook 'lsp-deferred)

;;(use-package ccls
;;  :hook ((c-mode c++-mode objc-mode) . (lambda () (require 'ccls) (lsp-deferred)))
;;  :config
;;  (setq ccls-executable "~/.emacs.d/ccls/Release/ccls")
;;  ;;TODO(daftcoder)
;;  ;;(setq
;;  ;; ccls-initialization-options
;;  ;; `(:index (:multiVersion 1 :trackDependency 1)))
;;
;;  ;; # Indentation for ccls
;;  ;;
;;  ;; https://github.com/MaskRay/ccls/issues/459
;;  ;; https://clang.llvm.org/docs/ClangFormatStyleOptions.html
;;  ;;
;;  ;; 1) Place .clang-format in the project root, e.g.
;;  ;;
;;  ;; $ emacs .clang-format
;;  ;; BasedOnStyle: LLVM
;;  ;; IndentWidth: 4
;;  ;;
;;  ;; 2) If you don't want automatic type formatting, set lsp-enable-on-type-formatting to nil as follows.
;;  ;;
;;  ;; (setq lsp-enable-on-type-formatting nil)
;;  )

;;==============================================================================
;; Python
;;
;; - elpy (https://github.com/jorgenschaefer/elpy)
;;   elpy docs (https://elpy.readthedocs.io/en/latest/index.html)
;;   # Python
;;   $ sudo apt install python3
;;   $ sudo apt install python
;;   # virtualenv
;;   $ sudo apt install python3-venv
;;   $ pip3 install virtualenv
;;   # Completion and code navigation
;;   $ pip3 install jedi
;;   # Code checks
;;   $ pip3 install flake8
;;   # Refactoring
;;   $ pip3 install rope
;;   # Automatic formatting (PEP8, Yapf or Black)
;;   $ pip3 install autopep8
;;   $ pip3 install yapf
;;   $ pip3 install black (only available on Python 3)
;;
;;   # Install Python Dependencies
;;   (setq elpy-rpc-python-command "python3")
;;   M-x elpy-rpc-reinstall-virtualenv
;;
;; - importmagic (https://github.com/anachronic/importmagic.el)
;;   $ pip3 install importmagic epc
;;   or
;;   $ sudo apt install python3-importmagic python3-epc
;;
;; - lsp-pyright server installation (https://github.com/emacs-lsp/lsp-pyright)
;;   $ npm install -g pyright
;;==============================================================================

(setq python-shell-interpreter "python3"
      python-shell-completion-native-enable nil)

(use-package python
  :mode ("\\.py" . python-mode))

(use-package pip-requirements
  ;;:config
  ;;(add-hook 'pip-requirements-mode-hook #'pip-requirements-auto-complete-setup)
  )

(use-package py-autopep8
  ;;:config
  ;;(add-hook 'python-mode-hook 'py-autopep8-enable-on-save)
  )

(use-package epc)

(use-package importmagic
  :config
  (add-hook 'python-mode-hook 'importmagic-mode)
  (setq importmagic-python-interpreter "~/miniforge3/bin/python3"))

(use-package pyvenv
  :config
  (cond
   ((file-directory-p "~/miniforge3/envs")
    (setenv "WORKON_HOME" "~/miniforge3/envs"))
   ((file-directory-p "~/opt/miniforge3/envs")
    (setenv "WORKON_HOME" "~/opt/miniforge3/envs")))
  (pyvenv-mode 1))

(use-package lsp-pyright
  :hook (python-mode . (lambda () (require 'lsp-pyright) (lsp-deferred)))
  :config
  (add-hook 'pyvenv-post-activate-hooks (lambda () (lsp-restart-workspace)))
  (add-hook 'pyvenv-post-deactivate-hooks (lambda () (lsp-restart-workspace)))

  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-tramp-connection (lambda ()
                                            (cons "pyright-langserver"
                                                  lsp-pyright-langserver-command-args)))
    :major-modes '(python-mode)
    :remote? t
    :server-id 'pyright-remote
    :multi-root t
    :priority 3
    :initialization-options (lambda () (ht-merge (lsp-configuration-section "pyright")
                                                 (lsp-configuration-section "python")))
    :initialized-fn (lambda (workspace)
                      (with-lsp-workspace workspace
                        (lsp--set-configuration
                         (ht-merge (lsp-configuration-section "pyright")
                                   (lsp-configuration-section "python")))))
    :download-server-fn (lambda (_client callback error-callback _update?)
                          (lsp-package-ensure 'pyright callback error-callback))
    :notification-handlers (lsp-ht ("pyright/beginProgress" 'lsp-pyright--begin-progress-callback)
                                   ("pyright/reportProgress" 'lsp-pyright--report-progress-callback)
                                   ("pyright/endProgress" 'lsp-pyright--end-progress-callback))))

  ;; [daft-hard-coded] Adding directory paths containing Pyright from remote servers to the list 'tramp-remote-path'.
  (add-to-list 'tramp-remote-path "/home/genai/.nvm/versions/node/v22.13.1/bin")
  (add-to-list 'tramp-remote-path "/home/mplab/.nvm/versions/node/v22.13.1/bin"))

;;(use-package elpy
;;  :init
;;  (add-to-list 'auto-mode-alist '("\\.py$" . python-mode))
;;  :config
;;  (setq elpy-rpc-python-command "python3")
;;  (setq eldoc-idle-delay 1)  ;; in second
;;  (defun python-send-buffer-with-args (args)
;;    (interactive "sPython arguments: ")
;;    (let ((source-buffer (current-buffer))
;;          (current-buffer-name (buffer-name)))
;;      (with-temp-buffer
;;        (insert "import sys; sys.argv = '''" current-buffer-name " " args "'''.split()\n")
;;        (insert-buffer-substring source-buffer)
;;        (elpy-shell-send-buffer))))
;;  (define-key elpy-mode-map (kbd "C-c C-a") 'python-send-buffer-with-args)
;;  :bind (:map elpy-mode-map
;;              ("M-." . elpy-goto-definition)
;;              ("M-," . pop-tag-mark)))
;;(elpy-enable)

;; EIN -- Emacs IPython Notebook
;; https://github.com/millejoh/emacs-ipython-notebook
(use-package ein
  :config
  ;; https://github.com/millejoh/emacs-ipython-notebook/issues/88
  (defun ein:preview-md-cell-latex ()
    "Preview LaTeX from the current markdown cell in a separate buffer."
    (interactive)
    (let* ((cell (ein:worksheet-get-current-cell))
           (buffer (if (ein:markdowncell-p cell)
                       (get-buffer-create "*ein: LaTeX in Markdown preview*")
                     (error "Not on a markdown cell"))))
      (with-current-buffer buffer
        (when buffer-read-only
          (toggle-read-only))
        (unless (= (point-min) (point-max))
          (delete-region (point-min) (point-max)))
        (insert (slot-value cell :input))
        (goto-char (point-min))
        (org-mode)
        (org-toggle-latex-fragment 16)
        (special-mode)
        (unless buffer-read-only
          (toggle-read-only))
        (display-buffer
         buffer
         '((display-buffer-below-selected display-buffer-at-bottom)
           (inhibit-same-window . t)))
        (fit-window-to-buffer (window-in-direction 'below))))))

;;==============================================================================
;; Javascript/Typescript
;;
;; - lsp-typescript server installation
;;   M-x lsp-install-server RET ts-ls RET
;;    or
;;   npm i -g typescript-language-server; npm i -g typescript
;;
;; - vscode-json-languageserver installation
;;   M-x lsp-install-server RET json-ls RET
;;    or
;;   npm i -g vscode-json-languageserver
;;
;;   https://emacs-lsp.github.io/lsp-mode/page/lsp-typescript/
;;   https://github.com/typescript-language-server/typescript-language-server
;;==============================================================================

;; https://github.com/emacs-typescript/typescript.el
(use-package typescript-mode)

(add-hook 'js-mode-hook (lambda () (lsp-deferred)))
(add-hook 'typescript-mode-hook (lambda () (lsp-deferred)))

;;==============================================================================
;; Rust
;;==============================================================================

(use-package rust-mode
  :init
  (setq rust-mode-treesitter-derive t)
  :config
  (add-hook 'rust-mode-hook
            (lambda () (setq indent-tabs-mode nil))))

;;==============================================================================
;; haskell-mode
;;==============================================================================

(use-package haskell-mode)

;;==============================================================================
;; lua-mode
;;==============================================================================

(use-package lua-mode
  :config
  (autoload 'lua-mode "lua-mode" "Lua editing mode." t)
  (add-to-list 'auto-mode-alist '("\\.lua$" . lua-mode))
  (add-to-list 'interpreter-mode-alist '("lua" . lua-mode))
  (setq lua-indent-level 2))

;;==============================================================================
;; Objective C
;;
;; https://www.emacswiki.org/emacs/ObjectiveCMode
;;==============================================================================

(add-to-list 'auto-mode-alist '("\\.mm\\'" . objc-mode))

(add-to-list 'magic-mode-alist
             `(,(lambda ()
                  (and (buffer-file-name)
                       (string= (file-name-extension buffer-file-name) "h")
                       (re-search-forward "@\\<interface\\>"
                                          magic-mode-regexp-match-limit t)))
               . objc-mode))

(require 'find-file) ;; for the "cc-other-file-alist" variable
(nconc (cadr (assoc "\\.h\\'" cc-other-file-alist)) '(".m" ".mm"))

(defun ff-get-file-name--ff-get-file-name-framework (orig-fun search-dirs fname-stub &rest args)
  "Search for Mac framework headers as well as POSIX headers."
  (or
   (if (string-match "\\(.*?\\)/\\(.*\\)" fname-stub)
       (let* ((framework (match-string 1 fname-stub))
              (header (match-string 2 fname-stub))
              (fname-stub (concat framework ".framework/Headers/" header)))
         (apply orig-fun search-dirs fname-stub args)))
   (apply orig-fun search-dirs fname-stub args)))
(advice-add 'ff-get-file-name :around #'ff-get-file-name--ff-get-file-name-framework)

;; for lsp-mode
(add-hook 'objc-mode-hook 'lsp-deferred)

;; objc-font-lock
(use-package objc-font-lock)

;;==============================================================================
;; Swift
;;
;; https://github.com/swift-emacs/swift-mode
;;==============================================================================

(use-package swift-mode)

;;==============================================================================
;; cuda-mode
;;==============================================================================

(use-package cuda-mode)

;;==============================================================================
;; JSON
;;==============================================================================

(use-package json-mode)

;; https://github.com/sterlingg/json-snatcher
(use-package json-snatcher
  :config
  (defun js-mode-bindings ()
    "Sets a hotkey for using the json-snatcher plugin"
    (when (string-match  "\\.json$" (buffer-name))
      (local-set-key (kbd "C-c C-g") 'jsons-print-path)))
  (add-hook 'js-mode-hook 'js-mode-bindings)
  (add-hook 'js2-mode-hook 'js-mode-bindings))

(use-package json-reformat)

;;==============================================================================
;; yaml-mode
;;==============================================================================

(use-package yaml-mode
  :config
  (add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-mode))
  (add-hook 'yaml-mode-hook
            #'(lambda ()
                (define-key yaml-mode-map "\C-m" 'newline-and-indent))))

;;==============================================================================
;; qml-mode
;;==============================================================================

(use-package qml-mode
  :config
  (autoload 'qml-mode "qml-mode" "Editing Qt Declarative." t)
  (add-to-list 'auto-mode-alist '("\\.qml$" . qml-mode)))

;;==============================================================================
;; cmake-mode
;;==============================================================================

(use-package cmake-mode)

;;==============================================================================
;; i3wm-config-mode
;;==============================================================================

(use-package i3wm-config-mode)

;;==============================================================================
;; fish-mode
;;==============================================================================

(use-package fish-mode)

;;==============================================================================
;; ligature
;;
;; https://github.com/mickeynp/ligature.el
;;==============================================================================

(use-package ligature
  :config
  ;; Enable the "www" ligature in every possible major mode
  (ligature-set-ligatures 't '("www"))
  ;; Enable traditional ligature support in eww-mode, if the
  ;; `variable-pitch' face supports it
  (ligature-set-ligatures 'eww-mode '("ff" "fi" "ffi"))
  ;; Enable all Cascadia Code ligatures in programming modes
  (ligature-set-ligatures 'prog-mode '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
                                       ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
                                       "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
                                       "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
                                       "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
                                       "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
                                       "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
                                       "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
                                       ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
                                       "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
                                       "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
                                       "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
                                       "\\\\" "://"))
  ;; Enables ligature checks globally in all buffers. You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))

;;==============================================================================
;; Docker 🐳
;;==============================================================================

;; https://github.com/Silex/docker.el
(use-package docker)

;; https://github.com/spotify/dockerfile-mode
(use-package dockerfile-mode
  :config
  (add-to-list 'auto-mode-alist '("Dockerfile\\'" . dockerfile-mode)))

;; https://github.com/meqif/docker-compose-mode
(use-package docker-compose-mode)

;;==============================================================================
;; Graphviz
;;
;; https://graphviz.org/
;;==============================================================================

;; https://github.com/ppareit/graphviz-dot-mode
(use-package graphviz-dot-mode
  :config
  (setq graphviz-dot-indent-width 4)
  (add-hook 'graphviz-dot-mode-hook 'company-mode))

;;==============================================================================
;; focus
;;==============================================================================

(use-package focus)

;;==============================================================================
;; rich-minority
;;==============================================================================

(use-package rich-minority)

;;==============================================================================
;; emeld
;;
;; https://github.com/captainflasmr/emeld
;;==============================================================================

(use-package emeld
  :ensure t)

;;==============================================================================
;; ediff
;;
;; https://oremacs.com/2015/01/17/setting-up-ediff/
;;==============================================================================

(defmacro csetq (variable value)
  `(funcall (or (get ',variable 'custom-set)
                'set-default)
            ',variable ,value))
(csetq ediff-window-setup-function 'ediff-setup-windows-plain)
(csetq ediff-split-window-function 'split-window-horizontally)
(csetq ediff-diff-options "-w")
(add-hook 'ediff-after-quit-hook-internal 'winner-undo)

;;==============================================================================
;; vdiff
;;
;; https://github.com/justbur/emacs-vdiff
;; https://github.com/justbur/emacs-vdiff-magit
;;==============================================================================

(use-package vdiff
  :config
  (define-key vdiff-mode-map (kbd "C-c") vdiff-mode-prefix-map)

  ;; Whether to lock scrolling by default when starting vdiff
  (setq vdiff-lock-scrolling t)

  ;; diff program/algorithm to use. Allows choice of diff or git diff along with
  ;; the various algorithms provided by these commands. See
  ;; `vdiff-diff-algorithms' for the associated command line arguments.
  (setq vdiff-diff-algorithm 'git-diff)

  ;; diff3 command to use. Specify as a list where the car is the command to use
  ;; and the remaining elements are the arguments to the command.
  (setq vdiff-diff3-command '("diff3"))

  ;; Don't use folding in vdiff buffers if non-nil.
  (setq vdiff-disable-folding t)

  ;; Unchanged lines to leave unfolded around a fold
  (setq vdiff-fold-padding 6)

  ;; Minimum number of lines to fold
  (setq vdiff-min-fold-size 4)

  ;; If non-nil, allow closing new folds around point after updates.
  (setq vdiff-may-close-fold-on-point t)

  ;; Function that returns the string printed for a closed fold. The arguments
  ;; passed are the number of lines folded, the text on the first line, and the
  ;; width of the buffer.
  (setq vdiff-fold-string-function 'vdiff-fold-string-default)

  ;; Default syntax table class code to use for identifying "words" in
  ;; `vdiff-refine-this-change'. Some useful options are
  ;;
  ;; "w"   (default) words
  ;; "w_"  symbols (words plus symbol constituents)
  ;;
  ;; For more information see
  ;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Syntax-Class-Table.html
  (setq vdiff-default-refinement-syntax-code "w")

  ;; If non-nil, automatically refine all hunks.
  (setq vdiff-auto-refine t)

  ;; How to represent subtractions (i.e., deleted lines). The
  ;; default is full which means add the same number of (fake) lines
  ;; as those that were removed. The choice single means add only one
  ;; fake line. The choice fringe means don't add lines but do
  ;; indicate the subtraction location in the fringe.
  (setq vdiff-subtraction-style 'full)

  ;; Character to use for filling subtraction lines. See also
  ;; `vdiff-subtraction-style'.
  (setq vdiff-subtraction-fill-char ?-))

(use-package vdiff-magit
  :config
  (define-key magit-mode-map "e" 'vdiff-magit-dwim)
  (define-key magit-mode-map "E" 'vdiff-magit)
  (transient-suffix-put 'magit-dispatch "e" :description "vdiff (dwim)")
  (transient-suffix-put 'magit-dispatch "e" :command 'vdiff-magit-dwim)
  (transient-suffix-put 'magit-dispatch "E" :description "vdiff")
  (transient-suffix-put 'magit-dispatch "E" :command 'vdiff-magit)

  ;; This flag will default to using ediff for merges.
  ;; (setq vdiff-magit-use-ediff-for-merges nil)

  ;; Whether vdiff-magit-dwim runs show variants on hunks.  If non-nil,
  ;; vdiff-magit-show-staged or vdiff-magit-show-unstaged are called based on what
  ;; section the hunk is in.  Otherwise, vdiff-magit-dwim runs vdiff-magit-stage
  ;; when point is on an uncommitted hunk.
  ;; (setq vdiff-magit-dwim-show-on-hunks nil)

  ;; Whether vdiff-magit-show-stash shows the state of the index.
  ;; (setq vdiff-magit-show-stash-with-index t)

  ;; Only use two buffers (working file and index) for vdiff-magit-stage
  ;; (setq vdiff-magit-stage-is-2way nil)
  )

;;==============================================================================
;; diff-hl
;;
;; diff-hl-mode highlights uncommitted changes on the left side of the window,
;; allows you to jump between and revert them selectively.
;;
;; https://github.com/dgutov/diff-hl
;;==============================================================================

(use-package diff-hl
  :config
  (global-diff-hl-mode +1)
  (diff-hl-flydiff-mode +1)
  (add-hook 'dired-mode-hook 'diff-hl-dired-mode)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh t))

;;==============================================================================
;; pdf-tools
;;==============================================================================

(use-package pdf-tools
  :config
  (pdf-tools-install)
  (add-hook 'pdf-tools-enabled-hook (lambda ()
                                      (pdf-view-fit-page-to-window)
                                      (pdf-isearch-batch-mode))))

;;==============================================================================
;; emureader
;;
;; pacman: sudo pacman -S mupdf mupdf-tools
;; apt: sudo apt install mupdf mupdf-tools
;;==============================================================================

(use-package emureader)

;;==============================================================================
;; nov - EPUB file reader
;;
;; https://depp.brause.cc/nov.el/
;;==============================================================================

(use-package nov
  :config
  (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
  (setq nov-text-width t)
  (defun daftemacs/nov-mode-hook ()
    (face-remap-add-relative 'variable-pitch :family "IBM 3270" :height 2.0)
    (visual-line-mode t))
  (add-hook 'nov-mode-hook 'daftemacs/nov-mode-hook))

;;==============================================================================
;; vterm
;;
;; - Install libvterm for MacOS
;;   $ brew install libvterm
;;
;; https://github.com/akermu/emacs-libvterm
;; https://github.com/suonlight/multi-vterm
;;==============================================================================

(use-package vterm
  :config
  (setq vterm-shell explicit-shell-file-name
        vterm-tramp-shells '(("ssh" "/bin/zsh") ("docker" "/bin/sh"))
        vterm-max-scrollback 1000000)

  (defun vterm-clear-all ()
    (interactive)
    (vterm-clear)
    (vterm-clear-scrollback))

  (add-hook 'vterm-mode-hook (lambda ()
                               (define-key vterm-mode-map (kbd "M-0") 'treemacs-or-neotree-select-window)
                               (define-key vterm-mode-map (kbd "M-]") 'centaur-tabs-forward)
                               (define-key vterm-mode-map (kbd "C-S-k") 'vterm-clear-all)
                               (define-key vterm-mode-map (kbd "C-c ESC ESC") 'kill-side-windows)

                               (setq-local global-hl-line-mode nil))))

(use-package multi-vterm
  :config
  (setq multi-vterm-dedicated-window-height 40)

  (defvar multi-vterm-dedicated-buffer-lock-state nil)

  (defun multi-vterm-dedicated-buffer-lock-toggle ()
    (interactive)
    (if multi-vterm-dedicated-buffer-lock-state
        (progn
          (hide-mode-line-mode)
          (setq multi-vterm-dedicated-buffer-lock-state nil)
          (message "multi-vterm-dedicated-buffer UNLOCKED."))
      (progn
        (hide-mode-line-mode -1)
        (redraw-frame)
        (setq multi-vterm-dedicated-buffer-lock-state t)
        (message "multi-vterm-dedicated-buffer LOCKED."))))

  (defun multi-vterm-dedicated--buffer-focus-out ()
    (if (and (multi-vterm-dedicated-exist-p) (not multi-vterm-dedicated-buffer-lock-state))
        (multi-vterm-dedicated-close)))

  (add-hook 'vterm-mode-hook (lambda ()
                               (define-key vterm-mode-map (kbd "C-c r") 'multi-vterm-rename-buffer)
                               (define-key vterm-mode-map (kbd "C-c l") 'multi-vterm-dedicated-buffer-lock-toggle)

                               (let ((buffer (current-buffer)))
                                 (when (string-prefix-p "*vterminal - dedicated" (buffer-name buffer))
                                   (hide-mode-line-mode)
                                   (define-key vterm-mode-map (kbd "C-x 1") #'(lambda ()
                                                                                (interactive)
                                                                                (message "`delete-other-windows` is disabled in the vterminal dedicated window.")))
                                   (define-key vterm-mode-map (kbd "C-x 2") #'(lambda ()
                                                                                (interactive)
                                                                                (message "`split-window-below` is disabled in the vterminal dedicated window.")))
                                   (define-key vterm-mode-map (kbd "C-x 3") #'(lambda ()
                                                                                (interactive)
                                                                                (message "`split-window-right` is disabled in the vterminal dedicated window.")))
                                   (buffer-focus-out-callback 'multi-vterm-dedicated--buffer-focus-out buffer)))))

  (defun multi-vterm-dedicated--change-height-on-frame-size-change (&optional _)
    (when (multi-vterm-dedicated-exist-p)
      (setq multi-vterm-dedicated-window-height (multi-vterm-current-window-height multi-vterm-dedicated-window))))

  (add-hook 'window-size-change-functions
            #'multi-vterm-dedicated--change-height-on-frame-size-change))

;;==============================================================================
;; ansi-term
;;
;; https://oremacs.com/2015/01/01/three-ansi-term-tips/
;;==============================================================================

(defun oleh-term-exec-hook ()
  (let* ((buff (current-buffer))
         (proc (get-buffer-process buff)))
    (set-process-sentinel
     proc
     `(lambda (process event)
        (if (string= event "finished\n")
            (kill-buffer ,buff))))))

(add-hook 'term-exec-hook 'oleh-term-exec-hook)

(eval-after-load "term"
  '(define-key term-raw-map (kbd "C-c C-y") 'term-paste))

;;==============================================================================
;; Eshell
;;==============================================================================

(add-hook 'eshell-mode-hook
          (lambda ()
            (local-set-key (kbd "C-c k") (lambda () (interactive) (eshell/clear 1)))))

;;==============================================================================
;; Asynchronous Shell Command Excution
;;
;; http://stackoverflow.com/questions/16815598/
;; run-commands-in-emacs-asynchronously-but-display-output-incrementally
;;==============================================================================

(defun execute-commands (buffer &rest commands)
  "Execute a list of shell commands sequentially"
  (with-current-buffer buffer
    (set (make-local-variable 'commands-list) commands)
    (start-next-command)))

(defun start-next-command ()
  "Run the first command in the list"
  (if (null commands-list)
      (insert "\nDone.")
    (let ((command  (car commands-list)))
      (setq commands-list (cdr commands-list))
      (insert (format ">> %s\n" command))
      (let ((process (start-process-shell-command command (current-buffer) command)))
        (set-process-sentinel process 'sentinel)))))

(defun sentinel (p e)
  "After a process exited, call `start-next-command' again"
  (let ((buffer (process-buffer p)))
    (when (not (null buffer))
      (with-current-buffer buffer
        ;(insert (format "Command `%s' %s" p e) )
        (start-next-command)))))

;;==============================================================================
;; Killing Buffers
;;
;; https://www.emacswiki.org/emacs/KillingBuffers
;;==============================================================================

(defun kill-other-buffers ()
  "Kill all other buffers."
  (interactive)
  (mapc 'kill-buffer (delq (current-buffer) (buffer-list))))

;;==============================================================================
;; Window Policy on Following Links
;;
;; The commands which follow a link open the target in another window: the
;; default value of `org-link-frame-setup' is `find-file-other-window'.  So a
;; click on a link always splits the frame.  The advice below replaces that
;; choice with the following policy: pop up a new window only when the frame
;; shows a single window, otherwise display the buffer in the selected window.
;;==============================================================================

(defun daftemacs/display-buffer-split-if-sole-window (buffer alist)
  "Display BUFFER in a new window only when the frame is not split yet.
When the frame already shows more than one window, BUFFER is displayed in the
selected window instead of popping up a new window.  ALIST is the action alist
passed by `display-buffer'.

This is an action function for buffer display."
  (if-let* ((window (and (one-window-p 'nomini)
                         (split-window-sensibly (selected-window)))))
      (window--display-buffer buffer window 'window alist)
    ;; `display-buffer-same-window' refuses to use the selected window when
    ;; ALIST asks for another one; the window configuration wins here.
    (display-buffer-same-window buffer (assq-delete-all 'inhibit-same-window alist))))

(defvar daftemacs-link-follow-commands
  '(org-open-at-point             ; Org link: mouse-1/mouse-2 click, C-c C-l
    org-agenda-open-link          ; Org link in an agenda buffer
    push-button                   ; help cross-reference, Custom widget, ... click
    widget-button-press           ; ... and its keyboard equivalent
    Info-follow-nearest-node      ; Info reference: RET, mouse-1/mouse-2 click
    markdown-follow-link-at-point ; Markdown link: mouse-2 click, C-c C-l
    markdown-follow-thing-at-point)
  "Commands which follow a link and therefore obey the window policy above.
Add a command here when its link still splits windows undesirably; commands
which are not defined yet are advised as soon as their package is loaded.

Jumping to a search result is handled by the policy below.  Commands which
list candidates -- `dired-mouse-find-file', `org-agenda-goto-mouse' -- are
left out: their own buffer is meant to stay visible, unlike a hyperlink.")

(defun daftemacs/around-link-follow-window-policy (original &rest arguments)
  "Follow a link with ORIGINAL obeying `daftemacs/display-buffer-split-if-sole-window'."
  (let ((inhibit-same-window nil)
        (switch-to-buffer-obey-display-actions t)
        (display-buffer-alist
         (cons '(t daftemacs/display-buffer-split-if-sole-window)
               display-buffer-alist)))
    (apply original arguments)))

(dolist (command daftemacs-link-follow-commands)
  (advice-add command :around #'daftemacs/around-link-follow-window-policy))

;;==============================================================================
;; Window Policy on Search Results
;;
;; `compilation-goto-locus', the code behind a click on a grep/rg/Occur match,
;; shows the match with (pop-to-buffer ... 'other-window) and `pop-up-windows'
;; set, so clicking matches of different files pops up yet another window until
;; the frame is filled.  The advice below keeps the search buffer visible,
;; reuses a window which is already open and splits the frame only when it is
;; not split yet, which limits it to two windows.
;;==============================================================================

(defun daftemacs/pick-reusable-window ()
  "Return an existing window which may display another buffer, or nil.
The selected window, the minibuffer and the windows dedicated to their buffer
are no candidates."
  (let ((window (get-lru-window nil nil t)))
    (when (and (window-live-p window)
               (not (window-dedicated-p window)))
      window)))

(defun daftemacs/display-buffer-at-most-two-windows (buffer alist)
  "Display BUFFER without adding a third window to the frame.
BUFFER is displayed in the window which shows it already, or in another
existing window of the frame, or -- when the frame is not split yet -- in a new
window.  ALIST is the action alist passed by `display-buffer'.

This is an action function for buffer display."
  (or (display-buffer-reuse-window buffer alist)
      (let ((window (and (not (one-window-p 'nomini))
                         (daftemacs/pick-reusable-window))))
        (and window (window--display-buffer buffer window 'reuse alist)))
      (let ((window (and (one-window-p 'nomini)
                         (split-window-sensibly (selected-window)))))
        (and window (window--display-buffer buffer window 'window alist)))
      (display-buffer-same-window buffer (assq-delete-all 'inhibit-same-window alist))))

(defvar daftemacs-search-result-commands
  '(next-error                        ; next-error/previous-error of any mode
    compile-goto-error                ; grep/rg/compile entry: RET
    compile-mouse-goto-error          ; ... and mouse-1/mouse-2 click (an alias)
    deadgrep-visit-result             ; deadgrep entry: RET
    deadgrep-visit-result-other-window)
  "Commands which jump to a search result and obey the window policy above.
Like `daftemacs-link-follow-commands', commands of packages which are not
loaded yet are advised as soon as they are defined.")

(defun daftemacs/around-search-result-window-policy (original &rest arguments)
  "Jump to a search result with ORIGINAL obeying
`daftemacs/display-buffer-at-most-two-windows'."
  (let ((switch-to-buffer-obey-display-actions t)
        (display-buffer-alist
         (cons '(t daftemacs/display-buffer-at-most-two-windows)
               display-buffer-alist)))
    (apply original arguments)))

(dolist (command daftemacs-search-result-commands)
  (advice-add command :around #'daftemacs/around-search-result-window-policy))

;;==============================================================================
;; Window Resize
;;
;; https://www.emacswiki.org/emacs/WindowResize
;;==============================================================================

(defun enlarge-margin-horizontally (delta)
  (let ((wm (window-margins (selected-window))))
    (if (not (car wm))
        (set-window-margins (selected-window) delta delta)
      (set-window-margins (selected-window) (+ (cdr wm) delta) (+ (cdr wm) delta))))
  ;; The workaround for the problem that the window's margin is not changed immediately when 'centaur-tabs-local-mode' is turned on.
  (if centaur-tabs-local-mode
      (window-resize nil 0 t)))

(defun shrink-margin-horizontally (delta)
  (let ((wm (window-margins (selected-window))))
    (if (car wm)
        (let ((nlm (- (cdr wm) delta))
              (nrm (- (cdr wm) delta)))
          (set-window-margins (selected-window) (if (< nlm 0) 0 nlm) (if (< nrm 0) 0 nrm)))))
  ;; The workaround for the problem that the window's margin is not changed immediately when 'centaur-tabs-local-mode' is turned on.
  (if centaur-tabs-local-mode
      (window-resize nil 0 t)))

(defun resize-window-and-margin (&optional arg)
  "*Resize window interactively."
  (interactive "p")
  (setq arg 4)
  (if (one-window-p)
      (let (c)
        (catch 'done
          (while t
            (message
             "+=widen margin, -=narrow margin, 1-9=unit(%d), q=quit"
             arg)
            (setq c (read-char))
            (condition-case ()
                (cond
                 ((= c ?+) (enlarge-margin-horizontally arg))
                 ((= c ?-) (shrink-margin-horizontally arg))
                 ((= c ?\^G) (keyboard-quit))
                 ((= c ?q) (throw 'done t))
                 ((and (> c ?0) (<= c ?9)) (setq arg (- c ?0)))
                 (t (beep)))
              (error (beep))))))
    (let (c)
      (catch 'done
        (while t
          (message
           "h=heighten, s=shrink, w=widen, n=narrow, b=balance, +=widen margin, -=narrow margin | 1-9=unit(%d), q=quit"
           arg)
          (setq c (read-char))
          (condition-case ()
              (cond
               ((= c ?h) (enlarge-window arg))
               ((= c ?s) (shrink-window arg))
               ((= c ?w) (enlarge-window-horizontally arg))
               ((= c ?n) (shrink-window-horizontally arg))
               ((= c ?+) (enlarge-margin-horizontally arg))
               ((= c ?-) (shrink-margin-horizontally arg))
               ((= c ?b) (balance-windows))
               ((= c ?\^G) (keyboard-quit))
               ((= c ?q) (throw 'done t))
               ((and (> c ?0) (<= c ?9)) (setq arg (- c ?0)))
               (t (beep)))
            (error (beep)))))))
  (message "Done."))

(defun resize-window (&optional arg)
  "*Resize window interactively."
  (interactive "p")
  (if (one-window-p)
      (error "Cannot resize sole window"))
  (setq arg 4)
  (let (c)
    (catch 'done
      (while t
        (message
         "h=heighten, s=shrink, w=widen, n=narrow, b=balance | 1-9=unit(%d), q=quit"
         arg)
        (setq c (read-char))
        (condition-case ()
            (cond
             ((= c ?h) (enlarge-window arg))
             ((= c ?s) (shrink-window arg))
             ((= c ?w) (enlarge-window-horizontally arg))
             ((= c ?n) (shrink-window-horizontally arg))
             ((= c ?b) (balance-windows))
             ((= c ?\^G) (keyboard-quit))
             ((= c ?q) (throw 'done t))
             ((and (> c ?0) (<= c ?9)) (setq arg (- c ?0)))
             (t (beep)))
          (error (beep))))))
  (message "Done."))

;;==============================================================================
;; fzf
;;
;; https://github.com/bling/fzf.el
;;==============================================================================

(use-package fzf
  :config
  (setq fzf/args "-x --color bw --print-query --margin=1,0 --no-hscroll"
        fzf/executable "fzf"
        fzf/git-grep-args "-i --line-number %s"
        ;; command used for `fzf-grep-*` functions
        ;; example usage for ripgrep:
        ;; fzf/grep-command "rg --no-heading -nH"
        fzf/grep-command "grep -nrH"
        ;; If nil, the fzf buffer will appear at the top of the window
        fzf/position-bottom t
        fzf/window-height 15))

;;==============================================================================
;; find-file-hook for handling the very large file
;;
;; https://stackoverflow.com/questions/18316665/
;; how-to-improve-emacs-performance-when-view-large-file
;;==============================================================================

(defun disable-slow-modes ()
  (interactive)
  (setq bidi-display-reordering nil)
  (jit-lock-mode nil)
  (set (make-variable-buffer-local 'font-lock-mode) nil)
  (set (make-variable-buffer-local 'global-hl-line-mode) nil))

(defun daftemacs/find-file-check-if-very-large-file-hook ()
  "If a file is over 2MB, turn off modes of the buffer that make it slow."
  (when (> (buffer-size) (* 2 1024 1024))
    (disable-slow-modes)))
(add-hook 'find-file-hook 'daftemacs/find-file-check-if-very-large-file-hook)

;;==============================================================================
;; vlf
;;
;; https://github.com/m00natic/vlfi
;;==============================================================================

(use-package vlf)

;;==============================================================================
;; keyfreq
;;==============================================================================

(use-package keyfreq
  :config
  (keyfreq-mode 1)
  (keyfreq-autosave-mode 1))

;;==============================================================================
;; imenu-list
;;==============================================================================

(use-package imenu-list)

;;==============================================================================
;; shrink-path
;;==============================================================================

(use-package shrink-path)

;;==============================================================================
;; Dos To Unix
;;
;; https://www.emacswiki.org/emacs/DosToUnix
;;==============================================================================

(defun dos2unix (buffer)
  "Automate M-% C-q C-m RET C-q C-j RET"
  (interactive "*b")
  (save-excursion
    (goto-char (point-min))
    (while (search-forward (string ?\C-m) nil t)
      (replace-match (string ?\C-j) nil t))))

;;==============================================================================
;; Syntax Color Hex/HSL Color Strings
;;
;; http://ergoemacs.org/emacs/emacs_CSS_colors.html
;;==============================================================================

(defun syntax-color-hex ()
  "Syntax color text of the form 「#ff1100」 and 「#abc」 in current buffer."
  (interactive)
  (font-lock-add-keywords
   nil
   '(("#[[:xdigit:]]\\{3\\}"
      (0 (put-text-property
          (match-beginning 0)
          (match-end 0)
          'face (list :background
                      (let* (
                             (ms (match-string-no-properties 0))
                             (r (substring ms 1 2))
                             (g (substring ms 2 3))
                             (b (substring ms 3 4)))
                        (concat "#" r r g g b b))))))
     ("#[[:xdigit:]]\\{6\\}"
      (0 (put-text-property
          (match-beginning 0)
          (match-end 0)
          'face (list :background (match-string-no-properties 0)))))))
  (font-lock-flush))

(defun syntax-color-hsl ()
  "Syntax color CSS's HSL color spec eg 「hsl(0,90%,41%)」 in current buffer."
  (interactive)
  (require 'color)
  (font-lock-add-keywords
   nil
   '(("hsl( *\\([0-9]\\{1,3\\}\\) *, *\\([0-9]\\{1,3\\}\\)% *, *\\([0-9]\\{1,3\\}\\)% *)"
      (0 (put-text-property
          (+ (match-beginning 0) 3)
          (match-end 0)
          'face
          (list
           :background
           (concat
            "#"
            (mapconcat
             'identity
             (mapcar
              (lambda (x) (format "%02x" (round (* x 255))))
              (color-hsl-to-rgb
               (/ (string-to-number (match-string-no-properties 1)) 360.0)
               (/ (string-to-number (match-string-no-properties 2)) 100.0)
               (/ (string-to-number (match-string-no-properties 3)) 100.0)))
             "" )) ;  "#00aa00"
           ))))))
  (font-lock-flush))

(add-hook 'css-mode-hook 'syntax-color-hex)
(add-hook 'css-mode-hook 'syntax-color-hsl)
(add-hook 'php-mode-hook 'syntax-color-hex)
(add-hook 'php-mode-hook 'syntax-color-hsl)
(add-hook 'html-mode-hook 'syntax-color-hex)
(add-hook 'html-mode-hook 'syntax-color-hsl)

;;==============================================================================
;; neato-graph-bar
;;==============================================================================

(use-package neato-graph-bar)

;;==============================================================================
;; proced
;;==============================================================================

(use-package proced-narrow)

(setq proced-tree-flag t)

(add-hook 'proced-mode-hook
          (lambda ()
            (local-set-key (kbd "N") #'proced-narrow)
            (local-set-key (kbd "!") #'proced-update)))

;;==============================================================================
;; disk-usage
;;
;; https://gitlab.com/ambrevar/emacs-disk-usage
;;==============================================================================

(use-package disk-usage)

;;==============================================================================
;; gt
;;
;; https://github.com/lorniu/gt.el
;;==============================================================================

(use-package gt
  :config
  (setq gt-langs '(en ko))
  (setq gt-default-translator
        (gt-translator
         :taker   (gt-taker :text 'buffer :pick 'paragraph)  ; config the Taker
         :engines (list (gt-google-engine) (gt-bing-engine)) ; specify the Engines
         :render  (gt-buffer-render)))                       ; config the Render
  (setq gt-preset-translators
        `((ts-1 . ,(gt-translator
                    :taker (gt-taker :langs '(en ko) :text 'word)
                    :engines (gt-bing-engine)
                    :render (gt-overlay-render)))
          (ts-2 . ,(gt-translator
                    :taker (gt-taker :langs '(en ko) :text 'sentence)
                    :engines (gt-google-engine)
                    :render (gt-insert-render)))
          (ts-3 . ,(gt-translator
                    :taker (gt-taker :langs '(en ko) :text 'buffer
                                     :pick 'word :pick-pred (lambda (w) (length> w 6)))
                    :engines (gt-google-engine)
                    :render (gt-overlay-render :type 'help-echo)))))
  (add-hook 'gt-buffer-render-init-hook #'visual-line-mode))

;;==============================================================================
;; gptel
;;==============================================================================

(use-package gptel
  :demand t
  :config
  (defun daftemacs/gptel-read-host-from-file (path default)
    "Read the host string from PATH if readable and non-empty, otherwise return DEFAULT."
    (let ((file (expand-file-name path)))
      (if (and (file-readable-p file)
               (not (file-directory-p file)))
          (let ((host (with-temp-buffer
                        (insert-file-contents file)
                        (string-trim (buffer-string)))))
            (if (string= host "") default host))
        default)))

  (defun daftemacs/gptel-read-key-from-file (path)
    "Read the API key from the text file at PATH, trimming surrounding whitespace and newlines."
    (let ((file (expand-file-name path)))
      (unless (file-readable-p file)
        (error "API key file not readable: %s" file))
      (with-temp-buffer
        (insert-file-contents file)
        (string-trim (buffer-string)))))

  (let ((host (daftemacs/gptel-read-host-from-file "~/.gptel-host" "localhost:12731"))
        (api-key-fn (lambda ()
                      (daftemacs/gptel-read-key-from-file "~/.daft-llm-api-key"))))
    ;; Default backend for general chat (keep reasoning enabled)
    (setq gptel-backend
          (gptel-make-openai "LlamaStash"
            :host host
            :protocol "http"
            :endpoint "/v1/chat/completions"
            :stream t
            :key api-key-fn
            :models '(halogen-qwen3.8-flash-next)))
    (setq gptel-model 'halogen-qwen3.8-flash-next)

    ;; Dedicated backend for gptel-magit (disable thinking)
    (setq daftemacs/gptel-magit-backend
          (gptel-make-openai "LlamaStash-NoThink"
            :host host
            :protocol "http"
            :endpoint "/v1/chat/completions"
            :stream t
            :key api-key-fn
            :request-params '(:chat_template_kwargs (:enable_thinking :json-false))
            :models '(halogen-qwen3.8-flash-next)))))

(use-package gptel-magit
  :after (gptel magit)
  :hook (magit-mode . gptel-magit-install)
  :config
  (setq gptel-magit-backend daftemacs/gptel-magit-backend
        gptel-magit-model 'halogen-qwen3.8-flash-next))

;;==============================================================================
;; mpv
;;==============================================================================

(use-package mpv)

;;==============================================================================
;; yeetube
;;
;; https://thanosapollo.org/projects/yeetube/
;; https://invidious.io/
;;==============================================================================

(use-package yeetube
  :config
  (setq yeetube-results-limit 50)
  (setq yeetube-player 'yeetube-mpv-play))

;;==============================================================================
;; elfeed
;;
;; https://github.com/skeeto/elfeed
;; https://github.com/karthink/elfeed-tube
;;==============================================================================

(use-package elfeed
  :config
  (setq elfeed-feeds
        '(;; Blog
          "https://darkpgmr.tistory.com/rss"
          "http://nullprogram.com/feed/"
          ("https://planet.emacslife.com/atom.xml" emacs)
          "http://arxiv.org/rss/cs.CV"
          ;; YouTube
          "https://www.youtube.com/feeds/videos.xml?channel_id=UCHnyfMqiRRG1u-2MsSQLbXA" ;; Veritasium
          ))

  (setq elfeed-show-mode-hook
        (lambda ()
          (cond
           ((string-equal system-type "gnu/linux")
            (set-face-attribute 'variable-pitch (selected-frame) :font (font-spec :family "JetBrains Mono" :size 25)))
           ((string-equal system-type "darwin")
            (set-face-attribute 'variable-pitch (selected-frame) :font (font-spec :family "JetBrains Mono" :size 12))))
          (setq fill-column 120)
          (setq elfeed-show-entry-switch #'daftemacs/show-elfeed)))

  (defun daftemacs/show-elfeed (buffer)
    (with-current-buffer buffer
      (setq buffer-read-only nil)
      (goto-char (point-min))
      (re-search-forward "\n\n")
      (fill-individual-paragraphs (point) (point-max))
      (setq buffer-read-only t))
    (switch-to-buffer buffer)))

(use-package elfeed-tube
  :after elfeed
  :demand t
  :config
  ;;(setq elfeed-tube-auto-save-p nil) ; default value
  ;;(setq elfeed-tube-auto-fetch-p t)  ; default value
  (elfeed-tube-setup)
  :bind (:map elfeed-show-mode-map
              ("F" . elfeed-tube-fetch)
              ([remap save-buffer] . elfeed-tube-save)
         :map elfeed-search-mode-map
              ("F" . elfeed-tube-fetch)
              ([remap save-buffer] . elfeed-tube-save)))

(use-package elfeed-tube-mpv
  :config
  (elfeed-tube-mpv-follow-mode)
  :bind (:map elfeed-show-mode-map
              ("C-c C-f" . elfeed-tube-mpv-follow-mode)
              ("C-c C-c" . elfeed-tube-mpv)
              ("C-c C-w" . elfeed-tube-mpv-where)))

;;==============================================================================
;; md4rd - Mode for reddit
;;
;; https://github.com/ahungry/md4rd
;;==============================================================================

(use-package md4rd
  :config
  (add-hook 'md4rd-mode-hook 'md4rd-indent-all-the-lines)
  (setq md4rd--oauth-client-id "daftcoder")
  (setq md4rd--oauth-redirect-uri "http://localhost:12345")
  ;;(setq md4rd--oauth-access-token "44428323-ci7Q1lW1XZadFiMIYPdQu2Xdj-asyw")
  ;;(setq md4rd--oauth-refresh-token "44428323-vwOa5w774LmcjoMcy7IxTySny2aXBw")
  ;;(message "md4rd--oauth-access-token: %s" md4rd--oauth-access-token)
  ;;(message "md4rd--oauth-refresh-token: %s" md4rd--oauth-refresh-token)
  ;;(run-with-timer 0 3540 'md4rd-refresh-login)
  (setq md4rd-subs-active '(emacs lisp+Common_Lisp prolog clojure rust)))

;;==============================================================================
;; hackernews-modern - Hacker News Modern Emacs Client
;;
;; https://git.andros.dev/andros/hackernews-modern-el
;;==============================================================================

(use-package hackernews-modern
  :config
  ;; Optional: enable emoji icons in the header and comment counts
  (setq hackernews-modern-enable-emojis t)
  ;; Optional: customize display width (default 80)
  (setq hackernews-modern-display-width 100)
  )

;;==============================================================================
;; devdocs (https://github.com/astoff/devdocs.el)
;; devdocs-browser (https://github.com/blahgeek/emacs-devdocs-browser)
;; biblio (https://github.com/cpitclaudel/biblio.el)
;; howdoyou (https://github.com/thanhvg/emacs-howdoyou)
;; arxiv-mode (https://github.com/fizban007/arxiv-mode)
;;==============================================================================

(use-package devdocs)
(use-package devdocs-browser)
(use-package biblio)
(use-package howdoyou)
(use-package arxiv-mode)

;;==============================================================================
;; fretboard
;;
;; https://github.com/skyefreeman/fretboard.el
;;==============================================================================

(use-package fretboard)

;;==============================================================================
;; stock-tracker
;;==============================================================================

(use-package stock-tracker
  :load-path "custom-packages/stock-tracker"
  :config
  ;; Refresh stock price every 5*10 secs
  (customize-set-variable 'stock-tracker-refresh-interval 1)
  ;; Set up as green, down as red
  (customize-set-variable 'stock-tracker-up-red-down-green nil))

;;==============================================================================
;; Global Keys
;;==============================================================================

(global-set-key (kbd "S-SPC") 'toggle-input-method)
(global-set-key (kbd "M-SPC") 'toggle-input-method) ;; 'Shift + Space' is recognized as 'M-SPC' on MacOS.

(global-set-key (kbd "M-x") 'counsel-M-x)
(global-set-key (kbd "C-x C-f") 'counsel-find-file)
(global-set-key (kbd "C-x C-b") 'bufler-sidebar)
(global-set-key (kbd "C-x C-S-b") 'persp-ibuffer)
(global-set-key (kbd "C-x b") 'persp-counsel-switch-buffer)
(global-set-key (kbd "C-x k") 'persp-kill-buffer*)
(global-set-key (kbd "C-x U") 'vundo)
(global-set-key (kbd "C-x _") 'whitespace-mode)

(global-set-key (kbd "M-o") 'ace-window)
(global-set-key (kbd "M-O") 'ace-select-previous-window)
(global-set-key (kbd "C-M-o") 'ace-swap-window)
(global-set-key (kbd "C-c o") 'projectile-find-other-file) ;; 'projectile-find-other-file or 'ff-find-other-file
(global-set-key (kbd "M-m") 'lsp-ui-imenu)
(global-set-key (kbd "M-M") 'imenu-list)
(global-set-key (kbd "M-0") 'treemacs-or-neotree-select-window)
(global-set-key (kbd "M-q") 'filldent-dwim)

(global-set-key (kbd "C-S-<up>") 'buf-focus-up)
(global-set-key (kbd "C-S-<down>") 'buf-focus-down)
(global-set-key (kbd "C-S-<left>") 'buf-focus-left)
(global-set-key (kbd "C-S-<right>") 'buf-focus-right)

(global-set-key (kbd "C-S-M-<up>") 'buf-move-up)
(global-set-key (kbd "C-S-M-<down>") 'buf-move-down)
(global-set-key (kbd "C-S-M-<left>") 'buf-move-left)
(global-set-key (kbd "C-S-M-<right>") 'buf-move-right)

(global-set-key (kbd "C-c m") 'magit)
(global-set-key (kbd "C-c 9") #'(lambda ()
                                  (interactive)
                                  (neotree-hide)
                                  (treemacs-select-window)))
(global-set-key (kbd "C-c 0") 'neotree-select-window)
(global-set-key (kbd "C-c s") 'swiper)
(global-set-key (kbd "C-c C-s") 'isearch-forward-regexp)
(global-set-key (kbd "C-c C-r") 'isearch-backward-regexp)
(global-set-key (kbd "C-c S") 'find-file-in-project)

(global-set-key (kbd "C-c b v") 'visual-line-mode)
(global-set-key (kbd "C-c b f") 'focus-mode)

(global-set-key (kbd "C-c p l") 'persp-state-load-default)

(global-set-key (kbd "C-c w c") 'centered-window-mode)
(global-set-key (kbd "C-c w l") 'centered-cursor-mode)
(global-set-key (kbd "C-c w s") 'resize-window)
(global-set-key (kbd "C-c w k") 'kill-buffer-and-window)

(global-set-key (kbd "C-c c r") 'counsel-register)
(global-set-key (kbd "C-c c e") 'counsel-recentf)
(global-set-key (kbd "C-c c s g") 'counsel-grep)
(global-set-key (kbd "C-c c s r") 'counsel-rg)
(global-set-key (kbd "C-c c s s") 'counsel-ag)

(global-set-key (kbd "C-c g g") 'gumshoe-persp-backtrack)
(global-set-key (kbd "C-c g G") 'gumshoe-peruse-globally)
(global-set-key (kbd "C-c g m") 'gumshoe-peruse-markers)
(global-set-key (kbd "C-c g M") 'gumshoe-drop-marker)

(defun open-dedicated-terminal ()
  (interactive)
  (multi-vterm-dedicated-toggle))

(defun open-terminal ()
  (interactive)
  (multi-vterm)
  ;;(eshell)
  ;;(ansi-term explicit-shell-file-name)
  )

(defun open-calculator ()
  (interactive)
  (calculator))

(add-hook 'calculator-mode-hook #'(lambda ()
                                    (let ((window (selected-window)))
                                      (if (< (window-height window) 3)
                                          (window-resize window 1)))))

(defun kill-side-windows ()
  (interactive)
  (treemacs-kill)
  (neotree-kill)
  (bufler-sidebar-close)
  (when (get-buffer-window "*Ilist*")
    (delete-window (get-buffer-window "*Ilist*")))
  (when (get-buffer "*lsp-ui-imenu*")
    (kill-buffer "*lsp-ui-imenu*"))
  (when (get-buffer minimap-buffer-name)
    (kill-buffer minimap-buffer-name))
  (when (get-buffer " *command-log*")
    (kill-buffer " *command-log*"))
  (when (multi-vterm-dedicated-exist-p)
    (multi-vterm-dedicated-close)))

(global-set-key (kbd "C-c u m") 'minimap-mode)
(global-set-key (kbd "C-c u s") 'open-dedicated-terminal)
(global-set-key (kbd "C-c u S") 'open-terminal)
(global-set-key (kbd "C-c u d") 'dirvish)
(global-set-key (kbd "C-c u D") 'dir-treeview-open)
(global-set-key (kbd "C-c u k") 'docker)
(global-set-key (kbd "C-c u c") 'open-calculator)
(when (string-equal system-type "gnu/linux")
  (global-set-key (kbd "C-c u p") 'neato-graph-bar))
(global-set-key (kbd "C-c u P") 'proced)
(global-set-key (kbd "C-c u u") 'disk-usage)
(global-set-key (kbd "C-c u t") 'gt-translate)
(global-set-key (kbd "C-c u f") 'elfeed)
(global-set-key (kbd "C-c u r") 'md4rd)
(global-set-key (kbd "C-c u h") 'hackernews-modern)
(global-set-key (kbd "C-c u a") 'arxiv-complex-search)
(global-set-key (kbd "C-c u o") 'stackoverflow-lookup)
(global-set-key (kbd "C-c u y") 'yeetube-search)
(global-set-key (kbd "C-c u $") 'stock-tracker-start)
(global-set-key (kbd "ESC ESC") 'kill-side-windows)

;; helpful
;; Note that the built-in `describe-function' includes both functions
;; and macros. `helpful-function' is functions only, so we provide
;; `helpful-callable' as a drop-in replacement.
(global-set-key (kbd "C-h f") #'helpful-callable)
(global-set-key (kbd "C-h v") #'helpful-variable)
(global-set-key (kbd "C-h k") #'helpful-key)

(global-set-key (kbd "C-h D") 'devdocs-browser-open)

;; GUD
(global-set-key [(shift f5)] 'gud-gdb)
(global-set-key [f5] 'gud-run)
(global-set-key [f6] 'gud-next)
(global-set-key [f7] 'gud-step)
(global-set-key [f8] #'(lambda ()
                         (interactive)
                         (call-interactively 'gud-tbreak)
                         (call-interactively 'gud-cont)))
(global-set-key [f9] 'gud-break)
(global-set-key [f10] 'gud-finish)
(global-set-key [f11] 'gdb-many-windows)

;;==============================================================================
;; Local Keys
;;==============================================================================

(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (local-set-key (kbd "C-c d") #'shortdoc-display-group)
            (local-set-key (kbd "C-c C-d") #'helpful-at-point)))

(add-hook 'python-mode-hook
          (lambda ()
            (define-key python-mode-map "\C-ca" 'py-autopep8)
            (define-key python-mode-map "\C-ce" 'pyvenv-workon)
            (define-key python-mode-map "\C-m" 'newline-and-indent)))

;;==============================================================================
;; command-log-mode
;;
;; https://github.com/lewang/command-log-mode
;;==============================================================================

(use-package command-log-mode
  :init
  (setq command-log-mode-key-binding-open-log nil))
