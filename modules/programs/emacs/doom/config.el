;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!

(load! "doom-dashboard.el" doom-user-dir)
(load! "org-config.el" doom-user-dir)
(load! "lsp.el" doom-user-dir)
(load! "ai.el" doom-user-dir)
(load! "../doom_vars.el")

;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
(setq user-full-name "Mel Bourgeois"
      user-mail-address "mason.bourgeois@gmail.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-unicode-font' -- for unicode glyphs
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

(setq! doom-font (font-spec :family "Maple Mono NF" :size 13.0 :weight 'normal :width 'normal))
;; Relax line height with text vertically centered.
;; Requires Emacs 31+ for the (ABOVE . BELOW) cons form of line-spacing.
(setq-default line-spacing '(0.03 . 0.03))
;; Undo doom hardcoding nerd fonts icons to "Symbols Nerd Font Mono"
;; in doom-ui.el for powerline symbols so they line up.
(add-hook! 'after-setting-font-hook (dolist (character '(#xe0b6 #xe0b4))
        (set-fontset-font t character "Maple Mono NF")))
(setq! doom-variable-pitch-font (font-spec :family "Source Serif 4" :size 20))
(setq! doom-symbols-font doom-font)
;; Use native unicode emoji rendering
(setq! emojify-display-style 'unicode)

;; Enable as many Maple Mono ligatures as possible!!
;; Generated with claude fable, but i mostly understand it
(let ((run "[][=<>|~:!#/+*?.{}_&;@(-]+")      ; any run of operator characters
      (hex "[0-9A-Fa-fx]*x[0-9A-Fa-f]+"))      ; 0xFF, 1920x1080
  ;; (set-font-ligatures! 'prog-mode nil)         ; drop Doom's default list
  (apply #'set-font-ligatures! 't
         `(,@(mapcar (lambda (c) (list (string c) run)) "-=<>|~:!#/+*?.{}_&;[]")
           ,@(mapcar (lambda (c) (list (string c) hex)) "0123456789")
           ("\\" "[]\\^$\"'`.*+()[{}|/?]")       ; thin backslash in escapes
           (" " ,(concat ">>" (substring run 0 -1) "*")) ; " >>" needs its leading space
           ("[" "[A-Z]+]")                       ; [TODO], [INFO], ...
           ("t" "odo))") ("f" "ixme))") ("T" "ODO))") ("F" "IXME))")
           ("C" "l+") ("a" "l+") ("c" "l+") ("e" "l+") ("i" "l+")
           ("u" "l+") ("x" "l+") ("l" "l+") ("f" "f+") ("t" "[tl]+"))))

;; Version that enables more selectively
;; (let* ((run "[][=<>|~:!#/+*?.{}_&;@(-]+")      ; any run of operator characters
;;        (hex "[0-9A-Fa-fx]*x[0-9A-Fa-f]+")       ; 0xFF, 1920x1080
;;        (tag '("[" "[A-Z]+]")))                  ; [TODO], [INFO], ...
;;   ;; Symbols, code buffers only. Replaces Doom's default list.
;;   (set-font-ligatures! 'prog-mode nil)
;;   (apply #'set-font-ligatures! 'prog-mode
;;          `(,@(mapcar (lambda (c) (list (string c) run)) "-=<>|~:!#/+*?.{}_&;[]")
;;            ,@(mapcar (lambda (c) (list (string c) hex)) "0123456789")
;;            ("\\" "[]\\^$\"'`.*+()[{}|/?]")       ; thin backslash in escapes
;;            (" " ,(concat ">>" (substring run 0 -1) "*")) ; " >>" needs its leading space
;;            ,tag))
;;   ;; Cursive letters and tags, everywhere.
;;   (apply #'set-font-ligatures! 't
;;          `(("C" "l+") ("a" "l+") ("c" "l+") ("e" "l+") ("i" "l+")
;;            ("u" "l+") ("x" "l+") ("l" "l+") ("f" "f+") ("t" "[tl]+")
;;            ("t" "odo))") ("f" "ixme))") ("T" "ODO))") ("F" "IXME))")  ; todo)) fixme))
;;            ("[" ,run) ,tag)))

;; Override all emoji unicode block to Noto Color Emoji detail
(after! unicode-fonts
  (dolist (unicode-block '("Emoticons"
                           "Dingbats"
                           "Enclosed Alphanumeric Supplement"
                           "Miscellaneous Technical"
                           "Enclosed Ideographic Supplement"
                           "Geometric Shapes Extended"
                           "Arrows"
                           "Geometric Shapes"
                           "Miscellaneous Symbols"
                           "Miscellaneous Symbols and Arrows"
                           "Miscellaneous Symbols and Pictographs"
                           "Supplemental Symbols and Pictographs"
                           "Transport and Map Symbols"))
    (push "Noto Color Emoji" (cadr (assoc unicode-block unicode-fonts-block-font-mapping))))
  (push '("Symbols and Pictographs Extended-A" ("Noto Color Emoji")) unicode-fonts-block-font-mapping)
  )

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function.
;; 
;; Use the noctalia theme if it exists, otherwise default to catppuccin installed via catppuccin-nix
;; Other themes I like: doom-rouge, doom-challenger-deep, doom-monokai-spectrum, doom-monokai-octagon, doom-city-lights, doom-material, doom-palenight, doom-tokyo-night, doom-dracula
(if (locate-file "noctalia-theme.el" (custom-theme--load-path))
    (progn
      (load-theme 'noctalia t)
      (setq doom-theme 'noctalia))
  (load-theme 'catppuccin :no-confirm)
  (setq doom-theme 'catppuccin))
;; Use fixed-pitch font in treemacs
(setq doom-themes-treemacs-enable-variable-pitch nil)

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)
(add-hook! 'markdown-mode-hook
  (visual-fill-column-mode)
  (setq visual-fill-column-center-text t)
  (display-line-numbers-mode -1))

;; Make doom/goto-private-config-file et al point to the source rather than the
;; built nix store object
(setq doom-private-dir "~/.config/nixpkgs/doom/")

;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `after!' block, otherwise Doom's defaults may override your settings. E.g.
;;
;;   (after! PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look up their documentation).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.

;; Theme customization
(custom-set-faces!
  ;; Italic comments
  '(font-lock-comment-face :slant italic))

;; Hotkeys
(map! :leader
      :desc "Clear search highlight"
      "s c" #'evil-ex-nohighlight)
(map! :leader
      :desc "Resize window interactively"
      "w c" #'+hydra/window-nav/body)
(map! :leader
      :desc "Repeat a recent search"
      "s R" #'vertico-repeat-select)

(map! :localleader
      :desc "Run NPM script"
      "n r" #'npm-mode-npm-run)

;; MX Master 3 forward/back buttons
(map! "<mouse-8>" #'previous-buffer)
(map! "<mouse-9>" #'next-buffer)
;; forward/back touchpad swipes with the gesture-improvements gnome extension
;; https://extensions.gnome.org/extension/4245/gesture-improvements/
(map! "<269025062>" #'previous-buffer)
(map! "<Back>" #'previous-buffer)
(map! "<269025063>" #'next-buffer)
(map! "<Forward>" #'next-buffer)

;; Scrolling customization
;; Enable horizontal scrolling
(setq mouse-wheel-tilt-scroll t)
(setq mouse-wheel-flip-direction nil)
(setq mouse-wheel-progressive-speed nil)

;; Focus follows mouse, just like in the desktop
(setq mouse-autoselect-window t)

(setq doom-modeline-major-mode-icon t)
(setq doom-modeline-height 35)

(after! evil-snipe
  (setq evil-snipe-scope 'buffer))

(after! vterm
  (setq vterm-timer-delay 0.03))

;; jsonian: https://github.com/iwahbe/jsonian
;; Indentation is left to jsonian's default (infer from file, fall back to 4).
(after! (jsonian flycheck) (jsonian-enable-flycheck))
(after! (jsonian so-long) (jsonian-no-so-long-mode))

;; NOTE: .jsonc syntax highlighting in magit diffs is handled via
;; delta's `default-language' in programs.delta (modules/programs/git.nix).

(after! magit
  (add-hook 'magit-mode-hook (lambda () (magit-delta-mode +1)))
  (map! :leader
        :desc "Worktree"
        "g w" #'magit-worktree))

;; Don't require saving a file to update the git gutters.
;; NOTE: keep an eye on the performance of this convenience feature.
(after! git-gutter
  (setq git-gutter:update-interval 0.3))

;; Various editor enhancements

;; The following functions make it simpler to run syncthing in the background on systems that don't
;; have an init system, such as WSL.

(defun syncthing-start ()
  "Start a syncthing process in the background."
  (interactive)
  (start-process "syncthing" "*syncthing*" "syncthing" "-no-browser"))

(defun syncthing-stop ()
  "Stop the syncthing background process if it exists."
  (interactive)
  (kill-process "syncthing"))

(use-package! auth-source
  :config
  (setq auth-source-do-cache nil))

(defun load-password (host user)
  "Loads a password from auth-source"
  (let ((found (car (auth-source-search :host host :user user :require '(:secret)))))
    (funcall (plist-get found :secret))))

(after! grip-mode
  (setq grip-github-user "Smona^grip")
  (setq grip-github-password (load-password "api.github.com" "Smona^grip")))

(use-package! prettier
  :config
  (global-prettier-mode)
  (setq prettier-enabled-parsers '(angular babel babel-flow babel-ts css elm graphql html json json5 json-stringify less markdown mdx postgresql scss svelte typescript vue xml yaml)))

(use-package! blacken
  :config
  (add-hook! 'python-mode-hook 'blacken-mode))

(setq +treemacs-git-mode 'deferred)

(after! treemacs
  (treemacs-set-scope-type 'Perspectives)
  (treemacs-follow-mode t)
  (setq treemacs-width-is-initially-locked nil))

(after! dap-mode
  (setq dap-python-debugger 'debugpy))

;; Disable modes' default prettify symbols since they conflict with native ligatures
(after! web-mode
  (setq web-mode-prettify-symbols-alist '()))
(after! rjsx-mode
  (setq js--prettify-symbols-alist '()))

(after! projectile
  (setq projectile-project-search-path '("~/dev"))
  ;; Disable auto-adding sub-projects in a repo workspace
  (setq projectile-project-root-files-bottom-up '(".git"))
  (setq projectile-auto-cleanup-known-projects t)
  (setq projectile-auto-discover t))

(use-package! dirvish
  :config
  (dirvish-override-dired-mode)
  (setq dirvish-hide-details t)
  (setq dirvish-open-with-programs
        ;; Audio
'((("ape" "stm" "s3m" "ra" "rm" "ram" "wma" "wax" "m3u" "med" "669" "mtm" "m15" "uni" "ult" "mka" "flac" "axa" "kar" "midi" "mid" "s1m" "smp" "smp3" "rip" "multitrack" "ecelp9600" "ecelp7470" "ecelp4800" "vbk" "pya" "lvp" "plj" "dtshd" "dts" "mlp" "eol" "uvva" "uva" "koz" "xhe" "loas" "sofa" "smv" "qcp" "psid" "sid" "spx" "opus" "ogg" "oga" "mp1" "mpga" "m4a" "mxmf" "mhas" "l16" "lbc" "evw" "enw" "evb" "evc" "dls" "omg" "aa3" "at3" "atx" "aal" "acn" "awb" "amr" "ac3" "ass" "aac" "adts" "726" "abs" "aif" "aifc" "aiff" "au" "mp2" "mp3" "mp2a" "mpa" "mpa2" "mpega" "snd" "vox" "wav")
  "vlc" "%f")
        ;; Video
 (("f4v" "rmvb" "wvx" "wmx" "wmv" "wm" "asx" "mk3d" "mkv" "fxm" "flv" "axv" "webm" "viv" "yt" "s1q" "smo" "smov" "ssw" "sswf" "s14" "s11" "smpg" "smk" "bk2" "bik" "nim" "pyv" "m4u" "mxu" "fvt" "dvb" "uvvv" "uvv" "uvvs" "uvs" "uvvp" "uvp" "uvvu" "uvu" "uvvm" "uvm" "uvvh" "uvh" "ogv" "m2v" "m1v" "m4v" "mpg4" "mp4" "mjp2" "mj2" "m4s" "3gpp2" "3g2" "3gpp" "3gp" "avi" "mov" "movie" "mpe" "mpeg" "mpegv" "mpg" "mpv" "qt" "vbs")
  "vlc" "%f"))))

;; Use language major mode, syntax highlihting, and configuration in markdown code blocks.
(use-package! polymode)
(use-package! poly-markdown)


;; Language support

(use-package! protobuf-mode)
(use-package! systemd)
(use-package! jinja2-mode)

;; Emacs 29 configuration

;; Hide unimportant warnings from doom incompatibility with emacs 29
(setq warning-minimum-level :error)

(add-to-list 'default-frame-alist '(alpha-background . 85))

(use-package! yuck-mode)

;; Custom default file templates
;; (set-file-template! "\\.tsx$" :trigger "__.tsx" :mode 'tsx-mode)

;; ROS support
(add-to-list 'auto-mode-alist '("\\.launch$" . xml-mode))

;; Typescript esnext support
(add-to-list 'auto-mode-alist '("\\.mts$" . typescript-mode))
(add-to-list 'auto-mode-alist '("\\.cts$" . typescript-mode))

(use-package! mermaid-mode)

;; Add support for viewing webp and other "exotic" image formats
(setq image-use-external-converter t)

;; Prevent vterm from messing with evil's mode-based cursor styling
(advice-add #'vterm--redraw :around (lambda (fun &rest args) (let ((cursor-type cursor-type)) (apply fun args))))
;; Fix https://github.com/emacs-evil/evil-collection/issues/651
(defadvice! +vterm-update-cursor (orig-fn &rest args) :before #'vterm-send-key (vterm-goto-char (point)))
(defadvice! +vterm-update-cursor-boon (orig-fn &rest args) :before #'boon-insert (vterm-goto-char (point)))

;; Get clippy suggestions from rust LSP
(setq lsp-rust-analyzer-cargo-watch-command "clippy")

;; Nix support
(add-hook! 'nix-ts-mode-hook 'nix-format-on-save-mode)

;; Terraform support
(after! terraform-mode
        (setq terraform-format-on-save t))

(use-package! jtsx
   :mode (("\\.jsx?\\'" . jtsx-jsx-mode)
         ("\\.tsx\\'" . jtsx-tsx-mode)
         ("\\.ts\\'" . jtsx-typescript-mode))
  :commands jtsx-install-treesit-language
  :hook ((jtsx-jsx-mode . hs-minor-mode)
         (jtsx-tsx-mode . hs-minor-mode)
         (jtsx-typescript-mode . hs-minor-mode))
  :config
    (map! :map jtsx-jsx-mode-map
        :localleader
        :desc "Jump to matching JSX tag"
        "%" #'jtsx-jump-jsx-element-tag-dwim)
    (map! :map jtsx-tsx-mode-map
        :localleader
        :desc "Jump to matching JSX tag"
        "%" #'jtsx-jump-jsx-element-tag-dwim)

  (add-hook 'jtsx-jsx-mode-hook 'lsp)
  (add-hook 'jtsx-tsx-mode-hook 'lsp)
  (add-hook 'jtsx-typescript-mode-hook 'lsp)
  (add-hook 'jtsx-jsx-mode-hook 'prettier-mode)
  (add-hook 'jtsx-tsx-mode-hook 'prettier-mode)
  (add-hook 'jtsx-typescript-mode-hook 'prettier-mode)

  ;; Integrate JTSX smart comment function with evil-nerd-commenter
  (defun use-jtsx-comment (beg end)
    (set-mark beg)(goto-char end)(activate-mark)(jtsx-comment-dwim nil))
  (defun my-comment-or-uncomment-region (beg end)
    (if (equal major-mode #'jtsx-tsx-mode)
        (use-jtsx-comment beg end)
      (evilnc-comment-or-uncomment-region-internal beg end)))
  (setq evilnc-comment-or-uncomment-region-function
        'my-comment-or-uncomment-region)

  ;; TODO: fix syntax highlighting in "show documentation" LSP help window for tsx? files.
  )

(after! rustic
  (setq rustic-format-on-save t))

(use-package! s3ed
        :config
        (map! :leader
                :desc "Find file in S3"
                "f a" #'s3ed-find-file)
        (s3ed-mode))

;; Safe local variables
(put 'python-pytest-executable 'safe-local-variable #'stringp)

;; This is needed to make bins installed from nixpkgs accessible to emacs when launched from the dock/spotlight on macos,
;; even with emacs-homebrew-plus's path hacks. It should also make doom/env less necessary on Linux, although that isn't
;; tested at time of writing.
(use-package! exec-path-from-shell
  :config
  (add-to-list 'exec-path-from-shell-variables "LSP_USE_PLISTS")
  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize)))

;; Blink the cursor while it's resting
(blink-cursor-mode)
(setq blink-cursor-delay 1.5)
(setq blink-cursor-interval 1)
(setq blink-cursor-blinks 0)

;; Enable ghost text for editing text inputs in chrome with emacs!
(use-package! atomic-chrome
  :init (atomic-chrome-start-server))


(use-package! company-posframe
  :config
  (setq! company-posframe-quickhelp-delay 0.3)
  (company-posframe-mode 1))

(use-package! ultra-scroll
  :init
  (setq scroll-conservatively 101 ; important!
        scroll-margin 0)
  :config
  (ultra-scroll-mode 1))

;; Major mode for .c4 / .likec4 files
(define-derived-mode likec4-mode prog-mode "LikeC4"
  "Major mode for LikeC4 architecture diagram files."
  (setq-local comment-start "// ")
  (setq-local comment-start-skip "//+ *")
  (setq-local comment-end "")
  ;; We have no other way to provide syntax highlighting for likec4 files
  (setq-local lsp-semantic-tokens-enable t))

(add-to-list 'auto-mode-alist '("\\.c4\\'"     . likec4-mode))
(add-to-list 'auto-mode-alist '("\\.likec4\\'" . likec4-mode))

(after! lsp-mode
  (add-hook 'likec4-mode-hook 'lsp)
(add-to-list 'lsp-language-id-configuration
               '(likec4-mode . "likec4"))
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-stdio-connection '("likec4" "lsp" "--stdio"))
    :activation-fn (lsp-activate-on "likec4")
    :server-id 'likec4-lsp))
  )

;; auto-format hook for likec4
(defun likec4-format-buffer ()
  "Run `likec4 format' on the current buffer's file."
  (when (and (eq major-mode 'likec4-mode) buffer-file-name)
    (call-process "likec4" nil nil nil "format" "--files" buffer-file-name)
   (revert-buffer t t t))
  )
(add-hook! 'after-save-hook 'likec4-format-buffer)
