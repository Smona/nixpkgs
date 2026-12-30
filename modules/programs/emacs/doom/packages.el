;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
;;(package! some-package)

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
;;(package! another-package
;;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
;;(package! this-package
;;  :recipe (:host github :repo "username/repo"
;;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, you can do so here
;; with the `:disable' property:
;;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
;;(package! builtin-package :recipe (:nonrecursive t))
;;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
;;(package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
;;(package! builtin-package :pin "1a2b3c4d5e")


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
;;(unpin! pinned-package)
;; ...or multiple packages
;;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
;;(unpin! t)
(unpin! org-roam)
(package! org-roam-ui)
(package! org-super-agenda)
(package! org-superstar)
(package! org-hide-drawers)
(package! company-posframe :recipe (:host github :repo "tumashu/company-posframe" :branch "master"))

(package! ox-slack)

(package! magit-delta)

(package! dirvish)

(package! polymode)
(package! poly-markdown)

;; Set up prisma-mode
(package! prisma-mode :recipe (:host github :repo "pimeys/emacs-prisma-mode" :branch "main"))

(package! protobuf-mode)

;; Prefer nix-installed pdf-tools
(package! pdf-tools :built-in 'prefer)

(package! yuck-mode)

(package! valign)

(package! mermaid-mode)
(package! ob-mermaid)

;; Language support for various random file formats
(package! systemd)
(package! jinja2-mode)
(package! lsp-tailwindcss :recipe (:host github :repo "merrickluo/lsp-tailwindcss"))
(package! prettier)
(package! blacken)

(package! jtsx)
(package! s3ed)

(package! exec-path-from-shell)
(package! catppuccin-theme)

(package! atomic-chrome)
(package! ultra-scroll :recipe (:host github :repo "jdtsmith/ultra-scroll"))

;; Presentations
(package! org-present)
(package! visual-fill-column)
;; jsonian: JSON major mode (replaces json-mode, see config.el)
;; https://github.com/iwahbe/jsonian
(package! jsonian :recipe (:host github :repo "iwahbe/jsonian"))
(package! json-mode :disable t)

;; claude code workflow
(package! shell-maker)
(package! acp)
(package! agent-shell)
