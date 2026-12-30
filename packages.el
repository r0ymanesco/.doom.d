;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
;(package! some-package)
(package! lsp-python-ms :disable t)
(package! org-ref)
(package! zettelkasten)
(package! org-superstar)
(package! eglot)
(package! rustic)
(package! org-fragtog)
(package! org-appear)
(package! ebib)
(package! biblio)
(package! ox-hugo)
(package! magit-todos)
(package! hydra)
(package! ranger)
(package! transient)
(package! aidermacs)
(package! cond-let)
(package! exec-path-from-shell)
(package! claude-code-ide
  :recipe (:host github :repo "manzaltu/claude-code-ide.el"))

;; ETAF framework (shared clone of emacs-taf/etaf) & etaf-md Markdown viewer
(package! ecss
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/ecss/ecss.el"
                   ("lisp" "packages/ecss/lisp/*.el"))))
(package! ekp
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/ekp/ekp.el"
                   ("lisp" "packages/ekp/lisp/*.el")
                   ("dictionaries" "packages/ekp/dictionaries/*")
                   ("native" "packages/ekp/native/manifest.json"))))
(package! ebox
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/ebox/ebox.el"
                   ("lisp" "packages/ebox/lisp/*.el"))))
(package! etaf
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/etaf/etaf.el"
                   ("lisp" "packages/etaf/lisp/*.el")
                   ("design" "packages/etaf/design/*"))))
(package! etaf-ui
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/etaf-ui/etaf-ui.el"
                   ("lisp" "packages/etaf-ui/lisp/*.el"))))
(package! etaf-media
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/etaf-media/etaf-media.el"
                   ("lisp" "packages/etaf-media/lisp/*.el")
                   ("native" "packages/etaf-media/native/manifest.json"))))
(package! etaf-doc
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/etaf-doc/etaf-doc.el"
                   ("lisp" "packages/etaf-doc/lisp/*.el")
                   ("native" "packages/etaf-doc/native/manifest.json"))))
(package! etaf-install
  :recipe (:host github :repo "emacs-taf/etaf" :local-repo "etaf"
           :files ("packages/etaf-install/etaf-install.el"
                   ("lisp" "packages/etaf-install/lisp/*.el"))))
(package! etaf-md
  :recipe (:host github :repo "emacs-taf/etaf-md"
           :files ("etaf-md.el"
                   ("lisp" "lisp/*.el"))))
;;(package! poetry)
;;(package! emacs-highlight-indent-guides)
;;(package! elfeed)
;;(package! elfeed-web)
;;(package! nord-theme)
;;(package! org-zettelkasten)

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
;(package! another-package
;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
;(package! this-package
;  :recipe (:host github :repo "username/repo"
;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, you can do so here
;; with the `:disable' property:
;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
;(package! builtin-package :recipe (:nonrecursive t))
;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
;(package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
;(package! builtin-package :pin "1a2b3c4d5e")


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
;(unpin! pinned-package)
;; ...or multiple packages
;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
;(unpin! t)
