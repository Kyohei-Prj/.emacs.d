;;; init-pilish.el --- Pi coding agent frontend -*- lexical-binding: t; -*-

;; `pilish' (https://github.com/dnouri/pilish) is an Emacs frontend for the
;; `pi' coding agent (https://pi.dev).  A session is two windows: the
;; conversation rendered as Markdown on top, and an ordinary buffer below for
;; composing prompts, so the kill ring, keyboard macros, isearch and the rest
;; of the editing setup apply to AI prompts like they do to code.
;;
;; It talks to the same `pi' CLI as the terminal UI through its RPC mode, so
;; providers, auth, sessions, skills and prompt templates are shared with the
;; command line unchanged.  `M-x pilish' (or `M-x pi', the alias defined
;; below) starts or focuses the session for the project in the current
;; directory; `C-c C-c' in the input window sends, `C-c C-s' steers a running
;; turn, `C-c C-k' aborts, `C-c C-m' selects the model, `C-c C-r' browses
;; sessions, and `C-c C-p' opens the transient menu holding everything else.

(eval-when-compile
  ;; `my/add-to-path' lives in init-core.el, which init.el has required
  ;; before this module; the require only keeps the byte-compiler quiet.
  (require 'init-core))

;;; Finding `pi'.
;;
;; Pilish starts `pilish-executable' (default `("pi")') as a subprocess, and
;; that launcher ends in `exec "$pi_release_bin"', where the release binary is
;; a script with a `#!/usr/bin/env node' shebang.  So both the CLI and a
;; `node' have to be reachable through the *environment* of the Emacs process:
;; `exec-path' alone satisfies `executable-find' but not `env'.  A GUI or
;; desktop launch does not read the shell rc files, which leaves out the pi
;; installer's ~/.pi/agent/bin and nvm's node directory, and the chat buffer
;; then reports `env: node: No such file or directory'.
;;
;; `my/ensure-pi-on-path' fills the gaps through init-core's
;; `my/add-to-path', once, when a pilish command is first used.  Nothing
;; happens on a machine without the pi CLI beyond a warning.

(defconst my/pi-bin-dirs
  '("~/.pi/agent/bin"     ; the managed installer; `pi update' keeps it current
    "~/.local/bin")       ; `npm install -g' with a user prefix
  "Directories that may hold the `pi' executable, best guess first.
~/.local/bin is in init-core's PATH list as well; `my/add-to-path'
drops the duplicate.")

(defvar my--pi-on-path nil
  "Non-nil once `my/ensure-pi-on-path' has run.")

(defun my/nvm-node-bin-dir ()
  "Return the `bin' directory of the newest Node release installed by nvm.
Returns nil when nvm is not used.  nvm keeps one directory per release
under ~/.nvm/versions/node/, so the highest version number is the one
`nvm use' resolves to by default; its name is what nvm writes in
~/.nvm/alias/default, but that alias may also hold an incomplete
version (\"lts/*\", \"24\"), which is not a directory."
  (let ((root (expand-file-name "~/.nvm/versions/node/"))
        (best nil))
    (when (file-directory-p root)
      (dolist (name (directory-files root nil directory-files-no-dot-files-regexp))
        (when (string-match "\\`v?\\([0-9]+\\(?:\\.[0-9]+\\)*\\)" name)
          ;; Take the version before `expand-file-name' runs: that can use
          ;; `string-match' itself and reset the match data.
          (let ((version (match-string 1 name))
                (bin (expand-file-name "bin" (file-name-as-directory
                                              (expand-file-name name root)))))
            (when (and (file-executable-p (expand-file-name "node" bin))
                       (or (null best) (version< (cdr best) version)))
              (setq best (cons bin version)))))))
    (car best)))

(defun my/ensure-pi-on-path ()
  "Make the `pi' CLI and a `node' for it reachable from Emacs.
Adds `my/pi-bin-dirs' plus, when no `node' is found already, the
directory the pi installer keeps its own Node in and `my/nvm-node-bin-dir'
to `exec-path' and `$PATH' through `my/add-to-path'.  Warns about
anything still missing; a warning rather than an error, because
`pilish-executable' can equally name `npx' or an absolute path."
  (unless my--pi-on-path
    (setq my--pi-on-path t)
    (dolist (directory my/pi-bin-dirs)
      (my/add-to-path directory))
    (unless (executable-find "node")
      ;; The pi installer can provision its own Node, and its launcher puts
      ;; that one on PATH for its own child processes -- but not for the
      ;; `env node' resolution of its shebang, which happens first.
      (dolist (directory (list (expand-file-name
                                "pi-node/current/bin"
                                (or (getenv "XDG_DATA_HOME")
                                    (expand-file-name "~/.local/share")))
                               (my/nvm-node-bin-dir)))
        (when directory
          (my/add-to-path directory))))
    (dolist (program '("pi" "node"))
      (unless (executable-find program)
        (display-warning
         'init
         (format (concat "Pilish: `%s' is not on Emacs' PATH, so sessions "
                         "cannot start.  Install it (see the README), or set "
                         "`pilish-executable' at an absolute path, or at npx "
                         "with (\"npx\" \"-y\" \"@earendil-works/pi-coding-agent\").")
                 program)
         :warning)))))

;;; The package.
;;
;; `use-package-always-ensure' installs `pilish' from MELPA at startup;
;; `:commands' defers the *load* until a session is actually started, which is
;; worth having because pilish pulls in magit-section, transient, md-ts-mode
;; and markdown-table-wrap along with it.  Those dependencies are resolved by
;; package.el: `transient' and `compat' are already built into Emacs 31,
;; `magit-section' comes with Magit, and md-ts-mode (the tree-sitter Markdown
;; mode pilish renders the chat with) plus markdown-table-wrap arrive from
;; MELPA with pilish itself.
;;
;; Installing md-ts-mode does not change how Markdown files are edited: it
;; touches `auto-mode-alist' only inside `md-ts-mode-enable-global', which is
;; never called here, so `.md' stays on `markdown-mode' (init-languages.el).
;; Pilish renders the chat with the `markdown' and `markdown-inline'
;; tree-sitter grammars.  `md-ts-mode' appends a `v0.4.1' pin for both to
;; `treesit-language-source-alist', and that release overruns a fixed
;; 1 KB scanner buffer on deeply nested documents, so pilish pins tested
;; builds of its own in `pilish-essential-grammar-recipes' (upstream v0.5.4
;; where this Emacs can load its ABI 15) and puts that recipe first while
;; installing.  Build them with `M-x pilish-install-grammars' rather than
;; `M-x treesit-install-language-grammar', which would take the `v0.4.1'
;; entry that comes first, and leave `markdown' out of init-treesit.el for
;; the same reason: user entries win over the ones pilish appends.

(use-package pilish
  :commands (pilish pilish-toggle)
  :init
  (my/ensure-pi-on-path)
  ;; Upstream's recommended shorthand: `M-x pi' starts or focuses the current
  ;; project's session.  A plain symbol, not `#'pilish': the package is not
  ;; loaded yet at this point, and `defalias' by symbol resolves the target
  ;; when the alias is called, autoload included.
  (defalias 'pi 'pilish))

(provide 'init-pilish)
;;; init-pilish.el ends here
