;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
(setq user-full-name "Yusman Kamaleri"
      user-mail-address "ykamamaleri@gmail.com")


;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-symbol-font' -- for symbols
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
;;(setq doom-font (font-spec :family "Fira Code" :size 12 :weight 'semi-light)
;;      doom-variable-pitch-font (font-spec :family "Fira Sans" :size 13))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
;; (setq doom-theme 'doom-one)

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
;; (setq org-directory "~/org/")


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


;;; =============================
;;; OS-specific Directory Settings
;;; =============================
(when IS-LINUX
  (setq hdir-dir-o "/mnt/o"
        hdir-dir-h "/mnt/H"
        hdir-dir-c "~/"))

;; Add slash for Windows ie. "O:/" Without it will call for last used folder in drive,
;; which can be very different from the root and cause confusion.
(when IS-WINDOWS
  (setq hdir-dir-o "O:/"
        hdir-dir-h "H:/"
        hdir-dir-c "C:/Users/ykama/"
        hdir-dir-cc "C:/"))

;;; =============================
;;; OneDrive Paths
;;; =============================
(when IS-LINUX
  (setq onedrive "OneDrive/"
        shortcutonedrive (concat hdir-dir-c "OneDrive/")))

;; Handle separators properly for Windows OneDrive paths, which often contain
;; spaces. Use `expand-file-name` to ensure correct path construction.
(when IS-WINDOWS
  (setq onedrive
        (expand-file-name "OneDrive - Helsedirektoratet/"
                          "C:/Users/ykama/")
        shortcutonedrive onedrive))


;;; =============================
;;; Fonts
;;; =============================
(when IS-WINDOWS
  (setq doom-font (font-spec :family "Consolas" :size 17)
        doom-big-font (font-spec :family "Consolas" :size 30)))

;;; =============================
;;; UI and Themes
;;; =============================

;; ;; Remove shortcuts on splashscreen
;; (remove-hook '+dashboard-functions #'+dashboard-widget-shortmenu)

;; (setq fancy-splash-image (expand-file-name "img/doom-emacs.png" doom-user-dir)) ;;
(setq fancy-splash-image (expand-file-name "img/hdir2.png" doom-user-dir))
;; (setq fancy-splash-image (expand-file-name "img/hdir_rainbow.png" doom-user-dir))

(defvar my-theme-index 0)
(defconst my-themes '(doom-fairy-floss
                      doom-gruvbox
                      doom-plain
                      doom-ayu-mirage
                      doom-earl-grey
                      ))

(defun cycle-themes ()
  "Cycle through my-themes without modifying the list."
  (interactive)
  (disable-theme (nth my-theme-index my-themes))
  (setq my-theme-index (mod (1+ my-theme-index) (length my-themes)))
  (load-theme (nth my-theme-index my-themes) :no-confirm)
  (message "Tema dipakai: %s" (nth my-theme-index my-themes)))

;; Load the first theme
(load-theme (nth my-theme-index my-themes) :no-confirm)

;;; =============================
;;; Git and Shell Configuration (Windows)
;;; =============================
;; CHANGED: `after! exec-path` is not a real package — removed that wrapper.
;; exec-path manipulation should happen unconditionally at startup, not deferred.
;; Also: set shell-file-name here only for Windows; global one is set below.
(when IS-WINDOWS
  (let ((git-bin "C:/Program Files/Git/usr/bin"))
    (when (file-directory-p git-bin)
      (add-to-list 'exec-path git-bin)
      (setenv "PATH" (concat git-bin ";" (getenv "PATH")))))

  ;; CHANGED: Set eshell to use bash (from Git for Windows) only on Windows.
  ;; Moved out of `after! eshell` because explicit-shell-file-name needs to be
  ;; set before eshell loads, not inside a deferred block that runs too late.
  (let ((bash-path "C:/Program Files/Git/bin/bash.exe"))
    (when (file-executable-p bash-path)
      (setq explicit-shell-file-name bash-path
            shell-file-name bash-path))))

;;; =============================
;;; General Settings
;;; =============================
(setq evil-want-fine-undo t) ; Fine-grained undo in Evil mode

;; CHANGED: Removed the duplicate/conflicting shell settings that appeared below.
;; The Windows-specific ones above are sufficient.
;; On Linux this falls through to whatever bash is in PATH.
(unless IS-WINDOWS
  (setq shell-file-name (executable-find "bash")))

;; REMOVED: vterm-shell and explicit-shell-file-name set to cmdproxy.exe.
;; cmdproxy.exe is a last-resort fallback — using it directly breaks many shell
;; features and is why eshell/shell behaved oddly. The Git bash path above is
;; the correct Windows shell to use. If you need vterm specifically, set it
;; separately: (setq vterm-shell "C:/Windows/System32/cmd.exe")

;;; Not used anymore, but keeping for reference in case you want to use cmdproxy.exe
;; ;;; add to $DOOMDIR/config.el
;; (setq-default vterm-shell "C:/Program
;;         Files/emacs-30.1/libexec/emacs/30.1/x86_64-w64-mingw32/cmdproxy.exe")
;; (setq-default explicit-shell-file-name "C:/Program
;;         Files/emacs-30.1/libexec/emacs/30.1/x86_64-w64-mingw32/cmdproxy.exe")

;;; =============================
;;; Format on Save (Selective)
;;; =============================
(setq +format-on-save-enabled-modes '(python-mode r-mode emacs-lisp-mode))

;;; ============================
;;; Which key defined
;;; ============================
(after! which-key
  (which-key-add-key-based-replacements
    "C-x RET" "set"
    "C-x a"   "abbreviation"
    "C-x 8"   "emoji"
    "C-x n"   "narrow-codes"
    "C-x r"   "register"
    "C-x t"   "tabs"
    "C-x x"   "buffer-related"
    "C-x w"   "winum"
    "SPC m c" "Comments"))

;;; =============================
;;; Eshell Aliases
;;; =============================
(map! :leader
      ;; :desc "ehsell frame"
      ;; "o X" #'+eshell/frame ;already bound to "SPC o E"
      :desc "Open eshell below"
      "o x" #'+eshell/split-below)

(dolist (alias
         `(("dsync" "~/.emacs.d/bin/doom sync")
           ("cdc" ,(concat "cd " hdir-dir-c "; ls -a"))
           ("cdo" ,(concat "cd " hdir-dir-o "; ls -a"))
           ("cdh" ,(concat "cd " hdir-dir-h "; ls -a"))
           ("cdr" ,(concat "cd " hdir-dir-o "/Prosjekt/Rusdata; ls -a"))
           ("cdp" ,(concat "cd "
                           (shell-quote-argument shortcutonedrive)
                           "; ls -a"))
           ("cdm" ,(concat "cd " hdir-dir-h "/meetings; ls -a"))))
  (set-eshell-alias! (car alias) (cadr alias)))

;;; =============================
;;; Eshell Extra Aliases
;;; =============================
(set-eshell-alias! "cdl" "cd $1; ls")

(dolist (alias '(("cgw" . "/Git-hdir/$1")
                 ("cgk" . "/Git-kh/$1")
                 ("cgp" . "/Git-personal/$1")
                 ("cgwl" . "/Git-hdir")
                 ("cgkl" . "/Git-kh")
                 ("cgpl" . "/Git-personal")))
  (set-eshell-alias! (car alias) (concat "cd " hdir-dir-c (cdr alias) "; ls -a")))

(set-eshell-alias!
 "gc" "git checkout $1"
 "gcb" "git checkout -b $1"
 "gb" "git branch"
 "gbd" "git branch -d $1"
 "gbD" "git branch -D $1"
 "gbdO" "git push origin --delete $1"
 "gfo" "git fetch origin"
 ;;  "gm" "git merge $1"
 "gr" "git rebase $1"
 "gmnf" "git merge --no-ff $1"
 "gmf" "git merge --ff-only $1"
 "gpusho" "git push origin"
 "gpush" "git push origin $1"
 ;;  "gp" "git pull"
 "gpr" "git pull --rebase origin $1"
 "gpushs" "git push origin master --recurse-submodules=on-demand"
 "gpulls" "git pull --recurse-submodules")


;;; ===========================
;;; Magit
;;; ===========================

;; Enable gravatars when viewing commits
(with-eval-after-load 'magit
  (setq magit-revision-show-gravatars '("^Author:     " . "^Commit:     ")))

;; ;; Husk settings
;; ;---------------
;; git config --global pull.rebase true
;; git config --global merge.ff only
;;
;; ; Steps---
;; git checkout dev
;; ;; make changes and commit
;; git fetch origin
;; git rebase origin/main

;; git checkout main
;; git merge --ff-only dev
;; git push origin main

;; ;;Tips for squashing commits into one:
;; git checkout main
;; git merge --squash dev
;; git commit -m "Fix #25 Add tooltip support"

;; Magit steps-by-steps
;; ----------------------
;; SPC g g        ; Magit
;; b b temp       ; switch to temp
;; ... work ...
;; s              ; stage
;; c c            ; commit
;; f f            ; fetch origin
;; r e            ; rebase onto
;; origin/main
;; b b main       ; switch to main
;; m -f m         ; fast-forward merge temp
;; P p            ; push
;; b k temp       ; delete temp

;;; =============================
;;; Focus Mode
;;; =============================
(use-package! focus
  :commands focus-mode) ;; Lazy load for performance

;;; =============================
;;; Split Windows Behavior
;;; =============================
(setq evil-vsplit-window-right t
      evil-split-window-below t)

(defadvice! prompt-for-buffer (&rest _)
  :after '(evil-window-split evil-window-vsplit)
  ;; Use Consult for buffer switching
  (consult-buffer))

;;; =============================
;;; Minimap
;;; ============================
;; CHANGED: added `:commands minimap-mode' and moved settings from `:config'
;; to `:init'. A bare `:config' block (with no `:defer'/`:commands'/`:hook')
;; makes use-package! load minimap.el immediately at startup even though you
;; only ever toggle it manually via "SPC o m". `:commands' tells use-package!
;; to defer loading until `minimap-mode' is actually called, and `:init' runs
;; the setq before that (still fine, since these are just defcustoms).
(use-package! minimap
  :commands minimap-mode
  :init
  ;; Always show minimap on the right
  (setq minimap-window-location 'right
        minimap-width-fraction 0.1
        minimap-major-modes '(prog-mode org-mode)))
;; Automatically open minimap when you open a file
;; (add-hook 'prog-mode-hook #'minimap-mode)

(map! :leader
      :desc "Toggle minimap"
      "o m" #'minimap-mode)

;;; =============================
;;; Evil Escape Settings
;;; =============================
(after! evil-escape
  (setq evil-escape-key-sequence "jk"
        evil-escape-delay 0.2)) ;; Adjust delay as needed

;;; =============================
;;; Rainbow Delimiters for Lisp, Stata, ESS, and All Prog Modes
;;; =============================
(use-package! rainbow-delimiters
  :hook ((emacs-lisp-mode . rainbow-delimiters-mode)
         (ado-mode . rainbow-delimiters-mode)
         (ess-mode . rainbow-delimiters-mode)      ;; For ESS major mode
         (ess-r-mode . rainbow-delimiters-mode)    ;; For R editing
         (prog-mode . rainbow-delimiters-mode)))   ;; For all programming modes

;;; =============================
;;; tree-sitter Configuration
;;; =============================

;; ;; Run `M-: treesit-extra-load-path' to see where grammars are installed eg. "C:/Users/ykama/.emacs.d/.local/etc/tree-sitter"
;; ;; Download grammars manually here https://github.com/emacs-tree-sitter/tree-sitter-langs/releases
;; ;; For Windows, add .dll file the folder shown by `treesit-extra-load-path' and rename to "tree-sitter-<lang>.dll" (e.g. tree-sitter-json.dll
;; ;; or libyaml.dll or yaml.dll
;; (use-package! tree-sitter-langs
;;   :after tree-sitter)

;; ;; Log more detail when installing grammars
;; (setq debug-on-error t)
;; (setenv "CC" "C:/Emacstillegg/msys2-portable-v2.29.0-ucrt64-ucrt-x86_64/ucrt64/bin/gcc.exe")

;; ;; Optional: ensure grammars install to a writable dir (Doom backports similar behavior)
;; ;; (setq treesit-extra-load-path (list (expand-file-name "tree-sitter" user-emacs-directory)))
;; (setq treesit-extra-load-path
;;       (list (expand-file-name "tree-sitter-grammars" user-emacs-directory)
;;             (expand-file-name ".local/etc/tree-sitter" user-emacs-directory)))

;; ;; Remap klassiske modes -> ts-modes
;; (add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode))


;; (after! treesit
;;   ;; Remap klassiske modes -> ts-modes
;;   (setq major-mode-remap-alist
;;         '((json-mode . json-ts-mode)
;;           (yaml-mode . yaml-ts-mode)))


;;   ;; Installer grammars dersom de mangler.
;;   ;; Emacs 30 har bedre auto-støtte, men vi gjør det eksplisitt.
;;   (defun ybk/ensure-ts-grammars ()
;;     "Installer nødvendige Tree-sitter-grammars for JSON/YAML."
;;     (dolist (lang '(json yaml))
;;       (unless (treesit-language-available-p lang)
;;         (condition-case err
;;             (progn
;;               (message "Installerer treesit-grammar for %s ..." lang)
;;               (treesit-install-language-grammar lang)
;;               (message "OK: %s" lang))
;;           (error
;;            (message "Feil ved installasjon av %s: %s" lang err))))))
;;   (ybk/ensure-ts-grammars))

;;; =============================
;;; JSON/YAML hooks
;;; ============================

(add-hook 'json-ts-mode-hook
          (lambda ()
            ;; Valgfritt: recompute font-lock features
            (when (fboundp 'treesit-font-lock-recompute-features)
              (treesit-font-lock-recompute-features))
            (display-line-numbers-mode 1)))

(after! yaml-ts-mode
  (setq yaml-indent-offset 2)
  (add-hook 'yaml-ts-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'yaml-ts-mode-hook #'display-line-numbers-mode))

;;; =============================
;;; Formatter/format-on-save (valgfritt)
;;; ============================
;; Apheleia eller Doom format when tree-sitter modes ie. lang-ts-mode
(after! apheleia
  (setf (alist-get 'json-ts-mode apheleia-mode-alist) '(prettier)
        (alist-get 'yaml-ts-mode apheleia-mode-alist) '(prettier)))

;; Doom format-on-save via +format modul (hvis aktivert):
(setq +format-with-lsp nil)   ; bruk formattere direkte, ikke via LSP

;;; =============================
;;; ESS Configuration
;;; =============================

;; CHANGED: Pinned to exact versioned Rterm.exe path. OBS! Change in Eglot path as well.
;; Using "R" (relying on PATH) is cleaner but can break if PATH isn't set up
;; properly in the Emacs GUI process on Windows (which doesn't inherit shell PATH).
(defconst ybk-rterm
  "C:/Program Files/R/R-4.6.0/bin/x64/Rterm.exe")

(defconst ybk-r-languageserver-cmd
  `(,ybk-rterm
    "--no-save"
    "--no-restore"
    "--slave"
    "-e"
    "languageserver::run()"))

(when (eq system-type 'windows-nt)
  (setq inferior-ess-r-program ybk-rterm))

;; (defun check-r-version ()
;;   "Display the R version used by Emacs."
;;   (interactive)
;;   (message "R version: %s"
;;            (car (split-string (shell-command-to-string
;;                                (format "\"%s\" --version"
;;                                        inferior-ess-r-program))))))

;; Set CRAN mirror automatically when R starts
(add-hook 'ess-r-post-run-hook
          (lambda ()
            (ess-send-string (ess-get-process)
                             "options(repos = c(CRAN='https://cran.rstudio.com'))\n")))

;; Helper functions for R coding
(defun my-add-column () (interactive) (insert " := "))
(defun my-add-match ()  (interactive) (insert " %in% "))
(defun my-add-pipe ()
  "Insert pipe operator and newline with indentation."
  (interactive)
  (just-one-space 1)
  (insert "%>%")
  (ess-newline-and-indent))

(defun ess-readline ()
  "Copy previous command from R process for editing."
  (interactive)
  (if (eq last-command 'ess-readline)
      (setq ess-readline-count (1+ ess-readline-count))
    (setq ess-readline-count 1))
  (comint-goto-process-mark)
  (goto-char (point-max))
  (comint-kill-input)
  (comint-previous-prompt ess-readline-count)
  (comint-copy-old-input)
  (setq this-command 'ess-readline))

(after! ess
  (setq inferior-R-args "--no-save --no-restore-history --no-restore"
        ess-indent-with-fancy-comments nil
        ess-ask-for-ess-directory nil
        ess-roxy-str "#'"
        ess-switch-process t)

  (add-to-list 'auto-mode-alist '("\\.[rR]\\'" . ess-r-mode))

  (map! (:map ess-mode-map
         :localleader
         "T" #'test-R-buffer
         "s" #'ess-indent-region-with-styler
         "g" #'run-ess-r-newest
         "c '" #'polymode-toggle-chunk-narrowing)
        (:map ess-r-mode-map
         :i "M--" #'ess-cycle-assign
         :i "M-+" #'my-add-column
         :i "M-'" #'my-add-match
         :i "M-\\" #'my-add-pipe
         :i "C-|" (lambda () (interactive) (insert " |> "))
         :i "C-%" (lambda () (interactive) (insert " %>% "))
         :i "C-i" (lambda () (interactive) (insert " %in% "))
         :i "C-c '" #'polymode-toggle-chunk-narrowing
         :n "C-c '" #'polymode-toggle-chunk-narrowing)
        (:map inferior-ess-r-mode-map
         :i "M--" #'ess-cycle-assign
         :i "M-+" #'my-add-column
         :n "C-<up>" #'ess-readline)))

;;; =============================
;;; Eglot for R (via languageserver)
;;; =============================
;; THE JSONRPC TIMEOUT FIX:
;; The error `jsonrpc-error request id=1 failed: Timed out` means Eglot sent a
;; request to the R languageserver but got no reply within the timeout window.
;; On Windows this almost always happens because:
;;   1. `languageserver::run()` takes 5-15 seconds to start up (R startup is slow).
;;   2. Eglot's default timeout (30s) is often not enough on a cold start with
;;      antivirus scanning R + languageserver + all its dependencies.
;;   3. The PATH "R" lookup fails silently in the GUI Emacs process on Windows,
;;      so languageserver never actually starts.
;;
;; Fixes applied below:
;;   - Use the full Rterm.exe path (not bare "R") to avoid PATH lookup failures.
;;   - Increase eglot-connect-timeout to 120s.
;;   - Add --no-save --no-restore flags to speed up R startup.
;;   - Wrap eglot-ensure in a short idle timer so ESS finishes loading before
;;     Eglot tries to connect (removes the mode-spec error on file open).
;;   - Kept eglot-events-buffer-size at a non-zero value for debugging; set to 0
;;     only after confirmed working (0 disables the log entirely).

;; CHANGED: Eglot is now MANUAL START ONLY.
;; Previously `ybk/eglot-ensure-safe' was hooked onto `ess-r-mode-hook', so an
;; idle timer silently launched Rterm.exe + languageserver (a several-second
;; process spin-up on Windows) every time you opened a .R file, whether or not
;; you actually wanted LSP for that buffer. That auto-hook is gone. The
;; `eglot-server-programs' registration below is still needed (it tells Eglot
;; *how* to start R's language server), but nothing calls `eglot-ensure'
;; automatically anymore — only `SPC m l s' does (see keybind at the bottom of
;; this block). Also removed `+lsp' from the `ess' module in init.el, which
;; was the other (redundant) source of auto-start.
(after! eglot
  (setq eglot-connect-timeout 120      ; Windows R startup is slow
        eglot-events-buffer-size 2000  ; small log for debugging; set 0 when stable
        eglot-report-progress nil)     ; avoids noisy modeline updates

  ;; Use full Rterm.exe path — GUI Emacs on Windows doesn't inherit shell PATH,
  ;; so bare "R" can fail silently.
  (when IS-WINDOWS
    (add-to-list
     'eglot-server-programs
     `(ess-r-mode . ,ybk-r-languageserver-cmd)))

  (unless IS-WINDOWS
    (add-to-list 'eglot-server-programs
                 '(ess-r-mode . ("R" "--slave" "-e" "languageserver::run()"))))

  ;; CHANGED: kept as an interactive command (was an automatic idle-timer
  ;; hook). Still skips polymode inner buffers — starting Eglot inside an
  ;; indirect polymode buffer is what caused the old "Polymode error
  ;; (pm--mode-setup)" timeout; the host .Rmd buffer's Eglot session covers
  ;; those chunks instead.
  (defun ybk/eglot-start ()
    "Manually start Eglot for the current R buffer.
Skips polymode inner buffers, whose LSP session is handled by the host buffer."
    (interactive)
    (cond
     ((eglot-managed-p)
      (message "Eglot is already managing this buffer."))
     ((and (boundp 'polymode-mode) polymode-mode (buffer-base-buffer))
      (message "Inside a polymode inner buffer — Eglot is managed by the host buffer."))
     (t
      (eglot-ensure)))))

;; Eglot keybindings — "l s" now calls the manual starter above instead of
;; auto-connecting; everything else is unchanged.
(map! :map ess-r-mode-map
      :localleader
      "l s" #'ybk/eglot-start   ; CHANGED: was #'eglot
      "l r" #'eglot-reconnect
      "l f" #'eglot-format
      "l a" #'eglot-code-actions
      "l d" #'eldoc
      "l R" #'eglot-rename
      "l =" #'apheleia-format-buffer)

;;; =============================
;;; Apheleia (R formatting via styler)
;;; =============================
(with-eval-after-load 'apheleia
  (setf (alist-get 'R apheleia-formatters)
        '("Rscript" "--vanilla" "-e"
          "styler::style_file(commandArgs(TRUE)[1])"
          filepath))
  (add-hook 'ess-r-mode-hook #'apheleia-mode))

(add-hook 'ess-r-mode-hook
          (lambda ()
            (when (bound-and-true-p apheleia-mode)
              (add-hook 'before-save-hook #'apheleia-format-buffer nil t))))

;;; =============================
;;; ESS Style & Comment Settings
;;; =============================
(after! ess-r-mode
  (setq ess-style 'RStudio
        comment-style 'plain
        ess-indent-with-fancy-comments nil
        ess-fancy-comments nil)

  (add-hook 'ess-r-mode-hook
            (lambda ()
              (setq-local comment-start "# "
                          comment-end ""
                          comment-add 0))))

;;; =============================
;;; Comment Align Helper
;;; =============================
(defun ybk/align-comment-line-generic (&optional width)
  "Pad comment line with '-' to reach WIDTH using buffer's `comment-start`."
  (interactive)
  (let* ((width  (or width (and (boundp 'fill-column) fill-column) 70))
         (cstart (or comment-start "#"))
         (cchar  (string (aref (string-trim-left cstart) 0)))
         (re (concat "^\\([ \t]*\\)\\(" (regexp-quote cchar) "+\\)\\s-*\\(.*\\)?$"))
         (line (buffer-substring-no-properties
                (line-beginning-position) (line-end-position))))
    (when (string-match re line)
      (let* ((indent (match-string 1 line))
             (hashes (match-string 2 line))
             (text   (or (match-string 3 line) ""))
             (text   (string-trim-right text))
             (base   (concat indent
                             hashes
                             (if (string-empty-p text) "" " ")
                             text
                             " "))
             (padding (max 0 (- width (string-width base))))
             (new-line (concat base (make-string padding ?-))))
        (delete-region (line-beginning-position) (line-end-position))
        (insert new-line)))))

(after! general
  (map! :map prog-mode-map "C-c -" #'ybk/align-comment-line-generic)
  (map! :map text-mode-map "C-c -" #'ybk/align-comment-line-generic)
  (map! :map conf-mode-map "C-c -" #'ybk/align-comment-line-generic))

(after! ess
  (map! :map ess-r-mode-map
        "C-c -" #'ybk/align-comment-line-generic)
  (map! :map ess-r-mode-map
        :localleader
        (:prefix ("c" . "Comments")
                 "-" #'ybk/align-comment-line-generic
                 "l" #'comment-line
                 "r" #'comment-region
                 "u" #'uncomment-region)))

;;; =============================
;;; Outline Folding for ESS & Markdown
;;; =============================
(after! evil
  (defun +custom/enable-outline-folding ()
    "Enable outline folding for comment headings."
    (outline-minor-mode 1)
    (setq-local outline-regexp "##+\\s-*")
    (setq-local outline-level (lambda () (length (match-string 0))))
    (setq-local +fold-provider-text 'outline))

  ;; Apply to ESS R mode
  (add-hook 'ess-r-mode-hook #'+custom/enable-outline-folding)

  ;; Apply to Markdown mode
  (add-hook 'markdown-mode-hook
            (lambda ()
              (outline-minor-mode 1)
              (setq-local outline-regexp "#+\\s-*")
              (setq-local outline-level (lambda () (length (match-string 0))))
              (setq-local +fold-provider-text 'outline)))

  ;; Doom-style folding keybindings
  (map! :map outline-minor-mode-map
        :n "z T a" #'outline-toggle-children
        :n "z T c" #'outline-hide-subtree
        :n "z T o" #'outline-show-subtree
        :n "z T m" #'outline-hide-body
        :n "z T r" #'outline-show-all)
  )

;; (after! outline
;;   (map! :map outline-minor-mode-map
;;         :nv
;;         (:prefix ("z T" . "Outline folding")
;;          :desc "Toggle children" "a" #'outline-toggle-children
;;          :desc "Hide subtree"    "c" #'outline-hide-subtree
;;          :desc "Show subtree"    "o" #'outline-show-subtree
;;          :desc "Hide body"       "m" #'outline-hide-body
;;          :desc "Show all"        "r" #'outline-show-all)))

;;; =============================
;;; Quarto Integration
;;; =============================
(after! ess
  (map! (:map markdown-mode-map
         :localleader
         :n "v" #'quarto-preview)))

;;; =============================
;;; Stata Mode
;;; =============================
(use-package! ado-mode
  :mode (("\\.do\\'" . ado-mode)
         ("\\.ado\\'" . ado-mode))
  :config
  (setq ado-stata-home "C:/Program Files/Stata18"))

;;; =============================
;;; Translation Tools
;;; =============================
;; Google Translate (basic)
(use-package! google-translate
  :commands (google-translate-smooth-translate google-translate-at-point google-translate-query-translate))

(use-package! google-translate-smooth-ui
  :after google-translate
  :config
  ;; Set translation directions
  (setq google-translate-translation-directions-alist
        '(("en" . "no")
          ("no" . "en"))))

;; Go-Translate (modern alternative)
(use-package! go-translate
  :commands gts-do-translate
  :config
  ;; Default languages
  (setq gt-langs '(en no))
  ;; Default translator: Google
  (setq gt-default-translator (gt-translator :engines (gt-google-engine)))
  ;; Advanced translator: Bing + Google, render in buffer
  (setq gt-default-translator
        (gt-translator
         :taker   (gt-taker :text 'buffer :pick 'paragraph)
         :engines (list (gt-bing-engine) (gt-google-engine))
         :render  (gt-buffer-render)))
  )

;; Optional: Add keybindings for quick access
(map! :leader
      (:prefix ("=" . "Translate")
       :desc "Google Translate" "g" #'google-translate-smooth-translate
       :desc "Go Translate" "t" #'gts-do-translate
       :desc "Translate at point" "l" #'google-translate-at-point
       :desc "Query Translate" "L" #'google-translate-query-translate))

;;; =============================
;;; Region Selection (Expand/Contract)
;;; =============================
(use-package! expand-region
  :commands (er/expand-region er/contract-region))

;; Better selection than keybind 'viw'
(map! :nvig "C-=" #'er/expand-region)
(map! (:map 'override
       :v "v" #'er/expand-region
       :v "V" #'er/contract-region))

;;; =============================
;;; Window Management
;;; =============================
;; Rotate windows (requires `rotate` package in init.el)
(map! :map evil-window-map
      "SPC" #'rotate-layout
      ;; Swap windows
      "C-<left>"  #'+evil/window-move-left
      "C-<down>"  #'+evil/window-move-down
      "C-<up>"    #'+evil/window-move-up
      "C-<right>" #'+evil/window-move-right)

;;; =============================
;;; Folders Navigation with treemacs
;;; =============================
;;; Use treemacs for folders navigation
(map! :leader
      :desc "Folder treemacs"
      "o t" #'treemacs)

;;; =============================
;;; Beacon (Cursor Blink)
;;; =============================
(use-package! beacon
  :commands beacon-blink)

(map! :leader
      :prefix ("c" . "code")
      :desc "Beacon blink" "b" #'beacon-blink)

;;; =============================
;;; Flyspell All Modes
;;; =============================
;; Use folder "hunspell-msvc-Release-x64" in PATH to use ispell
(after! flyspell
  ;; Windows-specific settings
  (when IS-WINDOWS
    (let ((dict-path "C:/Emacstillegg/dictionaries")
          (hunspell-path "C:/Emacstillegg/hunspell-1.3.2-3-w32-bin/bin/hunspell.exe"))
      (when (and (file-directory-p dict-path)
                 (file-executable-p hunspell-path))
        (setenv "DICPATH" dict-path)
        (setq ispell-program-name hunspell-path
              ispell-local-dictionary "nb_NO"
              ispell-local-dictionary-alist
              '(("nb_NO" "[[:alpha:]]" "[^[:alpha:]]" "[']" nil ("-d" "nb_NO") nil utf-8))))))

  ;; Linux-specific settings
  (when IS-LINUX
    (setq ispell-program-name "aspell"))

  ;; Language switching functions
  (defun my/flyspell-norwegian ()
    "Switch Flyspell to Norwegian."
    (interactive)
    (ispell-change-dictionary (if IS-WINDOWS "nb_NO" "norsk"))
    (flyspell-buffer)
    (message "Flyspell language: Norwegian"))

  (defun my/flyspell-english ()
    "Switch Flyspell to English."
    (interactive)
    (ispell-change-dictionary (if IS-WINDOWS "en_GB" "english"))
    (flyspell-buffer)
    (message "Flyspell language: English"))
  )

;; Keybindings
(map! :leader
      (:prefix ("t" . "toggle")
               (:prefix ("S" . "Spell lang")
                :desc "Auto (smart by mode)" "a" #'my/smart-flyspell-mode ; CHANGED: new — the manual trigger for what used to run automatically
                :desc "Norwegian" "n" #'my/flyspell-norwegian
                :desc "English" "e" #'my/flyspell-english
                :desc "Prog mode" "p" #'flyspell-prog-mode
                :desc "Full mode" "f" #'flyspell-mode
                :desc "Buffer check" "b" #'flyspell-buffer)))

;; =============================
;; What Gets Checked in Each Mode?
;; =============================

;; Programming modes (R, Emacs Lisp, Python, etc.):
;;   flyspell-prog-mode → ONLY comments and strings
;;   Example in R:
;;     my_variable <- 42          # ← Code: NOT checked
;;     # This is a comentt        # ← Comment: CHECKED ✓
;;     "This is a strng"          # ← String: CHECKED ✓

;; Text modes (Org, Markdown, plain text):
;;   flyspell-mode → EVERYTHING checked
;;   Example in Org:
;;     * TODO Write report        # ← CHECKED ✓
;;     This is a sentance.        # ← CHECKED ✓ ("sentance" → "sentence")
;;     - List item with typo      # ← CHECKED ✓

;; Markdown example:
;;   # Heading with Misstake     # ← CHECKED ✓
;;   This paragraph has erors.   # ← CHECKED ✓
;;   ```r
;;   code_here <- 42             # ← NOT checked (inside code block)
;;   ```

;; Choose the right flyspell mode based on buffer type — now invoked only via
;; keybind (see below), never automatically.
(defun my/smart-flyspell-mode ()
  "Enable appropriate flyspell mode based on major mode."
  (interactive)
  (cond
   ;; Programming modes: only check comments/strings
   ((derived-mode-p 'prog-mode)
    (flyspell-prog-mode))
   ;; Text modes: check everything
   ((derived-mode-p 'text-mode)
    (flyspell-mode))
   ;; Org mode: check everything
   ((derived-mode-p 'org-mode)
    (flyspell-mode))))

;; CHANGED: removed automatic activation.
;;   (add-hook 'text-mode-hook #'my/smart-flyspell-mode)
;;   (add-hook 'prog-mode-hook #'my/smart-flyspell-mode)
;; These forced ispell/hunspell to spin up on every text and prog buffer you
;; opened, which is exactly the "unless activated with a selected keybind"
;; behavior you wanted to avoid. `my/smart-flyspell-mode' is now bound under
;; "SPC t S a" instead (see the keybind block below) — press it when you
;; actually want spell-check for the current buffer.
;;
;; Doom's own `:checkers (spell +flyspell)' module also auto-hooks flyspell
;; onto `text-mode-hook'/`prog-mode-hook' by default. Remove those too so
;; nothing auto-starts flyspell, from Doom or from us:
(remove-hook 'text-mode-hook #'flyspell-mode)
(remove-hook 'prog-mode-hook #'flyspell-prog-mode)

;; Flyspell can be slow on large files - optimize it
(after! flyspell
  ;; Check less frequently while typing
  (setq flyspell-issue-message-flag nil  ; Don't show messages
        flyspell-issue-welcome-flag nil) ; Don't show welcome message

  ;; Only check visible text in large buffers
  (setq flyspell-large-region 1000))     ; Adjust threshold as needed

;;; =============================
;;; Outshine for Emacs Lisp Navigation
;;; =============================
(use-package! outshine
  :hook (emacs-lisp-mode . outshine-mode))


;;; =================================
;;; Corfu (modern CAPF completion)
;;; =================================

(use-package! corfu
  :init
  (setq corfu-auto t          ; enable auto popup
        corfu-auto-delay 0.6 ; delay in seconds (increase if needed)
        corfu-auto-prefix 2   ; number of chars before completion starts
        corfu-cycle t
        corfu-preselect 'valid
        corfu-quit-no-match 'separator  ; Better: quit only at separator
        corfu-quit-at-boundary 'separator
        corfu-scroll-margin 2
        corfu-popupinfo-delay 0.3)
  :config
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1)

  ;; Keep Corfu separate from Copilot - use different keys
  (map! :map corfu-map
        :i "RET"     #'corfu-insert
        :i "<tab>"   #'corfu-next          ; Alternative navigation
        :i "<backtab>" #'corfu-previous
        :i "M-d"     #'corfu-info-documentation
        :i "M-l"     #'corfu-info-location
        :i "C-g"     #'corfu-quit)

  (after! evil
    (add-hook 'corfu-mode-hook
              (lambda ()
                (evil-make-intercept-map corfu-map)
                ;; Ensure TAB works in corfu popup
                (evil-normalize-keymaps)))))

(custom-set-faces!
  '((corfu-popupinfo) :height 0.9))

;;; --- ESS + Corfu: Make TAB trigger completion in .R buffers ---
(after! ess
  ;; Let TAB do completion in scripts, not only indentation
  (setq ess-tab-complete-in-script t)

  ;; Ensure TAB invokes completion when popup is not up yet
  (map! :map ess-r-mode-map
        :i "<tab>" #'completion-at-point
        :i "TAB"   #'completion-at-point)

  ;; If you prefer manual popup only in ESS buffers, keep this:
  (add-hook 'ess-r-mode-hook
            (lambda ()
              (setq-local corfu-auto nil)
              ;; Optional: shorter menu latency for when you press TAB repeatedly
              (setq-local corfu-auto-delay 0.3))))

;;; =============================
;;; Cape (extra CAPF sources)
;;; =============================
;; CHANGED: merged what used to be two separate `use-package! cape' blocks
;; into one. Two specs for the same package register overlapping autoload/
;; hook setup twice for no benefit — same behavior, less startup bookkeeping.
(use-package! cape
  :after (corfu ess)
  :init
  ;; Global CAPF fallbacks: file-path completion and dabbrev (word completion
  ;; from open buffers). Deliberately NOT adding `cape-ispell' here — that
  ;; would be another auto spell-check path, which you don't want by default.
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)

  :config
  ;; Make TAB invoke completion when there is nothing to indent.
  (setq tab-always-indent 'complete)
  )

;;; =============================
;;; GitHub Copilot (no TAB conflicts)
;;; =============================
;; See Requirements from copilot GitHub page: https://github.com/copilot-emacs/copilot.el, especially Node.js
;; which can be downloaded from https://nodejs.org/en/download/ (Standalone binary recommended for Windows ie. zip)
;; Unzip and add the folder path to your PATH environment variable. Check with `node -v` in terminal.
;; Check npm -v to confirm npm is also available (comes with Node.js).
;; Copilot CLI is installed via npm, so having npm working is essential for installing the copilot-language-server.
;; Run `npm install -g @githubnext/copilot-cli` to install the CLI globally, which provides the copilot-language-server needed for Emacs integration.
;; If not successful, run this: npm install -g @github/copilot-language-server --prefix=C:\Users\ykama\.local (specify where the node.js is installed if npm global install doesn't work)
;; Run `doom sync` after adding copilot to the PATH after restarting
;; Node.js needed to be able to install copilot-language-server with M-x copilot-install-server
;; After installation run:  M-x copilot-login
;; Activate (company +childframe) in init.el if not using Corfu
(use-package! copilot
  :commands copilot-mode   ; CHANGED: was `:hook (prog-mode . copilot-mode)',
                                        ; which silently spun up copilot-mode (and its
                                        ; node-based language server) in every single
                                        ; programming buffer you opened. `:commands' defers
                                        ; loading the package until `copilot-mode' is
                                        ; actually called — now only via the toggle below.
  :bind (:map copilot-completion-map
              ("<tab>" . 'copilot-accept-completion)
              ("TAB" . 'copilot-accept-completion)
              ("C-TAB" . 'copilot-accept-completion-by-word)
              ("C-<tab>" . 'copilot-accept-completion-by-word)
              ("C-'"   . 'copilot-accept-completion-by-line)
              ("C-n" . 'copilot-next-completion)
              ("C-p" . 'copilot-previous-completion))

  :config
  ;; Make sure this is defined before copilot-mode runs ie. indentation 2 spaces
  (add-to-list 'copilot-indentation-alist '(prog-mode 2))
  (add-to-list 'copilot-indentation-alist '(org-mode 2))
  (add-to-list 'copilot-indentation-alist '(text-mode 2))
  (add-to-list 'copilot-indentation-alist '(clojure-mode 2))
  (add-to-list 'copilot-indentation-alist '(emacs-lisp-mode 2)))

;; CHANGED: new — on-demand start/stop for the current buffer, since Copilot no
;; longer auto-starts. `ybk/copilot-toggle' flips it on or off; the explicit
;; on/off variants are there in case you want them bound separately (e.g. one
;; key to always "start", another to always "stop", rather than a toggle).
(defun ybk/copilot-toggle ()
  "Toggle `copilot-mode' in the current buffer."
  (interactive)
  (if (bound-and-true-p copilot-mode)
      (progn (copilot-mode -1) (message "Copilot: off"))
    (progn (copilot-mode 1) (message "Copilot: on"))))

(defun ybk/copilot-on ()
  "Turn `copilot-mode' on in the current buffer."
  (interactive)
  (copilot-mode 1)
  (message "Copilot: on"))

(defun ybk/copilot-off ()
  "Turn `copilot-mode' off in the current buffer."
  (interactive)
  (copilot-mode -1)
  (message "Copilot: off"))

(map! :leader
      :prefix ("c" . "code")
      (:prefix ("p" . "Copilot")
       :desc "Toggle"  "p" #'ybk/copilot-toggle
       :desc "Start"   "s" #'ybk/copilot-on
       :desc "Stop"    "k" #'ybk/copilot-off))

;;; =============================
;;; Smart TAB with Better Corfu Detection
;;; =============================
(defun my/smart-tab ()
  "Confirm Corfu if visible; else accept Copilot; else indent."
  (interactive)
  (cond
   ;; Check if corfu popup is actually visible
   ((and (bound-and-true-p corfu-mode)
         (frame-live-p corfu--frame))
    (corfu-insert))
   ;; Check if copilot has a suggestion
   ((and (bound-and-true-p copilot-mode)
         (boundp 'copilot--overlay)
         copilot--overlay)
    (copilot-accept-completion))
   ;; Default: indent
   (t
    (indent-for-tab-command))))

(map! :i "<tab>" #'my/smart-tab)

;;; =============================
;;; ADDITIONAL: Useful Helper Function
;;; =============================
(defun my/show-keybinding-conflicts ()
  "Show potential keybinding conflicts in current buffer."
  (interactive)
  (let ((conflicts '()))
    (message "Check *Messages* buffer for keybinding information")
    (describe-bindings)))

;;; =============================
;;; Misc: Copy Current File Path
;;; =============================
(defun xah-copy-file-path (&optional dir-path-only-p)
  "Copy current buffer's file path or directory to kill-ring.
If DIR-PATH-ONLY-P is non-nil, copy only the directory path."
  (interactive "P")
  (let ((fpath (if (eq major-mode 'dired-mode)
                   (mapconcat 'identity (dired-get-marked-files) "\n")
                 (or (buffer-file-name) default-directory))))
    (kill-new
     (if dir-path-only-p
         (progn
           (message "Directory path copied: %s" (file-name-directory fpath))
           (file-name-directory fpath))
       (progn
         (message "File path copied: %s" fpath)
         fpath)))))

;; try any package with M-x try
(use-package! try)

;;; ============================
;;; External settings
;;; ============================
;; Load my custom org settings
(load! "+bindings.el")
(load! "+org.el")


;; Guide to use Daemon and Client for Windows
;; Create a EmacsClient shortcut on desktop eg. EmacsClient
;; Add in Target: C:\path\to\emacsclientw.exe -n -c --a ""
;; Alternatively add shortcut key with Ctrl + Alt + E
;; Start in is where Emacs will start with dired or M-x find-file

;; Open startup folder by running the command shell:startup in file explorer
;; Create a shortcut inside startup folder and rename to .bat ie. batch file
;; Add the codes below in the batch file where rem is "remark" for comment
;; rem Sets HOME for current shell
;; rem %APPDATA% is where C:\Users\<username>\AppData\Roaming is
;; set HOME=%HOME%

;; rem Clean previous server file info first
;; del /q ""%HOME%\\.emacs.d\\server\\*""

;; rem Start the Emacs daemon/server with HOME as the default directory
;; C:\Users\ybka\scoop\apps\emacs\current\bin\runemacs.exe --daemon

;; rem Open a client frame
;; start "" "C:\Users\%USERNAME%\Desktop\emacsclientw.exe - Shortcut.lnk
