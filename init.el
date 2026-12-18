;;; init.el --- minimal-emacs.d init.el -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 James Cherti | https://www.jamescherti.com/contact/

;; Author: James Cherti <https://www.jamescherti.com/contact/>
;; URL: https://github.com/jamescherti/minimal-emacs.d
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 1.6.1
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The minimal-emacs.d project is a lightweight and optimized Emacs base
;; (init.el and early-init.el) that gives you full control over your
;; configuration. It provides better defaults, an optimized startup, and a clean
;; foundation for building your own vanilla Emacs setup.
;;
;; Building the minimal-emacs.d init.el and early-init.el was the result of
;; extensive research and testing to fine-tune the best parameters and
;; optimizations for an Emacs configuration.
;;
;; Do not modify this file; instead, modify pre-init.el or post-init.el.

;;; Code:

;;; Load pre-init.el

(unless (bound-and-true-p minimal-emacs--early-init-loaded)
  (error (concat "Startup failed: the early-init.el file failed to "
                 "load. Debug by starting Emacs with: --debug-init")))

(if (fboundp 'minimal-emacs-load-user-init)
    (when minimal-emacs-load-pre-init
      (minimal-emacs-load-user-init "pre-init.el"))
  (error "The early-init.el file failed to load"))

;;; Before package

(setq
 ;; The initial buffer is created during startup even in non-interactive
 ;; sessions, and its major mode is fully initialized. Modes like `text-mode',
 ;; `org-mode', or even the default `lisp-interaction-mode' load extra packages
 ;; and run hooks, which can slow down startup.
 ;;
 ;; Using `fundamental-mode' for the initial buffer to avoid unnecessary
 ;; startup overhead.
 initial-major-mode 'fundamental-mode
 initial-scratch-message nil

 ;; Set-language-environment sets default-input-method, which is unwanted.
 default-input-method nil

 ;; Ask the user whether to terminate asynchronous compilations on exit.
 ;; This prevents native compilation from leaving temporary files in /tmp.
 native-comp-async-query-on-exit t

 ;; Allow for shorter responses: "y" for yes and "n" for no.
 read-answer-short t
 revert-buffer-quick-short-answers t)

;; Allow for shorter responses: "y" for yes and "n" for no.
(if (boundp 'use-short-answers)
    (setq use-short-answers t)
  (advice-add 'yes-or-no-p :override #'y-or-n-p))

;;; Misc

(setq undo-limit (* 13 160000)
      undo-strong-limit (* 13 240000)
      undo-outer-limit (* 13 24000000)

      whitespace-line-column nil  ; Use the value of `fill-column'.

      ;; Disable ellipsis when printing s-expressions in the message buffer
      eval-expression-print-length nil
      eval-expression-print-level nil

      ;; This directs gpg-agent to use the minibuffer for passphrase entry
      epg-pinentry-mode 'loopback

      ;; By default, Emacs stores sensitive authinfo credentials as unencrypted
      ;; text in your home directory. Use GPG to encrypt the authinfo file for
      ;; enhanced security.
      auth-sources '("~/.authinfo.gpg")

      ;; Speed up 'find-library' and reduce completion clutter by excluding
      ;; internal helper files. This provides a library-focused list.
      find-library-include-other-files nil

      ;; Lower the threshold to catch minified files earlier.
      so-long-threshold 6000

      ;; Disable evaluation of `eval' forms in file-local variables. This
      ;; reduces the risk of executing untrusted code when opening files.
      enable-local-eval nil)

;;  `prettify-symbols-mode': Show unprettified symbol at point
(setq prettify-symbols-unprettify-at-point 'right-edge)

;; Fix a known bug: https://github.com/emacs-evil/evil/issues/1983
(setq evil-mode-buffers nil)

;;; Minibuffer

(setq enable-recursive-minibuffers t ; Allow nested minibuffers

      ;; Keep the cursor out of the read-only portions of the.minibuffer
      minibuffer-prompt-properties
      '(read-only t intangible t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

;;; Display and user interface

;; By default, Emacs "updates" its ui more often than it needs to
(setq which-func-update-delay 1.0)
(with-no-warnings
  ;; Obsolete in >= 30.1
  (setq idle-update-delay which-func-update-delay))

(defalias #'view-hello-file #'ignore)  ; Never show the hello file

(setq
 ;; No beeping or blinking
 visible-bell nil
 ring-bell-function #'ignore

 ;; Position underlines at the descent line instead of the baseline.
 x-underline-at-descent-line t

 truncate-string-ellipsis "..."

 display-time-default-load-average nil ; Omit load average

 ;; Force the mouse to paste text at the active cursor position.
 mouse-yank-at-point t)

;;; Show-paren

(setq show-paren-delay 0.1
      show-paren-highlight-openparen t
      show-paren-when-point-inside-paren t
      show-paren-when-point-in-periphery t)

;;; Buffer management

(setq custom-buffer-done-kill t

      ;; Disable auto-adding a new line at the bottom when scrolling.
      next-line-add-newlines nil

      ;; This setting forces Emacs to save bookmarks immediately after each
      ;; change. Benefit: you never lose bookmarks if Emacs crashes.
      bookmark-save-flag 1

      ;; Disable bookmark fringe icon to reduce visual clutter.
      bookmark-fringe-mark nil

      uniquify-buffer-name-style 'forward)

;;; `display-line-numbers-mode'

(setq-default display-line-numbers-width 3
              display-line-numbers-widen t)

;;; imenu

;; Automatically rescan the buffer for Imenu entries when `imenu' is invoked
;; This ensures the index reflects recent edits.
(setq-default imenu-auto-rescan t)

;; Prevent truncation of long function names in `imenu' listings
(setq imenu-max-item-length 160)

;;; Tramp

(setq tramp-verbose 1
      tramp-use-scp-direct-remote-copying t
      tramp-copy-size-limit (* 2 1024 1024)
      remote-file-name-inhibit-cache 50
      ;; Disable lockfiles and auto-saves for remote files to eliminate lag
      remote-file-name-inhibit-locks t
      remote-file-name-inhibit-auto-save-visited t)

;;; Files

(setq
 ;; Delete by moving to trash in interactive mode
 delete-by-moving-to-trash (not noninteractive)
 remote-file-name-inhibit-delete-by-moving-to-trash t

 ;; Ignoring this is acceptable since it will redirect to the buffer regardless.
 find-file-suppress-same-file-warnings t

 ;; Automatically resolve symlinks to their true paths. This sets the correct
 ;; working directory so C-x C-f opens in the right folder and version control
 ;; tools recognize the Git repository.
 find-file-visit-truename t

 ;; Automatically follow a symlink to its source if that source is managed
 ;; by a version control system, rather than asking for permission.
 vc-follow-symlinks t

 ;; Prefer vertical splits over horizontal ones
 split-width-threshold 170
 split-height-threshold nil

 ;; Increase threshold for large-file warning to reduce prompts when opening
 ;; moderately large files while still preserving safeguards for large files.
 large-file-warning-threshold (* 100 1024 1024)) ; 100 Mb

;;; comint (general command interpreter in a window)

(setq ansi-color-for-comint-mode t ; Renders native ANSI colors in the shell
      comint-prompt-read-only t
      comint-buffer-maximum-size 4096
      ;; Move the cursor to the bottom when the process prints new output
      comint-move-point-for-output t
      ;; Scroll the window viewport down when new output arrives
      comint-scroll-to-bottom-on-output t
      ;; Snap the view back down to the prompt the moment you start typing
      comint-scroll-to-bottom-on-input t)

;;; Compilation

(setq compilation-ask-about-save nil
      compilation-always-kill t
      ;; Parse up to 2048 characters per line in compilation buffers. This
      ;; safely catches deep errors and long paths without risking hangs.
      compilation-max-output-line-length 2048
      compilation-scroll-output 'first-error

      ;; Skip confirmation prompts when creating a new file or buffer
      confirm-nonexistent-file-or-buffer nil)

;; Add the ANSI color filter to the compilation filter hook to apply colors
;; immediately during compilation output processing.
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)

;;; Backup files

(setq
 ;; Disable the creation of lockfiles (e.g., .#filename).
 ;; Modern workflows rely on `global-auto-revert-mode' to handle external file
 ;; changes gracefully, making the restrictive nature of lockfiles unnecessary.
 create-lockfiles nil

 ;; Disable backup files (e.g., filename~). Note that `auto-save-default'
 ;; remains enabled by default. Even with `make-backup-files' backups disabled,
 ;; Emacs will still generate temporary recovery files (e.g., #filename#) for
 ;; unsaved buffers. This protects your active work from sudden crashes while
 ;; ensuring the file system is cleaned up immediately upon a successful save.
 make-backup-files nil

 backup-directory-alist `(("." . ,(expand-file-name "backup" user-emacs-directory)))
 tramp-backup-directory-alist backup-directory-alist
 backup-by-copying-when-linked t
 backup-by-copying t  ; Backup by copying rather renaming
 delete-old-versions t  ; Delete excess backup versions silently
 version-control t  ; Use version numbers for backup files
 kept-new-versions 5
 kept-old-versions 5)

;;; VC

(setq vc-git-print-log-follow t
      ;; Remove obsolete version control systems to enhance file loading
      ;; performance, especially over TRAMP:
      ;;   - SCCS: A historical version control system.
      ;;   - SRC: A niche system with limited adoption.
      ;;   - Bzr: Obsolete. Even Canonical migrated to Git.
      ;;   - CVS: Largely superseded by newer version control systems.
      ;; Exception:
      ;;   - RCS: Obsolete, but still used by some sysadmins to version
      ;;     individual files, including files under /etc.
      vc-handled-backends '(Git SVN Hg RCS)
      vc-git-diff-switches '("--histogram"))  ; Faster algorithm for diffing.

;;; Auto save

;; Enable auto-save to safeguard against crashes or data loss. The
;; `recover-file' or `recover-session' functions can be used to restore
;; auto-saved data.
(setq auto-save-no-message t)

(when noninteractive
  ;; The command line interface
  (setq enable-dir-local-variables nil)
  (setq-default case-fold-search nil))

(setq
 ;; Do not auto-disable auto-save after deleting large chunks of text.
 auto-save-include-big-deletions t
 auto-save-list-file-prefix (expand-file-name "autosave/" user-emacs-directory)
 tramp-auto-save-directory (expand-file-name "tramp-autosave/" user-emacs-directory))

(defun minimal-emacs-setup-auto-save-transforms ()
  "Configure `auto-save-file-name-transforms' for local and remote files.
This should be called after changing `auto-save-list-file-prefix'."
  (setq auto-save-file-name-transforms
        `(("\\`/[^/]*:\\([^/]*/\\)*\\([^/]*\\)\\'"
           ;; Redirect TRAMP (remote) file auto-saves to the local machine
           ;; (prefixed with "tramp-") to prevent Emacs from hanging due to
           ;; network latency during auto-save operations.
           ,(file-name-concat auto-save-list-file-prefix "tramp-\\2-") sha1)
          ("\\`/\\([^/]+/\\)*\\([^/]+\\)\\'"
           ;; Redirect absolute file paths auto-saves to the
           ;; `auto-save-list-file-prefix' directory. This appends the base
           ;; filename to the prefix, avoiding #file.txt# files across the
           ;; system.
           ,(file-name-concat auto-save-list-file-prefix "\\2-") sha1)))

  (when (memq system-type '(windows-nt cygwin ms-dos))
    (push `("\\`\\(/\\|[a-zA-Z]:/\\|//\\)\\([^/]+/\\)*\\([^/]+\\)\\'"
            ,(file-name-concat auto-save-list-file-prefix "\\3-") sha1)
          auto-save-file-name-transforms)))

(minimal-emacs-setup-auto-save-transforms)

;; Ensure the directory for auto-save session logs exists with restricted
;; permissions.
(when auto-save-default
  (let ((auto-save-dir (file-name-directory auto-save-list-file-prefix)))
    (unless (file-directory-p auto-save-dir)
      (with-file-modes #o700
        (make-directory auto-save-dir t)))))

(setq kill-buffer-delete-auto-save-files t

      ;; Remove duplicates from the kill ring to reduce clutter
      kill-do-not-save-duplicates t

      ;; Preserve the system clipboard before Emacs delete/kill operations. By
      ;; default, deleting text in Emacs overwrites your system clipboard. For
      ;; example, if you copy a link from a browser, switch to Emacs, and delete
      ;; some text, your copied link is lost. This setting fixes that by pushing
      ;; the clipboard contents into your paste history right before the
      ;; deletion, ensuring external data remains retrievable via `yank-pop'.
      save-interprogram-paste-before-kill t)

;;; Auto revert
;; Auto-revert in Emacs is a feature that automatically updates the contents of
;; a buffer to reflect changes made to the underlying file.

;; Revert other buffers (e.g, Dired)
(setq global-auto-revert-non-file-buffers t
      global-auto-revert-ignore-modes '(Buffer-menu-mode))  ; Resolve issue #29

;;; recentf

;; `recentf' maintains a list of recently accessed files.
(setq recentf-max-saved-items 210
      recentf-max-menu-items 15)

;;; saveplace

;; Enables Emacs to remember the last location within a file upon reopening.
(setq save-place-file (expand-file-name "saveplace" user-emacs-directory))

;;; savehist

;; `savehist-mode' is an Emacs feature that preserves the minibuffer history
;; between sessions.
(setq history-length 300
      savehist-additional-variables
      '(register-alist                    ; macros
        mark-ring global-mark-ring        ; marks
        search-ring regexp-search-ring))  ; searches

;;; Frames and windows

(setq resize-mini-windows 'grow-only
      max-mini-window-height 0.33

      ;; The native border "uses" a pixel of the fringe on the rightmost
      ;; splits, whereas `window-divider-mode' does not.
      window-divider-default-bottom-width 1
      window-divider-default-places t
      window-divider-default-right-width 1)

;;; Scrolling

(setq
 ;; Enables faster scrolling. This may result in brief periods of inaccurate
 ;; syntax highlighting, which should quickly self-correct.
 fast-but-imprecise-scrolling t

 ;; Move point to top/bottom of buffer before signaling a scrolling error.
 scroll-error-top-bottom t

 ;; Keep screen position if scroll command moved it vertically out of the
 ;; window.
 scroll-preserve-screen-position t

 ;; Emacs recenters the window when the cursor moves past
 ;; `scroll-conservatively' lines beyond the window edge. A value over 101
 ;; disables recentering; the default (0) is too eager.
 scroll-conservatively 11

 ;; 1. Preventing automatic adjustments to `window-vscroll' for long lines.
 ;; 2. Resolving the issue of random half-screen jumps during scrolling.
 auto-window-vscroll nil

 ;; Horizontal scrolling
 hscroll-margin 2
 hscroll-step 1)

;; Emacs 29
(when (memq 'context-menu minimal-emacs-ui-features)
  (when (and (display-graphic-p) (fboundp 'context-menu-mode))
    (add-hook 'after-init-hook #'context-menu-mode)))

;;; Cursor

;; The blinking cursor is distracting and interferes with cursor settings in
;; some minor modes that try to change it buffer-locally (e.g., Treemacs).
(when (bound-and-true-p blink-cursor-mode)
  (blink-cursor-mode -1))

(setq
 ;; Don't blink the paren matching the one at point, it's too distracting.
 blink-matching-paren nil

 ;; Reduce rendering/line scan work by not rendering cursors or regions in
 ;; non-focused windows.
 highlight-nonselected-windows nil)

;;; Text editing, indent, font, and formatting

(setq
 ;; The default step jumps text size too much per press and skips intermediate
 ;; sizes. This gives finer control when zooming in or out.
 text-scale-mode-step 1.06

 ;; Avoid automatic frame resizing when adjusting settings.
 global-text-scale-adjust-resizes-frames nil

 ;; A longer delay can be annoying as it causes a noticeable pause after each
 ;; deletion, disrupting the flow of editing.
 delete-pair-blink-delay 0.03)

(setq-default
 ;; Saves CPU cycles by preventing the display engine from continually
 ;; calculating and redrawing hollow cursors in inactive windows.
 cursor-in-non-selected-windows nil

 ;; Continue wrapped lines at whitespace rather than breaking in the
 ;; middle of a word.
 word-wrap t

 ;; Disable wrapping by default due to its performance cost.
 truncate-lines t

 ;; Configure automatic indentation to be triggered exclusively by newline and
 ;; DEL (backspace) characters.
 electric-indent-chars '(?\n ?\^?)

 ;; Prefer spaces over tabs. Spaces offer a more consistent default compared to
 ;; 8-space tabs. This setting can be adjusted on a per-mode basis as needed.
 indent-tabs-mode nil
 tab-width 4

 ;; We often split terminals and editor windows or place them side-by-side,
 ;; making use of the additional horizontal space.
 fill-column 80)

(setq
 ;; If enabled and `truncate-lines' is nil, soft wrapping will not occur when
 ;; the window is narrower than `truncate-partial-width-windows' characters.
 truncate-partial-width-windows nil

 ;; Enable indentation and completion using the TAB key
 tab-always-indent 'complete
 tab-first-completion 'word-or-paren-or-punct

 ;; Perf: Reduce command completion overhead.
 read-extended-command-predicate #'command-completion-default-include-p

 ;; Enable multi-line commenting which ensures that `comment-indent-new-line'
 ;; properly continues comments onto new lines.
 comment-multi-line t

 ;; Ensures that empty lines within the commented region are also commented out.
 ;; This prevents unintended visual gaps and maintains a consistent appearance.
 comment-empty-lines t

 ;; Disable the obsolete practice of end-of-line spacing.
 sentence-end-double-space nil

 ;; According to the POSIX, a line is defined as "a sequence of zero or more
 ;; non-newline characters followed by a terminating newline".
 require-final-newline t

 ;; Eliminate delay before highlighting search matches
 lazy-highlight-initial-delay 0

 ;; Only affect leading indentation. This prevents destroying mid-line visual
 ;; alignments, such as aligning variable assignments or trailing comments, by
 ;; ensuring spaces in the middle of a line are never converted to tabs.
 tabify-regexp (rx line-start (zero-or-more ?\t) ?\s (one-or-more blank))

 ;; Prevent Emacs filling commands (such as `fill-paragraph', `fill-region',
 ;; `auto-fill-mode', and Evil's `gq' operator) from inserting line breaks
 ;; inside text that is currently hidden via text properties. This prevents
 ;; accidental corruption of folded outlines (e.g., in Org or Outline mode) and
 ;; concealed markup (e.g., hidden Markdown URLs).
 fill-nobreak-invisible t)

;;; Filetype

(setq
 ;; Do not notify the user each time Python tries to guess the indent offset
 python-indent-guess-indent-offset-verbose nil
 sh-indent-after-continuation 'always)

;;; Dired and ls-lisp

(setq dired-free-space nil
      dired-deletion-confirmer 'y-or-n-p
      dired-filter-verbose nil
      dired-recursive-deletes 'top
      dired-recursive-copies 'always
      dired-vc-rename-file t
      dired-create-destination-dirs 'ask
      ;; Suppress Dired buffer kill prompt for deleted dirs
      dired-clean-confirm-killing-deleted-buffers nil

      auto-revert-remote-files nil

      ;; Auto refresh Dired buffers, but only if the directory's modification
      ;; time has changed on disk. Using `dired-directory-changed-p' is
      ;; efficient: it avoids the unconditional re-renders of `t', and skips the
      ;; heavy overhead of `dired-buffer-stale-p' (which makes blocking I/O
      ;; calls for every inserted subdirectory, causing UI freezes on
      ;; remote/network drives).
      dired-auto-revert-buffer 'dired-directory-changed-p)

;; Automatically revert destination Dired buffers after file operations
;; (e.g., copying or renaming), but skip remote directories to prevent
;; TRAMP network latency and UI freezes.
(defun minimal-emacs--local-dir-p (dir)
  "Return non-nil if DIR is a local directory."
  (not (file-remote-p dir)))

(setq dired-do-revert-buffer #'minimal-emacs--local-dir-p

      ;; dired-omit-mode
      dired-omit-verbose nil
      dired-omit-files "\\`[.]\\'"

      ls-lisp-verbosity nil
      ls-lisp-dirs-first t)

;;; Ediff

;; Configure Ediff to use a single frame and split windows horizontally
(setq ediff-window-setup-function 'ediff-setup-windows-plain
      ediff-split-window-function 'split-window-horizontally)

;;; Diff

;; Move +/- indicators to the fringe for cleaner diffs
(setq diff-font-lock-prettify t)

;;; Help

(setq
 ;; Enhance `apropos' and related functions to perform more extensive searches
 apropos-do-all t

 ;; Fixes #11: Prevents help command completion from triggering autoload.
 ;; Loading additional files for completion can slow down help commands and may
 ;; unintentionally execute initialization code from some libraries.
 help-enable-completion-autoload nil
 help-enable-autoload nil
 help-enable-symbol-autoload nil
 help-clean-buttons t
 help-window-select t)  ;; Focus new help windows when opened

;;; Eglot

(setq eglot-report-progress init-file-debug ; Prevent minibuffer spam
      eglot-autoshutdown t ; Shut down after killing last managed buffer

      ;; A setting of 0 means Eglot will not block the UI at all, allowing Emacs
      ;; to remain fully responsive, although LSP features will only become
      ;; available once the connection is established in the background.
      eglot-sync-connect 0

      ;; Activate Eglot in cross-referenced non-project files
      eglot-extend-to-xref t

      ;; Disable margin indicators to prevent line-height shifts caused by emoji
      ;; font rendering issues. This disables both `left-fringe' and `margin'
      ;; indicators.
      eglot-code-action-indications '(eldoc-hint))

;; Eglot optimization
(if init-file-debug
    (setq eglot-events-buffer-config '(:size 2000000 :format full))
  ;; This reduces log clutter to improves performance.
  (with-no-warnings
    (setq eglot-events-buffer-size 0))  ; Deprecated
  (setq jsonrpc-event-hook nil
        ;; Reduce memory usage and avoid cluttering *EGLOT events* buffer
        eglot-events-buffer-config '(:size 0 :format short)))

;;; Flymake

(setq flymake-show-diagnostics-at-end-of-line nil
      flymake-wrap-around nil)

;;; hl-line-mode

;; Highlighting the current window, reducing clutter and improving performance
(setq hl-line-sticky-flag nil
      global-hl-line-sticky-flag nil)

;;; icomplete

;; Do not delay displaying completion candidates in `fido-mode' or
;; `fido-vertical-mode'
(setq icomplete-compute-delay 0.01)

;;; flyspell

;; Improves flyspell performance by preventing messages from being displayed for
;; each word when checking the entire buffer.
(setq flyspell-issue-message-flag nil
      flyspell-issue-welcome-flag nil)

;;; ispell

;; In Emacs 30 and newer, disable Ispell completion to avoid annotation errors
;; when no `ispell' dictionary is set.
(setq text-mode-ispell-word-completion nil
      ispell-silently-savep t)

;;; ibuffer

(setq ibuffer-show-empty-filter-groups nil
      ibuffer-formats
      '((mark modified read-only locked
              " " (name 55 55 :left :elide)
              " " (size 8 -1 :right)
              " " (mode 18 18 :left :elide) " " filename-and-process)
        (mark " " (name 16 -1) " " filename)))

;;; xref

;; Enable completion in the minibuffer instead of the definitions buffer
(setq xref-show-definitions-function 'xref-show-definitions-completing-read
      xref-show-xrefs-function 'xref-show-definitions-completing-read)

;;; abbrev

(setq
 ;; Ensure the abbrev_defs file is stored in the correct location when
 ;; `user-emacs-directory' is modified, as it defaults to ~/.emacs.d/abbrev_defs
 ;; regardless of the change.
 abbrev-file-name (expand-file-name "abbrev_defs" user-emacs-directory)

 save-abbrevs 'silently)

;;; dabbrev

(setq dabbrev-upcase-means-case-search t

      dabbrev-ignored-buffer-modes
      '(archive-mode image-mode docview-mode tags-table-mode
                     pdf-view-mode)

      dabbrev-ignored-buffer-regexps
      '(;; - Buffers starting with a space (internal or temporary buffers)
        "\\` "
        ;; Tags files such as ETAGS, GTAGS, RTAGS, TAGS, e?tags, and GPATH,
        ;; including versions with numeric extensions like <123>
        "\\(?:\\(?:[EG]?\\|GR\\)TAGS\\|e?tags\\|GPATH\\)\\(<[0-9]+>\\)?"))

;;; Remove warnings from narrow-to-region, upcase-region...

(dolist (cmd '(list-timers narrow-to-region narrow-to-page
                           upcase-region downcase-region list-threads
                           erase-buffer scroll-left set-goal-column))
  (put cmd 'disabled nil))

(with-eval-after-load 'dired
  (put 'dired-find-alternate-file 'disabled nil))

;;; package.el

(when (and (bound-and-true-p minimal-emacs-package-initialize-and-refresh)
           (not (bound-and-true-p byte-compile-current-file)))
  ;; Initialize and refresh package contents again if needed
  (package-initialize)
  (unless package-archive-contents
    (package-refresh-contents))
  (when (and (version< emacs-version "29.1")
             (not (package-installed-p 'use-package)))
    (package-install 'use-package))
  (require 'use-package))

;;; Load post init

(when (and minimal-emacs-load-post-init
           (fboundp 'minimal-emacs-load-user-init))
  (minimal-emacs-load-user-init "post-init.el"))

(setq minimal-emacs--init-loaded t)

;; Local variables:
;; byte-compile-warnings: (not free-vars)
;; End:

;;; init.el ends here
