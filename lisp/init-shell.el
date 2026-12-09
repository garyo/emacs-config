;;; init-shell.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'cl-lib)
(require 'shell)

;; use zsh or bash.  Do this early on before loading any git stuff,
;; otherwise that will try to use cmdproxy.exe.

(cond ((file-exists-p (msys-path "usr/bin/zsh.exe"))
       (setq explicit-shell-file-name (msys-path "usr/bin/zsh.exe")))
      ((executable-find "zsh")
       (setq explicit-shell-file-name "zsh"))
      ((executable-find "bash")
       (setq explicit-shell-file-name "bash"))
      (t
       (message "Can't find zsh or bash; using default shell: %s" shell-file-name)
       (setq explicit-shell-file-name shell-file-name)))

;; Setting this will make emacs use this shell for subprocesses
;; (shell-command, start-file-process, compilations, etc.)
;; Beware: on Windows with msys zsh, it'll translate paths
;; which might be what you want sometimes, but not others!
;; (so "grep /foo" will turn into "grep c:/tools/msys64/msys64/foo")
;; In that case you can double the initial slash (maybe!).
(setq shell-file-name explicit-shell-file-name)

;; Set up f7 to start or switch to shell.
;; Repeat presses switch to next shell buffer.
;; Would be nice if it worked with eshell.
(defun sh-buf-filter (condp lst)
  (delq nil (mapcar (lambda (x) (and (funcall condp x) x)) lst)))
(defun shell-dwim (&optional create)
  "Start or switch to an inferior shell process, in a smart way.
    If a buffer with a running shell process exists, simply switch
    to that buffer.  If a shell buffer exists, but the shell
    process is not running, restart the shell.  If already in an
    active shell buffer, switch to the next one, if any.  With
    prefix argument CREATE always start a new
    shell."
  (interactive "P")
  (let ((next-shell-buffer) (buffer)
        (shell-buf-list (identity ;;used to be reverse
                         (sort
                          (sh-buf-filter (lambda (x) (string-match "^\\*shell\\*" (buffer-name x))) (buffer-list))
                          #'(lambda (a b) (string< (buffer-name a) (buffer-name b)))))))
    (setq next-shell-buffer
          (if (string-match "^\\*shell\\*" (buffer-name buffer))
              (get-buffer (cadr (member (buffer-name) (mapcar (function buffer-name) (append shell-buf-list shell-buf-list)))))
            nil))
    (setq buffer
          (if create
              (generate-new-buffer-name "*shell*")
            next-shell-buffer))
    (shell buffer)
    ))
(global-set-key [f7] 'shell-dwim)
(global-set-key [f8] 'eshell)

;; Dirtrack mode in shell buffers; finds prompts with dir name
;; which should be better with msys2/cygwin where I can emit a
;; Windows-style dir name in the prompt.
(require 'dirtrack)
(add-hook 'shell-mode-hook
          #'(lambda ()
              (setq dirtrack-list '("(\\(.*?\\)\\( \\|) \\)" 1 t))
              (dirtrack-mode 1)))

(defface shell-hilight-face
  '((t (:background "grey80")))
  "Used for marking significant items in shell buffers."
  :group 'shell)
  ;; Hilight compiler and linker output filenames so I can see them more easily
(defvar my-shell-extra-keywords
  '(("/OUT:[^ ]+" 0 shell-hilight-face)
    ("/Fo[^ ]+" 0 shell-hilight-face)
    ))
(add-hook 'shell-mode-hook
          (lambda ()
            (font-lock-add-keywords nil my-shell-extra-keywords)))
(add-hook 'comint-output-filter-functions 'ansi-color-process-output)
(ignore-errors
  (pcomplete-shell-setup)	; set up emacs24 programmable completion for shell mode; not that great but OK
  )


(setq
 shell-pushd-regexp "pushd\\|1\\|2"
 shell-pushd-dextract t
 shell-pushd-dunique t
                                        ;shell-cd-regexp nil			; autopushd in zsh
 shell-chdrive-regexp "[a-z]:")		;

;;This is from Voelker's emacs NT page:
(defvar explicit-zsh-args)
(setq explicit-bash-args '("--login" "--noediting" "-i")
                                        ; explicit-zsh-args '("-i" "-o" "emacscygwinhack")
      explicit-zsh-args '("-i")
      comint-completion-addsuffix t
                                        ; comint-process-echoes nil ;; t for command.com, nil for bash
      comint-eol-on-send t
      comint-input-ignoredups t
      comint-input-ring-size 256
      )

(make-variable-buffer-local 'comint-completion-addsuffix)

;;; eshell (shell implemented entirely in emacs, sometimes useful):
(add-hook 'eshell-mode-hook
          (function
           (lambda ()
             ;; This prevents vertical bars between letters in typed-in text
             ;; (probably an emacs 21.1 bug?)
             (setq cursor-type '(bar . 10))
             )))

;;; Ghostel: terminal emulator powered by libghostty.  M-x ghostel.
;; Native module is a prebuilt binary that auto-downloads on first use.
;; Defaults to TERM=xterm-ghostty; ghostel-ssh-install-terminfo ('auto)
;; provisions that terminfo on remote hosts over SSH/TRAMP automatically,
;; so unlike eat there's no manual terminfo setup.  Set ghostel-term to
;; "xterm-256color" instead if you'd rather advertise a universal TERM
;; and skip remote terminfo entirely (at the cost of ghostel's extras).
(use-package ghostel
  :ensure t
  :config
  (keymap-set ghostel-mode-map "s-<mouse-1>" #'gco-ghostel-open-at-click)
  ;; Auto-install ghostel's xterm-ghostty terminfo on remote hosts on
  ;; first outbound ssh (cached per host).  Off by default because it's
  ;; gated behind ghostel-tramp-shell-integration (nil); set to t to
  ;; force it on so `ssh other-mac' doesn't arrive with an unknown TERM.
  (setq ghostel-ssh-install-terminfo t)
  ;; A program's "done" report (such as a finished Claude reply) clears
  ;; once its buffer has been looked at, not only after typing in it.
  (setopt ghostel-status-auto-acknowledge 'seen))

;; Cmd-click, as in Ghostty: plain clicks already follow ghostel's
;; detected file:line references and URLs; Cmd-click also opens git
;; commit hashes, such as those Claude mentions, in Magit.
(declare-function magit-rev-verify "magit-git")
(declare-function magit-show-commit "magit-diff")
(declare-function ghostel-open-link-at-click "ghostel-links")

(defun gco-ghostel-open-at-click (event)
  "Open the git commit or link under the mouse EVENT.
A hash that identifies a commit in the buffer's repository opens in
Magit; anything else gets ghostel's usual link handling."
  (interactive "e")
  (let ((posn (event-start event)))
    (with-current-buffer (window-buffer (posn-window posn))
      (let ((word (save-excursion
                    (goto-char (posn-point posn))
                    (thing-at-point 'word t))))
        (if (and word
                 (string-match-p "\\`[[:xdigit:]]\\{7,40\\}\\'" word)
                 (require 'magit nil t)
                 (magit-rev-verify word))
            (magit-show-commit word)
          (ghostel-open-link-at-click event))))))

;; Links to files Emacs can't usefully show, such as 3D models and
;; sliced print jobs, open in the system's default application.
(declare-function open-with-system-browser "init-system-open")

(defcustom gco-ghostel-system-open-extensions
  '("3mf" "stl" "step" "stp" "obj" "f3d")
  "Extensions of files that ghostel links open in their default application."
  :type '(repeat string)
  :group 'ghostel)

(defun gco-ghostel-open-link (orig url)
  "Call ORIG on URL, opening files with a system-open extension externally.
See `gco-ghostel-system-open-extensions'."
  (let ((find-file (symbol-function 'find-file-other-window)))
    (cl-letf (((symbol-function 'find-file-other-window)
               (lambda (file &rest args)
                 (if (and (member-ignore-case (file-name-extension file)
                                              gco-ghostel-system-open-extensions)
                          (not (file-remote-p file))
                          (file-exists-p file))
                     (open-with-system-browser (expand-file-name file))
                   (apply find-file file args)))))
      (funcall orig url))))

(with-eval-after-load 'ghostel-links
  (advice-add 'ghostel--open-link :around #'gco-ghostel-open-link))

;; Trackpad scrolling inside a mouse-tracking TUI (Claude Code, htop, less)
;; is far too fast: macOS emits a burst of wheel events per gesture and
;; ghostel forwards every one to the terminal as a button-4/5 press.
;; Forward only one in N.  (Scrollback scrolling, where the terminal isn't
;; tracking the mouse, is unaffected -- that path falls through to
;; `pixel-scroll-precision-mode'.)
(defcustom gco-ghostel-scroll-divisor 4
  "Forward only every Nth wheel event to a mouse-tracking terminal."
  :type 'natnum
  :group 'ghostel)

(defvar-local gco--ghostel-scroll-count 0)
(defvar-local gco--ghostel-scroll-sent nil)

(defun gco-ghostel-throttle-scroll (orig event button)
  "Forward one in `gco-ghostel-scroll-divisor' scroll events via ORIG.
EVENT and BUTTON are as for `ghostel--forward-scroll-event'.  Swallowed
events report the same result as the last forwarded one, so ghostel
doesn't fall back to scrolling the Emacs buffer instead."
  (prog1 (if (zerop (% gco--ghostel-scroll-count gco-ghostel-scroll-divisor))
             (setq gco--ghostel-scroll-sent (funcall orig event button))
           gco--ghostel-scroll-sent)
    (setq gco--ghostel-scroll-count (1+ gco--ghostel-scroll-count))))

(with-eval-after-load 'ghostel
  (advice-add 'ghostel--forward-scroll-event :around
              #'gco-ghostel-throttle-scroll))

(provide 'init-shell)
