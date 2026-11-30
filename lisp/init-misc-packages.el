;;; init-misc-packages.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

  ;;; Save minibuffer histories -- important w/ vertico, useful always
(use-package savehist
  :ensure nil
  :config
  (savehist-mode)
  )

  ;;; Ediff: split horizontally (A|B, like C-x 3) and
  ;;; don't use the little floating control frame.
(use-package ediff
  :ensure nil
  :config
  (setq ediff-split-window-function 'split-window-horizontally)
  (setq ediff-window-setup-function 'ediff-setup-windows-plain)
  )

  ;;; Images: wheel scrolling and drag to pan a zoomed image.
(declare-function image-display-size "image-mode")
(declare-function image-get-display-property "image-mode")
(declare-function image-scroll-down "image-mode")
(declare-function image-scroll-up "image-mode")
(declare-function image-set-window-hscroll "image-mode")
(declare-function image-set-window-vscroll "image-mode")

(defun gco-image-keep-point-on-image ()
  "Move point back onto the image if something moved it off.
The image commands on `i' act on the image at point, and fail with
point past the image at the end of the buffer."
  (unless (get-char-property (point) 'display)
    (goto-char (point-min))))

(defun gco-image-mode-setup ()
  "Set up wheel scrolling and keep point on the image.
`pixel-scroll-precision-mode' signals \"End of buffer\" instead of
scrolling a zoomed image down, and the ordinary wheel handler's
`scroll-up' jumps back to the top; image-mode's own scroll commands
work."
  (setq-local pixel-scroll-precision-mode nil
              mwheel-scroll-up-function #'image-scroll-up
              mwheel-scroll-down-function #'image-scroll-down)
  (add-hook 'post-command-hook #'gco-image-keep-point-on-image nil t))

(defun gco-image-drag-pan (event)
  "Select the window under mouse EVENT and pan its image by dragging."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (let* ((origin (cdr (mouse-pixel-position)))
         (vscroll (window-vscroll nil t))
         (hscroll (window-hscroll))
         (column (frame-char-width))
         (size (image-display-size (image-get-display-property) t))
         (max-vscroll (max 0 (- (ceiling (cdr size)) (window-body-height nil t))))
         (max-hscroll (max 0 (ceiling (- (car size) (window-body-width nil t)) column))))
    (track-mouse
      (while (mouse-movement-p (read-event))
        (pcase-let ((`(,x . ,y) (cdr (mouse-pixel-position))))
          (when (and x y)
            (image-set-window-vscroll
             (min max-vscroll (max 0 (- vscroll (- y (cdr origin))))))
            (image-set-window-hscroll
             (min max-hscroll (max 0 (- hscroll (/ (- x (car origin)) column)))))))))))

(use-package image-mode
  :ensure nil
  :hook (image-mode . gco-image-mode-setup)
  :bind (:map image-mode-map ("<down-mouse-1>" . gco-image-drag-pan)))

  ;;; Proced: show executables by name, so their arguments fit on screen.
(defvar gco-proced-full-paths nil
  "Non-nil shows each process's executable with its full path.")

(defvar proced-enable-color-flag)
(declare-function proced-format-args "proced")
(declare-function proced-update "proced")

(defun gco-proced-executable-end (args)
  "Return where the executable in ARGS ends.
An executable path can contain spaces, as macOS app bundles' do, so take
the shortest leading part that names a file, or else the first word."
  (let ((start 0) end)
    (while (and (not end) (string-prefix-p "/" args)
                (setq start (string-search " " args (1+ start))))
      (when (file-regular-p (substring args 0 start))
        (setq end start)))
    (or end
        (and (file-regular-p args) (length args))
        (string-search " " args)
        (length args))))

(defun gco-proced-format-args (args)
  "Format ARGS with the executable shortened to its file name.
Home directory paths in the arguments show as \"~\".  With
`gco-proced-full-paths' non-nil, use `proced-format-args' instead."
  (if gco-proced-full-paths
      (proced-format-args args)
    (let* ((end (gco-proced-executable-end args))
           (exe (file-name-nondirectory (substring args 0 end)))
           (rest (string-replace (expand-file-name "~/") "~/"
                                 (substring args end))))
      (string-replace
       "\n" "^J"
       (concat (if proced-enable-color-flag
                   (propertize exe 'font-lock-face 'proced-executable)
                 exe)
               rest)))))

(defun gco-proced-toggle-full-paths ()
  "Toggle between executables' names and their full paths."
  (interactive)
  (setq gco-proced-full-paths (not gco-proced-full-paths))
  (proced-update t)
  (message "Showing %s" (if gco-proced-full-paths "full paths" "names")))

(use-package proced
  :ensure nil
  :bind (:map proced-mode-map ("e" . gco-proced-toggle-full-paths))
  :config
  (setopt proced-enable-color-flag t)
  (setf (nth 1 (alist-get 'args proced-grammar-alist))
        #'gco-proced-format-args))

(use-package ztree)                     ; file tree browser

;; White space cleanup, without obtrusive white space removal.
;; Whitespaces at EOL and EOF are trimmed upon file save, and only for lines modified by you.
;; Much better than globally removing EOL whitespace on save, especially when
;; editing collaboratively with others.
(use-package ws-butler
  :ensure (:host github
           :repo "lewang/ws-butler"
           :branch "master")
  :hook (prog-mode . ws-butler-mode)
  )

;;; Looks cool but requires helm (?)
; (use-package filetree)
(use-package treemacs)

;;; Temporarily highlight undo, yank, find-tag and a few other things
(use-package volatile-highlights
  :config
  (volatile-highlights-mode t)
  :diminish volatile-highlights-mode
  )

(use-package all-the-icons)

;; better visual paren matching
(use-package mic-paren
  :hook ((c-mode-common .
                       (lambda ()
                        (paren-toggle-open-paren-context 1)))
         (c-ts-base-mode .
                       (lambda ()
                        (paren-toggle-open-paren-context 1)))
         )
  :config
  (paren-activate)
  )

;;; Useful for folding, manipulating and navigating indented languages like yaml
;;; (or even python)
(use-package indent-tools
  :bind (("C-c >" . indent-tools-hydra/body))
  )

;;; show keybindings following prefix in a popup
(use-package which-key
  :ensure nil                           ; built in since Emacs 30
  :diminish which-key-mode
  :config
  (which-key-mode)
  )

;;; Use M-x mc/<TAB> to see commands
(use-package phi-search)                ; to make Ctrl-S work with mc
(use-package multiple-cursors
  :after phi-search
  :bind (("C-S-<mouse-1>" . mc/add-cursor-on-click)) ; activate multiple cursors with Ctrl-shift-click
  )

;;; Useful when switching git branches
(use-package revert-buffer-all
  :commands (revert-buffer-all))

;;; Show breadcrumbs in top line (uses imenu and/or project; useful with eglot since lsp-mode does this itself)
(use-package breadcrumb
         :ensure (:host github
                          :repo "joaotavora/breadcrumb"
                          :branch "master")
  :hook ((prog-mode . breadcrumb-mode)
         (org-mode . breadcrumb-mode))
  :config
  ;; Workaround for breadcrumb crash (args-out-of-range "" 0 1):
  ;; When project-current returns "~/Documents/org-notes/" (or org-agenda/) but
  ;; buffer-file-name is "/Users/garyo/Documents/org-notes/..." (or org-agenda/),
  ;; breadcrumb--project-crumbs-1 computes a relative path that
  ;; starts with "/" (the full absolute path treated as relative).
  ;; Splitting on "/" produces an empty string "" component, and
  ;; breadcrumb--summarize crashes calling (aref "" 0) on it.
  (advice-add 'breadcrumb--project-crumbs-1 :filter-return
              (lambda (crumbs)
                (cl-remove-if (lambda (c) (and (stringp c) (string-empty-p c)))
                              crumbs))
              '((name . breadcrumb--filter-empty-crumbs)))
  )

;; Transient-based menu for calc mode on "C-o"
;;; Not working as of 2024-06-24
;; (use-package casual-calc
;;  :config
;;  (define-key calc-mode-map (kbd "C-o") 'casual-main-menu)
;;  )

;; Nice little package to make a QR Code from the region or URL under point.
;; Could be useful to send small stuff to phone.
(use-package qrencode
  )

;;; Recentf: remember recently visited files.

;; I like to have it save the list periodically in case of crashes or
;; when using emacs server.

;; Make recentf save silently
(defun recentf-save-silently-advice (original &rest args)
  (let ((inhibit-message t)
        (message-log-max nil))
    (apply original args)))
(advice-add 'recentf-save-list :around #'recentf-save-silently-advice)

(recentf-mode t)
(setq-default
 recentf-exclude '("semantic.cache"
                   "\\.completions"
                   "\\.projects\\.ede"
                   "\\.ido\\.last"
                   "recentf"
                   "\\.config/emacs/var/"
                   "ido\\.last"
                   ".tmp.babel-"
                   "/[a-z]+:.*:"       ;don't save tramp files
                   )
 recentf-max-menu-items 30
 recentf-max-saved-items 50)
;; emacs doesn't save recentf list until you "exit normally"
;; which never really happens with emacs-server. So just save every 10
;; min, and do it silently.
(run-at-time nil 600 (lambda () (let ((save-silently t))
                                  (recentf-save-list))))

;;; Timezone converter: functions are like `tzc-convert-*` and `tzc-world-clock`
(use-package tzc)

;; Edit server for Chrome (browser extension) (but only if installed):
;; Install this Chrome extension: https://chromewebstore.google.com/detail/chrome-emacs/dabdpcafiblbndpoadckibiaojbdnpjg
(use-package atomic-chrome
  :demand t
  :ensure (:host github
           :repo "KarimAziev/atomic-chrome"
           :flavor nil)
  :commands (atomic-chrome-start-server)
  :defines atomic-chrome-create-file-strategy
  :config
  (atomic-chrome-start-server)
  (setq-default atomic-chrome-extension-type-list '(atomic-chrome))
  (setq-default atomic-chrome-buffer-open-style 'frame)
  (setq-default atomic-chrome-auto-remove-file t)
  (setq-default atomic-chrome-url-major-mode-alist
                '(("github.com" . gfm-mode)
                  ("gitlab.com" . gfm-mode)
                  ("leetcode.com" . typescript-ts-mode)
                  ("codesandbox.io" . js-ts-mode)
                  ("typescriptlang.org" . typescript-ts-mode)
                  ("jsfiddle.net" . js-ts-mode)
                  ("w3schools.com" . js-ts-mode)))
  )

(use-package package-lint)

(use-package csv-mode)

(use-package popper
  :ensure t
  ;; XXX better key bindings?
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :init
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "Output\\*$"
          "\\*Async Shell Command\\*"
          "\\*Org QL View\\*"
          help-mode
          compilation-mode))
  :config
  (popper-mode +1)
  (popper-echo-mode +1))                ; For echo area hints


(provide 'init-misc-packages)
