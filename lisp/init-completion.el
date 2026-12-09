;;; init-completion.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;;; Completion packages: consult, vertico, corfu, orderless, embark

;; Emacs has two types of completion: minibuffer with
;; ~completing-read~, and in-buffer with ~completion-at-point~.
;; ~completing-read~ is what's used in ~M-x find-file~ and anything
;; that prompts in the minibuffer. ~completion-at-point~ (which I bind
;; to ~M-RET~ for historical reasons) is more complex and interesting,
;; with lots of options springing up in the last few years. But as of
;; 2024, Corfu is built in to emacs 29, and it's quite lightweight
;; compared to company, so it makes sense to switch to that.

;; For minibuffer completion, I use vertico.
;;   With vertico, I set up vertico + consult + marginalia + orderless.

;; For capf (in-buffer completion), I use corfu + cape.
;;   See https://github.com/minad/corfu for details.
;;   This also uses orderless.

;; Embark is a departure from regular emacs; it allows selecting the
;; object and then deciding what to do with it. I don't always use it,
;; but nice to have.


;; Until 2024 I used ~Company~ for my in-buffer completion framework,
;; used for e.g. identifier completion in programming languages. It
;; supports many backends, which are sources of completion candidates.
;; It can use ~vertico~ as a UI, but its own UI is fine. The default
;; backend is ~company-capf~ which in turn redirects to the
;; completion-at-point-functions (which defaults to
;; ~tags-completion-at-point-functions~ I think, but gets rebound by
;; various modes).

;; I grew up using Jim Salem's TMC completion so M-RET is in my
;; fingers. :-). In most modes I'd like to emulate that completion
;; type, which remembered what you type and recorded contents of
;; visited buffers, and used that cache to propose completions (based
;; on initial substring match). ~dabbrev~ is the closest modern
;; version of that, so I use it as a capf.

;; Vertico is just a simple "vertical" completion UI for minibuffer
;; completion (~completing-read~) -- no new commands. Consult adds
;; completing versions of various commands, and those get presented by
;; vertico. Try ~M-x~ or ~C-x C-f~ to see what this does.

;; Why not ~selectrum~? Selectrum was the predecessor of Vertico, so
;; Vertico seems to do what selectrum does but better in most cases.

;; There's some good samples of customizations at
;; https://kristofferbalintona.me/posts/202202211546/#extensions

;; Note that org-mode redefines ~M-RET~ as something else -- we rebind
;; it in that mode so it works there too.


;;;;;;;;;;;;;;
;;; Consult
;;;;;;;;;;;;;;

;; Lots of additional completion sources for various commands. I don't
;; use most of these consult bindings, so they could use a good
;; pruning. But things like ~consult-buffer~ are vital to my workflow.
;; Probably would be better to use ~[remap ...]~ more, to replace
;; standard bindings.

;; Use the ~substring~ completion style so calling this from isearch works properly
(defun consult-line-literal ()
  (interactive)
  (let ((completion-styles '(substring))
        (completion-category-defaults nil)
        (completion-category-overrides nil))
    (consult-line)))

(use-package consult
  :defines consult-buffer-sources
  :demand t
  :init
  (setq consult-preview-key 'any)
  :bind (
         ;; ;; !!! Replace isearch with consult-line
         ;; Update: NO, it can't really replace isearch. No way to go
         ;; between results on the same line, hard to exit the search
         ;; easily (have to use RET)... just too much friction.
         ;; But see below; I already have M-s l and C-o in isearch mode
         ;; to switch to consult-line.
         ;; ("C-s" . consult-line)
         ;; ("C-r" . consult-line)

         ;; C-c bindings (mode-specific-map)
         ("C-c h" . consult-history)
         ("C-c b" . consult-bookmark)
         ("C-c k" . consult-kmacro)
         ;; C-x bindings (ctl-x-map)
         ("C-x M-:" . consult-complex-command) ;; orig. repeat-complex-command
         ([remap switch-to-buffer] . consult-buffer)
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame) ;; orig. switch-to-buffer-other-frame
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store) ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings (goto-map)
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)
         ("M-g g" . consult-goto-line) ;; orig. goto-line
         ("M-g M-g" . consult-goto-line) ;; orig. goto-line
         ("M-g o" . consult-outline) ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings (search-map)
         ("M-s d" . consult-fd)                    ;; also in dired, which takes M-s f
         ("M-s f" . consult-fd)
         ("M-s F" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line-literal)
         ("M-s L" . consult-line-multi)
         ("M-s m" . consult-multi-occur)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("C-o" . consult-line-literal)
         ("M-e" . consult-isearch-history)
         ("M-s e" . consult-isearch-history) ;; orig. isearch-edit-string
         ("M-s l" . consult-line-literal) ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi) ;; needed by consult-line to detect isearch
         )
  :config
  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  (setq consult-narrow-key "<") ; use this to show different types of things in C-x b

  (consult-customize
   consult-theme                         :preview-key '(:debounce 0.4 any)
   )

  (defvar consult-source-git-project-files
    `(:name     "Git Project Files"
                :narrow   ?g
                :hidden   t                   ; only show when narrowed with "g"
                :category file
                :face     consult-file
                :history  file-name-history
                :action   ,#'find-file
                :enabled  ,(lambda ()
                             (when-let* ((project (project-current))
                                         (root (project-root project)))
                               (vc-git-root root)))
                :items
                ,(lambda ()
                   (when-let* ((project (project-current))
                               (default-directory (project-root project)))
                     (let ((files (split-string (shell-command-to-string "git ls-files") "\n" t)))
                       (mapcar (lambda (file)
                                 (expand-file-name file default-directory))
                               files))))))

  ;; consult 3.0+ made its buffer-source variables public (consult-source-*);
  ;; older versions used consult--source-*. Support both. Keep these as symbols
  ;; rather than their values, so a later redefinition of a source is picked up.
  (defun gco-consult-source (new old)
    "Return NEW if it is bound, else OLD."
    (if (boundp new) new old))
  (setq consult-buffer-sources
        (list (gco-consult-source 'consult-source-buffer 'consult--source-buffer)
              'consult-source-git-project-files ; current project's files (narrowed: g)
              (gco-consult-source 'consult-source-recent-file 'consult--source-recent-file)
              (gco-consult-source 'consult-source-project-root 'consult--source-project-root)
              (gco-consult-source 'consult-source-bookmark 'consult--source-bookmark)))
  )

(use-package consult-dir
  :bind (("C-x C-d" . consult-dir)
         :map minibuffer-local-completion-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

;; flycheck integration - nice if using flycheck. ~M-g f~
(if use-flycheck-mode
    (use-package consult-flycheck))

;;; Minibuffer completion: vertico + consult

(use-package vertico
  :ensure (:files (:defaults "extensions/*"))
  :after consult
  :demand t
  :config
  (vertico-mode)
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy) ; Correct file path when changed
  )

;;  "orderless"" completion style. See
;; `+orderless-dispatch' in the Consult wiki for an advanced Orderless style
;; dispatcher. Additionally enable `partial-completion' for file path
;; expansion. `partial-completion' is important for wildcard support.
;; Multiple files can be opened at once with `find-file' if you enter a
;; wildcard. You may also give the `initials' completion style a try.
(use-package orderless
  :after consult
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion))))
  )

;; show file metadata in buffer completion list (C-x b) etc.
(use-package marginalia
  :config
  (marginalia-mode))

;;; In-buffer completion (using complete-at-point-functions): corfu

(use-package corfu
  :ensure (:files (:defaults "extensions/*"))
  :demand t                      ; need this when using :bind or :hook
  :config
  (global-corfu-mode 1)

  ;; A session invoked explicitly (M-RET / C-M-i) is a statement of
  ;; intent, so acceptance is streamlined: first candidate preselected,
  ;; RET accepts the selection, SPC inserts the orderless field
  ;; separator to keep filtering, and a typo shows "No match" rather
  ;; than quitting (backspace recovers; C-g aborts).  The auto-popup
  ;; stays non-intrusive: nothing preselected, RET is a plain newline,
  ;; SPC dismisses, no match quits, and only TAB accepts.
  ;;
  ;; Both entry points funnel into the same session machinery, which
  ;; re-reads these vars throughout the session, so each session start
  ;; stamps them buffer-locally.
  (defvar-local my/corfu-manual nil
    "Non-nil while the current corfu session was invoked explicitly.")
  (defun my/corfu-begin-session (manual)
    (setq my/corfu-manual manual)
    (setq-local corfu-preselect (if manual 'first 'prompt)
                corfu-quit-no-match (not manual)))
  (defun my/corfu-begin-manual (&rest _) (my/corfu-begin-session t))
  (advice-add 'corfu--in-region-1 :before #'my/corfu-begin-manual)
  (with-eval-after-load 'corfu-auto
    (defun my/corfu-begin-auto (&rest _)
      ;; The idle timer may fire during a live session; don't let it
      ;; flip that session's settings.
      (unless completion-in-region-mode (my/corfu-begin-session nil)))
    (advice-add 'corfu-auto--complete-deferred :before #'my/corfu-begin-auto))

  ;; Keys whose meaning depends on the session kind: menu-item filters
  ;; (which :bind cannot express) decide at keypress time.  A nil
  ;; filter result leaves the key unbound here, falling through to the
  ;; mode's own binding.
  (keymap-set corfu-map "RET"
              `(menu-item "" corfu-insert
                          :filter ,(lambda (cmd)
                                     (and my/corfu-manual
                                          (>= corfu--index 0)
                                          cmd))))
  (keymap-set corfu-map "SPC"
              `(menu-item "" corfu-insert-separator
                          :filter ,(lambda (cmd)
                                     (if my/corfu-manual cmd #'corfu-quit))))

  ;; The auto-popup timer runs only where code is written; in text
  ;; modes typing is king and the popup mostly interrupts (manual
  ;; M-RET / C-M-i still completes anywhere).  corfu-mode consults
  ;; `corfu-auto' once, when it is enabled in a buffer, and mode hooks
  ;; run before global-corfu-mode's enabling hook, so a buffer-local
  ;; value set here is in place in time.
  (defun my/corfu-enable-auto () (setq-local corfu-auto t))
  (dolist (hook '(prog-mode-hook conf-mode-hook))
    (add-hook hook #'my/corfu-enable-auto))
  :custom
  (corfu-auto nil) ; default off; prog/conf modes turn it on (above)
  (corfu-auto-delay 0.75)
  (corfu-auto-prefix 3) ; need at least this many chars before auto-popup
  (corfu-preview-current nil) ; don't insert current candidate as preview text
  (corfu-quit-no-match t) ; auto sessions; manual sessions override per above
  (corfu-preselect 'prompt) ; auto sessions; manual sessions override per above
  ;; Might want to customize corfu-sort-function
  :bind
  (("M-RET" . completion-at-point)
   :map corfu-map
   ("TAB" . corfu-insert)     ; TAB accepts the selected completion
   ("<tab>" . corfu-insert)
   ("<return>" . nil)         ; let <return> translate to RET
   )
  )

;; corfu extension (in corfu/extensions/corfu-history.el); load after corfu
(use-package corfu-history
  :ensure nil
  :after corfu
  :config
  (corfu-history-mode)
  (savehist-mode 1)
  (add-to-list 'savehist-additional-variables 'corfu-history)
)

;(use-package tty-child-frames) ; new in Emacs 31 (Nov 2025), replaces corfu-terminal (where is it??)
;; Deprecated as of Emacs 31
;; (use-package corfu-terminal
;;   :after corfu
;;   :init
;;   (defvar corfu-terminal-mode)
;;   ;; TODO set this up, for use in non-GUI emacs
;;   )

;; Additional capf completion sources
(use-package cape
  :config
  ;; Note: order matters here. First one returning a result wins.
  ;; `add-hook' PREPENDS by default, so adding these in priority order
  ;; used to produce the reverse -- dabbrev first, swallowing nearly
  ;; every word before the more specific capfs could run.  The explicit
  ;; depths pin the intended order.  Use ~add-hook~ to add these, since
  ;; it sets the global (default) value of capf, instead of ~setq~
  ;; which would make it buffer-local (which would be bad): capf is
  ;; automatically buffer-local when set.
  ;; The buffer-local value, which takes precedence over these, calls these as long
  ;; as it ends with ~t~.
  (add-hook 'completion-at-point-functions #'cape-history 10)
  (add-hook 'completion-at-point-functions #'cape-file 20)
  (add-hook 'completion-at-point-functions #'cape-keyword 30)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 40)
  (message "Loading my capf extensions: %s" completion-at-point-functions)
  )

;; Nice icons for corfu popups
(use-package kind-icon
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

;;; Completion actions: Embark

;; embark is bound to C-. and allows actions on the current thing
;; at point, or the current completion candidate in the minibuffer.
;; This is nice because you can use C-x C-f (find-file) but then
;; decide to do something besides open it in a buffer using C-.

;; C-. pops up a nice window of commands you can do on the current
;; thing, so there's no learning curve.

(use-package embark
  :bind
  (("C-." . embark-act)
   ("C-;" . embark-dwim)
   ("C-h B" . embark-bindings)
   )
  :config
  (setq prefix-help-command #'embark-prefix-help-command)
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :after (embark consult)
  :demand t ; only necessary if you have the hook below
  ;; if you want to have consult previews as you move around an
  ;; auto-updating embark collect buffer
  :hook
  (embark-collect-mode . consult-preview-at-point-mode)
  )

;;; Emacs 31 completion niceties

;; These refine Emacs' built-in completion UI. `completion-eager-update'
;; refreshes the *Completions* display as you type; `completion-eager-display'
;; shows it automatically; `minibuffer-visible-completions' lets the arrow
;; keys move through the *Completions* buffer. They're harmless alongside
;; vertico/corfu and only take effect where the built-in UI is used. (The
;; icomplete-vertical options from the same Emacs 31 notes are intentionally
;; skipped, since I use vertico rather than icomplete.)
(when (boundp 'completion-eager-update)
  (setopt completion-eager-update t))
(when (boundp 'completion-eager-display)
  (setopt completion-eager-display 'auto))
(when (boundp 'minibuffer-visible-completions)
  (setopt minibuffer-visible-completions 'up-down))

(provide 'init-completion)
