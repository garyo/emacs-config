;;; claude-code-pins.el --- Work through the items you pinned in Claude Code  -*- lexical-binding: t -*-

;; Author: Gary Oberbrunner <garyo@oberbrunner.com>
;; Version: 0.1
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience

;;; Commentary:

;; Shows the lists kept by the "pins" mod for Claude Code: open items
;; Claude gave you, one list per project.  Tell Claude "pin your last
;; list", then check items off here as you go.  Claude sees what you
;; change with your next message, and what it changes appears here.
;;
;; Setup: add `claude-code-pins-environment' to
;; `claude-code-process-environment-functions', so that the mod shows its
;; lists here and not in the terminal, and bind `claude-code-pins-toggle'.
;; The mod reaches Emacs through emacsclient, so the server must run.
;;
;; Each list is a JSON file, FILE.  A writer first creates FILE.lock,
;; failing if it exists, then renames a finished copy over FILE.  The mod
;; follows the same rules.

;;; Code:

(require 'filenotify)
(require 'seq)

(defgroup claude-code-pins nil
  "Work through items pinned in Claude Code."
  :group 'tools)

(defface claude-code-pins-project '((t :inherit bold))
  "Face for project headings.")

(defface claude-code-pins-done '((t :inherit shadow :strike-through t))
  "Face for items that are done.")

(defcustom claude-code-pins-directory
  (expand-file-name "pins/" (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))
  "Directory where the pins mod keeps its lists."
  :type 'directory)

(defcustom claude-code-pins-display-action
  '((display-buffer-reuse-window display-buffer-pop-up-frame)
    (reusable-frames . visible)
    (pop-up-frame-parameters (width . 60) (height . 30) (no-focus-on-map . t)))
  "How to display the pins, as an action for `display-buffer'.
The default is a frame of their own, which leaves the width of Claude's
window alone, and which doesn't take the focus when Claude pins something."
  :type 'sexp)

(defconst claude-code-pins--buffer "*Claude Pins*")

(defconst claude-code-pins--lock-stale-seconds 3
  "Age at which a lock must have been left by a crash.")

(defvar claude-code-pins--watch nil
  "File notification descriptor for `claude-code-pins-directory'.")

(defvar claude-code-pins--refresh-timer nil)

;;;###autoload
(defun claude-code-pins-environment (_buffer-name _directory)
  "Return environment entries that make the pins mod show its lists here.
For `claude-code-process-environment-functions'."
  '("CLAUDE_CODE_PINS_VIEWER=emacs"))

;;; Files

(defun claude-code-pins--read (file)
  "Return the list in FILE as an alist."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'alist :false-object nil)))

(defun claude-code-pins--write (file list)
  "Replace FILE's contents with LIST in one step."
  (let ((temp (concat file ".tmp"))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file temp
      (json-insert list :false-object nil))
    (rename-file temp file t)))

(defun claude-code-pins--take-lock (lock)
  "Create the file LOCK, waiting while another writer has it."
  (while (condition-case nil
             (progn (write-region "" nil lock nil 'silent nil 'excl) nil)
           (file-already-exists t))
    (let ((modified (file-attribute-modification-time (file-attributes lock))))
      (if (and modified
               (time-less-p claude-code-pins--lock-stale-seconds
                            (time-since modified)))
          (delete-file lock)
        (sleep-for 0.02)))))

(defun claude-code-pins--change (file fn)
  "Replace the list in FILE with what FN returns for it."
  (let ((lock (concat file ".lock")))
    (claude-code-pins--take-lock lock)
    (unwind-protect
        (claude-code-pins--write file (funcall fn (claude-code-pins--read file)))
      (delete-file lock)))
  (claude-code-pins--render))

(defun claude-code-pins--change-items (file fn)
  "Replace the items of the list in FILE with what FN returns for them."
  (claude-code-pins--change
   file (lambda (list)
          (setf (alist-get 'items list) (vconcat (funcall fn (alist-get 'items list))))
          list)))

;;; Display

(defvar-keymap claude-code-pins-mode-map
  "RET" #'claude-code-pins-check
  "SPC" #'claude-code-pins-check
  "<mouse-2>" #'claude-code-pins-check
  "o" #'claude-code-pins-browse
  "a" #'claude-code-pins-add
  "c" #'claude-code-pins-clear-done
  "n" #'claude-code-pins-next
  "p" #'claude-code-pins-previous
  "q" #'claude-code-pins-hide)

(define-derived-mode claude-code-pins-mode special-mode "Claude Pins"
  "Major mode for working through items pinned in Claude Code.
\\{claude-code-pins-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (claude-code-pins--render)))
  (setq header-line-format
        (substitute-command-keys
         "\\<claude-code-pins-mode-map>\\[claude-code-pins-check] check  \
\\[claude-code-pins-browse] open link  \\[claude-code-pins-add] add  \
\\[claude-code-pins-clear-done] clear done  \\[claude-code-pins-hide] hide"))
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'claude-code-pins--unwatch nil t))

(defun claude-code-pins--format-time (milliseconds)
  "Return MILLISECONDS since the epoch as a clock time if today, else a date."
  (let ((time (/ milliseconds 1000.0)))
    (string-trim
     (format-time-string
      (if (equal (format-time-string "%F" time) (format-time-string "%F")) "%H:%M" "%b %e")
      time))))

(defun claude-code-pins--insert-item (item)
  "Insert a line for ITEM."
  (let-alist item
    (let ((start (point)))
      (insert (if .isDone "☑ " "☐ ")
              (propertize .text 'face (if .isDone 'claude-code-pins-done 'default)))
      (add-text-properties start (point)
                           `(mouse-face highlight follow-link t
                             help-echo "mouse-1: check or uncheck"))
      (when .url
        (insert " ")
        (insert-text-button "↗" 'action (lambda (_) (browse-url .url))
                            'follow-link t 'help-echo .url))
      (insert "\n")
      (add-text-properties start (point) `(claude-code-pins-item ,item wrap-prefix "  ")))))

(defun claude-code-pins--insert-list (file list)
  "Insert the heading and items of LIST, kept in FILE."
  (let-alist list
    (let ((start (point)))
      (insert (propertize (file-name-nondirectory (directory-file-name .root))
                          'face 'claude-code-pins-project
                          'help-echo (abbreviate-file-name .root))
              (propertize (format "  %d open · %s"
                                  (seq-count (lambda (item) (not (alist-get 'isDone item))) .items)
                                  (if .checkedAt
                                      (concat "checked " (claude-code-pins--format-time .checkedAt))
                                    "not checked yet"))
                          'face 'shadow)
              "\n")
      (seq-do #'claude-code-pins--insert-item .items)
      (insert "\n")
      (add-text-properties start (point) `(claude-code-pins-file ,file
                                           claude-code-pins-root ,.root)))))

(defun claude-code-pins--lists ()
  "Return (FILE . LIST) for each project with items, in order of project."
  (when (file-directory-p claude-code-pins-directory)
    (seq-remove (lambda (entry) (seq-empty-p (alist-get 'items (cdr entry))))
                (mapcar (lambda (file) (cons file (claude-code-pins--read file)))
                        (directory-files claude-code-pins-directory t "\\.json\\'")))))

(defun claude-code-pins--render ()
  "Redraw the pins buffer if it exists, keeping each window's place."
  (when-let* ((buffer (get-buffer claude-code-pins--buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (lists (claude-code-pins--lists))
            (line (line-number-at-pos))
            (places (mapcar (lambda (window)
                              (list window
                                    (line-number-at-pos (window-point window))
                                    (line-number-at-pos (window-start window))))
                            (get-buffer-window-list buffer nil t))))
        (erase-buffer)
        (if lists
            (pcase-dolist (`(,file . ,list) lists)
              (claude-code-pins--insert-list file list))
          (insert (propertize "Nothing pinned.  Ask Claude to pin its last list." 'face 'shadow)))
        (pcase-dolist (`(,window ,point-line ,start-line) places)
          (set-window-start window (claude-code-pins--line-start start-line) t)
          (set-window-point window (claude-code-pins--line-start point-line)))
        (goto-char (claude-code-pins--line-start line))))))

(defun claude-code-pins--line-start (line)
  "Return the position where LINE starts."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (point)))

;;; Following changes

(defun claude-code-pins--changed (_event)
  "Redraw soon, once for a burst of file events."
  (unless (timerp claude-code-pins--refresh-timer)
    (setq claude-code-pins--refresh-timer
          (run-at-time 0.1 nil (lambda ()
                                 (setq claude-code-pins--refresh-timer nil)
                                 (claude-code-pins--render))))))

(defun claude-code-pins--watch ()
  "Redraw whenever a list changes."
  (unless (file-notify-valid-p claude-code-pins--watch)
    (make-directory claude-code-pins-directory t)
    (setq claude-code-pins--watch
          (file-notify-add-watch claude-code-pins-directory '(change)
                                 #'claude-code-pins--changed))))

(defun claude-code-pins--unwatch ()
  "Stop following changes."
  (file-notify-rm-watch claude-code-pins--watch)
  (setq claude-code-pins--watch nil))

;;; Commands

(defun claude-code-pins--display (root)
  "Display the pins with point at the project containing ROOT.
Return the window."
  (let ((buffer (get-buffer-create claude-code-pins--buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'claude-code-pins-mode)
        (claude-code-pins-mode)))
    (claude-code-pins--watch)
    (claude-code-pins--render)
    (let ((window (display-buffer buffer claude-code-pins-display-action)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (when-let* ((match (text-property-search-forward
                            'claude-code-pins-root root
                            (lambda (root pinned) (and pinned (file-in-directory-p root pinned))))))
          (set-window-point window (prop-match-beginning match))))
      window)))

(defun claude-code-pins-show (root)
  "Show the pins at the project containing ROOT, leaving the focus alone."
  (unless (get-buffer-window claude-code-pins--buffer 'visible)
    (save-selected-window
      (claude-code-pins--display root)))
  t)

(defun claude-code-pins-hide (&optional window)
  "Hide the pins in WINDOW, by default the selected one.
Delete their frame if it was made for them."
  (interactive)
  (let ((frame-auto-hide-function #'delete-frame))
    (quit-window nil window)))

;;;###autoload
(defun claude-code-pins-toggle (&optional root)
  "Show the pins and select them, or hide them if they are visible.
Point goes to the project containing ROOT, by default the current
directory."
  (interactive)
  (if-let* ((window (get-buffer-window claude-code-pins--buffer 'visible)))
      (claude-code-pins-hide window)
    (let ((window (claude-code-pins--display (or root default-directory))))
      (select-frame-set-input-focus (window-frame window))
      (select-window window)))
  t)

(defun claude-code-pins--file ()
  "Return the file of the list at point."
  (or (get-text-property (point) 'claude-code-pins-file)
      (user-error "No project here")))

(defun claude-code-pins--item ()
  "Return the item at point."
  (or (get-text-property (point) 'claude-code-pins-item)
      (user-error "No item here")))

(defun claude-code-pins-check (&optional event)
  "Check off the item at point or at mouse EVENT, or uncheck it."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event) (mouse-set-point event))
  (let* ((item (claude-code-pins--item))
         (id (alist-get 'id item))
         (done (not (alist-get 'isDone item))))
    (claude-code-pins--change-items
     (claude-code-pins--file)
     (lambda (items)
       (seq-doseq (item items)
         (when (eql (alist-get 'id item) id)
           (setf (alist-get 'isDone item) done)))
       items))))

(defun claude-code-pins-browse ()
  "Open the link of the item at point."
  (interactive)
  (browse-url (or (alist-get 'url (claude-code-pins--item))
                  (user-error "This item has no link"))))

(defun claude-code-pins-add (text)
  "Add an item reading TEXT to the project at point."
  (interactive (progn (claude-code-pins--file)
                      (list (read-string "Pin: "))))
  (when (string-blank-p text) (user-error "Nothing to pin"))
  (claude-code-pins--change
   (claude-code-pins--file)
   (lambda (list)
     (let ((id (alist-get 'nextId list)))
       (setf (alist-get 'items list)
             (vconcat (alist-get 'items list) `[((id . ,id) (text . ,text) (isDone . nil))])
             (alist-get 'nextId list) (1+ id))
       list))))

(defun claude-code-pins-clear-done ()
  "Remove the finished items of the project at point."
  (interactive)
  (claude-code-pins--change-items
   (claude-code-pins--file)
   (lambda (items) (seq-remove (lambda (item) (alist-get 'isDone item)) items))))

(defun claude-code-pins--move (step)
  "Move by STEP lines at a time to the nearest line with an item."
  (let ((start (point)))
    (forward-line 0)
    (while (and (zerop (forward-line step))
                (not (eobp))
                (not (get-text-property (point) 'claude-code-pins-item))))
    (unless (get-text-property (point) 'claude-code-pins-item)
      (goto-char start))))

(defun claude-code-pins-next ()
  "Move to the next item."
  (interactive)
  (claude-code-pins--move 1))

(defun claude-code-pins-previous ()
  "Move to the previous item."
  (interactive)
  (claude-code-pins--move -1))

(provide 'claude-code-pins)
;;; claude-code-pins.el ends here
