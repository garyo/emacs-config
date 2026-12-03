;;; init-fonts-and-frames.el ---  -*- lexical-binding: t -*-
;;; Commentary:

;; Fonts, faces, text scaling, and frame setup

;;; Code:


;; frame title, with WSL indicator
(let ((base-frame-title-format '("[%b] - " system-name " - Emacs " emacs-version)))
  (cond (wsl1-p
         (setq frame-title-format (append base-frame-title-format '(" (WSL1)"))))
        (wsl2-p
         (setq frame-title-format (append base-frame-title-format '(" (WSL2)"))))
        (t
         (setq frame-title-format base-frame-title-format)))
  )

;;; FONTS

;; Notes:
;; use M-x describe-font RET to describe current font
;; C-u C-x = describes font under point (and lots of other goodies).
;; To list all fonts, in *scratch* buffer do (print (font-family-list))
;; To test a font, use Options menu -> Set Default Font...
(defvar preferred-fonts
      '(
        ("Hack" . 10.5) ; my new fave as of 2019 (very similar to DV Sans Mono)
	("DejaVu Sans Mono" . 10)       ; better ~ than Droid Sans Dotted Mono
	;; Droid Sans Mono: quite nice.
	;; 15 pixels total height at 10 point.  Clear & crisp.
	;; (e.g. http://www.fontex.org/download/Droid-sans-mono.ttf)
	("Droid Sans Mono Dotted" . 10)
	("Droid Sans Mono" . 10)
	;; Consolas: download installer from Microsoft.
	;; Quite beautiful and renders nicely, but a little light.
	;; Pretty similar to Droid Sans Mono.
	;; The slanted verticals on the capital M annoy me a little.
	;; (16 pixels height)
	("Consolas" . 10.5)
	;; Inconsolata: lots of people like this.
	;; http://www.levien.com/type/myfonts/inconsolata.html:
	;; about same size as Consolas-10.5, but thicker and less leading
	;; (17 pixels height) and not as smooth lines.  Feels chunky.
	("Inconsolata" . 12)
	;; default
	("Courier New" . 10.5)
        ("Courier" . 10)))

;; Mac: use larger fonts
(when-mac
 (setq preferred-fonts '(("Hack" . 13)
                         ("DejaVu Sans Mono" . 13)
                         ("Droid Sans Mono Dotted" . 13)
			 ("Courier New" . 13))))

(defun font-exists-p (font-name &optional frame)
  "Does this font exist? Returns font or nil."
  (find-font (font-spec :family font-name) frame))

(defun use-font (name size &optional frame)
  "Use font NAME at height SIZE (in points, float or int).
   FRAME of nil means all existing + new.
   Returns t if font exists and was set, else nil.
   `fixed-pitch' gets the same family, so monospaced text under
   `mixed-pitch-mode' (code, tables) matches the default face instead
   of falling back to the stock Monospace, which is Courier on Mac."
  (when (font-exists-p name frame)
    (set-face-attribute 'default frame :family name :height (round (* size 10)))
    (set-face-attribute 'fixed-pitch frame :family name)
    (face-all-attributes 'default)))

(defun my-dpi (&optional frame)
  "Get the DPI of FRAME (or current if nil)."
  (cl-flet ((pyth (lambda (w h)
                    (sqrt (+ (* w w)
                             (* h h)))))
            (mm2in (lambda (mm)
                     (/ mm 25.4))))
    (let* ((atts (frame-monitor-attributes frame))
           (pix-w (cl-fourth (assoc 'geometry atts)))
           (pix-h (cl-fifth (assoc 'geometry atts)))
           (pix-d (pyth pix-w pix-h))
           (mm-w (cl-second (assoc 'mm-size atts)))
           (mm-h (cl-third (assoc 'mm-size atts)))
           (mm-d (pyth mm-w mm-h)))
      (/ pix-d (mm2in mm-d)))))

;; Note: display-graphic-p returns false when emacs is started in daemon mode,
;; so we do much of the frame setup in the new-frame-setup hook, which is called
;; after the new frame is created but before it's selected. That means we have to
;; use 'frame' everywhere here, not assume selected-frame is valid.
;; Note: for testing, use (selected-frame) to get the current frame.
(defun new-frame-setup (frame)
  "Set default font and frame attributes for FRAME."
  (when (display-graphic-p frame)
    (tool-bar-mode 0)
    ;; (message "Setting up new graphic frame %s, current geom %s" frame (frame-geometry frame))
    (let ((font-info (cl-find-if (lambda (x) (font-exists-p (car x) frame))
                                 preferred-fonts)))
      (when font-info
	(message "Using font %s, at %.2f dpi" font-info (my-dpi))
	(use-font (car font-info) (cdr font-info) frame)
        ;; Keep a size `display-buffer' asked for, which it passes in
        ;; `pop-up-frame-alist' while the frame is made.
        (let ((width (alist-get 'width pop-up-frame-alist))
              (height (alist-get 'height pop-up-frame-alist)))
          (set-frame-width frame (if (natnump width) width 100))
          (set-frame-height frame (if (natnump height) height 48)))
	))))

;; run on existing frames (non-daemon startup)
(mapc 'new-frame-setup (frame-list))
;;; run when new frames created (daemon or server)
(add-hook 'after-make-frame-functions 'new-frame-setup)

;; I like italic comment face as long as the actual font supports it
;; (which Hack does)
(set-face-italic font-lock-comment-face t)

(pixel-scroll-precision-mode t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Variable/Mixed Pitch fonts
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package mixed-pitch
  :diminish mixed-pitch-mode
  :config
  (setq-default mixed-pitch-set-height t)
  )

;; First installed wins; heights are relative to the default face.
;; Verdana's tall x-height makes it look larger than its point size, so
;; it gets less scaling to match Helvetica Neue on the Mac.
(defvar preferred-variable-pitch-fonts
  '(("Helvetica Neue" . 1.15)
    ("Geneva" . 1.15)
    ("Lucida Grande" . 1.15)
    ("Verdana" . 1.1)
    ("Times New Roman" . 1.3)))

(when-let* ((font-info (cl-find-if (lambda (x) (font-exists-p (car x)))
                                   preferred-variable-pitch-fonts)))
  (set-face-attribute 'variable-pitch nil :font (car font-info)
                      :weight 'regular :height (cdr font-info)))

;;; to display Unicode math chars, like math A to z (𝐴 .. 𝑧, #x1D434 .. #x1D467)
;;; and pi: #1D70B = 𝜋
;;; Cambria and Segoe UI Symbol should both work on Windows, but Emacs
;;; may pick up some other inappropriate font.
(when-windows
 (set-fontset-font t 'mathematical "Segoe UI Symbol")
 ;; Emoji-ish chars such as #x1F5D3 are script `symbol' to Emacs, and nothing in
 ;; the default symbol fontset covers them. Appended, so Segoe UI Emoji is only
 ;; consulted for chars the existing symbol fonts don't already cover.
 (set-fontset-font t 'symbol (font-spec :family "Segoe UI Emoji") nil 'append))

;; Useful things for chars, fonts and fontsets:
;;  M-x describe-fontset
;;  C-u C-x = ; char details at point
;;  C-x 8 RET ; insert char by name or unicode (hex)
;;  var script-representative-chars: list of all (most?) Unicode script ranges with "representative" chars
;;  See https://lists.gnu.org/archive/html/help-gnu-emacs/2021-09/txtRLYx8BDBtJ.txt for useful math fontset test code
;;  Emacs 32 on Windows renders color emoji, via Segoe UI Emoji (see the fontset above).
;;  To set or adjust text scale: C-x C-= to enlarge, C-x C-- to shrink, C-x C-0 to reset.
;;    To modify interactively, S-0 followed by +, -, 0, etc.

(provide 'init-fonts-and-frames)
