;;; emjupy-latex.el --- LaTeX in markdown cells, as images  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Mathieu Renzo

;; Author: Mathieu Renzo <mrenzo@arizona.edu>
;; Assisted-by: Claude:claude-opus-5.5 and other free-tier LLMs
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; LaTeX in markdown cells, shown as images over the source, which stays
;; in the buffer and is what is saved.  org renders the images and is
;; loaded only when a preview is asked for.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emjupy-core)

;; Org loads only when a LaTeX preview is requested: these
;; declarations are for the compiler.
(declare-function org-create-formula-image "org")
(defvar org-format-latex-options)
(defvar org-format-latex-header)
(defvar org-latex-default-packages-alist)
(defvar org-latex-packages-alist)
(defvar org-preview-latex-process-alist)

;;;; Options

(defcustom emjupy-render-latex nil
  "Non-nil means show math in markdown cells as rendered images.

This needs LaTeX (`latex' and `dvipng'), or `math-preview' on PATH.
Org, which comes with Emacs, does the rendering."
  :type 'boolean
  :group 'emjupy-appearance
  :safe #'booleanp)

(defcustom emjupy-latex-backend 'auto
  "How a LaTeX fragment is turned into an image.

`auto' prefers org's built-in preview, since it needs no Emacs package
beyond what ships with Emacs, and falls back to `math-preview'."
  :type '(choice (const :tag "Whatever is available" auto)
                 (const :tag "org's built-in preview" org)
                 (const :tag "math-preview" math-preview))
  :group 'emjupy-advanced)

(defcustom emjupy-latex-foreground 'auto
  "Colour for rendered math.

`auto', the default, uses the foreground of the `default' face, so
formulae suit a light or a dark theme.  A colour string is used as
given."
  :type '(choice (const :tag "Follow the theme" auto)
                 (color :tag "Explicit colour"))
  :group 'emjupy-appearance
  :safe #'emjupy--colour-option-safe-p)

(defcustom emjupy-latex-scale 1.0
  "Scale factor for rendered math images."
  :type 'float
  :group 'emjupy-appearance
  :safe #'numberp)

;;;; LaTeX

(defconst emjupy--latex-environments
  "\\(?:equation\\|align\\|gather\\|multline\\|flalign\\|alignat\\|eqnarray\\)\\*?"
  "Regexp of the environments that are display math of their own.")

(defconst emjupy--latex-delimiters
  `(("\\\\\\[" . "\\\\\\]")
    ("\\$\\$"  . "\\$\\$")
    ("\\\\("   . "\\\\)")
    ("\\$"     . "\\$")
    (,(concat "\\\\begin{" emjupy--latex-environments "}")
     . ,(concat "\\\\end{" emjupy--latex-environments "}")))
  "Opening/closing math delimiter regexps, longest first.
`$$' has to be tried before `$', or a display block reads as two empty
inline ones.  A display environment needs none: Jupyter shows a bare
\\begin{align} as math.")

(emjupy--defcache emjupy--latex-failed 'equal
  "Images LaTeX could not make, so a redraw does not try them again.")

(defconst emjupy--latex-process
  '(dvipng :programs ("latex" "dvipng")
           :description "dvi > png"
           :message "you need latex and dvipng"
           :image-input-type "dvi"
           :image-output-type "png"
           :image-size-adjust (1.0 . 1.0)
           :latex-compiler
           ("latex -no-shell-escape -interaction nonstopmode -halt-on-error -output-directory %o %f")
           :image-converter ("dvipng -D %D -T tight -o %O %f")
           :transparent-image-converter
           ("dvipng -D %D -T tight -bg Transparent -o %O %f"))
  "How a notebook's LaTeX is made an image: emjupy's, whatever Org's says.
LaTeX runs with no shell escape: a notebook's markdown, someone else's
perhaps, could otherwise run a program merely by being shown.")

(defun emjupy--latex-fragments (start end)
  "Return math fragments between START and END as (BEG END BODY) triples.
BEG and END span the delimiters too, so an overlay across them replaces
the whole fragment with its image."
  (let ((found nil))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let ((hit nil)
              (here (point)))
          (cl-loop for (open . close) in emjupy--latex-delimiters
                   until hit
                   do (when (looking-at open)
                        (let ((body-start (match-end 0)))
                          (save-excursion
                            (goto-char body-start)
                            (when (re-search-forward close end t)
                              (setq hit (list here (point)
                                              (buffer-substring-no-properties
                                               body-start
                                               (match-beginning 0)))))))))
          (if hit
              (progn (push hit found) (goto-char (nth 1 hit)))
            (forward-char 1)))))
    (nreverse found)))

(defun emjupy--latex-available-p ()
  "Return the backend that can render math here, or nil."
  (pcase emjupy-latex-backend
    ('math-preview (and emjupy-probe-environment
                        (executable-find "math-preview") 'math-preview))
    ('org (and emjupy-probe-environment (executable-find "latex") 'org))
    (_ (cond ((not emjupy-probe-environment) nil)
             ((executable-find "latex") 'org)
             ((executable-find "math-preview") 'math-preview)
             (t nil)))))

(defun emjupy--latex-math (fragment)
  "Return FRAGMENT as LaTeX in math mode.
A fragment with its delimiters -- $...$, $$...$$, \\(...\\), \\[...\\]
-- is used as written; a bare body is taken as inline math.  A display
environment, such as align, is used without the $$ or \\[...\\] around
it: LaTeX refuses one inside display math, though MathJax takes it."
  (cond
   ((string-match (concat "\\`[ \t\n]*\\(?:\\$\\$\\|\\\\\\[\\)?[ \t\n]*"
                          "\\(\\\\begin{" emjupy--latex-environments "}"
                          "\\(?:.\\|\n\\)*\\\\end{" emjupy--latex-environments "}\\)"
                          "[ \t\n]*\\(?:\\$\\$\\|\\\\\\]\\)?[ \t\n]*\\'")
                  fragment)
    (match-string 1 fragment))
   ((string-match-p "\\`[ \t\n]*\\(?:\\$\\|\\\\[[(]\\)" fragment)
    fragment)
   (t (concat "$" fragment "$"))))

(defun emjupy--latex-error ()
  "Return the first error LaTeX reported to Org's preview, or nil."
  (when-let* ((log (get-buffer "*Org Preview LaTeX Output*")))
    (with-current-buffer log
      (goto-char (point-min))
      (when (re-search-forward "^! \\(.*\\)" nil t)
        (let ((what (match-string-no-properties 1)))
          (if (re-search-forward "^l\\.[0-9]+ \\(.*\\)" nil t)
              (format "%s at %s" what (match-string-no-properties 1))
            what))))))

(defun emjupy--latex-colour (colour)
  "Return COLOUR if Emacs can resolve it, else black.
Org fails on a colour name it cannot resolve: the default face's
foreground is \"unspecified-fg\" on a terminal and in batch, and an
option's value may be misspelt."
  (if (and (stringp colour) (color-name-to-rgb colour))
      colour
    "Black"))

(defun emjupy--latex-image (body)
  "Render BODY, a LaTeX math fragment, to an image spec, or nil.
BODY may bring its delimiters or not; see `emjupy--latex-math'."
  (when (and (eq (emjupy--latex-available-p) 'org)
             (require 'org nil 'noerror))
    (let* ((dir (expand-file-name (format "emjupy-latex-%s/" (user-login-name))
                                  temporary-file-directory))
           (_private (emjupy--private-directory dir "LaTeX images"))
           (fg (emjupy--latex-colour
                (if (stringp emjupy-latex-foreground)
                    emjupy-latex-foreground
                  (face-attribute 'default :foreground nil t))))
           ;; The colour is part of the cache key.  Without it a formula
           ;; rendered under one theme would be served back unchanged after
           ;; switching to another -- black glyphs on a dark background.
           (file (expand-file-name
                  (concat (md5 (format "%s-%s-%s" (emjupy--latex-math body)
                                       emjupy-latex-scale fg))
                          ".png")
                  dir))
           ;; Not Org's full preamble, which pulls in packages a
           ;; minimal TeX install does not have -- ulem, for one -- and then
           ;; every formula fails for want of something no formula needs.
           (org-latex-default-packages-alist '(("" "amsmath" t) (""
                                                                 "amssymb" t)))
           (org-latex-packages-alist nil)
           (org-format-latex-header
            (concat "\\documentclass{article}\n"
                    "\\usepackage[usenames]{color}\n"
                    "[PACKAGES]\n[DEFAULT-PACKAGES]\n"
                    ;; What MathJax, which Jupyter uses, knows and LaTeX
                    ;; does not: bm where it is installed, and three macros.
                    "\\IfFileExists{bm.sty}{\\usepackage{bm}}{}\n"
                    "\\providecommand{\\lt}{<}\\providecommand{\\gt}{>}\n"
                    "\\providecommand{\\href}[2]{#2}\n"
                    "\\pagestyle{empty}"))
           (opts (copy-sequence org-format-latex-options)))
      (setq opts (plist-put opts :scale emjupy-latex-scale))
      (setq opts (plist-put opts :foreground fg))
      ;; Transparent background: org would otherwise draw the theme's
      ;; background into the image, wrong under any other theme.  The
      ;; foreground carries the contrast.
      (setq opts (plist-put opts :background "Transparent"))
      (condition-case err
          (progn
            ;; Cached by content hash: dragging a slider over a notebook full
            ;; of formulae should not re-run LaTeX for each redraw.
            (unless (or (file-exists-p file)
                        (gethash file emjupy--latex-failed))
              ;; Pass the buffer: without it org uses its :html- options, black
              ;; on transparent, and ignores `emjupy-latex-scale'.
              (let ((org-preview-latex-process-alist
                     (list emjupy--latex-process)))
                (org-create-formula-image (emjupy--latex-math body) file opts
                                          (current-buffer) 'dvipng)))
            (when (and (file-exists-p file) (emjupy--image-displayable-p 'png))
              (create-image file 'png nil :ascent 'center)))
        ;; Catch any error: org reports a failed LaTeX run as a plain `error',
        ;; naming a missing .dvi rather than what LaTeX said.  Said once.
        (error
         (puthash file t emjupy--latex-failed)
         (message "[emjupy] LaTeX could not render %s: %s"
                  (truncate-string-to-width
                   (replace-regexp-in-string "[ \t\n]+" " " (string-trim body))
                   60 nil nil "...")
                  (or (emjupy--latex-error) (error-message-string err)))
         nil)))))

(defun emjupy--preview-latex-in (start end)
  "Lay rendered images over the math between START and END."
  (when (and emjupy-render-latex (emjupy--latex-available-p))
    (dolist (frag (emjupy--latex-fragments start end))
      (pcase-let ((`(,beg ,fin ,body) frag))
        (unless (string-empty-p (string-trim (or body "")))
          (when-let* ((image (emjupy--latex-image
                              ;; with its delimiters, which say whether the
                              ;; math is inline or display, and put LaTeX
                              ;; in math mode
                              (buffer-substring-no-properties beg fin))))
            (let ((ov (make-overlay beg fin)))
              (overlay-put ov 'display image)
              (overlay-put ov 'emjupy-latex t)
              (overlay-put ov 'evaporate t)
              ;; The source is still there underneath; show it on hover.
              (overlay-put ov 'help-echo body))))))))

(defun emjupy--latex-overlay-near (pos)
  "Return the rendered-LaTeX overlay covering or ending at POS, or nil."
  (or (seq-find (lambda (ov) (overlay-get ov 'emjupy-latex))
                (overlays-at pos))
      (and (> pos (point-min))
           (seq-find (lambda (ov) (overlay-get ov 'emjupy-latex))
                     (overlays-in (1- pos) pos)))))

(defun emjupy-latex-unrender-or-delete (&optional n)
  "Reveal the LaTeX source behind a rendered image, else delete backwards.

A rendered fragment is an image laid over its source, which stays in
the buffer and can be edited, but cannot be seen while the image covers
it.  So \\[backward-delete-char] against one takes the image away and
leaves point after the last character of the formula, ready to edit.
Pressed again, it deletes as usual.

N is passed on when this is an ordinary deletion."
  (interactive "p")
  (let ((ov (emjupy--latex-overlay-near (point))))
    (if (not ov)
        ;; `delete-char' with a negative count, not `delete-backward-char':
        ;; the latter is documented as interactive-only.
        (delete-char (- (or n 1)))
      (let ((end (overlay-end ov)))
        (delete-overlay ov)
        (goto-char end)
        (message "%s" (substitute-command-keys
                       "[emjupy] LaTeX source revealed; \\[emjupy-toggle-latex-preview] re-renders"))))))

(provide 'emjupy-latex)

;;; emjupy-latex.el ends here
