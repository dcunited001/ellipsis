;;; .doom.d/modules/dc-wrapping.el -*- lexical-binding: t; -*-

;; note: LLM-generated code

;; TLDR: something hooks auto-fill-mode kinda globally. toggle this first,
;; then work to other factors.
;; 
;; i have (add-hook 'text-mode-hook #'auto-fill-mode) in config, but it
;; doesn't show in text-mode-hook... this is what i want almost 100% of the
;; time, except for markdown-mode generally (for my markdown, i want hard-wraps)

(defun dc/diagnose-wrapping (intended-wrap)
  "Diagnose hard vs. soft wrapping factors in the current buffer.
INTENDED-WRAP should be a symbol: `hard', `soft', or `none'."
  (interactive
   (list (intern (completing-read "Intended wrapping style: "
                                  '("hard" "soft" "none")
                                  nil t))))
  (unless (memq intended-wrap '(hard soft none))
    (user-error "INTENDED-WRAP must be `hard', `soft', or `none'"))

  (let ((buf-name (buffer-name))
        (maj-mode major-mode)
        (hard-causes '())
        (soft-causes '())
        (misc-notes '()))

    ;; --- 1. Analyze Hard-Wrapping Factors (Modifies buffer text) ---
    (when (bound-and-true-p auto-fill-function)
      (push (format "`auto-fill-mode' is ENABLED (function: `%s', `fill-column': %d)"
                    auto-fill-function fill-column)
            hard-causes))

    (when (bound-and-true-p aggressive-fill-paragraph-mode)
      (push "`aggressive-fill-paragraph-mode' is ENABLED (auto-refills paragraphs on edit)"
            hard-causes))

    (when (bound-and-true-p refill-mode)
      (push "`refill-mode' is ENABLED (automatically refills paragraphs)"
            hard-causes))

    (when (memq 'auto-fill-function post-self-insert-hook)
      (push "`auto-fill-function' is directly present in `post-self-insert-hook'"
            hard-causes))

    ;; Check if electric-indent or mode-specific hooks might trigger hard fills
    (when (and (derived-mode-p 'org-mode) (bound-and-true-p org-auto-align-tags))
      (push "`org-auto-align-tags' is non-nil (can alter line lengths/wrapping in Org)"
            misc-notes))

    ;; --- 2. Analyze Soft-Wrapping Factors (Visual display only) ---
    (if truncate-lines
        (push "`truncate-lines' is non-nil (forces horizontal scrolling; DISABLES default soft-wrap)"
              misc-notes)
      (push "`truncate-lines' is nil (Emacs default: wraps long lines at window edge with continuation glyphs)"
            soft-causes))

    (when (and (not truncate-lines) truncate-partial-width-windows)
      (push (format "`truncate-partial-width-windows' is %s (may truncate in split windows instead of soft-wrapping)"
                    truncate-partial-width-windows)
            misc-notes))

    (when (bound-and-true-p visual-line-mode)
      (push "`visual-line-mode' is ENABLED (wraps at word boundaries; rebinds movement/editing to visual lines)"
            soft-causes))

    (when word-wrap
      (push "`word-wrap' is non-nil (wraps lines at word boundaries rather than mid-word)"
            soft-causes))

    (when (bound-and-true-p adaptive-wrap-prefix-mode)
      (push "`adaptive-wrap-prefix-mode' is ENABLED (indents soft-wrapped continuation lines)"
            soft-causes))

    (when (bound-and-true-p visual-fill-column-mode)
      (push (format "`visual-fill-column-mode' is ENABLED (soft-wraps visually at column %s instead of window edge)"
                    (or (bound-and-true-p visual-fill-column-width) fill-column))
            soft-causes))

    (when (bound-and-true-p olivetti-mode)
      (push (format "`olivetti-mode' is ENABLED (centers text and soft-wraps at `olivetti-body-width': %s)"
                    (bound-and-true-p olivetti-body-width))
            soft-causes))

    (when (bound-and-true-p org-indent-mode)
      (push "`org-indent-mode' is ENABLED (dynamically indents visual lines in Org buffers)"
            soft-causes))

    ;; --- 3. Reverse lists to preserve logical check order ---
    (setq hard-causes (nreverse hard-causes)
          soft-causes (nreverse soft-causes)
          misc-notes  (nreverse misc-notes))

    ;; --- 4. Format and Display Report ---
    (with-output-to-temp-buffer "*Wrap Diagnosis*"
      (princ (format "=== Wrapping Diagnosis for `%s' (Major Mode: `%s') ===\n"
                     buf-name maj-mode))
      (princ (format "Intended Wrapping: %s\n\n" (upcase (symbol-name intended-wrap))))

      ;; Verdict / Conflict Analysis
      (princ "--- DIAGNOSIS & CONFLICTS ---\n")
      (pcase intended-wrap
        ('hard
         (if hard-causes
             (princ "[OK] Hard-wrapping is active.\n")
           (princ "[MISSING] Intended HARD-wrapping, but no active hard-wrapping modes found (e.g., enable `auto-fill-mode').\n"))
         (when (or (bound-and-true-p visual-line-mode) (bound-and-true-p visual-fill-column-mode))
           (princ "[CONFLICT] Soft-wrapping modes (`visual-line-mode' / `visual-fill-column-mode') are active alongside hard-wrapping, which can mask missing hard breaks.\n")))

        ('soft
         (when hard-causes
           (princ "[CONFLICT] Intended SOFT-wrapping, but HARD-wrapping factors are active and inserting physical newlines!\n"))
         (if (and (not truncate-lines) (or word-wrap (bound-and-true-p visual-line-mode)))
             (princ "[OK] Word-aware soft-wrapping is active.\n")
           (princ "[SUBOPTIMAL] Soft-wrapping is either truncated or breaking mid-word (consider enabling `visual-line-mode').\n")))

        ('none
         (when hard-causes
           (princ "[CONFLICT] Intended NO wrapping, but HARD-wrapping is active!\n"))
         (if truncate-lines
             (princ "[OK] Lines are truncated (`truncate-lines' is t) and no hard-wrapping is active.\n")
           (princ "[CONFLICT] Intended NO wrapping, but `truncate-lines' is nil (Emacs will soft-wrap at window edge).\n"))))

      ;; Detailed Breakdown
      (princ "\n--- HARD-WRAPPING FACTORS (Inserts Newlines) ---\n")
      (if hard-causes
          (dolist (item hard-causes) (princ (format "  * %s\n" item)))
        (princ "  (None detected)\n"))

      (princ "\n--- SOFT-WRAPPING FACTORS (Visual Only) ---\n")
      (if soft-causes
          (dolist (item soft-causes) (princ (format "  * %s\n" item)))
        (princ "  (None detected)\n"))

      (when misc-notes
        (princ "\n--- OVERRIDES & EDGE CASES ---\n")
        (dolist (item misc-notes) (princ (format "  * %s\n" item))))

      (princ (format "\n--- RAW STATE SUMMARY ---\n  fill-column: %d | truncate-lines: %s | word-wrap: %s | auto-fill-function: %s\n"
                     fill-column truncate-lines word-wrap auto-fill-function)))))

(provide 'dc-wrapping)
