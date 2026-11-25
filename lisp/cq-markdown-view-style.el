;;; cq-markdown-view-style.el --- Reading typography -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'face-remap)
(require 'hl-line)
(require 'olivetti)
(require 'markdown-mode)

(defgroup cq-markdown-view-style nil
  "Bear-inspired typography restricted to Markdown View buffers."
  :group 'markdown)

(defcustom cq-markdown-view-style-heading-heights '(1.8 1.5 1.25 1.1 1.0 1.0)
  "Relative heights for headings H1 through H6."
  :type '(list number number number number number number))

(defcustom cq-markdown-view-style-heading-family 'variable-pitch
  "Use the `variable-pitch' face, a named font family, or nil for the current font."
  :type '(choice (const :tag "Variable pitch" variable-pitch)
                 (const :tag "Current font" nil)
                 string))

(defcustom cq-markdown-view-style-heading-weight 'bold
  "Weight used for all six heading levels."
  :type '(choice (const normal) (const medium) (const semi-bold) (const bold)))

(defcustom cq-markdown-view-style-line-spacing 0.15
  "Extra body line spacing as a fraction of the default font height."
  :type 'number)

(defcustom cq-markdown-view-style-heading-space-before 0.6
  "Extra visual space before a heading, in line heights.
No space is added above a heading at the beginning of the buffer."
  :type 'number)

(defcustom cq-markdown-view-style-heading-space-after 0.25
  "Extra visual space after a heading, in line heights."
  :type 'number)

(defcustom cq-markdown-view-style-paragraph-space 0.65
  "Height of existing blank separator lines, in line heights.
This does not insert blank lines or affect blank lines in code blocks."
  :type 'number)

(defcustom cq-markdown-view-style-list-bullets '("●" "○" "▸")
  "Bullet symbols by nesting level, repeated for deeper lists.
The list must contain at least one string.  Only the display changes."
  :type '(cons string (repeat string)))

(defcustom cq-markdown-view-style-list-indent-width 2
  "Spaces per list nesting level in Markdown View.
Use 2 for two-space nested lists, or 4 for four-space nested lists.
This buffer-local setting also informs Markdown's list navigation."
  :type '(integer :tag "Spaces per level (positive)"))

(defvar-local cq-markdown-view-style--cookies nil)
(defvar-local cq-markdown-view-style--overlays nil)
(defvar-local cq-markdown-view-style--saved-spacing nil)
(defvar-local cq-markdown-view-style--saved-list-settings nil)
(defvar-local cq-markdown-view-style--saved-reading-modes nil)
(defvar cq-markdown-view-style-mode)

(defun cq-markdown-view-style--clear ()
  "Remove this module's overlays and face remappings."
  (mapc #'delete-overlay cq-markdown-view-style--overlays)
  (setq cq-markdown-view-style--overlays nil)
  (mapc #'face-remap-remove-relative cq-markdown-view-style--cookies)
  (setq cq-markdown-view-style--cookies nil))

(defun cq-markdown-view-style--gap (height)
  "Return a display-only newline of HEIGHT line heights."
  (when (> height 0)
    (propertize "\n" 'face `(:height ,(float height))
                'line-spacing 0)))

(defun cq-markdown-view-style-refresh ()
  "Reapply current typography options in this Markdown View buffer.
Run this after changing options with Customize or `setq'."
  (interactive)
  (when cq-markdown-view-style-mode
    (unless (and (consp cq-markdown-view-style-list-bullets)
                 (cl-every #'stringp cq-markdown-view-style-list-bullets)
                 (integerp cq-markdown-view-style-list-indent-width)
                 (> cq-markdown-view-style-list-indent-width 0))
      (user-error "Set at least one bullet string and a positive list indent width"))
    (cq-markdown-view-style--clear)
    (setq-local line-spacing cq-markdown-view-style-line-spacing)
    (setq-local markdown-list-item-bullets cq-markdown-view-style-list-bullets)
    (setq-local markdown-list-indent-width cq-markdown-view-style-list-indent-width)
    (cl-loop for height in cq-markdown-view-style-heading-heights
             for level from 1 to 6
             do (push
                 (apply #'face-remap-add-relative
                        (intern (format "markdown-header-face-%d" level))
                        :height (float height)
                        :weight cq-markdown-view-style-heading-weight
                        (pcase cq-markdown-view-style-heading-family
                          ('variable-pitch '(:inherit variable-pitch))
                          ((pred stringp) (list :family cq-markdown-view-style-heading-family))))
                 cq-markdown-view-style--cookies))
    (save-restriction
      (widen)
      (font-lock-flush)
      (font-lock-ensure)
      (save-excursion
        (goto-char (point-min))
        (while (< (point) (point-max))
          (let ((start (point)))
            (cond
             ;; Use Markdown's parser, including Setext headings and code exclusions.
             ((markdown-heading-at-point start)
              (let* ((end (match-end 0))
                     (ov (make-overlay start end nil t nil)))
                (unless (= start (point-min))
                  (overlay-put ov 'before-string
                               (cq-markdown-view-style--gap
                                cq-markdown-view-style-heading-space-before)))
                (overlay-put ov 'after-string
                             (cq-markdown-view-style--gap
                              cq-markdown-view-style-heading-space-after))
                (push ov cq-markdown-view-style--overlays)
                (goto-char end)))
             ((and (looking-at-p "[ \t]*$")
                   (not (markdown-code-block-at-point-p start)))
              (let ((ov (make-overlay start (min (point-max) (1+ (line-end-position))))))
                (overlay-put ov 'face
                             `(:height ,(max 0.01 (float cq-markdown-view-style-paragraph-space))))
                (overlay-put ov 'line-spacing 0)
                (push ov cq-markdown-view-style--overlays))))
            (forward-line 1)))))))

;;;###autoload
(define-minor-mode cq-markdown-view-style-mode
  "Apply buffer-local reading typography only in `markdown-view-mode'.
Leaving that major mode removes the styling.  Text is never rewritten."
  :lighter nil
  (if cq-markdown-view-style-mode
      (if (not (derived-mode-p 'markdown-view-mode))
          (progn
            (setq cq-markdown-view-style-mode nil)
            (user-error "This style requires markdown-view-mode"))
        (unless cq-markdown-view-style--saved-spacing
          (setq cq-markdown-view-style--saved-spacing
                (list (local-variable-p 'line-spacing) line-spacing)))
        (unless cq-markdown-view-style--saved-list-settings
          (setq cq-markdown-view-style--saved-list-settings
                (mapcar (lambda (var)
                          (list var (local-variable-p var) (symbol-value var)))
                        '(markdown-list-item-bullets markdown-list-indent-width))))
        (unless cq-markdown-view-style--saved-reading-modes
          (setq cq-markdown-view-style--saved-reading-modes
                (list (cons 'olivetti-mode (and olivetti-mode t))
                      (cons 'hl-line-mode (and hl-line-mode t)))))
        (unless olivetti-mode (olivetti-mode 1))
        (unless hl-line-mode (hl-line-mode 1))
        (add-hook 'change-major-mode-hook #'cq-markdown-view-style--disable nil t)
        (add-hook 'after-revert-hook #'cq-markdown-view-style-refresh nil t)
        (cq-markdown-view-style-refresh))
    (cq-markdown-view-style--clear)
    (when cq-markdown-view-style--saved-spacing
      (if (car cq-markdown-view-style--saved-spacing)
          (setq-local line-spacing (cadr cq-markdown-view-style--saved-spacing))
        (kill-local-variable 'line-spacing))
      (setq cq-markdown-view-style--saved-spacing nil))
    (dolist (setting cq-markdown-view-style--saved-list-settings)
      (if (nth 1 setting)
          (set (make-local-variable (car setting)) (nth 2 setting))
        (kill-local-variable (car setting))))
    (setq cq-markdown-view-style--saved-list-settings nil)
    (dolist (state cq-markdown-view-style--saved-reading-modes)
      (unless (eq (and (symbol-value (car state)) t) (cdr state))
        (funcall (car state) (if (cdr state) 1 -1))))
    (setq cq-markdown-view-style--saved-reading-modes nil)
    (font-lock-flush)
    (remove-hook 'change-major-mode-hook #'cq-markdown-view-style--disable t)
    (remove-hook 'after-revert-hook #'cq-markdown-view-style-refresh t)))

;;;###autoload
(defun cq-markdown-view-style-enable ()
  "Enable reading typography when entering Markdown View.
Unlike toggling the minor mode, repeated hook calls keep it enabled."
  (cq-markdown-view-style-mode 1))

(defun cq-markdown-view-style--disable ()
  "Clean up before leaving Markdown View."
  (cq-markdown-view-style-mode -1))

(provide 'cq-markdown-view-style)
;;; cq-markdown-view-style.el ends here
