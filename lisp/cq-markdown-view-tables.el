;;; cq-markdown-view-tables.el --- Align Markdown tables for reading -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'markdown-mode)

(defvar-local cq-markdown-view-tables--overlays nil)
(defvar cq-markdown-view-tables-mode)

(defun cq-markdown-view-tables--clear ()
  (mapc #'delete-overlay cq-markdown-view-tables--overlays)
  (setq cq-markdown-view-tables--overlays nil))

(defun cq-markdown-view-tables--replace (beg end text)
  "Display TEXT in place of the table punctuation or padding at BEG..END."
  (unless (and (= beg end) (string-empty-p text))
    (let ((overlay (make-overlay beg end)))
      (overlay-put overlay (if (= beg end) 'before-string 'display) text)
      (push overlay cq-markdown-view-tables--overlays))))

(defun cq-markdown-view-tables--row ()
  "Return trimmed (BEG END WIDTH) cells on this line, or nil outside a pipe row."
  (save-excursion
    (back-to-indentation)
    (let* ((start (point))
           (end (progn (end-of-line) (skip-chars-backward " \t" start) (point)))
           pipes cells)
      (goto-char start)
      (while (search-forward "|" end t)
        (let ((pipe (1- (point))))
          (unless (or (markdown-inline-code-at-point-p pipe)
                      (save-excursion (goto-char pipe)
                                      (cl-oddp (- (skip-chars-backward "\\\\" start)))))
            (push pipe pipes))))
      (when (and pipes (> (- end start) 1))
        (setq pipes (nreverse pipes))
        (when (= (car pipes) start)
          (cl-incf start)
          (pop pipes))
        (unless (equal (car (last pipes)) (1- end))
          (setq pipes (append pipes (list end))))
        (dolist (stop pipes)
          (goto-char start)
          (skip-chars-forward " \t" stop)
          (let ((beg (point)) (column (current-column)))
            (goto-char stop)
            (skip-chars-backward " \t" beg)
            (push (list beg (point) (- (current-column) column)) cells))
          (setq start (1+ stop)))
        (nreverse cells)))))

(defun cq-markdown-view-tables--format (cell)
  "Read the Markdown delimiter CELL as a column alignment."
  (let ((marker (buffer-substring-no-properties (car cell) (cadr cell))))
    (when (string-match-p "\\`:?-+:?\\'" marker)
      (cond ((not (string-suffix-p ":" marker)) 'left)
            ((string-prefix-p ":" marker) 'center)
            (t 'right)))))

(defun cq-markdown-view-tables--render (rows separator formats)
  "Lay out ROWS and their SEPARATOR using FORMATS in display columns."
  (let ((widths (make-vector (length formats) 1)))
    (dolist (row rows)
      (cl-loop for cell in row for i from 0 do
               (aset widths i (max (aref widths i) (nth 2 cell)))))
    (dolist (row rows)
      (goto-char (caar row))
      (back-to-indentation)
      (let ((previous (point)) (gap 0))
        (cl-loop for (beg end width) in row for format in formats for maximum across widths
                 for slack = (- maximum width)
                 for left = (pcase format ('right slack) ('center (/ slack 2)) (_ 0))
                 do (cq-markdown-view-tables--replace
                     previous beg (make-string (+ gap left) ?\s))
                 do (setq previous end gap (+ 2 (- slack left))))
        (cq-markdown-view-tables--replace previous (line-end-position) "")))
    (goto-char separator)
    (back-to-indentation)
    (cq-markdown-view-tables--replace
     (point) (line-end-position)
     (mapconcat (lambda (width) (make-string width ?─)) widths "  "))))

(defun cq-markdown-view-tables-refresh ()
  "Rebuild the display of tables in the current Markdown View buffer."
  (interactive)
  (when cq-markdown-view-tables-mode
    (cq-markdown-view-tables--clear)
    (save-excursion
      (save-restriction
        (widen)
        (font-lock-ensure)
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*|?[ \t]*:?-+:?[ \t]*|" nil t)
          (let ((separator (line-beginning-position)))
            (unless (or (= separator (point-min)) (markdown-code-block-at-point-p separator))
              (let* ((formats (mapcar #'cq-markdown-view-tables--format
                                      (cq-markdown-view-tables--row)))
                     (header (save-excursion (forward-line -1) (cq-markdown-view-tables--row))))
                (when (and formats (not (memq nil formats)) (= (length header) (length formats)))
                  (forward-line 1)
                  (let ((rows (list header)) row)
                    (while (and (not (eobp)) (not (markdown-code-block-at-point-p))
                                (setq row (cq-markdown-view-tables--row))
                                (= (length row) (length formats)))
                      (push row rows)
                      (forward-line 1))
                    (save-excursion (cq-markdown-view-tables--render rows separator formats))))))))))))

(define-minor-mode cq-markdown-view-tables-mode
  "Visually align pipe tables for reading in Markdown View."
  :lighter nil
  (if cq-markdown-view-tables-mode
      (progn
        (unless (derived-mode-p 'markdown-view-mode)
          (setq cq-markdown-view-tables-mode nil)
          (user-error "Table display requires Markdown View"))
        (add-hook 'change-major-mode-hook #'cq-markdown-view-tables--clear nil t)
        (add-hook 'after-revert-hook #'cq-markdown-view-tables-refresh nil t)
        (cq-markdown-view-tables-refresh))
    (remove-hook 'change-major-mode-hook #'cq-markdown-view-tables--clear t)
    (remove-hook 'after-revert-hook #'cq-markdown-view-tables-refresh t)
    (cq-markdown-view-tables--clear)))

(provide 'cq-markdown-view-tables)
;;; cq-markdown-view-tables.el ends here
