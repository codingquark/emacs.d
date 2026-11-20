;;; cq-google-translate.el --- Translate a region or buffer with Google -*- lexical-binding: t; -*-

(require 'json)
(require 'subr-x)
(require 'url)
(require 'url-http)

;; The URL library sets these buffer-locally after receiving HTTP headers.
(defvar url-http-response-status)
(defvar url-http-end-of-headers)

(defgroup cq-google-translate nil
  "Translate text with Google's web service."
  :group 'applications)

(defcustom cq-google-translate-source-language "auto"
  "Source language code, or \"auto\" for automatic detection."
  :type 'string)

(defcustom cq-google-translate-target-language "en"
  "Target language code."
  :type 'string)

(defun cq-google-translate--chunks (text)
  "Split TEXT into (PASSAGE . SEPARATOR) pairs for bounded requests."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (chunks)
      (while (< (point) (point-max))
        (let* ((start (point))
               (limit (min (+ start 2000) (point-max)))
               (end limit))
          (goto-char limit)
          (when (< limit (point-max))
            (when (or (search-backward "\n\n" (1+ start) t)
                      (re-search-backward "[[:space:]]" (1+ start) t))
              (setq end (point)))
            (skip-chars-forward " \t\r\n"))
          (push (cons (buffer-substring start end)
                      (buffer-substring end (point)))
                chunks)))
      (nreverse chunks))))

(defun cq-google-translate--response (status)
  "Read the translation in the current URL buffer, or signal an error."
  (when (and (bound-and-true-p url-http-response-status)
             (/= url-http-response-status 200))
    (error "Google returned HTTP %s" url-http-response-status))
  (when-let* ((failure (plist-get status :error)))
    (error "Network request failed: %S" failure))
  (goto-char url-http-end-of-headers)
  (let* ((data (json-parse-buffer :object-type 'alist :array-type 'list))
         (sentences (alist-get 'sentences data)))
    (unless (consp sentences)
      (error "Google returned no translation"))
    (mapconcat (lambda (sentence)
                 (let ((text (alist-get 'trans sentence)))
                   (unless (stringp text)
                     (error "Unexpected Google translation response"))
                   text))
               sentences "")))

(defun cq-google-translate--request (url chunks output)
  "Translate CHUNKS in order via URL and append results to OUTPUT."
  (with-current-buffer output
    (condition-case err
        (let ((url-request-method "POST")
              (url-request-extra-headers
               '(("Content-Type" . "application/x-www-form-urlencoded")))
              (url-request-data (concat "q=" (url-hexify-string (caar chunks)))))
          (url-retrieve url #'cq-google-translate--receive
                        (list url chunks output) t t))
      (error (setq header-line-format
                   (concat "Translation stopped: " (error-message-string err)))))))

(defun cq-google-translate--receive (status url chunks output)
  "Handle a Google response with STATUS, then continue remaining CHUNKS."
  (let ((response (current-buffer)))
    (unwind-protect
        (when (buffer-live-p output)
          (condition-case err
              (let ((translation (cq-google-translate--response status)))
                (with-current-buffer output
                  (let ((inhibit-read-only t))
                    (save-excursion
                      (goto-char (point-max))
                      (insert translation (cdar chunks))))
                  (if (cdr chunks)
                      (cq-google-translate--request url (cdr chunks) output)
                    (setq header-line-format nil))))
            (error (with-current-buffer output
                     (setq header-line-format
                           (concat "Translation stopped: " (error-message-string err)))))))
      (kill-buffer response))))

;;;###autoload
(defun cq-google-translate-at-point ()
  "Send the active region or accessible buffer to Google for translation.
Display the result in a separate read-only buffer."
  (interactive)
  (let* ((text (string-trim
                (if (use-region-p)
                    (buffer-substring-no-properties (region-beginning) (region-end))
                  (buffer-substring-no-properties (point-min) (point-max)))))
         (url (concat "https://translate.googleapis.com/translate_a/single"
                      "?client=gtx&dt=t&dj=1"
                      "&sl=" (url-hexify-string cq-google-translate-source-language)
                      "&tl=" (url-hexify-string cq-google-translate-target-language))))
    (when (string-empty-p text)
      (user-error "No text to translate"))
    (let ((output (generate-new-buffer (format "*Translation: %s*" (buffer-name)))))
      (with-current-buffer output
        (special-mode)
        (setq-local header-line-format "Translating with Google…"))
      (display-buffer output)
      (cq-google-translate--request url (cq-google-translate--chunks text) output))))

(provide 'cq-google-translate)
;;; cq-google-translate.el ends here
