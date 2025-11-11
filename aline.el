;; -*- coding: utf-8; lexical-binding: t -*-

;; Aline variables

(defcustom aline-no-line-spacing-properties
  '(org-document-info-keyword
    org-meta-line
    org-table
    markdown-yaml-metadata-section
    markdown-yaml-metadata-begin
    markdown-yaml-metadata-end)
  "If the initial character on a line has one of these text properties,
Aline mode will not set the line height on that line."
  :type '(repeat symbol))

(defcustom aline-line-height-variation-step 0.25
  "The amount by which each invocation of `aline-increase-line-height' and
`aline-decrease-line-height' increases or decreases the line height."
  :type 'float)

(defcustom aline-default-line-height 1.25
  "The default line height for Aline mode."
  :type 'float)

(defcustom aline-maximum-line-height 2.5
  "The maximum allowed line height for Aline mode."
  :type 'float)

(defcustom aline-minimum-line-height 1.0
  "The minimum allowed line height for Aline mode."
  :type 'float)

(defvar-local aline--last-line)

(defvar-local aline-buffer-line-height)

;; Aline Functions

(defun aline-increase-line-height()
  "Increase `aline-buffer-line-height'.
Increases by `aline-line-height-variation-step' up to a maximum of
`aline-maximum-line-height'."
  (interactive)
  (unless
      (>= aline-buffer-line-height aline-maximum-line-height)
    (setq aline-buffer-line-height
          (min (+ aline-buffer-line-height
                  aline-line-height-variation-step)
               aline-maximum-line-height))))

(defun aline-decrease-line-height()
  "Decrease `aline-buffer-line-height'.
Decreases by `aline-line-height-variation-step' down to a minimum of
`aline-maximum-line-height'."
  (interactive)
  (unless
      (<= aline-buffer-line-height aline-minimum-line-height)
    (setq aline-buffer-line-height
          (max (- aline-buffer-line-height
                  aline-line-height-variation-step)
               aline-minimum-line-height))))

(defun aline-set-line-height()
  "Set the line height of a single line."
  (if-let* ((delta (- (or aline--last-line (line-number-at-pos)) (line-number-at-pos)))
            ((not (= delta 0)))
            ((= (abs delta) 1))
            (delta (1+ delta))
            (aline-buffer-line-height))
      (if-let* ((start (min (pos-eol delta) (pos-eol)))
                (end  (max (pos-bol delta) (pos-bol)))
                (delta (/ delta 2)))             
          (aline--maybe-set-line-height start end delta))))

(defun aline-set-line-height-buffer(&optional window)
  (interactive)
  "Set the line heights of all lines in a buffer."
  (save-mark-and-excursion
    (goto-char (point-min))
    (set-mark (point-max))
    (aline--set-line-height-region)))

(defun aline-set-line-height-paragraph()
  (interactive)
  "Set the `line-height' properties of lines in a paragraph."
  (save-mark-and-excursion
    (mark-paragraph)
    (aline--set-line-height-region)))

(defun aline-remove-line-heights()
  (interactive)
  (save-mark-and-excursion
    (goto-char (point-min))
    (while (and (forward-line) (< (point) (point-max)))
      (aline-remove-line-height))))

(defun aline-remove-line-height()
  (interactive)
  (and (< (pos-eol) (point-max))
  (remove-text-properties
   (pos-eol)
   (1+ (pos-eol))
   '(line-height nil))))

(defun aline--maybe-set-line-height(start end delta)
  "Internal function that sets the line height.
START and END delineate the carriage return character of which the
`line-height' property is set to `aline-buffer-line-height', unless the
line begins with a character that has a property set that is in
`aline-no-line-spacing-properties'. DELTA is a relative offset to the
line to be adjusted from the current line where point is located."
  (unless (seq-intersection
           (text-properties-at (pos-bol delta))
           aline-no-line-spacing-properties)
    ;;(remove-text-properties
    ;;       start end '(line-height))
    (put-text-property
     start end 'line-height aline-buffer-line-height)))

(defun aline--set-line-height-region()
  "Internal function to set line-heights in a region."
  (save-mark-and-excursion
    (while (< (pos-eol) (mark))
      (aline--maybe-set-line-height (pos-eol 0) (pos-bol) 0)
      (forward-line))
    t))

(defun aline--last-line ()
  "Record line number of point."
  (setq aline--last-line (line-number-at-pos)))

(defun aline--add-hooks()
  (add-hook 'pre-command-hook #'aline--last-line 0 t)
  (add-hook 'post-command-hook #'aline-set-line-height 0 t)
  (add-hook 'pre-redisplay-functions #'aline-set-line-height-buffer 0 t))

(defun aline--remove-hooks()
  (remove-hook 'pre-command-hook #'gjm--store-point t)
  (remove-hook 'post-command-hook #'aline-set-line-height t)
  (remove-hook 'pre-redisplay-functions #'aline-set-line-height-buffer t))

;;;###autoload
(define-minor-mode aline-mode
  "Toggle Aline mode.
Aline mode sets the line heights of carriage returns. It is designed for
use with filled, rather than wrapped, text, as it sets the line-height
property of the carriage return at the end of each line of filled text."
  :lighter nil
  (or (and aline-mode
     (setq aline-buffer-line-height aline-default-line-height)
     (aline--add-hooks))
      (and
       (aline--remove-hooks)
       (aline-remove-line-heights))))

(provide 'aline)
