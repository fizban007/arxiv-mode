;;; arxiv-view-pdf.el --- Open arXiv PDFs without downloading  -*- lexical-binding: t; -*-
;; Copyright (C) 2024 Free Software Foundation, Inc.
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;; arxiv-view-pdf.el is an optional helper for arxiv-mode.  Load it
;; after `arxiv-mode' to bind `v' to `arxiv-view-pdf'.
;;
;;; Code:
(require 'cl-lib)
(require 'url)

(defun arxiv-view-pdf--current-entry ()
  "Return the current arXiv entry, if one can be found."
  (let ((entry (if (fboundp 'arxiv-current-entry)
                   (funcall 'arxiv-current-entry)
                 (when (boundp 'arxiv-current-entry)
                   (symbol-value 'arxiv-current-entry)))))
    (or entry
        (and (boundp 'arxiv-entries)
             (boundp 'arxiv-current-entry-index)
             (integerp (symbol-value 'arxiv-current-entry-index))
             (listp (symbol-value 'arxiv-entries))
             (>= (length (symbol-value 'arxiv-entries))
                 (1+ (symbol-value 'arxiv-current-entry-index)))
             (nth (symbol-value 'arxiv-current-entry-index)
                  (symbol-value 'arxiv-entries))))))

(defun arxiv-view-pdf--collect-strings (obj)
  "Return a list of strings contained in OBJ."
  (if (stringp obj)
      (list obj)
    (let (result)
      (cond
       ((listp obj)
        (dolist (elt obj)
          (setq result (append result (arxiv-view-pdf--collect-strings elt)))))
       ((vectorp obj)
        (dolist (elt obj)
          (setq result (append result (arxiv-view-pdf--collect-strings elt)))))
       ((consp obj)
        (setq result (append (arxiv-view-pdf--collect-strings (car obj))
                              (arxiv-view-pdf--collect-strings (cdr obj)))))
       (t nil))
      result)))

(defun arxiv-view-pdf ()
  "Open the PDF of the current arXiv entry in a web browser.

This does not save the PDF to `arxiv-default-download-folder'; it opens
the PDF URL directly.  If only an abstract URL or arXiv identifier is
available, the corresponding PDF URL is derived."
  (interactive)
  (let ((entry (arxiv-view-pdf--current-entry))
        (strings (arxiv-view-pdf--collect-strings (or entry "")))
        pdf-url abs-url arxiv-id)
    (dolist (str strings)
      (cond
       ((string-match "^\\(https?://[^ ]*/pdf[^ ]*\\)" str)
        (setq pdf-url (match-string 1 str)))
       ((and (not abs-url)
             (string-match "^https?://[^ ]*arxiv\\.org[^ ]*" str))
        (setq abs-url str)))
      (unless arxiv-id
        (when (string-match "^\\(?:\\([a-zA-Z0-9-]+/[a-zA-Z0-9-]+\\|[a-zA-Z][a-zA-Z-]*[0-9]\\{4\\}[0-9]\\{1,2\\}\\|[0-9]\\{4\\}\\.[0-9]\\{4,5\\}\\)\\(?:v[0-9]+\\)?$" str)
          (setq arxiv-id (match-string 1 str)))))
    (cond
     (pdf-url
      (browse-url pdf-url))
     (abs-url
      (browse-url (replace-regexp-in-string "/abs/" "/pdf/" abs-url nil t)))
     (arxiv-id
      (browse-url (format "https://arxiv.org/pdf/%s" arxiv-id)))
     (t
      (user-error "Could not find a PDF URL for the current arXiv entry")))))

(with-eval-after-load 'arxiv-mode
  (when (boundp 'arxiv-mode-map)
    (define-key arxiv-mode-map (kbd "v") 'arxiv-view-pdf)))

(provide 'arxiv-view-pdf)
;;; arxiv-view-pdf.el ends here
