;;; site-data.el --- Shared metadata for Vida em 8 Bits -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'org)
(require 'subr-x)
(defconst blog/root (file-name-directory (or load-file-name buffer-file-name)))
(defconst blog/posts-directory (expand-file-name "content/posts" blog/root))

(defun blog/escape (value)
  "Escape VALUE for an HTML attribute or plain text node."
  (replace-regexp-in-string
   "[&<>\"']"
   (lambda (char)
     (cdr (assoc char '(("&" . "&amp;") ("<" . "&lt;") (">" . "&gt;")
                        ("\"" . "&quot;") ("'" . "&#39;")))))
   (format "%s" (or value "")) t t))

(defun blog/read-metadata (file)
  "Read page keywords from FILE without changing the source."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (org-mode))
    (let* ((keywords (org-collect-keywords '("TITLE" "DATE" "COVER" "DESCRIPTION" "DRAFT" "VIDEO" "SERIES")))
           (get (lambda (key) (string-trim (or (cadr (assoc key keywords)) ""))))
           (raw-date (funcall get "DATE"))
           (draft (downcase (funcall get "DRAFT")))
           (iso (and (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" raw-date)
                     (match-string 0 raw-date)))
           (slug (file-name-base file)))
      (list :file (expand-file-name file) :slug slug :title (funcall get "TITLE")
            :date iso
            :time (and iso (encode-time 0 0 12
                                        (string-to-number (substring iso 8 10))
                                        (string-to-number (substring iso 5 7))
                                        (string-to-number (substring iso 0 4))))
            :cover (funcall get "COVER") :description (funcall get "DESCRIPTION")
            :video (funcall get "VIDEO")
            :series (funcall get "SERIES")
            :draft (or (member draft '("t" "true" "yes" "1"))
                       (string-match-p "\\[video\\]\\'" slug))
            :url (concat "/blog/" slug "/")))))

(defun blog/post-files ()
  "Return all Org source files in the posts directory."
  (directory-files blog/posts-directory t "\\.org\\'"))

(defun blog/published-posts ()
  "Return published post metadata, newest first."
  (sort
   (cl-loop for file in (blog/post-files)
            for post = (blog/read-metadata file)
            unless (plist-get post :draft)
            collect (progn
                      (unless (and (plist-get post :date)
                                   (not (string-empty-p (plist-get post :title))))
                        (error "Published post needs TITLE and DATE: %s" file))
                      post))
   (lambda (a b) (time-less-p (plist-get b :time) (plist-get a :time)))))

(defun blog/date-label (iso &optional compact)
  "Format ISO as a Portuguese publication date; use COMPACT for cards."
  (when iso
    (let* ((day (string-to-number (substring iso 8 10)))
           (month (1- (string-to-number (substring iso 5 7))))
           (year (substring iso 0 4))
           (months ["janeiro" "fevereiro" "março" "abril" "maio" "junho"
                    "julho" "agosto" "setembro" "outubro" "novembro" "dezembro"])
           (short ["JAN" "FEV" "MAR" "ABR" "MAI" "JUN" "JUL" "AGO" "SET" "OUT" "NOV" "DEZ"]))
      (if compact (format "%02d %s %s" day (aref short month) year)
        (format "%d de %s de %s" day (aref months month) year)))))

(provide 'site-data)
