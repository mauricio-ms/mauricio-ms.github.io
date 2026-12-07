;;; site-render.el --- Static HTML components -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)
(require 'site-data)

(defun blog/template (name values)
  "Render template NAME with VALUES in one replacement pass."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "templates/" name ".html") blog/root))
    (let ((case-fold-search nil))
      (replace-regexp-in-string
       "{{\\([a-z-]+\\)}}"
       (lambda (token)
         (let ((entry (assoc (substring token 2 -2) values)))
           (unless entry (error "Missing template value %s in %s" token name))
           (or (cdr entry) "")))
       (buffer-string) t t))))

(defun blog/title-html (title)
  "Present TITLE with an optional subtitle, preserving its full text."
  (let ((split (string-match ": " title)))
    (if split
        (concat (blog/escape (substring title 0 split))
                "<span class=\"card-subtitle\">"
                (blog/escape (substring title (+ split 2))) "</span>")
      (blog/escape title))))

(defun blog/series-badge (post)
  "Render the series badge for POST, or nil when it has no SERIES."
  (let ((series (plist-get post :series)))
    (unless (string-empty-p series)
      (format "<span class=\"series-badge\">%s</span>" (blog/escape series)))))

(defun blog/card (post &optional featured heading-level)
  "Render POST as a card, optionally FEATURED."
  (let* ((title (plist-get post :title))
         (cover (plist-get post :cover))
         (visual (if (string-empty-p cover)
                     (concat "<div class=\"card-image card-image-code\" aria-hidden=\"true\">"
                             "<span class=\"code-art\"><span class=\"code-art-comment\">;; written in org mode</span>"
                             "<br><b>(</b>build <i>something</i><b>)</b>"
                             "<small>emacs / org / html</small></span></div>")
                   (format "<div class=\"card-image\"><img src=\"%s\" alt=\"%s\" %s></div>"
                           (blog/escape cover)
                           (blog/escape (concat "Ilustração do artigo " title))
                           (if featured "fetchpriority=\"high\"" "loading=\"lazy\"")))))
    (blog/template
     "card"
     (list
      (cons "class" (if featured "post-card featured-post" "post-card"))
      (cons "url" (blog/escape (plist-get post :url)))
      (cons "visual" visual)
      (cons "date" (blog/escape (plist-get post :date)))
      (cons "date-label" (blog/date-label (plist-get post :date) t))
      (cons "series" (blog/series-badge post))
      (cons "heading-tag" (if (equal heading-level 3) "h3" "h2"))
      (cons "title" (blog/title-html title))
      (cons "description" (blog/escape (plist-get post :description)))))))

(defun blog/youtube-id (video)
  "Extract the YouTube video ID from VIDEO, a URL or a bare ID."
  (if (string-match (concat "\\(?:youtu\\.be/\\|[?&]v=\\|/embed/\\|/shorts/\\|\\`\\)"
                            "\\([A-Za-z0-9_-]\\{11\\}\\)\\(?:[?&#]\\|\\'\\)")
                    video)
      (match-string 1 video)
    (error "Unrecognized YouTube video: %s" video)))

(defun blog/video-embed (post)
  "Render the YouTube player for POST, or nil when it has no VIDEO."
  (let ((video (plist-get post :video)))
    (unless (string-empty-p video)
      (format (concat "<figure class=\"article-video\">"
                      "<iframe src=\"https://www.youtube-nocookie.com/embed/%s\" title=\"%s\" "
                      "allow=\"accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share\" "
                      "referrerpolicy=\"strict-origin-when-cross-origin\" allowfullscreen></iframe></figure>")
              (blog/youtube-id video)
              (blog/escape (concat "Vídeo do artigo " (plist-get post :title)))))))

(defun blog/cards (posts &optional heading-level)
  "Render POSTS with the latest post featured."
  (cl-loop for post in posts for index from 1
           concat (blog/card post (= index 1) heading-level)))
(provide 'site-render)
