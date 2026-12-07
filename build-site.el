;;; build-site.el --- Publish Vida em 8 Bits -*- lexical-binding: t; -*-
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'site-data)
(require 'site-render)
(require 'site-feed)
(require 'package)
(setq package-user-dir (expand-file-name ".packages" blog/root))
(package-initialize)
(unless (require 'htmlize nil t)
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
  (unless package-archive-contents (package-refresh-contents))
  (package-install 'htmlize)
  (require 'htmlize))
(require 'ox-publish)
(require 'ox-html)
(require 'diff-mode)

(define-derived-mode git-log-mode fundamental-mode "Git-Log"
  "Color `git log --stat' output in `#+begin_src git-log' blocks."
  (setq-local font-lock-defaults
              '((("^\\(commit\\) \\([0-9a-f]+\\)"
                  (1 font-lock-keyword-face) (2 font-lock-constant-face))
                 ("^\\(?:Author\\|Commit\\|Date\\|Merge\\):" . font-lock-keyword-face)
                 ("<[^>\n]+@[^>\n]+>" . font-lock-string-face)
                 ("^    .+" . font-lock-function-name-face)
                 ("^ \\([^ |\n][^|\n]*?\\) +| +\\([0-9]+\\) \\(\\+*\\)\\(-*\\)$"
                  (1 font-lock-type-face) (2 font-lock-constant-face)
                  (3 'diff-added) (4 'diff-removed))
                 ("^ \\(?:\\.\\.\\.\\|[0-9]+ files? changed\\).*" . font-lock-comment-face))
                t)))

(defconst blog/output-directory
  (file-name-as-directory
   (expand-file-name (or (getenv "BLOG_OUTPUT_DIR") "public") blog/root)))
(defconst blog/site-origin
  (string-remove-suffix "/" (or (getenv "BLOG_SITE_URL") "https://vidaem8bits.com")))
(defconst blog/posts (blog/published-posts))
(defconst blog/default-description
  "Sistemas, compiladores, algoritmos e ferramentas. Estudos e experiências de quem aprende construindo software.")

(when (or (file-equal-p blog/root blog/output-directory)
          (file-in-directory-p blog/root blog/output-directory)
          (cl-some (lambda (directory)
                     (or (file-equal-p directory blog/output-directory)
                         (file-in-directory-p blog/output-directory directory)))
                   (mapcar (lambda (name) (expand-file-name name blog/root))
                           '("content" "assets" "templates" ".git" ".packages"))))
  (error "BLOG_OUTPUT_DIR must be a separate generated-output directory"))

(setq org-publish-use-timestamps-flag nil
      org-publish-timestamp-directory (expand-file-name ".cache/org-publish/" blog/root)
      org-export-with-section-numbers nil
      org-export-use-babel nil
      org-export-with-smart-quotes t
      org-export-with-sub-superscripts nil
      org-export-with-tags nil
      org-html-htmlize-output-type 'css
      org-html-prefer-user-labels t
      org-html-link-org-files-as-html t
      org-html-html5-fancy t
      org-html-self-link-headlines t
      org-export-with-toc nil
      org-export-default-language "pt_BR"
      org-src-preserve-indentation t
      make-backup-files nil)

(defun blog/post-page-p (file)
  "Whether FILE is an article source."
  (file-in-directory-p file blog/posts-directory))

(defun blog/page-route (file)
  "Return the existing public route for FILE."
  (if (blog/post-page-p file)
      (plist-get (blog/read-metadata file) :url)
    (pcase (file-name-base file)
      ("index" "/") ("blog" "/blog/") ("404" "/404.html")
      (name (concat "/" name "/")))))

(defun blog/absolute-url (path)
  "Convert site-relative PATH into an absolute metadata URL."
  (if (or (string-prefix-p "https://" path) (string-prefix-p "http://" path))
      path
    (concat blog/site-origin path)))

(defun blog/page-metadata (page route article)
  "Render metadata for PAGE at ROUTE; ARTICLE selects OpenGraph type."
  (let ((title (blog/escape (plist-get page :title)))
        (description (blog/escape
                      (if (string-empty-p (plist-get page :description))
                          blog/default-description
                        (plist-get page :description))))
        (url (blog/escape (blog/absolute-url route)))
        (cover (blog/escape
                (blog/absolute-url
                 (if (string-empty-p (plist-get page :cover))
                     "/img/vida-em-8-bits-banner.png"
                   (plist-get page :cover))))))
    (concat
     (format (concat "<meta name=\"description\" content=\"%s\">\n"
                     "<link rel=\"canonical\" href=\"%s\">\n"
                     "<meta property=\"og:locale\" content=\"pt_BR\">\n"
                     "<meta property=\"og:site_name\" content=\"Vida em 8 Bits\">\n"
                     "<meta property=\"og:title\" content=\"%s\">\n"
                     "<meta property=\"og:description\" content=\"%s\">\n"
                     "<meta property=\"og:type\" content=\"%s\">\n"
                     "<meta property=\"og:url\" content=\"%s\">\n"
                     "<meta property=\"og:image\" content=\"%s\">")
             description url title description (if article "article" "website") url cover)
     ;; giscus links each GitHub discussion back to this URL, even when the
     ;; first comment is posted from a local preview.
     (when article
       (format "\n<meta name=\"giscus:backlink\" content=\"%s\">" url)))))

(defun blog/contents-nav (info)
  "Build navigation from the same references used by Org's headings."
  (let ((headlines (org-export-collect-headlines info 2)))
    (when (> (length headlines) 1)
      (concat
       "<aside class=\"contents\"><p>NESTE ARTIGO</p><nav aria-label=\"Índice do artigo\">"
       (cl-loop for headline in headlines for index from 1
                concat (format "<a href=\"#%s\"><span>%02d</span>%s</a>"
                               (blog/escape (org-html--reference headline info))
                               index
                               (org-export-data (org-element-property :title headline) info)))
       "</nav><span class=\"contents-rule\"></span>"
       "<a href=\"#top\" class=\"contents-top\">Voltar ao topo ↑</a></aside>"))))

(defun blog/org-template (contents info)
  "Wrap full Org CONTENTS using the appropriate static page template."
  (let* ((file (plist-get info :input-file))
         (page (blog/read-metadata file))
         (title (plist-get page :title))
         (route (blog/page-route file))
         (article (blog/post-page-p file))
         (toc (and article (blog/contents-nav info)))
         (_ (when article
              (puthash (plist-get page :slug) contents blog/feed-bodies)))
         (body
          (cond
           (article
            (blog/template
             "article"
             (list
              (cons "title" (blog/title-html title))
              (cons "date" (blog/escape (plist-get page :date)))
              (cons "date-label" (blog/date-label (plist-get page :date)))
              (cons "series" (blog/series-badge page))
              (cons "description"
                    (unless (string-empty-p (plist-get page :description))
                      (concat "<p class=\"article-deck\">"
                              (blog/escape (plist-get page :description)) "</p>")))
              (cons "cover"
                    (unless (or (string-empty-p (plist-get page :cover))
                                (string= (plist-get page :series) "Boletim Bit por Bit"))
                      (format "<figure class=\"article-cover\"><img src=\"%s\" alt=\"%s\" fetchpriority=\"high\"></figure>"
                              (blog/escape (plist-get page :cover))
                              (blog/escape (concat "Capa do artigo " title)))))
              (cons "video" (blog/video-embed page))
              (cons "grid-class" (if toc "" " article-grid--single"))
              (cons "toc" toc)
              (cons "body" contents))))
           ((string= route "/")
            (blog/template "home"
                           (list (cons "body" contents)
                                 (cons "cards" (blog/cards blog/posts 3))
                                 (cons "post-count" (format "%02d" (length blog/posts))))))
           ((string= route "/blog/")
            (blog/template "listing"
                           (list (cons "title" (blog/escape title))
                                 (cons "description" (blog/escape (plist-get page :description)))
                                 (cons "body" contents))))
           (t (blog/template "404"
                             (list (cons "title" (blog/escape title))
                                   (cons "body" contents)))))))
    (blog/template
     "base"
     (list (cons "title" (blog/escape (if (string= route "/") title (concat title " - Vida em 8 Bits"))))
           (cons "metadata" (blog/page-metadata page route article))
           (cons "header" (blog/template "header" nil))
           (cons "body" body)
           (cons "footer" (blog/template "footer" nil))))))

(org-export-define-derived-backend 'blog-html 'html
  :translate-alist '((template . blog/org-template)))

(defun blog/publish-org (plist file _publishing-directory)
  "Export FILE to its existing route, excluding drafts."
  (let ((page (blog/read-metadata file)))
    (unless (and (blog/post-page-p file) (plist-get page :draft))
      (let* ((route (blog/page-route file))
             (relative (if (string-suffix-p ".html" route)
                           (substring route 1)
                         (concat (substring route 1) "index.html")))
             (target (expand-file-name relative blog/output-directory)))
        (make-directory (file-name-directory target) t)
        (cl-letf (((symbol-function 'org-export-output-file-name)
                   (lambda (&rest _arguments) target)))
          (org-publish-org-to 'blog-html file ".html" plist
                             (file-name-directory target)))))))

;; Remove only known draft pages that an older build might have exported.
(dolist (file (blog/post-files))
  (let* ((post (blog/read-metadata file))
         (target (expand-file-name
                  (concat (substring (plist-get post :url) 1) "index.html")
                  blog/output-directory)))
    (when (and (plist-get post :draft) (file-exists-p target))
      (delete-file target))))

(let ((drafts (cl-loop for file in (blog/post-files)
                       when (plist-get (blog/read-metadata file) :draft)
                       collect (file-name-nondirectory file))))
  (setq org-publish-project-alist
        (list
         (list "blog:pages" :base-directory (expand-file-name "content" blog/root)
               :base-extension "org" :recursive nil
               :publishing-directory blog/output-directory
               :publishing-function #'blog/publish-org
               :with-title nil :with-timestamps nil)
         (list "blog:posts" :base-directory blog/posts-directory
               :base-extension "org" :recursive nil
               :exclude (and drafts (regexp-opt drafts))
               :publishing-directory (expand-file-name "blog" blog/output-directory)
               :publishing-function #'blog/publish-org
               :with-title nil :with-timestamps nil)
         (list "blog:post-assets" :base-directory blog/posts-directory
               :base-extension "png\\|jpg\\|jpeg\\|gif\\|svg\\|webp\\|pdf"
               :recursive t
               :publishing-directory (expand-file-name "blog" blog/output-directory)
               :publishing-function #'org-publish-attachment)
         (list "blog:assets" :base-directory (expand-file-name "assets" blog/root)
               :base-extension "css\\|js\\|png\\|jpg\\|jpeg\\|gif\\|svg\\|webp\\|pdf\\|mp3\\|ogg\\|woff2\\|ttf"
               :recursive t :publishing-directory blog/output-directory
               :publishing-function #'org-publish-attachment))))

(org-publish-all t)
(blog/write-feed (expand-file-name "feed.xml" blog/output-directory)
                 "/feed.xml" "Vida em 8 Bits"
                 blog/default-description blog/site-origin blog/posts)
(message "Published %d articles to %s" (length blog/posts) blog/output-directory)
