# Agent Notes

## Project Shape
- Static blog generated from Org files with Emacs Lisp; source pages live in `content/`, reusable assets in `assets/`, HTML templates in `templates/`, generated deploy output in `public/`.
- Build wiring: `site-data.el` (post metadata, drafts, date labels), `site-render.el` (templates and cards), `generate-blog-page.el` (blog index) and `build-site.el` (publishing). There are no package-manager manifests, lint, or typecheck scripts.

## Commands
- Full rebuild: `./build.sh`, which runs `emacs -Q --script generate-blog-page.el` and `emacs -Q --script build-site.el`. It overwrites generated files but never deletes the output directory.
- Isolated preview: `BLOG_OUTPUT_DIR=/tmp/vida-blog-ui-preview ./build.sh`, then `python3 serve.py /tmp/vida-blog-ui-preview` (port 8765 on 127.0.0.1; like GitHub Pages, it answers a missing path with `404.html`, which `python3 -m http.server` does not). `build-site.el` refuses an output directory that is the repo root, contains it, or sits inside `content/`, `assets/`, `templates/`, `.git/`, or `.packages/`.
- Validate generated output: `python3 tests/check_site.py [output-dir]` (defaults to `public/`).
- Focused post index refresh: `emacs -Q --script generate-blog-page.el` regenerates `content/blog.org` from `content/posts/*.org`.

## Generation Quirks
- Emacs package installs go into local `.packages/`, which is ignored; do not assume dependencies are in `~/.emacs.d`.
- `BLOG_SITE_URL` overrides the canonical origin used in page metadata (default `https://vidaem8bits.com`); assets always use root-relative URLs.
- `content/blog.org` is generated; edit post metadata or `templates/card.html` instead of hand-editing the post listing.
- Published posts need `#+TITLE:` and `#+DATE: <YYYY-MM-DD>`; `#+DESCRIPTION:` feeds the card excerpt and metadata, `#+SERIES:` adds a series badge to the card, article header and RSS `<category>` (and for `Boletim Bit por Bit`, hides `.article-cover` on the article detail page while keeping the cover on cards, OpenGraph and feeds), and `#+COVER: /blog/<slug>/...` is optional for OpenGraph images.
- `#+VIDEO: <YouTube URL or ID>` embeds the post's video (via `youtube-nocookie.com`) at the top of the article text; `tests/check_site.py` rejects any other iframe.
- `#+DRAFT: t` excludes a post from the listing and publication; files ending in `[video].org` are always treated as drafts. The build deletes stale HTML for draft pages.
- Post output paths come from the Org filename: `content/posts/foo.org` publishes to `public/blog/foo/index.html`; images beside the Org file are copied recursively into the matching `public/blog/foo/` tree.
- The build writes an RSS 2.0 feed to `/feed.xml` from `site-feed.el`: every published post, newest first, with the summary as `description` and the whole article as `content:encoded` (absolute URLs, diagrams replaced by their alt text and a link). Its links use `BLOG_SITE_URL`, so a preview feed points at the local server only when the build sets it. `tests/check_site.py` checks the feed.
- Analytics is loaded from `templates/base.html`.
- Post comments use giscus, backed by the Discussions of `mauricio-ms/mauricio-ms.github.io` (category "Comentários"), with one discussion per page path. The config is the `.giscus` element in `templates/article.html`; `assets/js/site.js` loads it and keeps it in the site's light/dark theme. giscus reads `giscus.json` (allowed origins) from the repo root on `master`, so changes to it apply only once pushed. Its iframe is injected at runtime, so `tests/check_site.py` never sees it.

## Deploy
- `.github/workflows/publish.yml` runs on pushes to `master` and deploys the checked-in `public/` folder to `gh-pages`.
- The workflow build steps are commented out, so source/content changes that affect the site must include regenerated `public/` output when publishing.
