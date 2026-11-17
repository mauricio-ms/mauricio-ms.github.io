---
name: post-from-video
description: Create a blog post from a Vida em 8 Bits YouTube video, using the narration transcript, cover and images in the channel repo (~/Personal/development/projects/canal). Use when the user asks to create, write or publish a post for a video.
---

# Post from a video

The blog is the companion site of the YouTube channel. A post made from a video
is the video's narration, kept verbatim, with the video embedded above it.

## 1. Gather the material

The channel repo is `~/Personal/development/projects/canal` (read-only from
ai-jail), one folder per video, `<N>-<slug>/`.

- **Transcript:** `<video>/00_content/transcript*.org`. Several
  `transcript-<n>-*.org` files mean several parts: ask whether they become one
  post or several. `00_content/` also holds other text (`transcript-annotated.org`,
  `post.md`, `linkedin-post.md`); the narration is `transcript.org`. Older videos
  predate this layout: search the repo for a distinctive sentence of the video
  (`grep -rIl`), and ask the user when nothing turns up.
- **Cover:** `<video>/0<n>_cover/` (older videos: `<video>/cover/`). These
  folders hold several versions, candidates and drafts. Ask which one to use
  unless the user named it; do not pick the newest file on your own.
- **Images:** `<video>/images/`, `<video>/drawings/` (Xournal++ `.xopp`,
  exportable with `xournalpp`) and `00_content/assets/` (mapped to transcript
  lines in `assets/README.md`). Prefer the author's own diagrams and generated
  images. Third-party images need their license (`description.org`,
  `licenses/`); ask before using them.
- **Date:** the day the video was posted on YouTube, never the day the post is
  written. `published/<YYYY-MM-DD>/` folders record it for some videos, not all.
  Ask the user when the video has no dated folder.
- **YouTube URL:** ask the user. YouTube is unreachable from ai-jail (yt-dlp and
  web fetches fail at the proxy) and the channel repo stores no video links.

## 2. Write the post

`content/posts/<slug>.org`, where the slug is the title lowercased, without
accents, words joined by hyphens (`por-que-computadores-so-entendem-0s-e-1s`).
Assets go in `content/posts/<slug>/` and are linked by bare name,
`[[file:rele.png]]`.

```org
#+TITLE: Por que computadores só entendem 0s e 1s?
#+DATE: <2025-12-12>
#+DESCRIPTION: One sentence; it becomes the card excerpt and page metadata.
#+COVER: /blog/<slug>/cover.png
#+VIDEO: https://youtu.be/fsUhCkr79Ys
```

`#+VIDEO:` takes a youtu.be, watch?v=, shorts or embed link, or a bare ID. The
article page embeds it (youtube-nocookie) at the top of the text, beside the
table of contents.

### The narration is verbatim

The user rejects edits to the narration, even corrections of real factual
errors. Keep the wording, numbers, informal style and typos exactly as in the
transcript. Check facts if useful, but report doubts (facts, spelling) in the
final message and apply only the fixes the user approves.

Only add structure:

- **Headings** (`*`) for the table of contents, when the transcript has none.
  Newer transcripts already have headings; keep them.
- **Code blocks** (`#+begin_src text`) around loose lines that Org would merge
  into one paragraph: worked examples, expressions, bit patterns. Keep their
  spacing.
- **Tables:**
  - give a transcript table a header row (`|---+---|` after its first row);
  - turn lists of pairs into tables, such as counting lists (`0: 0`, `1: 1`, …)
    or letters under their bytes;
  - keep alignments that depend on spacing (bit groups with digits under them)
    as code blocks.
  - Leave a blank line before and after every table.
- **Lists:** runs of one-item lines (`01 significa…`, `10 significa…`) become a
  `- ` list.
- **Images** with `#+CAPTION:` and `#+ATTR_HTML: :alt`, short and in Portuguese,
  describing only the image.

Drop the transcript's production lines: `#+OPTIONS`, `#+PROPERTY`, `#+TITLE` and
`# …` comments such as `# ASSET(…)` notes. Src block header arguments such as
`:tangle` are harmless; the build does not run Babel.

### Build it with a script

Hand edits drift. Copy `scripts/build_post.py` from this skill to `.scratch/`,
fill in its header and operations, and run it on the transcript:

```sh
python3 -I .scratch/build_post.py <transcript.org> content/posts/<slug>.org
python3 -I .claude/skills/post-from-video/scripts/check_narration.py <transcript.org> content/posts/<slug>.org
```

The check compares the prose of both files and prints every difference. Only
lines moved into code blocks, lists or tables, and approved fixes, may differ.

### Org pitfalls in this build

- Consecutive lines join into one paragraph.
- A line starting with `|` is a table, `* ` a heading, `#` a comment or
  keyword, `- ` a list item.
- `2^0` stays literal; sub- and superscripts are off.
- `=…=` is verbatim. Emphasis needs whitespace before its opening marker, so
  `P+E` and `sim/não` are safe.

## 3. Prepare the images

Keep files small, in the post folder:

- **Cover:** copy the chosen file as `cover.png` (or `.jpg`). Resize to
  1280x720 only when it is over about 500 KB. The article frame is 16:9, like a
  YouTube thumbnail, and cards are 1.9:1, so 16:9 covers show whole.
- **Diagrams from video frames:**
  `magick in.png -trim +repage -bordercolor white -border 40 -resize '900x>' -strip out.png`
- **Photos:** `magick in.jpg -strip -quality 85 out.jpg`

## 4. Check and preview

1. `BLOG_OUTPUT_DIR=.scratch/preview ./build.sh` regenerates `content/blog.org`
   and the site. Then run `python3 tests/check_site.py .scratch/preview`.
2. Inspect the post's HTML for stray markup: no `<del>`, only intended `<i>` and
   `<b>`, every `<img>`, the expected number of `<table>`, the `article-video`
   iframe.
3. Start the local preview as `CLAUDE.md` describes ("Local preview") and give
   the user the post URL.
4. In the final message, include:
   - the transcript path;
   - the cover and date used;
   - every doubt left unapplied.

Do not commit unless asked. A commit that publishes the post also needs a
`./build.sh` into `public/`, since the deploy publishes `public/` as checked in.
