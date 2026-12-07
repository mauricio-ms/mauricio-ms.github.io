---
name: post-from-video
description: Create a blog post from a Vida em 8 Bits YouTube video — either a long technical video (~/Personal/development/projects/canal) or a short Boletim Bit por Bit episode (~/development/projects/vida-em-8-bits-news) — and add the video to it once it is on YouTube. Use when the user asks to create, write or publish a post for a video, or sends the YouTube link of a video whose post is already published.
---

# Post from a video

The blog is the companion site of the YouTube channel. A post made from a video
is the video's narration, kept verbatim, with the video embedded above it.

The post goes live before the video: the video's YouTube description links to
the post, so the post must exist first, and the video URL does not exist yet.
Publish without the video (step 5), then add it when the user sends the link
(step 6).

This skill covers what is particular to videos. `CLAUDE.md` ("Writing posts")
has what applies to every post: the file and header, fixing the author's text,
links to other posts, Org pitfalls, images, covers and checks.

## 1. Gather the material

Videos come from two repositories:

- **Long technical videos:** `~/Personal/development/projects/canal` (read-only from ai-jail), one folder per video, `<N>-<slug>/`.
- **Short news/tech videos (*Boletim Bit por Bit*):** `~/development/projects/vida-em-8-bits-news`, one folder per episode, `episodes/<YYYY-MM-DD>-<slug>/`.

For `canal`:
- **Transcript:** `<video>/00_content/transcript*.org`. Several
  `transcript-<n>-*.org` files mean several parts: ask whether they become one
  post or several. `00_content/` also holds other text (`transcript-annotated.org`,
  `post.md`, `linkedin-post.md`); the narration is `transcript.org`. Older videos
  predate this layout: search the repo for a distinctive sentence of the video
  (`grep -rIl`), and ask the user when nothing turns up.
- **Cover:** `<video>/0<n>_cover/` (older videos: `<video>/cover/`). These
  folders hold several versions, candidates and drafts. Ask which one to use
  unless the user named it; do not pick the newest file on your own. A folder
  with a single version holds only the YouTube thumbnail: do not reuse it, make
  a new cover (`CLAUDE.md`, "Covers").
- **Images:** `<video>/images/`, `<video>/drawings/` (Xournal++ `.xopp`,
  exportable with `xournalpp`) and `00_content/assets/` (mapped to transcript
  lines in `assets/README.md`). Prefer the author's own diagrams and generated
  images. Third-party images need their license (`description.org`,
  `licenses/`); ask before using them.
- **Date:** the day the video goes up on YouTube, never the day the post is
  written. `published/<YYYY-MM-DD>/` folders record it for some videos, not all.
  Ask the user when the video has no dated folder.

For `vida-em-8-bits-news` (*Boletim Bit por Bit*):
- **Series keyword:** set `#+SERIES: Boletim Bit por Bit` in the post header so
  the card and article masthead show the series badge.
- **Transcript:** `episodes/<ep>/01_script/transcript.org` (delivery cues like
  `[DIDÁTICO]` / `[RÁPIDO]` and `#+BEGIN_COMMENT` blocks are stripped by
  `build_post.py`, and production headings like `* Vinheta` can be dropped while
  keeping the verbatim sentence).
- **Visuals & sources:** `03_vstudio/*.vstudio/project.json` lists the actual
  `@draw-*` diagrams and `@code-terminal` snippets used in the video;
  `05_publish/youtube.md` holds the title, chapters and curated links to append
  as `* Fontes e referências`.
- **Cover:** `04_cover/` holds the 3 YouTube A/B covers. Ask the user which
  cover to reuse (or copy the chosen one as `cover.jpg`, including image
  credits in `* Fontes e referências` when applicable). For `Boletim Bit por
  Bit`, `build-site.el` uses `#+COVER:` only on listing cards, OpenGraph and
  feeds, omitting `.article-cover` on the article detail page (where the
  embedded video already shows its thumbnail).
- **YouTube description backlink:** update `05_publish/youtube.md` with the
  post's public URL (`https://vidaem8bits.com/blog/<slug>/`) so the link is
  ready when uploading the video.
- **Date:** confirm the YouTube publication date with the user (often the date
  spoken in the vinheta, not the dossier folder date).

- **YouTube URL:** usually there is none yet, so do not wait for it: the post
  is published without `#+VIDEO:` (step 5). If the video is already up, ask for
  the link. YouTube is unreachable from ai-jail (yt-dlp and web fetches fail at
  the proxy) and neither video repo stores video links.

## 2. Write the post

### The narration is verbatim

The user rejects edits to the narration, even corrections of real factual
errors. Keep the wording, numbers and informal style exactly as in the
transcript. The only changes to the prose are the fixes the user confirms and
links to other posts (`CLAUDE.md`), both applied through `APPROVED_FIXES`.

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
- **Images** from the video's material.

Drop the transcript's production lines: `#+OPTIONS`, `#+PROPERTY`, `#+TITLE`,
`#+DATE`, `#+BEGIN_COMMENT`/`#+END_COMMENT` blocks, standalone voice-delivery
cues (`[DIDÁTICO]`, `[RÁPIDO]`, etc.), and `# …` comments such as `# ASSET(…)`
notes. Src block header arguments such as `:tangle` are harmless.

### Build it with a script

Hand edits drift. Copy `scripts/build_post.py` from this skill to `.scratch/`,
fill in its header and operations, and run it on the transcript:

```sh
python3 -I .scratch/build_post.py <transcript.org> content/posts/<slug>.org
python3 -I .claude/skills/post-from-video/scripts/check_narration.py <transcript.org> content/posts/<slug>.org
```

The check compares the prose of both files and prints every difference. Only
lines moved into code blocks, lists or tables, confirmed fixes and links may
differ.

## 3. Prepare the images

- **Chosen cover:** copy it as `cover.png` (or `.jpg`), sized as `CLAUDE.md`
  ("Covers") says.
- **The video's diagrams:** redraw them as inline SVG (`CLAUDE.md`, "Images")
  instead of using frames of the video. Keep the video's layout, labels and
  arrows and change only the style; the user rejected a redesign: "i want it
  similar just changed in style". Find each drawing in the export
  (`*_vstudio/output.mp4`, by the `@draw-board` times in `project.json`) and
  copy its structure.

## 4. Check and preview

Check the post and start the preview as `CLAUDE.md` ("Checking a post")
describes. In the final message, include:

- the transcript path;
- the cover and date used;
- the typo and grammar fixes, as a `from → to` list to confirm (or, once
  confirmed, applied);
- the links added to other posts;
- every doubt left unapplied.

## 5. Publish without the video

When the user asks to publish, follow `CLAUDE.md` ("Checking a post"): a
`./build.sh` into `public/`, then commit the post, its folder,
`content/blog.org` and `public/`. Give the user the post's public URL,
`https://vidaem8bits.com/blog/<slug>/`, for the YouTube description.

From here on the committed post is the source: the build script in `.scratch/`
was only for the first draft and may be gone.

## 6. Add the video

When the user sends the YouTube link of a published post:

1. Add `#+VIDEO: <link>` to the post's header, after `#+COVER:`. Change nothing
   else in the post.
2. Rebuild the preview and run the checks in `CLAUDE.md`; the post's HTML must
   now have the `article-video` iframe with the right video ID.
3. Give the user the preview URL, and commit (with a `./build.sh` into
   `public/`) when asked.
