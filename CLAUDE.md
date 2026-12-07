# Claude Instructions

Use `AGENTS.md` for repository-specific agent instructions.

Guidance that is not tied to one skill belongs in this file, not in a skill, so
every task can use it. A skill keeps only its own workflow and points here for
the rest. When a skill gains a rule that also applies outside it, move the rule
here.

# Temporary files

Use `.scratch/` in the repository root for temporary work, including scratch
scripts, logs, and intermediate files. The folder is gitignored; keep its contents
out of commits.

Only create or save preview images and screenshots when the user explicitly asks
for them. Store requested previews in `.scratch/` so they can be opened directly
from the workspace. Do not automatically save previews for routine changes.

Anything temporary meant for the user to look at or choose from, such as cover
options, drafts or previews, also goes in `.scratch/`, never in a system temp
directory or the session scratchpad. Give the user the paths.

# Memories

A memory is a handoff note that lets a later session pick up unfinished work.
In this repository, "create a memory" (or "save where we are") means writing
`.scratch/memories/<slug>.md`, not Claude Code's built-in memory. The slug names
the task (`post-o-ataque-da-coldcard.md`). If a memory for the task exists,
update it instead of starting another.

Write it so a session with no context can resume without asking again what was
already decided. Use repo-relative paths, quote the user's decisions, and keep
only what the files and git history do not show. Scratch artifacts the work
depends on need the script or command that regenerates them, saved in
`.scratch/`.

```markdown
# <Task>

Status: in progress | waiting on the user | done
Updated: <YYYY-MM-DD>
Skill: <skill in use, if any>

## Goal
What the finished work is, in one or two sentences.

## Decisions
What the user chose, quoted when useful, so it is not asked again.

## State
What exists now: files created or changed, what is uncommitted, scratch
artifacts and the commands that rebuild them, and the last checks run.

## Waiting on the user
Each open question, with the options already shown.

## Next steps
Ordered and concrete; each step names the file or command.

## Notes
Doubts, pitfalls, and anything a new session would otherwise rediscover.
```

To continue from a memory, read it; when the user names none, list
`.scratch/memories/` and ask if more than one is unfinished. Check that its
State still holds (`git status`, the listed files), then resume from "Waiting on
the user" (ask those questions again) or "Next steps". Keep the file updated as
the work moves, and delete it once the work is committed or dropped.

# YouTube channel

This blog is the companion site for the Vida em 8 Bits YouTube channel,
https://www.youtube.com/@vidaem8bits. The home hero (`templates/home.html`) and
the footer (`templates/footer.html`) link to it. Long technical video files live
in `~/Personal/development/projects/canal`, and short *Boletim Bit por Bit*
episodes live in `~/development/projects/vida-em-8-bits-news`.

To create a post from a video, use the `post-from-video` skill
(`.claude/skills/post-from-video/`).

# Writing posts

A post is `content/posts/<slug>.org`, where the slug is the title lowercased,
without accents, words joined by hyphens
(`por-que-computadores-so-entendem-0s-e-1s`). Its assets go in
`content/posts/<slug>/` and are linked by bare name, `[[file:rele.png]]`.

```org
#+TITLE: Por que computadores só entendem 0s e 1s?
#+DATE: <2025-12-12>
#+SERIES: Boletim Bit por Bit
#+DESCRIPTION: One sentence; it becomes the card excerpt and page metadata.
#+COVER: /blog/<slug>/cover.png
#+VIDEO: https://youtu.be/fsUhCkr79Ys
```

`#+SERIES:` is optional; when set, the post card and article masthead show a
series badge (and the RSS feeds emit `<category>`). `#+VIDEO:` is optional. It takes a youtu.be, watch?v=, shorts or embed link, or
a bare ID, and the article page embeds it (youtube-nocookie) at the top of the
text, beside the table of contents.

## Fixing the author's text

Typos and grammar errors are fixed, but only after the user confirms them: list
every fix as `from → to` (`ínicio` → `início`, `destinada à funções` →
`destinada a funções`) and apply only the confirmed ones. Check facts if useful,
but report doubts about facts and code without changing them unless the user
asks.

## Linking posts

Cite the blog's other posts wherever a post mentions their subject, such as a
previous video or a concept another post explains. Link the mention itself with
a relative Org link, `[[../<slug>/][texto]]`; `tests/check_site.py` fails on
links whose target does not exist. List the links you added in the final
message.

## Org pitfalls in this build

- Consecutive lines join into one paragraph.
- A line starting with `|` is a table, `* ` a heading, `#` a comment or
  keyword, `- ` a list item.
- `2^0` stays literal; sub- and superscripts are off.
- `=…=` is verbatim. Emphasis needs whitespace before its opening marker, so
  `P+E` and `sim/não` are safe.
- Src blocks keep their indentation (`org-src-preserve-indentation`), and the
  build does not run Babel.

## Images

Keep files small, in the post folder. Give each image a `#+CAPTION:` and an
`#+ATTR_HTML: :alt`, short and in Portuguese, describing only the image.
Photos: `magick in.jpg -strip -quality 85 out.jpg`.

Diagrams are drawn as inline SVG, not pasted as frames or screenshots, so they
follow the light/dark theme. Each one is an `#+begin_export html` block holding
`<div class="figure"><div class="diagram"><svg class="dg">…</svg></div><p>caption</p></div>`,
styled by the `.dg` classes in `assets/css/site.css` (`box`, `wire`, `tip`,
`mark`, `lbl`, `acc`, `math`). Give the svg its natural `width` and `height`, a
`min-width` when it is wider than about 400 px (phones then scroll it),
`role="img"` and a `<title>` with the alt text. Number the captions by hand
(`<span class="figure-number">Figura N: </span>`): Org numbers only its own
images, so a post that mixes both gets duplicate numbers.

## Covers

The cover is `cover.png` (or `.jpg`) in the post folder. The article frame is
16:9, so a 16:9 cover shows whole there. The home cards are 1.9:1 and zoom 2.5%
on hover, which cuts about 16 px off the top and bottom of a 640x360 drawing
(48 px at 1920x1080); keep text clear of those strips. Resize to 1280x720 when
a cover is over about 500 KB.

A new cover is designed from the post's content, in a style that fits its
subject. Do not copy the style of another post's cover: the home page shows the
covers side by side, and a repeated style makes the grid monotonous. Look at the
existing `content/posts/*/cover.*` first. Propose three or four distinct ideas,
in words with a rough sketch, and let the user choose. The user may pick one, or
ask to render a few of them in `.scratch/covers/` to compare. Do not install a
cover before the user chooses.

Keep to the blog's 8-bit identity: pixel font, the site palette
(`assets/css/site.css`), the banner's yellow, and the pixel avatar
(`assets/img/vida-em-8-bits-me.piskel`, a 32x32 PNG in base64 inside the JSON).
Draw with ImageMagick at 640x360 with `+antialias` and scale 3x with
`-sample 300%`, which keeps every pixel crisp. Pillow is not installed. The
channel's pixel font, Press Start 2P, is not installed either, and Google Fonts
and GitHub fail at the ai-jail proxy, but npm works:

```sh
mkdir -p .scratch/fonts && curl -sSL https://registry.npmjs.org/@fontsource/press-start-2p/-/press-start-2p-5.3.0.tgz \
  | tar -xz -C .scratch/fonts --strip-components=2 package/files/press-start-2p-latin-400-normal.woff
```

Its accented capitals render as lowercase (`Í` looks like `í`). With
`-gravity`, `-annotate` aligns each string by its own top, so glyphs placed one
by one need `+gravity` and a baseline `y`.

## Checking a post

1. `BLOG_OUTPUT_DIR=.scratch/preview ./build.sh` regenerates `content/blog.org`
   and the site. Then run `python3 tests/check_site.py .scratch/preview`.
2. Inspect the post's HTML for stray markup: no `<del>`, only intended `<i>` and
   `<b>`, every `<img>` and `<svg class="dg">`, the expected number of `<table>`, and the
   `article-video` iframe when the post has `#+VIDEO:`.
3. Start the local preview (below) and give the user each post's URL.

Do not commit unless asked. A commit that publishes a post also needs a
`./build.sh` into `public/`, since the deploy publishes `public/` as checked in.
That build also rewrites the other posts' pages, whose generated anchor IDs
change on every build; commit them with the post.

# Local preview

Whenever the user asks to create a post or to change one or more posts, finish by
starting the site locally so they can test it, and give them the URL of each
affected post (`http://127.0.0.1:8765/blog/<slug>/`):

```sh
BLOG_OUTPUT_DIR=.scratch/preview ./build.sh
python3 serve.py .scratch/preview
```

`serve.py` answers a missing path with the site's `404.html` and status 404,
like GitHub Pages; `python3 -m http.server` shows its own error page instead.

Run the server in the background. If it is already running on port 8765, just
rebuild; the server picks up the new files.

Claude Code runs inside ai-jail, which gives the session its own network with
only a loopback interface. The user's browser reaches the server only when
ai-jail publishes port 8765: `publish_ports = [8765]` in the project `.ai-jail`
(honored only because `~/.ai-jail` lists this repo under `trust_project_config`,
and kept only with `no_save_config = true`, since auto-save strips published
ports) or `--publish-port 8765` on the command line. A running
`ai-jail-landlock --publish-bridge 8765` process means the port is published. Without it, rebuild anyway and
ask the user to serve `.scratch/preview` from a host terminal with the same
`python3 serve.py` command.
