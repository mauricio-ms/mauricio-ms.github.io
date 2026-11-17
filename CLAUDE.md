# Claude Instructions

Use `AGENTS.md` for repository-specific agent instructions.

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

# YouTube channel

This blog is the companion site for the Vida em 8 Bits YouTube channel,
https://www.youtube.com/@vidaem8bits. The home hero (`templates/home.html`) and
the footer (`templates/footer.html`) link to it. Video production files live in
a separate git repository, `~/Personal/development/projects/canal`.

To create a post from a video, use the `post-from-video` skill
(`.claude/skills/post-from-video/`).

# Linking posts

Cite the blog's other posts wherever a post mentions their subject, such as a
previous video or a concept another post explains, in every post, not only
those made from videos. Link the mention itself with a relative Org link,
`[[../<slug>/][texto]]`; `tests/check_site.py` fails on links whose target
does not exist. List the links you added in the final message.

# Local preview

Whenever the user asks to create a post or to change one or more posts, finish by
starting the site locally so they can test it, and give them the URL of each
affected post (`http://127.0.0.1:8765/blog/<slug>/`):

```sh
BLOG_OUTPUT_DIR=.scratch/preview ./build.sh
python3 -m http.server 8765 --bind 127.0.0.1 --directory .scratch/preview
```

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
`python3 -m http.server` command.
