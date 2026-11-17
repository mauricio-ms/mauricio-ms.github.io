# Claude Instructions

Use `AGENTS.md` for repository-specific agent instructions.

# Temporary files

Use `.scratch/` in the repository root for temporary work, including scratch
scripts, logs, and intermediate files. The folder is gitignored; keep its contents
out of commits.

Only create or save preview images and screenshots when the user explicitly asks
for them. Store requested previews in `.scratch/` so they can be opened directly
from the workspace. Do not automatically save previews for routine changes.

# YouTube channel

This blog is the companion site for the Vida em 8 Bits YouTube channel,
https://www.youtube.com/@vidaem8bits. The home hero (`templates/home.html`) and
the footer (`templates/footer.html`) link to it.

Video production files live outside this repo, in its own git repository at
`~/Personal/development/projects/canal`: one folder per video (Kdenlive
projects, footage, covers, descriptions), plus shared assets and scripts. See its
`CLAUDE.md` and `README.org` for details. When a post has a matching video, the
video script is kept here as `content/posts/<slug>[video].org`, which the build
never publishes, and the published post sets `#+VIDEO: <YouTube URL>` so the
article page embeds the video at the top of the post.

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
