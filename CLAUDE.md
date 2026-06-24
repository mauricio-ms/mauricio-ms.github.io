# Claude Instructions

Use `AGENTS.md` for repository-specific agent instructions.

# Temporary files

Use `.scratch/` in the repository root for temporary work, including scratch
scripts, logs, and intermediate files. The folder is gitignored; keep its contents
out of commits.

Only create or save preview images and screenshots when the user explicitly asks
for them. Store requested previews in `.scratch/` so they can be opened directly
from the workspace. Do not automatically save previews for routine changes.
