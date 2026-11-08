#!/bin/sh
set -eu
BLOG_ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$BLOG_ROOT"
# Use a fresh BLOG_OUTPUT_DIR for an isolated preview. Never delete an arbitrary output path.
emacs -Q --script generate-blog-page.el
emacs -Q --script build-site.el
