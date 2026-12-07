#!/usr/bin/env python3
"""Build a blog post from a video transcript without touching the narration.

Copy to .scratch/, fill in HEADER, APPROVED_FIXES and build(), then run:

    python3 -I .scratch/build_post.py <transcript.org> content/posts/<slug>.org

Every operation finds its place by the start of a transcript line and fails
when that start is missing or not unique.
"""
import re
import sys
from pathlib import Path

DIAGRAMS = Path(__file__).resolve().parent / "diagrams"  # the post's SVG files
FIGURE = "Figura {n}"  # placeholder, numbered in document order by render()

HEADER = """#+TITLE: TODO
#+DATE: <YYYY-MM-DD>
#+DESCRIPTION: TODO
#+COVER: /blog/TODO/cover.png
"""
# Optional for series posts (e.g. Boletim Bit por Bit):
# #+SERIES: Boletim Bit por Bit

# Fixes the user confirmed (typos, grammar) and links to other posts, as
# (old, new); each old text must occur once.
APPROVED_FIXES = []


def build(post):
    """Structural operations only. Examples from the 0s e 1s post:

    post.heading("Estamos acostumados a manipular números", "Sistemas de numeração")
    post.wrap("12 / 2 = 6, resto 0", 4)
    post.header_row("| AND |")
    post.pairs_table("  16: 20", ":", ("Decimal", "Octal"))
    post.as_list("01 significa", "10 significa", "11 significa", "00 não")
    post.image("Um relé consiste de um switch", "rele.png",
               "Um relé controlando uma lâmpada",
               "Diagrama de um relé com um switch e uma lâmpada")

    From the ColdCard post:

    post.figure("O conceito de entradas e saídas", "utxo.svg",
                "Bob paga 0,1 BTC para Alice com duas entradas e recebe o troco")
    post.dedent("  --- a/shared/seed.py")  # diff-mode needs the lines unindented
    """


class Post:
    def __init__(self, lines):
        self.lines = lines

    def find(self, prefix):
        hits = [i for i, line in enumerate(self.lines) if line.startswith(prefix)]
        assert len(hits) == 1, f"{prefix!r} matches lines {hits}"
        return hits[0]

    def drop_line(self, exact):
        """Remove the single line matching EXACT."""
        hits = [i for i, line in enumerate(self.lines) if line == exact]
        assert len(hits) == 1, f"{exact!r} matches lines {hits}"
        del self.lines[hits[0]]

    def insert_after(self, prefix, new_lines):
        """Insert NEW_LINES right after the line starting with PREFIX."""
        i = self.find(prefix) + 1
        self.lines[i:i] = new_lines

    def block(self, prefix):
        """Return the (begin, end) line indexes of the block holding PREFIX."""
        i = self.find(prefix)
        begin = max(j for j in range(i) if self.lines[j].lower().startswith("#+begin_"))
        end = next(j for j in range(i, len(self.lines))
                   if self.lines[j].lower().startswith("#+end_"))
        return begin, end

    def dedent(self, prefix):
        """Strip the common indentation of the block holding PREFIX."""
        begin, end = self.block(prefix)
        body = self.lines[begin + 1:end]
        cut = min(len(line) - len(line.lstrip(" ")) for line in body if line.strip())
        self.lines[begin + 1:end] = [line[cut:] for line in body]

    def wrap(self, prefix, count):
        """Put COUNT lines, from the one starting with PREFIX, in a text block."""
        i = self.find(prefix)
        block = self.lines[i:i + count]
        self.lines[i:i + count] = ["", "#+begin_src text", *block, "#+end_src", ""]

    def heading(self, prefix, title, level=1):
        i = self.find(prefix)
        self.lines[i:i] = ["", f"{'*' * level} {title}", ""]

    def header_row(self, prefix):
        """Mark the table row starting with PREFIX as the header."""
        i = self.find(prefix)
        columns = self.lines[i].strip().strip("|").count("|") + 1
        self.lines[i:i + 1] = ["", self.lines[i], "|" + "+".join(["---"] * columns) + "|"]

    def pairs_table(self, last_entry, sep, headers):
        """Turn the text block ending in LAST_ENTRY, made of `key SEP value`
        lines, into a table of HEADERS shown as two side-by-side halves."""
        end = self.find(last_entry)
        start = max(i for i in range(end) if self.lines[i].startswith("#+begin_src"))
        assert self.lines[end + 1] == "#+end_src", "LAST_ENTRY must end its block"
        entries = [tuple(part.strip() for part in line.split(sep, 1))
                   for line in self.lines[start + 1:end + 1]]
        half = (len(entries) + 1) // 2
        row = lambda cells: "| " + " | ".join(cells) + " |"
        rows = [row(headers * 2), "|" + "+".join(["---"] * len(headers) * 2) + "|"]
        for i in range(half):
            right = entries[i + half] if i + half < len(entries) else ("",) * len(headers)
            rows.append(row((*entries[i], *right)))
        self.lines[start:end + 2] = ["", *rows, ""]

    def table(self, prefix, count, rows):
        """Replace COUNT loose lines with ROWS (first row is the header).
        The cells must hold exactly the transcript's text."""
        i = self.find(prefix)
        row = lambda cells: "| " + " | ".join(cells) + " |"
        out = [row(rows[0]), "|" + "+".join(["---"] * len(rows[0])) + "|"]
        out += [row(cells) for cells in rows[1:]]
        self.lines[i:i + count] = ["", *out, ""]

    def as_list(self, *prefixes):
        for prefix in prefixes:
            i = self.find(prefix)
            self.lines[i] = "- " + self.lines[i]

    def figure(self, prefix, svg, caption):
        """Add the inline SVG in DIAGRAMS/SVG as a numbered figure after PREFIX,
        in the markup Org gives image figures (render() fills in the number).
        The svg's <title> is the alt text; see CLAUDE.md, "Images"."""
        i = self.find(prefix) + 1
        body = (DIAGRAMS / svg).read_text().rstrip("\n").split("\n")
        self.lines[i:i] = ["", "#+begin_export html", '<div class="figure">',
                           '<div class="diagram">', *body, "</div>",
                           f'<p><span class="figure-number">{FIGURE}: </span>{caption}</p>',
                           "</div>", "#+end_export", ""]

    def image(self, prefix, name, caption, alt, before=False):
        """Add an image after (or BEFORE) the line starting with PREFIX."""
        i = self.find(prefix) + (0 if before else 1)
        self.lines[i:i] = ["", f"#+CAPTION: {caption}", f"#+ATTR_HTML: :alt {alt}",
                           f"[[file:{name}]]", ""]

    def render(self):
        text = "\n".join(self.lines).strip("\n")
        assert FIGURE not in text or "[[file:" not in text, \
            "Org numbers its own images apart from the SVG figures: use one kind"
        count = iter(range(1, text.count(FIGURE) + 1))
        text = re.sub(re.escape(FIGURE), lambda _: f"Figura {next(count)}", text)
        return re.sub(r"\n{3,}", "\n\n", text) + "\n"


def load(path):
    text = Path(path).read_text()
    for old, new in APPROVED_FIXES:
        assert text.count(old) == 1, f"{old!r} must occur once"
        text = text.replace(old, new)
    lines, in_block, in_comment = [], False, False
    for line in text.rstrip("\n").split("\n"):
        stripped = line.strip()
        lower = stripped.lower()
        if lower == "#+begin_comment":
            in_comment = True
            continue
        if in_comment:
            if lower == "#+end_comment":
                in_comment = False
            continue
        if lower.startswith("#+begin_"):
            in_block = True
        elif lower.startswith("#+end_"):
            in_block = False
        elif not in_block and (
                lower.startswith(("#+options", "#+property", "#+title", "#+date"))
                or line == "#" or line.startswith("# ")
                or re.match(r"^\[[^\[\]]+\]$", stripped)):
            continue  # transcript production lines and delivery cues, not narration
        lines.append(line)
    return lines


def main():
    if len(sys.argv) != 3:
        raise SystemExit("usage: build_post.py <transcript.org> <post.org>")
    post = Post(load(sys.argv[1]))
    build(post)
    Path(sys.argv[2]).write_text(HEADER + "\n" + post.render())


if __name__ == "__main__":
    main()
