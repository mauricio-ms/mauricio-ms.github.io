#!/usr/bin/env python3
"""Check actual published HTML, local assets, routes, and Org heading links."""
import os
import re
import sys
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urljoin, urlsplit

REPO = Path(__file__).resolve().parents[1]
OUTPUT = Path(sys.argv[1] if len(sys.argv) > 1 else REPO / "public").resolve()
ORIGIN = os.environ.get("BLOG_SITE_URL", "https://vidaem8bits.com").rstrip("/")
YOUTUBE_EMBED = "https://www.youtube-nocookie.com/embed/"


class Page(HTMLParser):
    def __init__(self, text):
        super().__init__(convert_charrefs=True)
        self.ids = set()
        self.references = []
        self.h1 = 0
        self.main = 0
        self.lang = None
        self.canonical = None
        self.cards = []
        self.iframes = []
        self.feed(text)

    def handle_starttag(self, tag, attributes):
        attrs = dict(attributes)
        if attrs.get("id"):
            self.ids.add(attrs["id"])
        if attrs.get("name") and tag == "a":
            self.ids.add(attrs["name"])
        if tag == "html":
            self.lang = attrs.get("lang")
        self.h1 += tag == "h1"
        self.main += tag == "main"
        if tag == "iframe":
            self.iframes.append(attrs.get("src", ""))
        if tag == "link" and attrs.get("rel") == "canonical":
            self.canonical = attrs.get("href")
        if "post-card" in attrs.get("class", "").split():
            self.cards.append(attrs.get("href"))
        for key in ("href", "src"):
            if attrs.get(key):
                self.references.append(attrs[key])

    handle_startendtag = handle_starttag


def local_target(reference, base):
    parsed = urlsplit(reference)
    if parsed.scheme and parsed.scheme not in ("http", "https"):
        return None
    if parsed.netloc and parsed.netloc != urlsplit(ORIGIN).netloc:
        return None
    resolved = urlsplit(urljoin(base, reference))
    path = OUTPUT / unquote(resolved.path).lstrip("/")
    if resolved.path.endswith("/") or path.is_dir():
        path /= "index.html"
    return path, unquote(resolved.fragment)


def published_posts():
    posts = []
    for source in (REPO / "content/posts").glob("*.org"):
        text = source.read_text()
        draft = re.search(r"^#\+DRAFT:\s*(t|true|yes|1)\s*$", text, re.I | re.M)
        if draft or source.stem.endswith("[video]"):
            continue
        date = re.search(r"^#\+DATE:.*?(\d{4}-\d{2}-\d{2})", text, re.M)
        if not date:
            raise AssertionError(f"Published post lacks DATE: {source}")
        posts.append((date[1], f"/blog/{source.stem}/"))
    return [route for _, route in sorted(posts, reverse=True)]


def main():
    if not OUTPUT.is_dir():
        raise SystemExit(f"Output directory does not exist: {OUTPUT}")
    errors = []
    posts = published_posts()
    routes = ["/", "/blog/", "/404.html", *posts]
    pages = {path: Page(path.read_text()) for path in OUTPUT.rglob("*.html")}
    for route in routes:
        target, _ = local_target(route, "/")
        if target not in pages:
            errors.append(f"Missing route: {route}")
            continue
        page = pages[target]
        if page.lang != "pt-BR" or page.h1 != 1 or page.main != 1:
            errors.append(f"{route}: expected pt-BR, one H1 and one main")
        if page.canonical != ORIGIN + route:
            errors.append(f"{route}: incorrect canonical URL {page.canonical}")
        if any(not src.startswith(YOUTUBE_EMBED) for src in page.iframes):
            errors.append(f"{route}: unexpected mockup iframe")
        if route in ("/", "/blog/") and page.cards != posts:
            errors.append(f"{route}: article list/order differs from published inventory")
    for path, page in pages.items():
        relative = "/" + path.relative_to(OUTPUT).as_posix()
        if "[video]" in relative:
            errors.append(f"Draft was exported: {relative}")
        for reference in page.references:
            result = local_target(reference, relative)
            if result is None:
                continue
            target, fragment = result
            if not target.is_file():
                errors.append(f"{relative}: missing {reference}")
            elif fragment and target in pages and fragment not in pages[target].ids:
                errors.append(f"{relative}: missing anchor {reference}")
    stylesheets = set()
    for source, page in pages.items():
        base = "/" + source.relative_to(OUTPUT).as_posix()
        for reference in page.references:
            result = local_target(reference, base)
            if result and result[0].suffix == ".css" and result[0].is_file():
                stylesheets.add(result[0])
    for path in stylesheets:
        relative = "/" + path.relative_to(OUTPUT).as_posix()
        for reference in re.findall(r"url\(['\"]?([^)'\"\s]+)", path.read_text()):
            result = local_target(reference, relative)
            if result and not result[0].is_file():
                errors.append(f"{relative}: missing CSS asset {reference}")
    if errors:
        print("\n".join(errors))
        raise SystemExit(1)
    print(f"PASS: {len(routes)} routes, {len(posts)} articles, local assets and heading anchors")


if __name__ == "__main__":
    main()
