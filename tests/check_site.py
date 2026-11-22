#!/usr/bin/env python3
"""Check actual published HTML, local assets, routes, Org heading links and the feed."""
import os
import re
import sys
import xml.etree.ElementTree as ET
from email.utils import parsedate_to_datetime
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urljoin, urlsplit

REPO = Path(__file__).resolve().parents[1]
OUTPUT = Path(sys.argv[1] if len(sys.argv) > 1 else REPO / "public").resolve()
ORIGIN = os.environ.get("BLOG_SITE_URL", "https://vidaem8bits.com").rstrip("/")
YOUTUBE_EMBED = "https://www.youtube-nocookie.com/embed/"
FEED = "/feed.xml"
ATOM_LINK = "{http://www.w3.org/2005/Atom}link"
CONTENT = "{http://purl.org/rss/1.0/modules/content/}encoded"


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
    return sorted(posts, reverse=True)


def check_feed(route, posts, pages):
    """Check the RSS feed against the published posts, newest first."""
    path = OUTPUT / route.lstrip("/")
    if not path.is_file():
        return [f"Missing feed: {route}"]
    try:
        channel = ET.parse(path).getroot().find("channel")
    except ET.ParseError as error:
        return [f"{route}: invalid XML: {error}"]
    errors = []
    self_link = channel.find(ATOM_LINK)
    if self_link is None or self_link.get("href") != ORIGIN + route:
        errors.append(f"{route}: missing or wrong atom:link self")
    items = channel.findall("item")
    if [item.findtext("link") for item in items] != [ORIGIN + post for _, post in posts]:
        errors.append(f"{route}: item list/order differs from published inventory")
    dates = {ORIGIN + post: date for date, post in posts}
    for item in items:
        link = item.findtext("link")
        if item.findtext("guid") != link:
            errors.append(f"{route}: guid differs from link {link}")
        try:
            published = parsedate_to_datetime(item.findtext("pubDate")).date().isoformat()
        except (TypeError, ValueError):
            published = None
        if published != dates.get(link):
            errors.append(f"{route}: wrong pubDate for {link}")
        content = item.findtext(CONTENT)
        if not content:
            errors.append(f"{route}: content:encoded missing in {link}")
        elif re.search(r"<[^>]*\sid=", content):
            errors.append(f"{route}: id attribute (random per build) in {link}")
        for html in (item.findtext("description"), content):
            if not html:
                continue
            if re.search(r"<(svg|iframe|script)\b", html):
                errors.append(f"{route}: svg, iframe or script in {link}")
            for reference in Page(html).references:
                if not urlsplit(reference).scheme:
                    errors.append(f"{route}: relative URL {reference} in {link}")
                    continue
                result = local_target(reference, "/")
                if result is None:
                    continue
                target, fragment = result
                if not target.is_file():
                    errors.append(f"{route}: missing {reference} in {link}")
                elif fragment and target in pages and fragment not in pages[target].ids:
                    errors.append(f"{route}: missing anchor {reference} in {link}")
    return errors


def main():
    if not OUTPUT.is_dir():
        raise SystemExit(f"Output directory does not exist: {OUTPUT}")
    errors = []
    dated = published_posts()
    posts = [route for _, route in dated]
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
    errors.extend(check_feed(FEED, dated, pages))
    if errors:
        print("\n".join(errors))
        raise SystemExit(1)
    print(f"PASS: {len(routes)} routes, {len(posts)} articles, local assets, heading anchors and feed")


if __name__ == "__main__":
    main()
