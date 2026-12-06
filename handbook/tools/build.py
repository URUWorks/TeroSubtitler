#!/usr/bin/env python3
"""Build the Tero Subtitler Handbook web page from the Markdown sources.

    pip install markdown
    python3 handbook/tools/build.py            # writes handbook/dist/
    python3 handbook/tools/build.py --check    # only report problems

Every folder in handbook/ that holds a handbook.md is a language
(en/, es/, it/, ...). The output is one self-contained page,
dist/index.html, with all languages and the language selector, plus a small
dist/<lang>/index.html for each language that opens the page in that language
(so handbook.uruworks.net/es/ works).

Missing pages or interface texts in a translation fall back to English, so a
partial translation can be published while it is being finished.
"""
import argparse, base64, html, json, os, re, sys

try:
    import markdown
except ImportError:
    sys.exit("This script needs the Python 'markdown' package: pip install markdown")

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BASE_LANG = "en"
warnings = []


def warn(msg):
    warnings.append(msg)


# ---------------------------------------------------------------- parsing

def read_source(code):
    path = os.path.join(ROOT, code, "handbook.md")
    text = open(path, encoding="utf-8").read().replace("\r\n", "\n")
    m = re.match(r"---\n(.*?)\n---\n", text, re.S)
    if not m:
        sys.exit(f"{code}/handbook.md: the file must start with the --- settings block")
    meta = {}
    for n, line in enumerate(m.group(1).split("\n"), 2):
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        if ":" not in line:
            warn(f"{code}/handbook.md line {n}: expected 'key: value', got {line!r}")
            continue
        k, v = line.split(":", 1)
        meta[k.strip()] = v.strip()
    body = text[m.end():]
    pages, cur = {}, None
    for line in body.split("\n"):
        h = re.match(r"# (.+?)\s*\{#([\w-]+)\}\s*$", line)
        if h:
            cur = h.group(2)
            if cur in pages:
                warn(f"{code}: page #{cur} appears twice")
            pages[cur] = {"title": h.group(1), "md": []}
        elif line.startswith("# "):
            warn(f"{code}: page heading without an id: {line!r} (add {{#page-id}} at the end)")
        elif cur:
            pages[cur]["md"].append(line)
    return meta, pages


def md_to_html(text):
    return markdown.markdown(text, extensions=["tables", "attr_list"], output_format="html")


def inline_html(text):
    out = md_to_html(text)
    return re.sub(r"^<p>(.*)</p>$", r"\1", out, flags=re.S)


FIG = ('<figure class="shot"><button class="zoom" type="button" aria-label="{zoom}">'
       '<img src="@@IMG:{name}@@" alt="{alt}" loading="lazy"></button><figcaption>{cap}</figcaption></figure>')


def render_page(code, slug, src, images, zoom="Enlarge screenshot"):
    body = "\n".join(src["md"]).strip("\n")
    out = md_to_html(body)
    # sections: ## Heading {#id}  ->  <h3 id="page--id">
    def head(m):
        return f'<h3 id="{slug}--{m.group(1)}">{m.group(2)}</h3>'
    out = re.sub(r'<h2 id="([\w-]+)">(.*?)</h2>', head, out)
    if re.search(r"<h2>", out):
        warn(f"{code} #{slug}: a ## heading has no {{#id}}; add one (copy it from the English file)")
        out = out.replace("<h2>", "<h3>").replace("</h2>", "</h3>")
    if re.search(r"<h[1456]", out):
        warn(f"{code} #{slug}: use only # for pages and ## for sections")

    # screenshots: a paragraph holding only an image becomes a figure with caption
    def fig(m):
        attrs = dict(re.findall(r'(\w+)="([^"]*)"', m.group(1)))
        src_ = attrs.get("src", "")
        name = os.path.splitext(os.path.basename(src_))[0]
        if not os.path.exists(os.path.join(ROOT, "images", name + ".png")):
            warn(f"{code} #{slug}: image not found: {src_}")
        images.add(name)
        alt = attrs.get("alt", "")
        return FIG.format(name=name, alt=alt, cap=alt, zoom=html.escape(zoom))
    out = re.sub(r"<p><img ([^>]*?)\s*/?></p>", fig, out)
    # tables scroll sideways on small screens
    out = re.sub(r"<table>", '<div class="table-wrap"><table>', out)
    out = re.sub(r"</table>", "</table></div>", out)
    # links to other sites open in a new tab
    out = re.sub(r'<a href="(https?://[^"]+)">', r'<a href="\1" target="_blank" rel="noopener">', out)
    return out


def plain(s):
    s = re.sub(r"<[^>]+>", " ", s)
    return re.sub(r"\s+", " ", html.unescape(s)).strip()


def page_record(code, slug, num, group_name, kind, title, body_html):
    first = re.search(r"<p>(.*?)</p>", body_html, re.S)
    ftxt = re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", "", first.group(1)))).strip() if first else ""
    m = re.match(r"^(.*?[.!?])(?=\s|$)", ftxt, re.S)
    summary = m.group(1) if m else ftxt
    toc = [[m.group(1), plain(m.group(2))] for m in re.finditer(r'<h3 id="([^"]+)">(.*?)</h3>', body_html)]
    sections = []
    parts = re.split(r'(?=<h3 id=")', body_html)
    for part in parts:
        hm = re.match(r'<h3 id="([^"]+)">(.*?)</h3>', part)
        text = re.sub(r"<figure.*?</figure>", " ", part, flags=re.S)  # captions are not searched
        sections.append({"id": hm.group(1) if hm else "", "t": plain(hm.group(2)) if hm else "", "x": plain(text)})
    return {"slug": slug, "num": num, "title": plain(title) if "<" in title else html.unescape(title),
            "group": group_name, "kind": kind, "summary": summary, "html": body_html,
            "toc": toc, "sections": sections}


# ---------------------------------------------------------------- build

def build_lang(code, structure, base, images):
    meta, src = read_source(code)
    bmeta, bsrc = base if base else (meta, src)
    if code != BASE_LANG:
        for k in bmeta:
            if k not in meta:
                warn(f"{code}: missing setting '{k}' (English text used)")
        for slug in src:
            if slug not in bsrc:
                warn(f"{code}: page #{slug} is not in the English handbook and was skipped")
    get = lambda k: meta.get(k, bmeta.get(k, ""))
    ui = {k[3:]: get(k) for k in bmeta if k.startswith("ui.")}
    groups, pages, num = [], [], 0
    for g in structure["groups"]:
        gname = get("group." + g["id"])
        groups.append({"name": gname, "pages": g["pages"], "kind": g["kind"]})
        for slug in g["pages"]:
            if g["kind"] == "chapter":
                num += 1
            p = src.get(slug)
            if p is None:
                if code != BASE_LANG:
                    warn(f"{code}: page #{slug} not translated yet (English shown)")
                p = bsrc.get(slug)
                if p is None:
                    sys.exit(f"{BASE_LANG}/handbook.md has no page #{slug} (listed in structure.json)")
                body = render_page(BASE_LANG, slug, p, images, ui.get("zoom", ""))
            else:
                body = render_page(code, slug, p, images, ui.get("zoom", ""))
                if code != BASE_LANG and slug in bsrc:
                    ids = lambda h: re.findall(r'<h3 id="([^"]+)"', h)
                    want = ids(render_page(BASE_LANG, slug, bsrc[slug], set()))
                    have = ids(body)
                    if want != have:
                        warn(f"{code} #{slug}: section ids differ from English "
                             f"(missing: {sorted(set(want) - set(have))}, extra: {sorted(set(have) - set(want))})")
            pages.append(page_record(code, slug, num if g["kind"] == "chapter" else "", gname,
                                     g["kind"], p["title"], body))
    return {"name": get("language") or code, "pages": pages, "groups": groups,
            "lead": "<p>" + inline_html(get("lead")) + "</p>", "ui": ui}, (meta, src)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--check", action="store_true", help="only report problems, write nothing")
    ap.add_argument("--out", default=os.path.join(ROOT, "dist"), help="output folder (default handbook/dist)")
    ap.add_argument("--only", help="comma-separated language codes to include (default: all)")
    args = ap.parse_args()

    structure = json.load(open(os.path.join(ROOT, "structure.json"), encoding="utf-8"))
    codes = sorted(d for d in os.listdir(ROOT)
                   if os.path.isfile(os.path.join(ROOT, d, "handbook.md")))
    if BASE_LANG not in codes:
        sys.exit("handbook/en/handbook.md is missing")
    if args.only:
        keep = set(args.only.split(",")) | {BASE_LANG}
        codes = [c for c in codes if c in keep]
    codes.remove(BASE_LANG)
    codes = [BASE_LANG] + codes

    images, langs = set(), {}
    langs[BASE_LANG], base = build_lang(BASE_LANG, structure, None, images)
    for c in codes[1:]:
        langs[c], _ = build_lang(c, structure, base, images)

    hero = structure.get("hero", "main")
    images.add(hero)
    imgs = {}
    for name in sorted(images):
        p = os.path.join(ROOT, "images", name + ".png")
        if os.path.exists(p):
            imgs[name] = "data:image/png;base64," + base64.b64encode(open(p, "rb").read()).decode()
    data = {"langs": langs, "hero": f"@@IMG:{hero}@@", "imgs": imgs}

    for w in warnings:
        print("warning:", w)
    print(f"{len(codes)} language(s): {', '.join(codes)}; {len(imgs)} images; {len(warnings)} warning(s)")
    if args.check:
        return

    tpl = open(os.path.join(ROOT, "template", "handbook.html"), encoding="utf-8").read()
    js = json.dumps(data, ensure_ascii=False, separators=(", ", ": ")).replace("</", "<\\/")
    page = tpl.replace("/*@@DATA@@*/null", js, 1)
    os.makedirs(args.out, exist_ok=True)
    with open(os.path.join(args.out, "index.html"), "w", encoding="utf-8") as f:
        f.write(page)
    for c in codes:
        os.makedirs(os.path.join(args.out, c), exist_ok=True)
        with open(os.path.join(args.out, c, "index.html"), "w", encoding="utf-8") as f:
            f.write(f'<!doctype html><meta charset="utf-8"><title>{html.escape(langs[c]["ui"].get("title", ""))}</title>'
                    f'<meta http-equiv="refresh" content="0; url=../?lang={c}">'
                    f'<script>location.replace("../?lang={c}" + location.hash);</script>'
                    f'<a href="../?lang={c}">{html.escape(langs[c]["name"])}</a>\n')
    print("written:", os.path.join(args.out, "index.html"))


if __name__ == "__main__":
    main()
