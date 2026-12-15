"""The API reference: a page for each built-in type and each module of the
standard library, with every public item, its signature and its docs, read
from the doc comments of the source.

Usage: python3 docs/api.py OUT_DIR BUILTINS

OUT_DIR is where the pages go (docs/book/api once the book is built), and
BUILTINS the declarations of the built-in types, zeru-editors'
server/src/builtins.zr.
"""

import html
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
STD = ROOT / "std"

BUILTIN_TYPES = {
    "Vec": ("Vec", "Vec<T>"),
    "String": ("String", "String"),
    "Str": ("str", "str"),
    "Slice": ("slice", "[T] and Array<T, N>"),
    "Int": ("integer", "Integers"),
    "Optional": ("optional", "T?"),
    "Result": ("result", "T!"),
}

MODULES = [
    "math",
    "fs",
    "os",
    "net",
    "term",
    "regex",
    "simd",
    "collections/hashmap",
    "collections/hashset",
    "collections/bitset",
    "collections/vecdeque",
    "collections/binary_heap",
]

KEYWORDS = {
    "fn", "pub", "var", "const", "struct", "enum", "trait", "impl", "import",
    "return", "if", "else", "while", "for", "in", "match", "default", "break",
    "continue", "self", "true", "false", "None", "Some", "Ok", "Err", "as",
}


class Item:
    """A documented declaration: its kind, name, signature as written and doc
    lines, and for a struct or enum the members inside it."""

    def __init__(self, kind, name, signature, doc):
        self.kind = kind
        self.name = name
        self.signature = signature
        self.doc = doc
        self.members = []


def parse(text, everything):
    """The items of a formatted .zr file: the public ones, or with
    `everything` all of them, as the built-ins declare theirs without `pub`."""
    lines = text.split("\n")
    items = []
    at = 0

    def take_doc(end, indent):
        doc = []
        k = end - 1
        while k >= 0 and lines[k].startswith(indent + "//"):
            doc.insert(0, lines[k][len(indent) + 2:].removeprefix(" "))
            k -= 1
        return doc

    def skip_body(start, indent):
        """The line after the body that opens on line `start`."""
        line = lines[start].rstrip()
        if line.endswith("{}") or line.endswith(";"):
            return start + 1
        k = start + 1
        while k < len(lines) and lines[k].rstrip() != indent + "}":
            k += 1
        return k + 1

    def signature(start, indent):
        """The declaration from line `start` up to its body, and its last line."""
        parts = []
        k = start
        while True:
            part = lines[k].strip()
            parts.append(part)
            if part.endswith("{") or part.endswith("{}") or part.endswith(";"):
                break
            k += 1
        joined = " ".join(parts)
        joined = re.sub(r"\(\s+", "(", joined)
        joined = re.sub(r",?\s*\)", ")", joined)
        joined = re.sub(r"\s*(\{\}?|;)$", "", joined)
        joined = re.sub(r"\s*=\s*.*$", "", joined) if joined.startswith(("pub const", "const")) else joined
        return joined.removeprefix("pub "), k

    def members(start, indent, kind):
        found = []
        k = start + 1
        inner = indent + "    "
        while k < len(lines) and lines[k].rstrip() != indent + "}":
            line = lines[k]
            stripped = line.strip()
            if not line.startswith(inner) or line.startswith(inner + " ") or stripped.startswith("//"):
                k += 1
                continue
            public = stripped.startswith("pub ")
            body = stripped.removeprefix("pub ")
            if body.startswith("fn ") and (public or everything):
                text, end = signature(k, inner)
                name = re.match(r"fn (\w+)", text).group(1)
                found.append(Item("method", name, text, take_doc(k, inner)))
                k = skip_body(end, inner)
                continue
            if kind == "struct" and re.match(r"\w+:", body):
                name = body.split(":")[0]
                found.append(Item("field", name, body.rstrip(","), take_doc(k, inner)))
            elif kind == "enum" and re.match(r"[A-Z]\w*", body):
                name = re.match(r"\w+", body).group(0)
                found.append(Item("variant", name, body.rstrip(","), take_doc(k, inner)))
            k += 1
        return found, k + 1

    while at < len(lines):
        line = lines[at]
        public = line.startswith("pub ")
        body = line.removeprefix("pub ")
        if not (public or everything) or line.startswith(" "):
            at += 1
            continue
        match = re.match(r"(fn|const|struct|enum) (\w+)", body)
        if not match or (not public and not everything):
            at += 1
            continue
        kind, name = match.groups()
        if name.startswith("__"):
            at += 1
            continue
        doc = take_doc(at, "")
        if kind in ("struct", "enum"):
            text = line.rstrip(" {").removeprefix("pub ")
            item = Item(kind, name, text, doc)
            item.members, at = members(at, "", kind)
        else:
            text, end = signature(at, "")
            item = Item(kind, name, text, doc)
            at = skip_body(end, "")
        items.append(item)
    return items


def highlight(code):
    """`code` as HTML with its keywords, strings, numbers and comments marked."""
    pattern = re.compile(
        r'(?P<comment>//[^\n]*)|(?P<string>"(?:\\.|[^"\\])*"|`[^`]*`|\'(?:\\.|[^\'\\])\')'
        r"|(?P<number>\b\d[\d_]*(?:\.\d+)?(?:[eE][+-]?\d+)?\b)|(?P<word>\b[A-Za-z_]\w*\b)"
    )
    out = []
    last = 0
    for found in pattern.finditer(code):
        out.append(html.escape(code[last:found.start()]))
        text = html.escape(found.group(0))
        if found.lastgroup == "word":
            word = found.group(0)
            if word in KEYWORDS:
                text = f'<span class="kw">{text}</span>'
            elif word[0].isupper():
                text = f'<span class="ty">{text}</span>'
        else:
            text = f'<span class="{found.lastgroup}">{text}</span>'
        out.append(text)
        last = found.end()
    out.append(html.escape(code[last:]))
    return "".join(out)


def inline(text):
    """Markdown inside a line: `code`, **bold** and [links](url)."""
    parts = re.split(r"(`[^`]*`)", text)
    out = []
    for part in parts:
        if part.startswith("`") and part.endswith("`") and len(part) > 1:
            out.append(f"<code>{html.escape(part[1:-1])}</code>")
            continue
        part = html.escape(part)
        part = re.sub(r"\*\*(.+?)\*\*", r"<strong>\1</strong>", part)
        part = re.sub(r"\[([^\]]+)\]\(([^)]+)\)", r'<a href="\2">\1</a>', part)
        out.append(part)
    return "".join(out)


def markdown(lines):
    """The doc comment `lines` as HTML: paragraphs, headings, lists and code."""
    out = []
    paragraph = []
    listing = []
    k = 0

    def flush():
        if paragraph:
            out.append("<p>" + inline(" ".join(paragraph)) + "</p>")
            paragraph.clear()
        if listing:
            out.append("<ul>" + "".join(f"<li>{inline(x)}</li>" for x in listing) + "</ul>")
            listing.clear()

    while k < len(lines):
        line = lines[k]
        if line.startswith("```"):
            flush()
            code = []
            k += 1
            while k < len(lines) and not lines[k].startswith("```"):
                code.append(lines[k])
                k += 1
            out.append('<pre class="code"><code>' + highlight("\n".join(code)) + "</code></pre>")
        elif line.startswith("#"):
            flush()
            out.append("<h4>" + inline(line.lstrip("#").strip()) + "</h4>")
        elif line.startswith(("- ", "* ")):
            if paragraph:
                flush()
            listing.append(line[2:])
        elif listing and line.startswith("  "):
            listing[-1] += " " + line.strip()
        elif not line.strip():
            flush()
        else:
            if listing:
                flush()
            paragraph.append(line.strip())
        k += 1
    flush()
    return "\n".join(out)


def summary(doc):
    """The first sentence of a doc, as plain text."""
    first = " ".join(x for x in doc[: next((i for i, x in enumerate(doc) if not x.strip()), len(doc))])
    return re.sub(r"`", "", first)


def anchor(item):
    return f"{item.kind}.{item.name}"


class Page:
    """One page of the reference: its file, title and HTML body, and the
    items it lists for the sidebar and the search."""

    def __init__(self, file, title, kind):
        self.file = file
        self.title = title
        self.kind = kind
        self.body = []
        self.entries = []


def item_html(item, page, heading="h3"):
    """An item: its signature, linked to itself, then its docs."""
    page.entries.append((item.name, f"{page.file}#{anchor(item)}", summary(item.doc), item.kind))
    return (
        f'<section class="item" id="{anchor(item)}">'
        f'<{heading} class="sig"><a href="#{anchor(item)}">{highlight(item.signature)}</a></{heading}>'
        f'<div class="doc">{markdown(item.doc)}</div></section>'
    )


def struct_body(item, page):
    """A struct's or an enum's docs, then its variants, methods, and fields
    when it has no methods: a struct with methods keeps its fields to itself."""
    out = [f'<div class="doc">{markdown(item.doc)}</div>']
    data = not any(m.kind == "method" for m in item.members)
    groups = [
        ("Fields", [m for m in item.members if m.kind == "field" and data]),
        ("Variants", [m for m in item.members if m.kind == "variant"]),
        ("Methods", [m for m in item.members if m.kind == "method"]),
    ]
    for title, members in groups:
        if members:
            out.append(f"<h2>{title}</h2>")
            out.extend(item_html(member, page) for member in members)
    return "\n".join(out)


def guide_intro(module):
    """A link to the book's page on `module`."""
    name = module.split("/")[-1]
    if module.startswith("collections/"):
        section = {"hashmap": "hashmap-and-hashset", "hashset": "hashmap-and-hashset"}.get(name, name.replace("_", ""))
        return f'<p class="guide">Explained in the guide: <a href="../std/collections.html#{section}">collections</a>.</p>'
    if not (ROOT / "docs" / "src" / "std" / f"{name}.md").is_file():
        return ""
    return f'<p class="guide">Explained in the guide: <a href="../std/{name}.html">{name}</a>.</p>'


def builtin_pages(builtins):
    pages = []
    prelude = Page("prelude.html", "Prelude functions", "module")
    prelude.body.append(
        "<p>Functions every file has without an import.</p>"
    )
    for item in parse(builtins.read_text(), True):
        if item.kind == "struct" and item.name in BUILTIN_TYPES:
            slug, title = BUILTIN_TYPES[item.name]
            page = Page(f"{slug}.html", title, "type")
            page.entries.append((title, page.file, summary(item.doc), "type"))
            page.body.append(struct_body(item, page))
            pages.append(page)
        elif item.kind == "fn":
            prelude.body.append(item_html(item, prelude))
    for item in parse((STD / "builtin.zr").read_text(), False):
        if item.kind in ("fn", "const"):
            prelude.body.append(item_html(item, prelude))
    pages.append(prelude)
    return pages


def module_pages():
    modules = {str(p.relative_to(STD).with_suffix("")) for p in STD.rglob("*.zr")}
    missing = modules - {"builtin"} - set(MODULES)
    if missing:
        raise ValueError(f"Missing API pages for {sorted(missing)}")
    pages = []
    for module in MODULES:
        page = Page(module.replace("/", "-") + ".html", f"std.{module.replace('/', '.')}", "module")
        page.body.append(guide_intro(module))
        items = parse((STD / f"{module}.zr").read_text(), False)
        page.entries.append((page.title, page.file, "", "module"))
        groups = [
            ("Structs", "struct"),
            ("Enums", "enum"),
            ("Functions", "fn"),
            ("Constants", "const"),
        ]
        for title, kind in groups:
            chosen = [i for i in items if i.kind == kind]
            if not chosen:
                continue
            page.body.append(f"<h2>{title}</h2>")
            for item in chosen:
                if kind in ("struct", "enum"):
                    page.entries.append((item.name, f"{page.file}#{anchor(item)}", summary(item.doc), kind))
                    page.body.append(
                        f'<section class="type" id="{anchor(item)}">'
                        f'<h3 class="sig"><a href="#{anchor(item)}">{highlight(item.signature)}</a></h3>'
                        f"{struct_body(item, page)}</section>"
                    )
                else:
                    page.body.append(item_html(item, page))
        pages.append(page)
    return pages


STYLE = """
:root { --bg: #ffffff; --fg: #1f2328; --muted: #59636e; --side: #f6f8fa; --line: #d1d9e0;
  --code: #f6f8fa; --link: #0969da; --kw: #8250df; --ty: #953800; --str: #0a3069; --num: #0550ae; --com: #6e7781; }
@media (prefers-color-scheme: dark) { :root { --bg: #0d1117; --fg: #e6edf3; --muted: #9198a1; --side: #151b23;
  --line: #3d444d; --code: #151b23; --link: #4493f8; --kw: #d2a8ff; --ty: #ffa657; --str: #a5d6ff; --num: #79c0ff; --com: #8b949e; } }
* { box-sizing: border-box; }
body { margin: 0; background: var(--bg); color: var(--fg); font: 16px/1.6 system-ui, sans-serif; display: flex; }
nav { width: 260px; min-height: 100vh; background: var(--side); border-right: 1px solid var(--line);
  padding: 16px; position: sticky; top: 0; height: 100vh; overflow-y: auto; flex-shrink: 0; }
nav h1 { font-size: 18px; margin: 0 0 12px; } nav h1 a { color: var(--fg); text-decoration: none; }
nav h2 { font-size: 13px; text-transform: uppercase; color: var(--muted); margin: 18px 0 6px; letter-spacing: .04em; }
nav a { display: block; color: var(--link); text-decoration: none; padding: 2px 0; font-family: ui-monospace, monospace; font-size: 14px; }
nav a.here { font-weight: 700; }
main { flex: 1; min-width: 0; padding: 24px 40px 80px; max-width: 960px; }
main > h1 { font-family: ui-monospace, monospace; font-size: 28px; border-bottom: 1px solid var(--line); padding-bottom: 8px; }
h2 { border-bottom: 1px solid var(--line); padding-bottom: 4px; margin-top: 36px; }
.sig { font-family: ui-monospace, monospace; font-size: 15px; font-weight: 600; background: var(--code);
  border-left: 3px solid var(--link); padding: 8px 12px; margin: 24px 0 8px; overflow-x: auto; white-space: pre-wrap; }
.sig a { color: var(--fg); text-decoration: none; }
.item .doc, .type > .doc { padding-left: 15px; }
.type { margin-top: 28px; } .type > h3.sig { font-size: 17px; }
code { font-family: ui-monospace, monospace; font-size: 14px; background: var(--code); padding: 1px 4px; border-radius: 4px; }
pre.code { background: var(--code); padding: 12px; border-radius: 6px; overflow-x: auto; line-height: 1.45; }
pre.code code { background: none; padding: 0; }
h4 { margin: 14px 0 4px; font-size: 15px; }
.kw { color: var(--kw); } .ty { color: var(--ty); } .string { color: var(--str); } .number { color: var(--num); } .comment { color: var(--com); font-style: italic; }
a { color: var(--link); }
#search { width: 100%; padding: 6px 8px; border: 1px solid var(--line); border-radius: 6px; background: var(--bg); color: var(--fg); font-size: 14px; }
#results { margin: 0 0 8px; } #results a { font-size: 13px; } #results span { display: block; color: var(--muted); font-family: system-ui; font-size: 12px; }
.guide { color: var(--muted); font-size: 14px; }
table { border-collapse: collapse; } td { padding: 4px 16px 4px 0; vertical-align: top; }
@media (max-width: 800px) { body { display: block; } nav { width: auto; height: auto; min-height: 0; position: static; } main { padding: 16px; } }
"""

SEARCH = """
const input = document.getElementById("search");
const results = document.getElementById("results");
input.addEventListener("input", () => {
  const query = input.value.trim().toLowerCase();
  results.innerHTML = "";
  if (!query) return;
  const found = INDEX.filter(e => e[0].toLowerCase().includes(query)).slice(0, 30);
  for (const [name, href, text, kind] of found) {
    const link = document.createElement("a");
    link.href = href;
    link.textContent = name + "  ·  " + kind;
    const note = document.createElement("span");
    note.textContent = text;
    link.appendChild(note);
    results.appendChild(link);
  }
});
"""


def write(out, pages):
    index = [entry for page in pages for entry in page.entries]
    out.mkdir(parents=True, exist_ok=True)
    (out / "style.css").write_text(STYLE)
    entries = ",\n".join(
        "[" + ", ".join('"' + x.replace("\\", "\\\\").replace('"', '\\"') + '"' for x in entry) + "]"
        for entry in index
    )
    (out / "search.js").write_text("const INDEX = [\n" + entries + "\n];\n" + SEARCH)
    types = [p for p in pages if p.kind == "type"]
    modules = [p for p in pages if p.kind == "module"]

    def nav(current):
        def links(group):
            here = ' class="here"'
            return "".join(
                f'<a href="{p.file}"{here if p is current else ""}>{html.escape(p.title)}</a>'
                for p in group
            )

        return (
            '<nav><h1><a href="index.html">Zeru API</a></h1>'
            '<input id="search" placeholder="Search…" autocomplete="off"><div id="results"></div>'
            f"<h2>Built-in types</h2>{links(types)}<h2>Library</h2>{links(modules)}"
            '<h2>Guide</h2><a href="../index.html">The Zeru book</a></nav>'
        )

    def page_html(title, current, body):
        return (
            '<!doctype html><html lang="en"><head><meta charset="utf-8">'
            '<meta name="viewport" content="width=device-width, initial-scale=1">'
            f"<title>{html.escape(title)} - Zeru API</title>"
            '<link rel="stylesheet" href="style.css"></head><body>'
            f"{nav(current)}<main><h1>{html.escape(title)}</h1>{body}</main>"
            '<script src="search.js"></script></body></html>'
        )

    for page in pages:
        (out / page.file).write_text(page_html(page.title, page, "\n".join(page.body)))

    def row(p):
        text = next((e[2] for e in p.entries if e[1] == p.file and e[2]), "")
        return f'<tr><td><a href="{p.file}"><code>{html.escape(p.title)}</code></a></td><td>{html.escape(text)}</td></tr>'

    overview = (
        "<p>Every built-in type and every public item of the standard library, "
        "with its signature, docs and examples. The guide explains how they fit together.</p>"
        f"<h2>Built-in types</h2><table>{''.join(row(p) for p in types)}</table>"
        f"<h2>Library</h2><table>{''.join(row(p) for p in modules)}</table>"
    )
    (out / "index.html").write_text(page_html("Zeru API reference", None, overview))
    return index


def main():
    out, builtins = Path(sys.argv[1]), Path(sys.argv[2])
    pages = builtin_pages(builtins) + module_pages()
    index = write(out, pages)
    print(f"{len(pages)} pages, {len(index)} items in {out}")


main()
