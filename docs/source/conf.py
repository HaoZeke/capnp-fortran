import json
from pathlib import Path

project = "capnp-fortran"
copyright = "2026, Rohit Goswami"
author = "Rohit Goswami"
release = "0.5.1"

extensions = [
    "sphinx.ext.graphviz",
    "sphinxcontrib.bibtex",
    "sphinx_ookcite",
    "sphinx_copybutton",
    "sphinx_design",
    "sphinxcontrib.mermaid",
]

bibtex_bibfiles = ["references.bib"]
bibtex_default_style = "alpha"
bibtex_reference_style = "author_year"

_snapshot = Path(__file__).parent / "_static" / "stats.json"
_stats = json.loads(_snapshot.read_text(encoding="utf-8"))
rst_epilog = f"""
.. |meter-date| replace:: {_stats['updated_utc'][:10]}
.. |meter-downloads| replace:: {_stats['github']['release_downloads']:,}
.. |meter-releases| replace:: {_stats['github']['release_count']:,}
"""

templates_path = ["_templates"]
exclude_patterns = ["_build"]

html_theme = "shibuya"
html_static_path = ["_static"]
html_extra_path = [
    "llms.txt",
    "robots.txt",
    "_headers",
    "capnp-fortran-badge.svg",
    "capnp-fortran-shield.svg",
    "uses-capnp-fortran.svg",
]
html_css_files = ["custom.css", "services.css"]
html_favicon = "_static/favicon.svg"
html_title = "capnp-fortran documentation"
html_baseurl = "https://capnp-fortran.rgoswami.me/"

# Edit-this-page + repo-stats sidebars (Shibuya built-ins)
html_context = {
    "source_type": "github",
    "source_user": "HaoZeke",
    "source_repo": "capnp-fortran",
    "source_version": "main",
    "source_docs_path": "/docs/orgmode/",
}

html_sidebars = {
    "**": [
        "sidebars/localtoc.html",
        "sidebars/repo-stats.html",
        "sidebars/edit-this-page.html",
    ],
}

html_theme_options = {
    "show_ai_links": False,
    "github_url": "https://github.com/HaoZeke/capnp-fortran",
    "accent_color": "indigo",
    "dark_code": True,
    "globaltoc_expand_depth": 1,
    "nav_links": [
        {"title": "Install", "url": "install", "summary": "fpm, pixi, plugin, interop"},
        {"title": "Tutorial", "url": "tutorial", "summary": "Write 1 AddressBook and read it back"},
        {"title": "Codegen", "url": "codegen", "summary": "capnpc-fortran plugin"},
        {"title": "Performance", "url": "performance", "summary": "Bulk primitive-list copies"},
        {"title": "Architecture", "url": "architecture", "summary": "Wire, arena, emitter, vat"},
        {"title": "Parity", "url": "parity", "summary": "What is implemented, and what is still partial"},
        {"title": "Limits", "url": "security", "summary": "Bounds for untrusted input"},
        {"title": "Reference", "url": "reference", "summary": "Public API tables"},
        {
            "title": "Ecosystem",
            "children": [
                {
                    "title": "c-capnproto",
                    "url": "https://c-capnproto.rgoswami.me",
                    "summary": "Pure C runtime and capnpc-c",
                    "external": True,
                },
                {
                    "title": "capnp-janet",
                    "url": "https://capnp-janet.rgoswami.me",
                    "summary": "Janet / C wire runtime",
                    "external": True,
                },
                {
                    "title": "capnp-ts",
                    "url": "https://capnp-ts.rgoswami.me",
                    "summary": "TypeScript wire runtime and capnpc-ts",
                    "external": True,
                },
                {
                    "title": "Cap'n Proto",
                    "url": "https://capnproto.org",
                    "summary": "The reference C++ implementation and the wire spec",
                    "external": True,
                },
                {
                    "title": "SciMap bearings",
                    "url": "https://scimap.rgoswami.me/#stack=capnp-fortran,capnp-janet,capnp-ts",
                    "summary": "Dependency map, integration guides, and badge builder",
                    "external": True,
                },
            ],
        },
        {"title": "GitHub", "url": "https://github.com/HaoZeke/capnp-fortran"},
    ],
}

copybutton_prompt_text = r">>> |\.\.\. |\$ |In \[\d*\]: | {2,5}\.\.\.: | {5,8}: "
copybutton_prompt_is_regexp = True
# Do not copy line numbers / prompts; keep blocks paste-friendly
copybutton_exclude = ".linenos, .gp, .go"
copybutton_line_continuation_character = "\\"
copybutton_here_doc_delimiter = "EOF"


def _edit_org_source(app, pagename, templatename, context, doctree):
    if context.get("page_source_suffix"):
        context["page_source_suffix"] = ".org"


def _write_full_text_bundle(app, exception):
    if exception is not None or app.builder.name != "html":
        return
    repo_root = Path(__file__).resolve().parents[2]
    org_root = repo_root / "docs" / "orgmode"
    sections = []
    index_file = Path(__file__).resolve().parent / "llms.txt"
    if index_file.is_file():
        sections.append(
            f"<!-- source: docs/source/llms.txt -->\n\n{index_file.read_text(encoding='utf-8').strip()}"
        )
    for page in sorted(org_root.rglob("*.org")):
        rel = page.relative_to(repo_root).as_posix()
        sections.append(
            f"<!-- source: {rel} -->\n\n{page.read_text(encoding='utf-8').strip()}"
        )
    (Path(app.outdir) / "llms-full.txt").write_text(
        "\n\n---\n\n".join(sections) + "\n", encoding="utf-8"
    )


def setup(app):
    app.connect("build-finished", _ensure_sitemap)
    app.connect("html-page-context", _edit_org_source)
    app.connect("build-finished", _write_full_text_bundle)


def _ensure_sitemap(app, exception):
    if exception is not None:
        return
    from pathlib import Path
    from xml.sax.saxutils import escape
    out = Path(app.outdir)
    sm = out / "sitemap.xml"
    if sm.exists():
        return
    base = (getattr(app.config, "html_baseurl", "") or "").rstrip("/")
    if not base:
        return
    skip = {"search.html", "genindex.html", "404.html"}
    urls = []
    for f in sorted(out.rglob("*.html")):
        rel = f.relative_to(out).as_posix()
        if f.name in skip or rel.startswith("_"):
            continue
        loc = f"{base}/" if rel == "index.html" else f"{base}/{rel}"
        urls.append(f"  <url><loc>{escape(loc)}</loc></url>")
    xml = (
        '<?xml version="1.0" encoding="utf-8"?>\n'
        '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n'
        + "\n".join(urls)
        + "\n</urlset>\n"
    )
    sm.write_text(xml, encoding="utf-8")
