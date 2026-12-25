"""Settings of the manual. CITATION.cff and meerkat.toml give the rest."""

extensions = [
    "sphinx_ookcite",
    "sphinxcontrib.bibtex",
    "sphinxcontrib.mermaid",
    "meerkat.sphinx_site",
]

bibtex_default_style = "alpha"
bibtex_reference_style = "author_year"

html_theme_options = {"accent_color": "indigo"}

meerkat_nav_links = [
    {
        "title": "Cap'n Proto",
        "children": [
            {
                "title": "c-capnproto",
                "url": "https://c-capnproto.rgoswami.me",
                "summary": "Runtime and code generator for C",
                "external": True,
            },
            {
                "title": "capnp-janet",
                "url": "https://capnp-janet.rgoswami.me",
                "summary": "Runtime and code generator for Janet",
                "external": True,
            },
            {
                "title": "capnp-ts",
                "url": "https://capnp-ts.rgoswami.me",
                "summary": "Runtime, code generator and calls for TypeScript",
                "external": True,
            },
            {
                "title": "Cap'n Proto",
                "url": "https://capnproto.org",
                "summary": "The C++ implementation and the specification",
                "external": True,
            },
        ],
    },
]
