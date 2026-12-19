#!/usr/bin/env python3
"""Set the reserving URL, metadata, introduction and selected lab for static readers."""
from __future__ import annotations

import argparse
from pathlib import Path
import json
import re
import sys

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "index.html"
DEST = ROOT / "reserving" / "index.html"

RES_TITLE = "Loss Reserving &amp; Mack Variability Simulator | Robert Jurgens, FCAS"
RES_TITLE_PLAIN = "Loss Reserving & Mack Variability Simulator | Robert Jurgens, FCAS"
RES_DESC = (
    "Interactive Rust/WebAssembly P&amp;C loss reserving simulator for Chain-Ladder ultimates, "
    "Mack (1993) standard errors, Cape Cod estimates, Bornhuetter–Ferguson estimates, and runoff by loss basis. By Robert Jurgens, FCAS."
)
RES_URL = "https://sinisterrob.github.io/reserving/"


def build_reserving_html(src_html: str) -> str:
    html = src_html

    # Keep the three sets of social and search metadata in sync.
    html = re.sub(r'<title>.*?</title>', f'<title>{RES_TITLE}</title>', html, count=1)
    for field, value in {
        'description': RES_DESC, 'og:description': RES_DESC, 'twitter:description': RES_DESC,
        'og:title': RES_TITLE, 'twitter:title': RES_TITLE, 'og:url': RES_URL, 'canonical': RES_URL,
    }.items():
        pattern = rf'((?:name|property|rel)="{field}" (?:content|href)=")[^"]*"'
        html, count = re.subn(pattern, rf'\g<1>{value}"', html)
        assert count == 1, field

    start = html.index('>', html.index('<script type="application/ld+json"')) + 1
    end = html.index('</script>', start)
    document = json.loads(html[start:end])
    page = next(node for node in document['@graph'] if node['@type'] == 'WebPage')
    page.update({'@id': RES_URL + '#webpage', 'url': RES_URL, 'name': RES_TITLE_PLAIN,
                 'mainEntity': {'@id': 'https://sinisterrob.github.io/#reserving-lab'}})
    markup = json.dumps(document, ensure_ascii=False, indent=2)
    html = html[:start] + '\n  ' + markup.replace('\n', '\n  ') + '\n  ' + html[end:]

    for before, after in [
        ('id="pricing-intro"', 'id="pricing-intro" hidden'),
        ('id="reserving-intro" hidden', 'id="reserving-intro"'),
        ('id="slide-ilf" role=', 'id="slide-ilf" hidden role='),
        ('id="slide-reserving" hidden role=', 'id="slide-reserving" role='),
        ('id="tab-ilf" aria-selected="true"', 'id="tab-ilf" tabindex="-1" aria-selected="false"'),
        ('id="tab-reserving" tabindex="-1" aria-selected="false"', 'id="tab-reserving" aria-selected="true"'),
        ('https://sinisterrob.github.io/og-image.png', RES_URL + 'og-image.png'),
        ('Excess Layer and ILF Simulator by Robert Jurgens, FCAS, showing the 1.48× baseline ILF.',
         'RAA chain ladder with $52.1M IBNR and $26.9M Mack prediction standard error.'),
    ]:
        assert before in html, before
        html = html.replace(before, after)

    return html


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    expected = build_reserving_html(SRC.read_text())
    if parser.parse_args().check:
        if not DEST.exists() or DEST.read_text() != expected:
            sys.exit("Run python3 scripts/generate-reserving-page.py to refresh reserving/index.html")
    else:
        DEST.parent.mkdir(exist_ok=True)
        DEST.write_text(expected)
