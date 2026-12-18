"""Generate the static directory, technical notes, JSON examples and discovery files."""
import argparse
import json
from html import escape as esc
from pathlib import Path
from methods import libraries, methods

root = Path(__file__).resolve().parents[1]
origin = 'https://sinisterrob.github.io'
github = 'https://github.com/SinisterRob/'
home = (root / 'index.html').read_text()
# Share the site's font imports, saved theme and analytics opt-out logic.
end = 'data-before-send="umamiBeforeSend"></script>'
head = home[home.index('<link rel="preconnect"'):home.index(end) + len(end)]
pages = {}
files = {}
catalog = []
demo = (root / 'scripts/transfer.html').read_text()
demo_path = '/methods/gaussian-transfer/'

def link(path, label):
    return f'<a href="{esc(path)}">{esc(label)}</a>'

def page(path, title, description, body, kind='WebPage'):
    url = origin + path
    name = esc(title + ' | Robert Jurgens, FCAS')
    structured = {'@context': 'https://schema.org', '@type': kind, 'url': url,
                  'name': title, 'description': description,
                  'author': {'@type': 'Person', 'name': 'Robert Jurgens', 'url': origin + '/'}}
    pages[path] = title
    files[path.strip('/') + '/index.html'] = f'''<!doctype html>
<html lang="en" data-theme="light">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>{name}</title>
  <meta name="description" content="{esc(description)}">
  <link rel="canonical" href="{url}">
  <link rel="icon" href="/favicon.svg">
  <link rel="alternate" type="application/json" href="/kernels/catalog.json" title="Rust methods and examples">
  <meta property="og:title" content="{name}">
  <meta property="og:description" content="{esc(description)}">
  <meta property="og:url" content="{url}">
  <meta property="og:type" content="website">
  {head}
  <link rel="stylesheet" href="/reference.css">
  <script type="application/ld+json">{json.dumps(structured, ensure_ascii=False)}</script>
  <script src="/reference.js" defer></script>
</head>
<body class="reference">
  <a class="skip-link" href="#main">Skip to content</a>
  <header class="site-header">
    <div class="wrap header-inner">
      <a class="brand" href="/" aria-label="Robert Jurgens, FCAS home"><span class="monogram">RJ</span>
        <span class="brand-text"><span class="brand-name">Robert Jurgens</span><span class="brand-cred">FCAS</span></span>
      </a>
      <nav aria-label="Main"><a href="/#lab">Labs</a><a href="/kernels/">Kernels</a><button id="theme" hidden>Theme</button></nav>
    </div>
  </header>
  <main id="main" class="wrap" tabindex="-1">
{body}
  </main>
  <footer class="wrap"><a href="/">Robert Jurgens, FCAS</a><a href="/kernels/catalog.json">Method catalog (JSON)</a><a href="{github}">GitHub ↗</a></footer>
</body>
</html>
'''

def method_rows(key):
    return ''.join(f'''<a class="row" href="/methods/{m.slug}/"><span>{esc(m.title)}<small>{esc(m.question)}</small></span><span aria-hidden="true">→</span></a>'''
                   for m in methods if m.library == key)

def resources(key, current=None):
    lib = libraries[key]
    urls = [(github + lib.name, 'GitHub ↗'), ('https://crates.io/crates/' + lib.name, 'crates.io ↗'),
            (f'https://docs.rs/{lib.name}/{lib.version}/', 'API docs ↗')]
    if key == 'bayesian-transfer':
        urls.extend([(demo_path, 'Interactive demo →'), (github + lib.name + '#performance', 'Benchmark chart ↗')])
    if key == 'reserving':
        urls.append(('/reserving/#lab', 'Reserving lab →'))
    if key == 'pricing':
        urls.append(('/#lab', 'Excess layer lab →'))
    return '<div class="resources">' + ''.join(link(*pair) for pair in urls if pair[0] != current) + '</div>'

def directory():
    rows = ''
    for i, (key, lib) in enumerate(libraries.items(), 1):
        rows += f'''<section class="entry">
  <div><span class="eyebrow">0{i} / v{lib.version}</span>
    <h2>{link('/kernels/' + key + '/', lib.title + ' →')}</h2>
    <code>{lib.name}</code><p>{lib.summary}</p>
  </div>
  <div class="rows">{method_rows(key)}</div>
</section>'''
    page('/kernels/', 'Actuarial and Bayesian libraries in Rust',
         'Explore four Rust libraries for insurance pricing, loss reserving, portfolio risk and Bayesian inference with tested examples and interactive models.',
         f'''<div class="intro"><div>
  <p class="eyebrow">Open-source software / Rust</p>
  <h1>Actuarial and Bayesian kernels</h1>
  <p class="lead">Pick a calculation to see the assumptions, run the Rust example and check the answer.</p>
  <div class="resources"><a href="/kernels/catalog.json">View the method catalog (JSON) →</a></div>
</div>
<a class="feature" href="{demo_path}">
  <span class="eyebrow">Interactive / WebAssembly</span>
  <h2>How much should you borrow from history?</h2>
  <div class="weights" aria-hidden="true"><span></span></div>
  <div class="labels"><span>Historical 76.2%</span><span>New 23.8%</span></div>
  <strong>Try Gaussian transfer →</strong>
</a></div>
{rows}''', 'CollectionPage')

def library_page(key, lib):
    page('/kernels/' + key + '/', lib.title + ' in Rust · ' + lib.name, lib.summary,
         f'''<div class="crumb"><a href="/kernels/">All kernels</a> / {lib.name} {lib.version}</div>
<h1>{lib.title} in Rust</h1><p class="lead">{lib.summary}</p>
{resources(key)}
<div class="columns"><div><h2>Worked examples</h2><div class="rows">{method_rows(key)}</div>
<h2>Choosing a method</h2><p>{lib.guidance}</p></div>
<aside><h2>Installation</h2><p>In a Rust project, run</p>
<pre><code>cargo add {lib.name}@={lib.version}</code></pre>
<p>Examples use Rust 1.97 or later. Keep Cargo.lock to reproduce the dependency versions.</p></aside></div>''')

def method_page(m):
    lib = libraries[m.library]
    path = '/methods/' + m.slug + '/'
    libpath = '/kernels/' + m.library + '/'
    install = f'cargo add {lib.name}@={lib.version}'
    catalog.append(dict(slug=m.slug, name=m.title, url=origin + path, crate=lib.name,
                        version=lib.version, api=m.symbol, install=install,
                        question=m.question, inputs=m.inputs, assumptions=m.caution,
                        rust=m.code, expected_stdout=m.result, reference=m.source_url,
                        docs=f'https://docs.rs/{lib.name}/{lib.version}/'))
    page(path, m.title + ' in Rust', m.question + ' Worked example using ' + lib.name + '.',
         f'''<div class="crumb"><a href="/kernels/">All kernels</a> / {link(libpath, lib.title)}</div>
<h1>{esc(m.title)}</h1><p class="lead">{esc(m.question)}</p>
<div class="columns"><article>
{demo if path == demo_path else ''}
<h2>Worked example</h2>
<p>{esc(m.inputs)}</p>
<div class="formula">{esc(m.formula)}</div>
<p>{esc(m.explanation)}</p>
<h2>What to watch for</h2><p>{esc(m.caution)}</p>
<h2 id="rust">Run it in Rust</h2>
<p>From an empty directory with Rust 1.97 or later, run these commands.</p>
<pre><code>cargo new --bin {m.slug}
cd {m.slug}
{install}</code></pre>
<p>Replace <code>src/main.rs</code> with this example.</p>
<div class="code-head"><code>src/main.rs</code><button id="copy" hidden>Copy code</button></div>
<pre class="source" tabindex="0" aria-label="Rust source"><code id="snippet">{esc(m.code.rstrip())}</code></pre>
<p>Run <code>cargo run --locked --quiet</code>. The default inputs give</p>
<pre><code>{esc(m.result)}</code></pre>
<h2>Further reading</h2><p>{link(m.source_url, m.source + ' ↗')}</p>
</article><aside>
  <span class="eyebrow">Rust library</span><h2>{link(libpath, lib.name)}</h2>
  <p>Version {lib.version}</p><code>{esc(m.symbol)}</code>
  {resources(m.library, path)}
  <a href="#rust">Jump to code ↓</a>
</aside></div>''', 'TechArticle')

def generate():
    directory()
    for key, lib in libraries.items():
        library_page(key, lib)
    for method in methods:
        method_page(method)
    files['kernels/catalog.json'] = json.dumps({'schema_version':1, 'language':'Rust', 'methods':catalog},
                                              indent=2, ensure_ascii=False) + '\n'
    urls = ['/', '/reserving/', *pages]
    files['sitemap.xml'] = ('<?xml version="1.0" encoding="UTF-8"?>\n'
        '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">\n'
        + ''.join(f'  <url><loc>{origin}{path}</loc></url>\n' for path in urls) + '</urlset>\n')
    name = 'llms.txt'
    text = (root / name).read_text()
    start = '## Rust libraries and worked examples'
    prefix = text.split('## Community')[0].split(start)[0].rstrip()
    suffix = text[text.index('## Community'):]
    files[name] = (prefix + '\n\n' + start + '\n\n'
        + f'- [JSON catalog]({origin}/kernels/catalog.json) includes exact versions, runnable Rust and expected output.\n'
        + ''.join(f'- [{title}]({origin}{path})\n' for path, title in pages.items()) + '\n' + suffix)

if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    generate()
    for name, content in files.items():
        path = root / name
        if args.check:
            if not path.exists() or path.read_text() != content:
                raise SystemExit(f'Run python3 scripts/generate-reference.py to update {name}')
        else:
            path.parent.mkdir(exist_ok=True, parents=True)
            path.write_text(content)
    print(f'{len(pages)} reference pages, {len(catalog)} examples')
