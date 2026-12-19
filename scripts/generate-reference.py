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
head = home.split('<!-- Shared head -->')[1].split('<!-- End shared head -->')[0].strip()
toggle_start = home.index('<button class="theme-toggle"')
toggle = home[toggle_start:home.index('</button>', toggle_start) + len('</button>')]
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
  <link rel="stylesheet" href="/reference.css?v=3">
  <script type="application/ld+json">{json.dumps(structured, ensure_ascii=False)}</script>
  <script src="/reference.js?v=3" defer></script>
</head>
<body class="reference">
  <a class="skip-link" href="#main">Skip to content</a>
  <header class="site-header">
    <div class="wrap header-inner">
      <a class="brand" href="/" aria-label="Robert Jurgens FCAS — Home">
        <img class="brand-mark" src="/favicon.svg" width="38" height="38" alt="" title="Robbit">
        <span class="brand-text"><span class="brand-name">Robert Jurgens</span> <span class="brand-cred">FCAS</span></span>
      </a>
      <nav aria-label="Main"><a href="/#lab">Pricing</a><a href="/reserving/#lab">Reserving</a><a href="/kernels/" aria-current="{'page' if path == '/kernels/' else 'location'}">Kernels</a>{toggle}</nav>
    </div>
  </header>
  <main id="main" class="wrap" tabindex="-1">
{body}
  </main>
  <footer class="wrap"><a href="/">Robert Jurgens, FCAS</a><a href="/kernels/catalog.json">Method catalog (JSON)</a><a href="{github}">GitHub ↗</a></footer>
</body>
</html>
'''

def rows(key, *, detail=False):
    items = []
    for m in methods:
        if m.library == key:
            note = f'<small>{esc(m.question)}</small>' if detail else ''
            items.append(f'<a href="/methods/{m.slug}/"><span>{esc(m.title)}{note}</span></a>')
    return '<div class="rows">' + '\n'.join(items) + '</div>'

def resources(key, current=None):
    lib = libraries[key]
    links = [(f'https://docs.rs/{lib.name}/{lib.version}/', 'API docs'),
             (github + lib.name, 'GitHub'), ('https://crates.io/crates/' + lib.name, 'crates.io')]
    if key == 'bayesian-transfer':
        links.extend([(demo_path, 'Gaussian demo'), (github + lib.name + '#performance', 'Timings')])
    if key == 'reserving':
        links.append(('/reserving/#lab', 'Reserving lab'))
    if key == 'pricing':
        links.append(('/#lab', 'Excess layer lab'))
    return '<div class="resources">' + ''.join(link(*entry) for entry in links if entry[0] != current) + '</div>'

def directory():
    sections = ''.join(f'''<section class="entry">
  <div><h2>{link('/kernels/' + key + '/', lib.title)}</h2>
    <span class="package">{lib.name} · v{lib.version}</span>
  </div>
  {rows(key)}
</section>''' for key, lib in libraries.items())
    page('/kernels/', 'Actuarial and Bayesian libraries in Rust',
         'Rust libraries and worked examples for insurance pricing, loss reserving, portfolio risk and Bayesian inference.',
         f'''<div class="intro"><div>
  <p class="eyebrow">Open source / Rust</p>
  <h1>Actuarial and Bayesian kernels</h1>
  <p class="lead">Each example includes the assumptions, Rust code and the result I get.</p>
</div>
<a class="feature" href="{demo_path}">
  <span class="eyebrow">Bayesian transfer</span>
  <h2>How much weight would you give the new experience?</h2>
  <div class="weights" aria-hidden="true"><span></span></div>
  <div class="labels"><span>Historical 76.2%</span><span>New 23.8%</span></div>
  <strong>Change the assumptions →</strong>
</a></div>
<div class="directory-head"><span>Rust library</span><span>Worked examples</span></div>
{sections}''', 'CollectionPage')

def library_page(key, lib):
    page('/kernels/' + key + '/', lib.title + ' in Rust · ' + lib.name, lib.summary,
         f'''<div class="crumb"><a href="/kernels/">Kernels</a> / {lib.name} · v{lib.version}</div>
<h1>{lib.title} in Rust</h1><p class="lead">{lib.summary}</p>
<div class="columns"><article><h2>Worked examples</h2>{rows(key, detail=True)}
<h2>When to use it</h2><p>{lib.guidance}</p></article>
<aside><h2>Add to a Rust project</h2>
{code_box('cargo add ' + lib.name + '@=' + lib.version, 'Terminal')}
<p>Requires Rust 1.97 or later.</p>{resources(key)}</aside></div>''')

def code_box(code, label, ident='commands'):
    button_id = "copy" if ident == "snippet" else "copy-commands"
    return f'''<div class="code-head"><span id="{ident}-label">{label}</span>
<button type="button" data-copy="{ident}" id="{button_id}" aria-labelledby="{button_id} {ident}-label" aria-live="polite" hidden>Copy</button></div>
<pre tabindex="0" aria-label="{label}"><code id="{ident}">{esc(code.rstrip())}</code></pre>'''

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
    setup = f'cargo new --bin {m.slug}\ncd {m.slug}\n{install}'
    related = [link('/methods/' + other.slug + '/', other.title) for other in methods
               if other.library == m.library and other != m]
    more = '<h2>Related examples</h2>' + ''.join(related) if related else ''
    page(path, m.title + ' in Rust', m.question + ' Worked example using ' + lib.name + '.',
         f'''<div class="crumb"><a href="/kernels/">Kernels</a> / {link(libpath, lib.title)}</div>
<h1>{esc(m.title)}</h1>
<div class="question"><p class="lead">{esc(m.question)}</p><div class="jumps"><a href="#rust">Rust code ↓</a><a href="#result">Result ↓</a></div></div>
<div class="columns"><article>
{demo if path == demo_path else ''}
<h2>Calculation</h2>
<p>{esc(m.inputs)}</p>
<div class="formula">{esc(m.formula)}</div>
<p>{esc(m.explanation)}</p>
<p class="caution">{esc(m.caution)}</p>
<h2 id="rust">Reproduce the result</h2>
<p>Create a project with Rust 1.97 or later.</p>
{code_box(setup, 'Terminal')}
<p>Replace <code>src/main.rs</code> with the following.</p>
{code_box(m.code, 'src/main.rs', 'snippet')}
<p>Run <code>cargo run --locked --quiet</code>.</p>
<pre class="result" id="result"><code>{esc(m.result)}</code></pre>
<p class="source">Reference · {link(m.source_url, m.source + ' ↗')}</p>
</article><aside>
  <span class="eyebrow">Rust library · v{lib.version}</span>
  <h2>{link(libpath, lib.name)}</h2><code>{esc(m.symbol)}</code>
  {resources(m.library, path)}
{more}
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
