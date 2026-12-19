"""Compare two local site roots using Chromium. Run python3 scripts/bench-ui.py OLD NEW."""
import functools
import hashlib
import json
import sys
import threading
from contextlib import contextmanager
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from statistics import median, quantiles

from playwright.sync_api import sync_playwright

# Each case reads the visible numbers and forces layout after every control change.
CASES = [
    ('/', '#excess-layers[data-ready]', ['ilf', 'loss-excess-key', 'sim-check', 'avg-hit']),
    ('/reserving/', '#reserving-lab[data-ready]', ['res-ibnr', 'res-se', 'res-unreported']),
    ('/reserving/?audit', '#reserving-lab[data-ready]', ['res-ibnr', 'res-se', 'res-unreported', 'res-tables']),
    ('/methods/gaussian-transfer/', '#shift:enabled', ['mean', 'spread', 'current']),
    ('/kernels/', '.entry', []),
]
MEASURE = """fields => {
    const slider = document.querySelector('#shift, #res-tail-slider');
    const tails = document.querySelectorAll('[data-tail]');
    const values = fields.map(id => document.getElementById(id));
    const times = [], samples = [];
    for (let run = 0; run < 10; run++) {
        const start = performance.now();
        for (let i = 0; i < 63; i++) {
            if (location.pathname === '/') {
                tails[(i + 2) % 3].click();
            } else {
                slider.value = slider.id === 'shift' ? i % 51 : 1 + (i % 21) / 100;
                slider.dispatchEvent(new Event('input', { bubbles: true }));
            }
            samples.push(values.map(el => el.textContent));
            document.body.offsetHeight;
        }
        times.push(performance.now() - start);
    }
    return {times, samples};
}"""


# Start with a fresh page per sweep so a warm JS results cache cannot mask kernel costs.
SWEEP = """model => {
    const top = document.getElementById('layer-top');
    const ids = ['sim-check', 'mc-details', 'sim-delta', 'ilf', 'loss-excess-key', 'avg-hit'];
    const samples = [];
    const start = performance.now();
    if (model === 'spliced') document.querySelector('[data-severity-model=spliced]').click();
    for (let limit = 125000; limit <= 1000000; limit += 25000) {
        top.value = limit;
        top.dispatchEvent(new Event('input', {bubbles: true}));
        top.dispatchEvent(new Event('change', {bubbles: true}));
        samples.push(ids.map(id => document.getElementById(id).textContent));
        document.body.offsetHeight;
    }
    return [performance.now() - start, samples];
}"""


class Handler(SimpleHTTPRequestHandler):
    def log_message(self, *args):
        pass


@contextmanager
def serve(folder):
    handler = functools.partial(Handler, directory=folder)
    with ThreadingHTTPServer(('127.0.0.1', 0), handler) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        try:
            yield f'http://127.0.0.1:{server.server_port}'
        finally:
            server.shutdown()


def report(case, samples):
    measured = samples[1:]  # discard warmup
    q1, mid, q3 = quantiles(measured, n=4)
    print(f'{case:42s} {mid:6.2f} ms  [{q1:.2f}, {q3:.2f}]', flush=True)
    return median(measured)


def measure(browser, root):
    results, hashes = {}, {}
    page = browser.new_page(viewport={'width': 1280, 'height': 900}, reduced_motion='reduce')
    page.route('https://**/*', lambda route: route.abort())
    for path, ready, fields in CASES:
        times = []
        for _ in range(10):
            page.goto(root + path, wait_until='domcontentloaded')
            page.wait_for_selector(ready, state='attached')
            times.append(page.evaluate('() => { document.body.offsetHeight; return performance.now() }'))
        results[path + ' ready'] = report(path + ' ready', times)
        if fields:
            if 'audit' in path:
                page.locator('#res-audit summary').click()
                page.wait_for_selector('#res-tables table')
            values = page.evaluate(MEASURE, fields)
            results[path] = report(path + ' 63 inputs', values['times'])
            hashes[path] = hashlib.sha256(json.dumps(values['samples']).encode()).hexdigest()
    for model in ('lognormal', 'spliced'):
        case = model + ' 36 limits'
        times = []
        for _ in range(10):
            page.goto(root + '/', wait_until='domcontentloaded')
            page.wait_for_selector('#excess-layers[data-ready]')
            ms, samples = page.evaluate(SWEEP, model)
            if samples[0] == samples[-1]:
                sys.exit(f'{model} did not respond to limit changes')
            digest = hashlib.sha256(json.dumps(samples).encode()).hexdigest()
            if digest != hashes.setdefault(case, digest):
                sys.exit(f'Inconsistent {model} results')
            times.append(ms)
        results[case] = report(case, times)
    page.close()
    return results, hashes


if __name__ == '__main__':
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    with sync_playwright() as pw, serve(sys.argv[1]) as old, serve(sys.argv[2]) as new:
        browser = pw.chromium.launch()
        baseline, reference = measure(browser, old)
        current, actual = measure(browser, new)
        browser.close()
        if reference != actual:
            sys.exit('Displayed results changed. Inspect the calculators.')
        print('Displayed results match. Median speedups relative to baseline')
        for case in baseline:
            print(f'{case:42s} {baseline[case] / current[case]:.2f}x')
