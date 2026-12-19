#!/usr/bin/env python3
"""Pre-commit / pre-push / CI static lint, dedupe, Rust/WASM, and browser verification for SinisterRob.github.io."""

from __future__ import annotations

import argparse
from collections import Counter, defaultdict
import functools
import http.server
from pathlib import Path
import re
import shutil
import socketserver
import subprocess
import sys
import tempfile
import threading

ROOT = Path(__file__).resolve().parent.parent


class WasmHandler(http.server.SimpleHTTPRequestHandler):
    extensions_map = {
        **http.server.SimpleHTTPRequestHandler.extensions_map,
        ".wasm": "application/wasm",
        ".js": "application/javascript",
        ".svg": "image/svg+xml",
    }

    def log_message(self, *args):
        pass


def check_html(failures: list[str]) -> set[str]:
    html = (ROOT / "index.html").read_text(encoding="utf-8")
    ids = re.findall(r'\bid="([^"]+)"', html)
    dup_ids = {k: v for k, v in Counter(ids).items() if v > 1}
    if dup_ids:
        failures.append(f"Duplicate HTML id attributes in index.html: {dup_ids}")

    id_set = set(ids)
    broken_anchors = [h for h in re.findall(r'\bhref="#([^"]+)"', html) if h not in id_set]
    if broken_anchors:
        failures.append(f"Broken internal #anchor links in index.html: {sorted(set(broken_anchors))}")

    # The document URL changes in place when the selected tab changes.
    # A relative icon or lazy resource could resolve under either pathname.
    for ref in re.findall(r'\b(?:href|src)="([^"#][^"]*)"', html):
        if ref.startswith(("http://", "https://", "mailto:", "tel:", "data:", "//")):
            continue
        if not ref.startswith("/"):
            failures.append(f"Asset URL depends on the active lab: {ref}")
            continue
        asset = ROOT / ref[1:].split("?", 1)[0]
        if asset.is_dir():
            asset /= "index.html"
        if not asset.is_file():
            failures.append(f"Missing local asset: {ref}")

    for folder in (ROOT, ROOT / "reserving"):
        preview = folder / "og-image.png"
        if not preview.is_file() or preview.read_bytes()[16:24] != (1200).to_bytes(4, "big") + (630).to_bytes(4, "big"):
            failures.append(f"Missing or incorrectly sized 1200×630 preview: {preview}")

    gen_script = ROOT / "scripts" / "generate-reserving-page.py"
    if gen_script.exists():
        sync = subprocess.run([sys.executable, str(gen_script), "--check"], capture_output=True, text=True)
        if sync.returncode != 0:
            failures.append(sync.stderr.strip() or "reserving/index.html is out of sync with index.html")
    subprocess.run([sys.executable, str(ROOT / "scripts/generate-reference.py"), "--check"], check=True)
    return id_set


def check_css(failures: list[str], name: str) -> None:
    css = (ROOT / name).read_text(encoding="utf-8")
    stripped = re.sub(r"/\*.*?\*/", "", css, flags=re.S)

    # 1. Balanced braces and duplicate top-level selectors
    depth = 0
    buf: list[str] = []
    line = 1
    sel_start = 1
    top_selectors: dict[str, list[int]] = defaultdict(list)
    for ch in stripped:
        if ch == "\n":
            line += 1
        if ch == "{":
            if depth == 0:
                sel = re.sub(r"\s+", " ", "".join(buf).strip())
                if sel and not sel.startswith("@"):
                    top_selectors[sel].append(sel_start)
            depth += 1
            buf = []
        elif ch == "}":
            depth -= 1
            if depth < 0:
                failures.append(f"Unmatched '}}' in {name} near line {line}")
                depth = 0
            buf = []
            sel_start = line
        elif depth == 0:
            if not buf and ch.strip():
                sel_start = line
            buf.append(ch)
    if depth != 0:
        failures.append(f"Unclosed '{{' in {name} (remaining depth={depth})")

    dup_top = {sel: lns for sel, lns in top_selectors.items() if len(lns) > 1}
    if dup_top:
        failures.append(f"Duplicate top-level CSS selectors in {name}: {dup_top}")

    # 2. Duplicate properties within the same declaration block
    dup_props: list[str] = []
    for match in re.finditer(r"([^{}@]+)\{([^{}]+)\}", stripped):
        sel = re.sub(r"\s+", " ", match.group(1).strip())
        seen: set[str] = set()
        for decl in match.group(2).split(";"):
            decl = decl.strip()
            if ":" in decl:
                prop = decl.split(":", 1)[0].strip()
                if prop in seen:
                    dup_props.append(f"{sel} -> {prop}")
                seen.add(prop)
    if dup_props:
        failures.append(f"Duplicate CSS properties in same block: {dup_props}")


def check_js(id_set: set[str], failures: list[str]) -> None:
    node = shutil.which("node")
    for js_file in ("labs.js", "excess-layers.js", "reserving-lab.js", "theme.js", "reference.js", "transfer.js"):
        path = ROOT / js_file
        if not path.exists():
            failures.append(f"Missing expected JS file: {js_file}")
            continue
        if node:
            res = subprocess.run([node, "--check", str(path)], capture_output=True, text=True)
            if res.returncode != 0:
                failures.append(f"JS syntax error in {js_file}: {res.stderr.strip()}")
        src = path.read_text(encoding="utf-8")
        if re.search(r"\bdebugger\b", src):
            failures.append(f"Stray debugger statement in {js_file}")
        missing_ids = sorted(
            {
                dom_id
                for dom_id in re.findall(r'getElementById\(["\']([^"\']+)["\']\)', src)
                if dom_id not in id_set
            }
        )
        if missing_ids:
            failures.append(f"{js_file} references unknown DOM IDs: {missing_ids}")


def check_shell_and_rust(failures: list[str]) -> None:
    if shutil.which("shellcheck"):
        sh_files = [
            str(p)
            for p in list((ROOT / ".githooks").glob("*")) + list((ROOT / "scripts").glob("*.sh"))
            if p.is_file()
        ]
        if sh_files:
            res = subprocess.run(["shellcheck", *sh_files], capture_output=True, text=True)
            if res.returncode != 0:
                failures.append(f"shellcheck failed:\n{res.stdout}{res.stderr}".strip())

    rs_src = ROOT / "src" / "excess_layers.rs"
    if rs_src.exists() and shutil.which("rustc"):
        with tempfile.TemporaryDirectory(prefix="excess_layers_test_") as tmp:
            test_bin = Path(tmp) / "excess_layers_test"
            comp = subprocess.run(
                ["rustc", "--edition=2024", "--test", "-D", "warnings", str(rs_src), "-o", str(test_bin)],
                capture_output=True,
                text=True,
            )
            if comp.returncode != 0:
                failures.append(f"rustc test compile failed for src/excess_layers.rs:\n{comp.stderr.strip()}")
            else:
                run = subprocess.run([str(test_bin)], capture_output=True, text=True)
                if run.returncode != 0:
                    failures.append(f"Rust unit tests failed:\n{run.stdout}{run.stderr}".strip())

    if shutil.which("node"):
        smoke_js = """
const assert = require("assert");
const fs = require("fs");
(async () => {
  const ex = (await WebAssembly.instantiate(fs.readFileSync("excess_layers.wasm"))).instance.exports;
  for (const fn of ["limited_expected_value", "expected_layer", "simulated_layer", "simulation_hits", "simulation_se", "exceedance_prob", "severity_pdf"]) {
    assert.strictEqual(typeof ex[fn], "function", `excess_layers.wasm missing ${fn}`);
  }
  const primary = ex.expected_layer(1, 100000, 350000, 0);
  const excess = ex.expected_layer(1, 100000, 350000, 1);
  assert.ok(Math.abs(primary - 61707.51) < 0.05, `primary=${primary}`);
  assert.ok(Math.abs(excess - 29650.34) < 0.05, `excess=${excess}`);

  const rare = ex.simulated_layer(0, 975000, 1000000, 1);
  assert.strictEqual(ex.simulation_hits(), 1);
  assert.ok(Math.abs(rare - ex.simulation_se()) < 1e-10);

  // Compare a reused simulation with a fresh module after each distribution change.
  const module = await WebAssembly.compile(fs.readFileSync("excess_layers.wasm"));
  function stats(e, body, tail, top) {
    const mean = body === null ? e.simulated_layer(tail, 100000, top, 1)
      : e.spliced_simulated_layer(body, tail, 100000, top, 1);
    return [mean, e.simulation_hits(), e.simulation_se()];
  }
  for (const [body, tail] of [[null, 1], [null, 2], [0, 2], [1, 2], [1, 0], [null, 1]]) {
    for (const top of [350000, 1000000]) {
      const fresh = new WebAssembly.Instance(module).exports;
      assert.deepStrictEqual(stats(ex, body, tail, top), stats(fresh, body, tail, top));
    }
  }

  const rk = (await WebAssembly.instantiate(fs.readFileSync("reserving_kernels.wasm"))).instance.exports;
  for (const fn of ["memory", "rk_n_max", "rk_tri_ptr", "rk_chain_ladder", "rk_mack", "rk_cape_cod"]) {
    assert.ok(fn in rk, `reserving_kernels.wasm missing ${fn}`);
  }
})().catch((err) => { console.error(err); process.exit(1); });
"""
        res = subprocess.run(["node", "-e", smoke_js], cwd=str(ROOT), capture_output=True, text=True)
        if res.returncode != 0:
            failures.append(f"WASM export smoke test failed:\n{res.stderr.strip()}")


def rects_overlap(a: dict, b: dict) -> bool:
    return not (
        a["right"] <= b["left"] + 1
        or a["left"] >= b["right"] - 1
        or a["bottom"] <= b["top"] + 1
        or a["top"] >= b["bottom"] - 1
    )


def run_browser_checks(failures: list[str]) -> None:
    from playwright.sync_api import sync_playwright

    handler = functools.partial(WasmHandler, directory=str(ROOT))
    httpd = socketserver.TCPServer(("127.0.0.1", 0), handler)
    port = httpd.server_address[1]
    threading.Thread(target=httpd.serve_forever, daemon=True).start()
    base_url = f"http://127.0.0.1:{port}"

    executable = shutil.which("chromium") or shutil.which("chromium-browser") or shutil.which("google-chrome")
    launch_kwargs = {"executable_path": executable} if executable else {}

    try:
        with sync_playwright() as p:
            browser = p.chromium.launch(**launch_kwargs)
            context = browser.new_context(viewport={"width": 1440, "height": 900})
            page = context.new_page()

            page_errors: list[str] = []
            failed_requests: list[str] = []

            page.on("pageerror", lambda e: page_errors.append(f"pageerror: {e}"))
            page.on(
                "console",
                lambda m: page_errors.append(f"console.error: {m.text}")
                if m.type == "error" and "umami" not in m.text.lower()
                else None,
            )
            page.on(
                "response",
                lambda r: failed_requests.append(f"{r.status} {r.url}")
                if r.url.startswith(base_url) and r.status >= 400
                else None,
            )

            # 1. Load home & verify both WASM simulators hydrate
            page.goto(f"{base_url}/", wait_until="domcontentloaded")
            page.wait_for_selector("#excess-layers[data-ready]", timeout=8000)
            page.wait_for_selector("#reserving-lab[data-ready]", state="attached", timeout=8000)

            ilf_val = page.locator("#ilf").text_content()
            sim_delta = page.locator("#sim-delta").text_content()
            if ilf_val != "1.48×":
                failures.append(f"Unexpected baseline ILF: {ilf_val!r}")
            if sim_delta != "+0.3% vs. formula":
                failures.append(f"Missing MC error label: {sim_delta!r}")

            # 1b. Switch Distribution to Gamma–Pareto, pick body k = 6.0, and verify labels & ILF update
            if page.locator("#body-severity-row").is_visible():
                failures.append("Gamma body row should be hidden when Lognormal is active")
            page.click('[data-severity-model="spliced"]')
            if not page.locator("#body-severity-row").is_visible():
                failures.append("Gamma body row did not appear after selecting Gamma–Pareto")
            if page.locator("#tail-label").text_content() != "Pareto tail (α)":
                failures.append(f"Expected 'Pareto tail (α)' label, got {page.locator('#tail-label').text_content()!r}")
            page.click('[data-body="2"]')
            tail_first = page.locator('[data-tail="0"]').text_content()
            if tail_first != "4.0":
                failures.append(f"Expected Pareto tail label '4.0' after Gamma–Pareto click, got {tail_first!r}")
            spliced_ilf = page.locator("#ilf").text_content()
            if not spliced_ilf or not spliced_ilf.endswith("×") or spliced_ilf == "NaN×":
                failures.append(f"Invalid Gamma + Pareto ILF: {spliced_ilf!r}")
            page.click('[data-severity-model="lognormal"]')
            if page.locator("#body-severity-row").is_visible():
                failures.append("Gamma body row did not hide after returning to Lognormal")

            page.check("#width-lock")
            page.fill("#attach-input", "150")
            page.press("#attach-input", "Enter")
            if page.input_value("#top-input") != "400":
                failures.append("A locked $250k layer changed width")
            page.click("#reset-case")
            page.click("#slide-ilf .info-tip >> nth=0")
            page.keyboard.press("Escape")
            if not page.locator("#slide-ilf .info-tip:focus").count():
                failures.append("Closing a definition failed to return focus")

            # Only the selected panel should participate in the focus order.
            page.focus("#tab-ilf")
            page.keyboard.press("ArrowRight")
            if not page.locator("#tab-reserving:focus[aria-selected=true]").count():
                failures.append("ArrowRight did not activate the reserving tab")
            for selector in ("#reset-case", "#share-case", "[data-res-dataset=raa]"):
                page.keyboard.press("Tab")
                if not page.locator(selector + ":focus").count():
                    failures.append(f"Unexpected focus order at {selector}")
            if page.url != base_url + "/reserving/" or page.is_visible("#slide-ilf"):
                failures.append("Active panel and canonical route disagree")
            if page.eval_on_selector('link[rel="icon"]', "icon => icon.href") != base_url + "/favicon.svg":
                failures.append("Tab switch changed favicon URL")
            if not page.evaluate("""() => {
                const bars = document.querySelectorAll('.chart-bar-group');
                if (bars.length !== 10) return false;
                const line = bars[9].querySelector('.chart-whisker');
                const rect = bars[9].querySelector('.chart-bar-reported');
                return line && +line.getAttribute('y2') > +rect.getAttribute('y') + +rect.getAttribute('height');
            }"""):
                failures.append("RAA year 10 minus one SE should extend below zero")
            res_ibnr = page.locator("#res-ibnr").text_content()
            res_se = page.locator("#res-se").text_content()
            if res_ibnr != "$52.1M" or res_se != "$26.9M":
                failures.append(f"Unexpected RAA Mack baseline: IBNR={res_ibnr!r}, SE={res_se!r}")
            cf_6m = page.locator("#res-cf-6m-inc").text_content()
            cf_12m = page.locator("#res-cf-12m-cum").text_content()
            cf_18m = page.locator("#res-cf-18m-cum").text_content()
            if cf_6m != "$8.8M" or cf_12m != "$17.5M" or cf_18m != "$24.0M":
                failures.append(
                    f"Unexpected RAA incurred emergence: 6m={cf_6m!r}, 12m={cf_12m!r}, 18m={cf_18m!r}"
                )

            page.click('[data-res-method="bf"]')
            if page.text_content("#res-ibnr") != "$68.4M" or page.locator(".chart-whisker").count():
                failures.append("RAA BF should have its own estimate without Mack whiskers")
            page.click('[data-res-dataset="auto"]')
            page.click('[data-res-method="cc"]')
            page.click('[data-res-view="pattern"]')
            if "US Auto" not in (page.locator("#res-chart-label").text_content() or ""):
                failures.append("Reserving chart label did not update to US Auto")

            if page.text_content("#runoff-title") != "Payment runoff":
                failures.append("Paid triangle mislabeled")
            page.click('[data-res-view="ultimate"]')
            page.click('[data-res-method="bf"]')
            page.fill("#res-elr-input", "75.5")
            valid = page.text_content("#res-ibnr")
            if page.locator(".chart-whisker").count() or "Mack" in page.inner_text("#risk-label"):
                failures.append("Mack uncertainty applied to BF")
            page.fill("#res-elr-input", "300")
            if not page.inner_text("#elr-error") or page.text_content("#res-ibnr") != valid:
                failures.append("Out-of-range ELR should preserve the last valid estimate with an error")
            page.press("#res-elr-input", "Tab")
            if page.input_value("#res-elr-input") != "75.5":
                failures.append("ELR input disagrees with last valid estimate")
            page.click("#res-audit summary")
            page.wait_for_selector("#res-tables table", state="attached", timeout=3000)
            if page.locator("#res-tables table").count() != 3:
                failures.append("Missing triangle, development or accident year table")
            region = page.locator("#res-tables .audit-table").first.element_handle()
            page.click('[data-res-method="cl"]')
            if not region.evaluate("el => el.isConnected && el.querySelectorAll('thead th').length === 10"):
                failures.append("Changing reserving method lost the table or its Mack columns")
            page.click('[data-res-method="bf"]')
            if region.evaluate("el => el.querySelectorAll('thead th').length") != 7:
                failures.append("BF retained a Mack column")
            context.grant_permissions(["clipboard-read", "clipboard-write"])
            page.click("#share-case")
            page.wait_for_function("document.querySelector('#share-status').textContent.includes('copied')")
            link = page.evaluate("navigator.clipboard.readText()")
            page.wait_for_function("new URL(location.href).searchParams.get('elr') === '75.5'", timeout=3000)
            if link != page.url + "#lab":
                failures.append(f"Incorrect scenario link {link}")
            shared = browser.new_page()
            shared.goto(link, wait_until="domcontentloaded")
            shared.wait_for_selector("#reserving-lab[data-ready]", timeout=8000)
            if shared.text_content("#res-ibnr") != valid or shared.input_value("#res-elr-input") != "75.5":
                failures.append("New browser session did not restore the shared BF scenario")
            shared.close()
            page.evaluate("""() => {
                const slider = document.querySelector('#res-tail-slider');
                for (let i = 1; i <= 125; i++) {
                    slider.value = 1 + (i % 21) / 100;
                    slider.dispatchEvent(new Event('input'));
                }
            }""")
            page.wait_for_function("new URL(location.href).searchParams.get('tail') === '1.2'", timeout=3000)
            if page.text_content("#res-tail-value") != "1.20×":
                failures.append("Tail drag did not settle on the last input")
            page.click("#reset-case")
            page.click("#tab-ilf")

            # Check both sides of responsive breakpoints, including a 320 CSS pixel viewport.
            for width in (320, 375, 390, 720, 834, 900, 1024, 1440):
                height = 900
                label = "layout"
                page.set_viewport_size({"width": width, "height": height})
                page.wait_for_timeout(120)
                geom = page.evaluate(
                    """() => {
                        const r = el => {
                            const b = el.getBoundingClientRect();
                            return { left: b.left, right: b.right, top: b.top, bottom: b.bottom, width: b.width, height: b.height };
                        };
                        return {
                            overflow: document.documentElement.scrollWidth > document.documentElement.clientWidth,
                            scrollWidth: document.documentElement.scrollWidth,
                            clientWidth: document.documentElement.clientWidth,
                            switcher: r(document.querySelector('.lab-switcher')),
                            prev: r(document.getElementById('tab-ilf')),
                            next: r(document.getElementById('tab-reserving')),
                            title: r(document.getElementById('lab-title')),
                            workCols: getComputedStyle(document.querySelector('#work .editorial-columns')).display,
                        };
                    }"""
                )
                if geom["overflow"]:
                    failures.append(
                        f"[{label} {width}px] horizontal page overflow: {geom['scrollWidth']} > {geom['clientWidth']}"
                    )
                if rects_overlap(geom["prev"], geom["next"]):
                    failures.append(f"[{label} {width}px] lab tabs overlap")
                if rects_overlap(geom["title"], geom["prev"]) or rects_overlap(geom["title"], geom["next"]):
                    failures.append(f"[{label} {width}px] tabs overlap lab title")
                if geom["workCols"] != "grid":
                    failures.append(f"[{label} {width}px] #work .editorial-columns display={geom['workCols']!r}")

            # 4. Verify dark theme toggle & #work anchor visibility
            page.set_viewport_size({"width": 1440, "height": 900})
            page.click("#theme-toggle")
            if page.evaluate("document.documentElement.dataset.theme") != "dark":
                failures.append("Theme toggle did not switch to dark mode")
            page.goto(f"{base_url}/#work", wait_until="domcontentloaded")
            page.wait_for_function(
                "parseFloat(getComputedStyle(document.getElementById('work')).opacity) >= 0.99",
                timeout=2000,
            )

            # Regression for sparse losses rounded to zero, plus original entry points.
            page.goto(base_url + "/?a=975000&b=1000000&tail=0", wait_until="domcontentloaded")
            page.wait_for_selector("#excess-layers[data-ready]", timeout=8000)
            if (page.text_content("#loss-excess-key") != "$0.11"
                    or page.text_content("#sim-check") != "$0.38"
                    or "Sparse" not in page.inner_text("#sim-delta")):
                failures.append("Rare losses rounded to zero or compared using unstable relative error")
            page.click('[data-severity-model="spliced"]')
            page.keyboard.press("Control+k")
            page.keyboard.press("ArrowUp")
            active = page.get_attribute("#cmd-input", "aria-activedescendant")
            if active != page.get_attribute('#cmd-list [aria-selected="true"]', 'id'):
                failures.append("Quick jump selection is out of sync")
            page.keyboard.press("Tab")
            if not page.locator("#cmd-close:focus").count():
                failures.append("Quick jump has extra tab stops")
            page.keyboard.press("Shift+Tab")
            page.fill("#cmd-input", "high")
            page.press("#cmd-input", "Enter")
            page.wait_for_function("location.hash === '#lab'", timeout=3000)
            if (page.input_value("#attach-input") != "250" or page.input_value("#top-input") != "1000"
                    or not page.locator('[data-severity-model="lognormal"][aria-pressed=true]').count()):
                failures.append("High layer command did not restore the lognormal scenario")
            for path in ("/reserving/", "/?lab=reserving", "/#reserving-lab"):
                page.goto(base_url + path, wait_until="domcontentloaded")
                page.wait_for_selector("#reserving-lab[data-ready]", timeout=8000)
                if not page.is_visible("#reserving-title") or page.is_visible("#slide-ilf"):
                    failures.append(f"Wrong panel on {path}")
            page.set_viewport_size({"width": 375, "height": 700})
            page.locator("#menu-toggle").press("Enter")
            page.keyboard.press("Tab")
            if not page.locator("#primary-nav a:first-child:focus").count():
                failures.append("Menu does not lead to the first navigation link")
            page.keyboard.press("Escape")
            if page.is_visible("#primary-nav") or not page.locator("#menu-toggle:focus").count():
                failures.append("Escape should close navigation and return focus to Menu")
            static = browser.new_page(java_script_enabled=False)
            static.goto(base_url + "/reserving/", wait_until="domcontentloaded")
            if not static.is_visible("#reserving-title") or static.is_visible("#slide-ilf"):
                failures.append("Static reserving page shows wrong example")
            demo = base_url + "/methods/gaussian-transfer/"
            static.goto(demo, wait_until="domcontentloaded")
            if static.inner_text("#mean") != "109.52" or not static.is_visible("#snippet"):
                failures.append("Static Gaussian example missing")
            static.close()

            for folder in ("methods", "kernels"):
                for file in sorted((ROOT / folder).rglob("index.html")):
                    path = "/" + str(file.parent.relative_to(ROOT)) + "/"
                    page.goto(base_url + path, wait_until="domcontentloaded")
                    if page.get_attribute("link[rel=canonical]", "href") != "https://sinisterrob.github.io" + path:
                        failures.append(f"Incorrect canonical on {path}")
                    if folder == "methods":
                        for target in ("rust", "result"):
                            if not page.locator(f'.jumps a[href="#{target}"]').count() or not page.locator("#" + target).count():
                                failures.append(f"Missing jump to {target} on {path}")
                    for width in (320, 1280):
                        page.set_viewport_size({"width": width, "height": 900})
                        if page.evaluate("document.documentElement.scrollWidth > innerWidth"):
                            failures.append(f"Overflow at {width}px on {path}")

            page.goto(base_url + "/kernels/", wait_until="domcontentloaded")
            page.click(".feature")
            page.wait_for_selector("#shift:enabled", timeout=8000)
            for button in page.locator("[data-copy]").all():
                button.press("Enter")
                page.wait_for_function("id => document.getElementById(id).textContent === 'Copied'", arg=button.get_attribute("id"), timeout=4000)
                if page.evaluate("navigator.clipboard.readText()") != page.text_content("#" + button.get_attribute("data-copy")):
                    failures.append("Copied text differs from the displayed example")
            page.locator("#shift").press("End")
            if page.inner_text("#mean") != "134.53" or page.inner_text("#current") != "New 86.3%":
                failures.append("Wrong Gaussian shift response")
            page.locator("#target").press("Home")
            if page.inner_text("#mean") != "139.98":
                failures.append("Wrong Gaussian precision response")
            page.click("#reset")
            if page.inner_text("#mean") != "109.52" or page.inner_text("#spread") != "Posterior SD 9.76":
                failures.append("Wrong Gaussian baseline after reset")

            if page_errors:
                failures.extend(page_errors)
            if failed_requests:
                failures.extend([f"HTTP error: {r}" for r in failed_requests])

            browser.close()
    finally:
        httpd.shutdown()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--static-only",
        action="store_true",
        help="Run static HTML/CSS/JS/Rust/WASM/shell checks without launching Chromium",
    )
    args = parser.parse_args()

    failures: list[str] = []
    id_set = check_html(failures)
    for name in ("base.css", "style.css", "reference.css"):
        check_css(failures, name)
    check_js(id_set, failures)
    check_shell_and_rust(failures)

    if not args.static_only:
        run_browser_checks(failures)

    if failures:
        print("verify-site FAILED:", file=sys.stderr)
        for item in failures:
            print(f"  - {item}", file=sys.stderr)
        return 1

    mode = "static" if args.static_only else "static + browser, scenarios, keyboard and 320–1440px layout"
    print(f"verify-site OK ({mode})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
