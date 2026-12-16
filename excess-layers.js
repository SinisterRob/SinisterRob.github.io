import { selectLab, updateScenario, settings, dataTable } from './labs.js?v=20261215b';

const GROUND_UP_MEAN = 100_000;
const MIN_VALUE = 25_000;
const MAX_LIMIT = 1_000_000;
const LIMIT_STEP = 25_000;
const PDF_MAX = 1_000_000;
const TAILS = ['Lighter', 'Moderate', 'Heavier'];
const TAIL_SIGMAS = ['σ = 0.55', 'σ = 1.00', 'σ = 1.55'];
const PARETO_ALPHAS = ['α = 4.0', 'α = 2.5', 'α = 1.7'];
const PARETO_BTN_LABELS = ['4.0', '2.5', '1.7'];
const LOGNORMAL_BTN_LABELS = ['0.55', '1.00', '1.55'];
const BODIES = ['Dispersed', 'Moderate', 'Tight'];
const BODY_SHAPES = ['k = 1.2', 'k = 2.5', 'k = 6.0'];

const dollars = new Intl.NumberFormat('en-US', {
  style: 'currency',
  currency: 'USD',
  maximumFractionDigits: 0,
});

const percent = new Intl.NumberFormat('en-US', {
  style: 'percent',
  minimumFractionDigits: 1,
  maximumFractionDigits: 1,
});

const compactDollars = value => {
  if (value >= 1_000_000) {
    const m = value / 1_000_000;
    return `$${Number.isInteger(m) ? m : m.toFixed(2).replace(/0$/, '')}M`;
  }
  return `$${Math.round(value / 1000)}k`;
};

const compactDollarsPrecise = value => {
  if (value >= 1_000_000) return `$${(value / 1_000_000).toFixed(2).replace(/\.?0+$/, '')}M`;
  if (value >= 1000) return `$${(value / 1000).toFixed(1).replace(/\.0$/, '')}k`;
  return dollars.format(value);
};
const ratio = value => `${value.toFixed(2)}×`;
const money = v => v > 0 && v < 0.01 ? '<$0.01' : v > 0 && v < 10 ? `$${v.toFixed(2)}` : dollars.format(v);
const chance = p => p > 0 && p < 0.001 ? (p < 0.0001 ? '<0.01%' : `${(100*p).toFixed(2)}%`) : percent.format(p);
const byId = id => document.getElementById(id);

const debugAnalytics = new URLSearchParams(window.location.search).has('debug_analytics');
const pageStart = performance.now();
const pendingAnalytics = [];
let labEngaged = false;
let labController = null;

const OUTBOUND_MAP = {
  'linkedin-hero': { target: 'linkedin', location: 'hero' },
  'github-hero': { target: 'github', location: 'hero' },
  'rust-source': { target: 'rust_source', location: 'lab' },
  'cas-actuarial-review': { target: 'actuarial_review', location: 'lab' },
  'linkedin-experience': { target: 'linkedin', location: 'experience' },
  'github-interests': { target: 'github', location: 'interests' },
  'reserving-kernels': { target: 'reserving_kernels', location: 'interests' },
  'pricing-kernels': { target: 'pricing_kernels', location: 'interests' },
  'ut-scholarship': { target: 'ut_scholarship', location: 'background' },
  'ut-case-comp': { target: 'ut_case_comp', location: 'background' },
  'linkedin-footer': { target: 'linkedin', location: 'footer' },
  'github-footer': { target: 'github', location: 'footer' },
};

function flushAnalytics() {
  if (!window.umami) return;
  while (pendingAnalytics.length) {
    const item = pendingAnalytics.shift();
    try {
      if (item.kind === 'identify' && typeof window.umami.identify === 'function') {
        window.umami.identify(item.payload);
      } else if (item.kind === 'track' && typeof window.umami.track === 'function') {
        window.umami.track(item.name, item.payload);
      } else if (item.kind === 'error' && typeof window.umami.captureException === 'function') {
        window.umami.captureException(item.error, item.payload);
      }
    } catch {
      // Analytics must never interrupt UX.
    }
  }
}

function track(eventName, payload = {}) {
  // Count controls used without recording the visitor's scenario.
  if (eventName === 'lab_interact') payload = {control: payload.control};
  if (debugAnalytics) {
    console.info('[analytics:event]', eventName, payload);
  }
  try {
    if (window.umami && typeof window.umami.track === 'function') {
      window.umami.track(eventName, payload);
    } else if (pendingAnalytics.length < 32) {
      pendingAnalytics.push({ kind: 'track', name: eventName, payload });
    }
  } catch {
    // Analytics must never interrupt UX.
  }
}

function identifySession(traits) {
  if (debugAnalytics) {
    console.info('[analytics:identify]', traits);
  }
  try {
    if (window.umami && typeof window.umami.identify === 'function') {
      window.umami.identify(traits);
    } else if (pendingAnalytics.length < 32) {
      pendingAnalytics.push({ kind: 'identify', payload: traits });
    }
  } catch {
    // Analytics must never interrupt UX.
  }
}

function captureError(error, tags = {}) {
  if (debugAnalytics) {
    console.info('[analytics:error]', error, tags);
  }
  try {
    if (window.umami && typeof window.umami.captureException === 'function') {
      window.umami.captureException(error, { tags });
    } else if (pendingAnalytics.length < 32) {
      pendingAnalytics.push({ kind: 'error', error, payload: { tags } });
    }
  } catch {
    // Analytics must never interrupt UX.
  }
}

function timeBucket(ms) {
  const sec = ms / 1000;
  if (sec < 5) return '<5s';
  if (sec < 15) return '5-15s';
  if (sec < 60) return '15-60s';
  return '60s+';
}

function deriveChannel() {
  const params = new URLSearchParams(window.location.search);
  const utm = params.get('utm_source')?.trim().toLowerCase();
  if (utm) return utm.slice(0, 32);
  if (!document.referrer) return 'direct';
  try {
    const host = new URL(document.referrer).hostname.replace(/^www\./, '').toLowerCase();
    if (host.includes('linkedin')) return 'linkedin';
    if (host.includes('github')) return 'github';
    if (host.includes('google')) return 'google';
    if (host.includes('bing')) return 'bing';
    if (host.includes('duckduckgo')) return 'duckduckgo';
    if (host.includes('casact')) return 'cas';
    if (host.includes('utexas')) return 'utexas';
    if (host === window.location.hostname) return 'internal';
    return 'referral';
  } catch {
    return 'referral';
  }
}

function getViewportTier() {
  const w = window.innerWidth;
  if (w < 640) return 'mobile';
  if (w < 1024) return 'tablet';
  return 'desktop';
}

function trackLabEngagement(trigger) {
  if (labEngaged) return;
  labEngaged = true;
  track('lab_engaged', {
    trigger,
    time_bucket: timeBucket(performance.now() - pageStart),
  });
}

function initAnalytics() {
  const umamiScript = document.querySelector('script[data-website-id]');
  if (umamiScript) {
    umamiScript.addEventListener('load', flushAnalytics, { once: true });
  }
  window.addEventListener('load', flushAnalytics, { once: true });

  const seenSections = new Set();
  let engagedFired = false;

  function fireEngagedReader(trigger) {
    if (engagedFired) return;
    engagedFired = true;
    track('engaged_reader', {
      trigger,
      sections: seenSections.size,
      lab_engaged: labEngaged ? 'yes' : 'no',
    });
  }

  document.addEventListener('click', event => {
    const tracked = event.target.closest('[data-track]');
    if (tracked) {
      const mapped = OUTBOUND_MAP[tracked.dataset.track] || {
        target: tracked.dataset.track,
        location: 'page',
      };
      track('outbound_click', mapped);
      return;
    }

    const nav = event.target.closest('[data-nav]');
    if (nav) {
      const raw = nav.dataset.nav;
      let source = 'desktop_nav';
      let target = raw;
      if (nav.closest('.mobile-nav')) {
        source = 'mobile_nav';
      } else if (raw.startsWith('hero-')) {
        source = 'hero_cta';
        target = raw.slice(5);
      } else if (raw.startsWith('interests-')) {
        source = 'interests_card';
        target = raw.slice(10);
      } else if (raw.startsWith('footer-')) {
        source = 'footer';
        target = raw.slice(7);
      }
      track('nav_click', { target, source });
      return;
    }

    const contact = event.target.closest('[data-contact]');
    if (contact) {
      track('contact_click', { method: contact.dataset.contact });
    }
  });

  // One-shot section funnel tracking
  if ('IntersectionObserver' in window) {
    const sectionObserver = new IntersectionObserver(
      entries => {
        entries.forEach(entry => {
          const id = entry.target.id;
          if (entry.isIntersecting && id && !seenSections.has(id)) {
            seenSections.add(id);
            track('section_view', { section: id });
            sectionObserver.unobserve(entry.target);
            if ((id === 'about' || id === 'contact') && performance.now() - pageStart >= 10_000) {
              fireEngagedReader('deep_read');
            }
          }
        });
      },
      { threshold: 0.35 },
    );
    document.querySelectorAll('main section[id], footer[id]').forEach(el => sectionObserver.observe(el));
  }

  // Active visible-tab 30s dwell milestone
  let visibleMs = 0;
  let visibleSince = document.visibilityState === 'visible' ? performance.now() : null;
  let dwellTimer;

  function scheduleDwell() {
    if (engagedFired || visibleSince === null) return;
    const remaining = Math.max(0, 30_000 - visibleMs);
    clearTimeout(dwellTimer);
    dwellTimer = setTimeout(() => {
      if (!engagedFired && document.visibilityState === 'visible') {
        fireEngagedReader('dwell_30s');
      }
    }, remaining);
  }

  document.addEventListener('visibilitychange', () => {
    if (engagedFired) return;
    if (document.visibilityState === 'hidden' && visibleSince !== null) {
      visibleMs += performance.now() - visibleSince;
      visibleSince = null;
      clearTimeout(dwellTimer);
    } else if (document.visibilityState === 'visible' && visibleSince === null) {
      visibleSince = performance.now();
      scheduleDwell();
    }
  });
  scheduleDwell();

  // High-intent executive / recruiter signals: print/PDF save & manual text copy (section ID only, zero PII)
  window.addEventListener('beforeprint', () => {
    track('print_page', { theme: document.documentElement.dataset.theme || 'light' });
  });

  document.addEventListener('copy', () => {
    const sel = window.getSelection();
    if (!sel || !sel.toString().trim()) return;
    const anchor = sel.anchorNode;
    const el = anchor && anchor.nodeType === 1 ? anchor : anchor?.parentElement;
    const section = el?.closest('section[id], footer[id]')?.id || (el?.closest('.hero') ? 'hero' : 'other');
    track('text_copy', { section });
  });
}

let toggleThemeFn = () => {};

function initTheme() {
  const root = document.documentElement;
  const button = byId('theme-toggle');
  const themeColor = document.querySelector('meta[name="theme-color"]');

  function apply(theme) {
    root.dataset.theme = theme;
    const isDark = theme === 'dark';
    const next = isDark ? 'light' : 'dark';
    button.setAttribute('aria-pressed', String(isDark));
    button.setAttribute('aria-label', `Switch to ${next} theme`);
    button.title = `Switch to ${next} theme`;
    if (themeColor) {
      themeColor.content = isDark ? '#0e1013' : '#f7f4ee';
    }
  }

  let initial = root.dataset.theme === 'dark' ? 'dark' : 'light';
  try {
    const saved = localStorage.getItem('rj-theme');
    if (saved === 'dark' || saved === 'light') {
      initial = saved;
    } else if (window.matchMedia('(prefers-color-scheme: dark)').matches) {
      initial = 'dark';
    }
  } catch {
    // Keep pre-paint theme when storage is unavailable.
  }

  apply(initial);
  toggleThemeFn = () => {
    const next = root.dataset.theme === 'dark' ? 'light' : 'dark';
    apply(next);
    track('theme_toggle', { to: next });
    try {
      localStorage.setItem('rj-theme', next);
    } catch {
      // Theme toggle still works for the current session without storage.
    }
  };
  button.addEventListener('click', toggleThemeFn);
}

let copyEmailFn = async () => false;

function initCopyEmail() {
  const button = byId('copy-email');
  const status = byId('copy-status');
  const label = button?.querySelector('.copy-label');
  if (!button) return;

  let resetTimer;
  copyEmailFn = async () => {
    const email = button.dataset.email || 'robertdjurgens@gmail.com';
    let copied = false;

    try {
      if (navigator.clipboard && window.isSecureContext) {
        await navigator.clipboard.writeText(email);
        copied = true;
      }
    } catch {
      copied = false;
    }

    if (!copied) {
      try {
        const input = document.createElement('textarea');
        input.value = email;
        input.setAttribute('readonly', '');
        input.style.position = 'fixed';
        input.style.opacity = '0';
        document.body.appendChild(input);
        input.select();
        copied = document.execCommand('copy');
        document.body.removeChild(input);
      } catch {
        copied = false;
      }
    }

    if (copied) {
      track('contact_click', { method: 'copy_email' });
      if (label) label.textContent = 'Copied ✓';
      else button.textContent = 'Copied ✓';
      button.classList.add('is-copied');
      if (status) status.textContent = `Copied ${email} to clipboard.`;
      clearTimeout(resetTimer);
      resetTimer = setTimeout(() => {
        if (label) label.textContent = 'Copy email';
        else button.textContent = 'Copy email';
        button.classList.remove('is-copied');
      }, 2000);
    }
    if (!copied && status) status.textContent = 'Copy failed. Select the email address above to copy it manually.';
    return copied;
  };

  button.addEventListener('click', copyEmailFn);
}

function initNavInert() {
  const primary = byId('primary-nav');
  const mobile = byId('mobile-nav');
  if (!primary || !mobile) return;
  const mq = window.matchMedia('(max-width: 56rem)');
  function sync() {
    const isMobile = mq.matches;
    primary.inert = isMobile;
    primary.setAttribute('aria-hidden', String(isMobile));
    mobile.inert = !isMobile;
    mobile.setAttribute('aria-hidden', String(!isMobile));
  }
  if (typeof mq.addEventListener === 'function') mq.addEventListener('change', sync);
  else if (typeof mq.addListener === 'function') mq.addListener(sync);
  sync();
}

function initScrollOrientation() {
  const bar = byId('scroll-progress-bar');
  const targets = [...document.querySelectorAll('main section[id], footer[id]')];
  const navLinks = [...document.querySelectorAll('.site-nav a[data-nav], .mobile-nav a[data-nav]')];
  let activeId = null;
  let anchor = location.hash.slice(1);
  window.addEventListener('hashchange', () => {
    anchor = location.hash.slice(1);
    requestUpdate();
  });
  for (const event of ['wheel', 'touchmove', 'keydown', 'pointerdown']) {
    window.addEventListener(event, () => { anchor = ''; }, {passive: true});
  }
  navLinks.forEach(link => link.addEventListener('click', () => {
    anchor = link.dataset.nav;
    requestUpdate();
  }));
  let ticking = false;

  function setActive(id) {
    if (id === activeId) return;
    activeId = id;
    navLinks.forEach(link => {
      const match = link.dataset.nav === id;
      link.classList.toggle('is-active', match);
      if (match) link.setAttribute('aria-current', 'location');
      else link.removeAttribute('aria-current');
    });
  }

  function update() {
    ticking = false;
    const scrollTop = window.scrollY || document.documentElement.scrollTop || 0;
    const maxScroll = Math.max(1, document.documentElement.scrollHeight - window.innerHeight);
    const pct = Math.min(1, Math.max(0, scrollTop / maxScroll));
    if (bar) {
      bar.style.transform = `scaleX(${pct.toFixed(4)})`;
    }

    if (anchor && targets.some(el => el.id === anchor)) {
      setActive(anchor);
      return;
    }
    // Near top, clear the current section.
    if (scrollTop < 140) {
      setActive(null);
      return;
    }

    // Near bottom: highlight Contact
    if (scrollTop + window.innerHeight >= document.documentElement.scrollHeight - 40) {
      setActive('contact');
      return;
    }

    const probe = window.innerHeight * 0.34;
    let current = targets[0]?.id || null;
    for (const el of targets) {
      const rect = el.getBoundingClientRect();
      if (rect.top <= probe) {
        current = el.id;
      } else {
        break;
      }
    }
    setActive(current);
  }

  function requestUpdate() {
    if (!ticking) {
      ticking = true;
      window.requestAnimationFrame(update);
    }
  }

  window.addEventListener('scroll', requestUpdate, { passive: true });
  window.addEventListener('resize', requestUpdate, { passive: true });
  update();
}

function initReveal() {
  const sections = [...document.querySelectorAll('[data-reveal]')];
  if (!sections.length) return;
  if (window.matchMedia('(prefers-reduced-motion: reduce)').matches) return;

  function sweepVisible() {
    const threshold = window.innerHeight * 0.96;
    sections.forEach(el => {
      if (!el.classList.contains('is-pending')) return;
      const rect = el.getBoundingClientRect();
      // Reveal if entering viewport OR already scrolled past (prevents stuck hidden sections on fast scroll / anchor jumps)
      if (rect.top <= threshold) {
        el.classList.remove('is-pending');
      }
    });
  }

  const fold = window.innerHeight * 0.96;
  sections.forEach(el => {
    const rect = el.getBoundingClientRect();
    if (rect.top > fold) {
      el.classList.add('is-pending');
    }
  });

  if ('IntersectionObserver' in window) {
    const observer = new IntersectionObserver(
      entries => {
        entries.forEach(entry => {
          if (entry.isIntersecting || entry.boundingClientRect.top <= window.innerHeight) {
            entry.target.classList.remove('is-pending');
            observer.unobserve(entry.target);
          }
        });
      },
      { rootMargin: '0px 0px 40px 0px', threshold: 0.01 },
    );
    sections.forEach(el => {
      if (el.classList.contains('is-pending')) observer.observe(el);
    });
  }

  window.addEventListener('scroll', sweepVisible, { passive: true });
  window.addEventListener('hashchange', sweepVisible);
  window.addEventListener('beforeprint', () => {
    sections.forEach(el => el.classList.remove('is-pending'));
  });
}

function initMethodologyDrawer() {
  const drawer = byId('method-drawer');
  if (!drawer) return;

  drawer.addEventListener('toggle', () => {
    track('lab_interact', {
      control: 'methodology',
      value: drawer.open ? 'open' : 'close',
    });
  });
}

function initPrintButton() {
  const btn = byId('print-brief');
  if (!btn) return;
  btn.addEventListener('click', () => window.print());
}

function initCommandPalette() {
  const dialog = byId('cmd-dialog');
  const trigger = byId('cmd-trigger');
  const input = byId('cmd-input');
  const list = byId('cmd-list');
  const closeBtn = byId('cmd-close');
  const kbd = byId('cmd-kbd');
  if (!dialog || !trigger || !input || !list) return;

  const isMac = /Mac|iPhone|iPad|iPod/i.test(navigator.platform || navigator.userAgent);
  if (kbd) kbd.textContent = isMac ? '⌘K' : 'Ctrl K';

  const items = [
    { group: 'Navigate', label: 'Open excess layers', sub: 'ILF', keywords: 'severity pricing increased limits', run: () => { selectLab(0); jumpTo('#lab', 'lab'); } },
    { group: 'Navigate', label: 'Open loss reserving', sub: 'Mack', keywords: 'reserves reserving BF chain ladder cape cod', run: () => { selectLab(1); jumpTo('#lab', 'lab'); } },
    { group: 'Navigate', label: 'Core Capabilities', sub: '#work', keywords: 'pricing xll excel monte carlo capital', run: () => jumpTo('#work', 'work') },
    { group: 'Navigate', label: 'Career Experience', sub: '#experience', keywords: 'edgewater oliver wyman tokio marine', run: () => jumpTo('#experience', 'experience') },
    { group: 'Navigate', label: 'Independent Research', sub: '#interests', keywords: 'reserving quant bayesian', run: () => jumpTo('#interests', 'interests') },
    { group: 'Navigate', label: 'Credentials & Background', sub: '#about', keywords: 'fcas acas ut austin cas mentor', run: () => jumpTo('#about', 'about') },
    { group: 'Navigate', label: 'Contact', sub: '#contact', keywords: 'email linkedin github connect', run: () => jumpTo('#contact', 'contact') },
    { group: 'Simulator', label: 'Load high lognormal layer', sub: '$750k xs $250k · σ 1.55', keywords: 'heavy tail high severity excess preset lab 1m', requiresModel: true, run: () => runLabPreset(250_000, 1_000_000, 2, 'excess') },
    { group: 'Simulator', label: 'Load low lognormal layer', sub: '$200k xs $50k · σ 0.55', keywords: 'light tail low severity working layer preset lab', requiresModel: true, run: () => runLabPreset(50_000, 250_000, 0, 'working') },
    { group: 'Simulator', label: 'Cycle ILF, density and survival', sub: 'Chart view', keywords: 'pdf ilf chart survival view', requiresModel: true, run: () => toggleLabView() },
    { group: 'Actions', label: 'Copy Email Address', sub: 'robertdjurgens@gmail.com', keywords: 'mail clipboard contact', run: () => copyEmailFn() },
    { group: 'Actions', label: 'Switch Light / Dark Theme', sub: 'Appearance', keywords: 'dark light mode theme', run: () => toggleThemeFn() },
    { group: 'Actions', label: 'Print / Save Executive Brief (PDF)', sub: 'Print', keywords: 'resume cv pdf print', run: () => setTimeout(() => window.print(), 120) },
    { group: 'External', label: 'Open LinkedIn Profile', sub: 'linkedin.com ↗', keywords: 'social profile', run: () => openExternal('https://www.linkedin.com/in/robert-jurgens-fcas-352017143/', 'linkedin') },
    { group: 'External', label: 'Open GitHub (@SinisterRob)', sub: 'github.com ↗', keywords: 'code repos rust', run: () => openExternal('https://github.com/SinisterRob', 'github') },
    { group: 'External', label: 'Open reserving-kernels Crate', sub: 'reserving-kernels ↗', keywords: 'rust crate reserving mack odp', run: () => openExternal('https://github.com/SinisterRob/reserving-kernels', 'reserving_kernels') },
    { group: 'External', label: 'Open pricing-kernels Crate', sub: 'pricing-kernels ↗', keywords: 'rust crate pricing glm ilf mbbefd credibility ncci', run: () => openExternal('https://github.com/SinisterRob/pricing-kernels', 'pricing_kernels') },
    { group: 'External', label: 'Inspect Rust WASM Kernel Source', sub: 'excess_layers.rs ↗', keywords: 'rust wasm source', run: () => openExternal('https://github.com/SinisterRob/SinisterRob.github.io/blob/main/src/excess_layers.rs', 'rust_source') },
  ];

  function scrollBehavior() {
    return window.matchMedia('(prefers-reduced-motion: reduce)').matches ? 'auto' : 'smooth';
  }

  function jumpTo(hash, target) {
    track('nav_click', { target, source: 'command_palette' });
    const el = document.querySelector(hash);
    if (el) { window.location.hash = hash; el.scrollIntoView({ behavior: scrollBehavior() }); }
    else window.location.hash = hash;
  }

  function runLabPreset(attach, limit, tailIndex, name) {
    selectLab(0);
    if (labController) {
      labController.applyPreset(attach, limit, tailIndex, name, 'command_palette');
    }
    jumpTo('#lab', 'lab');
  }

  function toggleLabView() {
    selectLab(0);
    if (labController) {
      labController.toggleView();
    }
    jumpTo('#lab', 'lab');
  }

  function openExternal(url, target) {
    track('outbound_click', { target, location: 'command_palette' });
    window.open(url, '_blank', 'noopener,noreferrer');
  }

  let filtered = items;
  let selectedIndex = 0;

  function renderList(query = '') {
    const q = query.trim().toLowerCase();
    filtered = items.filter(item =>
      (!item.requiresModel || labController) &&
      `${item.label} ${item.sub} ${item.group} ${item.keywords}`.toLowerCase().includes(q),
    );
    selectedIndex = 0;

    if (!filtered.length) {
      list.innerHTML = '<p class="cmd-empty" role="presentation">No matching sections or actions.</p>';
      input.removeAttribute('aria-activedescendant');
      return;
    }

    let lastGroup = '';
    const html = [];
    filtered.forEach((item, idx) => {
      if (item.group !== lastGroup) {
        lastGroup = item.group;
        html.push(`<div class="cmd-group-label" role="presentation">${item.group}</div>`);
      }
      html.push(
        `<button type="button" id="cmd-opt-${idx}" class="cmd-item ${idx === selectedIndex ? 'is-selected' : ''}" role="option" aria-selected="${idx === selectedIndex}" data-cmd-idx="${idx}"><span>${item.label}</span><span class="cmd-item-sub">${item.sub}</span></button>`,
      );
    });
    list.innerHTML = html.join('');
    input.setAttribute('aria-activedescendant', `cmd-opt-${selectedIndex}`);
  }

  function updateSelection(next) {
    if (!filtered.length) return;
    selectedIndex = (next + filtered.length) % filtered.length;
    const buttons = [...list.querySelectorAll('.cmd-item')];
    buttons.forEach((btn, idx) => {
      const sel = idx === selectedIndex;
      btn.classList.toggle('is-selected', sel);
      btn.setAttribute('aria-selected', String(sel));
      if (sel) btn.scrollIntoView({ block: 'nearest' });
    });
    input.setAttribute('aria-activedescendant', `cmd-opt-${selectedIndex}`);
  }

  let restoreFocusEl = null;
  let skipRestoreFocus = false;

  function execute(idx) {
    const item = filtered[idx];
    if (!item) return;
    skipRestoreFocus = true;
    dialog.close();
    item.run();
  }

  function openPalette() {
    if (dialog.open) return;
    restoreFocusEl = document.activeElement instanceof HTMLElement ? document.activeElement : trigger;
    skipRestoreFocus = false;
    input.value = '';
    renderList('');
    dialog.showModal();
    input.focus();
  }

  dialog.addEventListener('close', () => {
    if (!skipRestoreFocus) {
      (restoreFocusEl || trigger).focus();
    }
    skipRestoreFocus = false;
  });

  trigger.addEventListener('click', openPalette);
  closeBtn?.addEventListener('click', () => dialog.close());
  dialog.addEventListener('click', e => {
    if (e.target === dialog) dialog.close();
  });

  input.addEventListener('input', () => renderList(input.value));
  input.addEventListener('keydown', e => {
    if (e.key === 'Escape') {
      e.preventDefault();
      dialog.close();
    } else if (e.key === 'ArrowDown') {
      e.preventDefault();
      updateSelection(selectedIndex + 1);
    } else if (e.key === 'ArrowUp') {
      e.preventDefault();
      updateSelection(selectedIndex - 1);
    } else if (e.key === 'Enter') {
      e.preventDefault();
      execute(selectedIndex);
    }
  });

  list.addEventListener('click', e => {
    const btn = e.target.closest('[data-cmd-idx]');
    if (btn) execute(Number(btn.dataset.cmdIdx));
  });

  document.addEventListener('keydown', e => {
    if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'k') {
      e.preventDefault();
      if (dialog.open) dialog.close();
      else openPalette();
    }
  });
}

async function loadModel() {
  const url = new URL('./excess_layers.wasm?v=20261215', import.meta.url);
  if (typeof WebAssembly.instantiateStreaming === 'function') {
    try {
      const { instance } = await WebAssembly.instantiateStreaming(fetch(url));
      return instance.exports;
    } catch {
      // Fallback when server lacks application/wasm MIME type.
    }
  }
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Model request returned ${response.status}`);
  const { instance } = await WebAssembly.instantiate(await response.arrayBuffer());
  return instance.exports;
}

function getPlot(svg, plotWidth, { start, end, left, right, low, high }) {
  const width = Math.max(250, Math.round(plotWidth || 540));
  const height = width < 380 ? 176 : 236;
  const top = 22;
  const bottom = height - 26;
  svg.setAttribute('viewBox', `0 0 ${width} ${height}`);
  return {
    width,
    height,
    top,
    bottom,
    left,
    right: width - right,
    start,
    end,
    x: value => left + ((value - start) / (end - start)) * (width - left - right),
    y: value => bottom - ((value - low) / (high - low)) * (bottom - top),
  };
}

function axes(plot, xTicks, yTicks = [], pivotValue = null) {
  const { x, y, left, right, bottom } = plot;
  const grid = yTicks
    .map(value => {
      const isPivot = pivotValue !== null && Math.abs(value - pivotValue) < 1e-6;
      return `
      <line class="${isPivot ? 'chart-pivot-line' : 'chart-grid'}" x1="${left}" y1="${y(value).toFixed(1)}" x2="${right}" y2="${y(value).toFixed(1)}"/>
      <text class="chart-text${isPivot ? ' is-attachment' : ''}" x="${left - 6}" y="${(y(value) + 4).toFixed(1)}" text-anchor="end">${ratio(value)}</text>`;
    })
    .join('');

  const labels = xTicks
    .map((value, index) => {
      const anchor = index === 0 ? 'start' : index === xTicks.length - 1 ? 'end' : 'middle';
      return `<text class="chart-text" x="${x(value).toFixed(1)}" y="${bottom + 18}" text-anchor="${anchor}">${value === 0 ? '$0' : compactDollars(value)}</text>`;
    })
    .join('');

  return `${grid}<line class="chart-baseline" x1="${left}" y1="${bottom}" x2="${right}" y2="${bottom}"/>${labels}`;
}

function path(points, x, y) {
  return points
    .map(([a, b], index) => `${index ? 'L' : 'M'} ${x(a).toFixed(1)} ${y(b).toFixed(1)}`)
    .join(' ');
}

function chartLabels(title, description) {
  return `<title id="chart-title">${title}</title><desc id="chart-description">${description}</desc>`;
}

function ilfAxisScale(maxIlf) {
  if (maxIlf <= 1.52) return { high: 1.6, ticks: [0, 0.5, 1, 1.5] };
  if (maxIlf <= 2.04) return { high: 2.12, ticks: [0, 0.5, 1, 1.5, 2] };
  if (maxIlf <= 3.05) return { high: 3.16, ticks: [0, 1, 2, 3] };
  const topTick = Math.ceil(maxIlf);
  const step = topTick <= 4 ? 1 : Math.ceil(topTick / 4);
  const ticks = [0, 1];
  for (let v = step > 1 ? step : 2; v <= topTick; v += step) {
    if (v > 1) ticks.push(v);
  }
  return { high: Math.max(maxIlf * 1.06, topTick + 0.12), ticks };
}

const ILF_GRID = (() => {
  const g = [0, 5_000, 10_000, 15_000, 25_000, 40_000, 50_000, 75_000];
  for (let l = 100_000; l <= MAX_LIMIT; l += LIMIT_STEP) g.push(l);
  return g;
})();

function renderIlf(svg, plotWidth, lev, tail, attach, limit, ilf) {
  const narrow = (plotWidth || 540) < 420;
  const curves = TAILS.map((_, tailIndex) => {
    const base = Math.max(1e-6, lev(tailIndex, attach));
    return ILF_GRID.map(l => [l, lev(tailIndex, l) / base]);
  });
  const maxIlf = Math.max(...curves.map(pts => pts.at(-1)[1]), ilf);
  const { high, ticks: yTicks } = ilfAxisScale(maxIlf);

  const plot = getPlot(svg, plotWidth, {
    start: 0,
    end: MAX_LIMIT,
    left: 51,
    right: narrow ? 12 : 74,
    low: 0,
    high,
  });
  const { x, y, top, bottom, left, right } = plot;
  const xTicks = narrow
    ? [0, 500_000, MAX_LIMIT]
    : [0, 250_000, 500_000, 750_000, MAX_LIMIT];

  const comparison = curves
    .map((points, index) => (index === tail ? '' : `<path d="${path(points, x, y)}" class="chart-curve ref-${index}"/>`))
    .join('');

  const activeFull = curves[tail];
  const activePrimary = activeFull.filter(([v]) => v <= attach);
  const activeExcess = activeFull.filter(([v]) => v >= attach);

  const labels = !narrow
    ? (() => {
        const items = curves.map((points, index) => ({
          index,
          yPos: y(points.at(-1)[1]) + 4,
        }));
        items.sort((a, b) => a.yPos - b.yPos);
        for (let i = 1; i < items.length; i++) {
          if (items[i].yPos - items[i - 1].yPos < 19) {
            items[i].yPos = items[i - 1].yPos + 19;
          }
        }
        return items
          .map(
            item =>
              `<text class="chart-text ${item.index === tail ? 'is-active' : ''}" x="${right + 8}" y="${item.yPos.toFixed(1)}">${TAILS[item.index]}</text>`,
          )
          .join('');
      })()
    : '';

  const xAtt = x(attach);
  const xLim = x(limit);
  const yPivot = y(1);
  const markerY = y(ilf);
  const markerLabel = `${compactDollars(limit)} · ${ratio(ilf)}`;
  const halfW = (markerLabel.length * 7.5) / 2;
  const labelX = Math.max(left + halfW, Math.min(xLim, right - halfW));

  const attText = compactDollars(attach);
  const attHalfW = (attText.length * 7.5) / 2;
  const attLabelX = Math.max(left + attHalfW, Math.min(xAtt, right - attHalfW));
  const showAttLabel = Math.abs(labelX - attLabelX) > halfW + attHalfW + 8;

  svg.innerHTML = `
    ${chartLabels('Increased limits factor by coverage limit', `With the ${TAILS[tail].toLowerCase()} tail, the ${compactDollars(limit)} coverage limit has an ILF of ${ilf.toFixed(2)} relative to the ${compactDollars(attach)} attachment.`)}
    ${axes(plot, xTicks, yTicks, 1)}
    <rect class="chart-primary-band" x="${left.toFixed(1)}" y="${top}" width="${Math.max(0, xAtt - left).toFixed(1)}" height="${(bottom - top).toFixed(1)}"/>
    <rect class="chart-layer-band" x="${xAtt.toFixed(1)}" y="${top}" width="${Math.max(0, xLim - xAtt).toFixed(1)}" height="${(bottom - top).toFixed(1)}"/>
    <line class="chart-marker attachment" x1="${xAtt.toFixed(1)}" y1="${top}" x2="${xAtt.toFixed(1)}" y2="${bottom}"/>
    <line class="chart-marker" x1="${xLim.toFixed(1)}" y1="${top}" x2="${xLim.toFixed(1)}" y2="${bottom}"/>
    ${comparison}
    <path d="${path(activePrimary, x, y)}" class="chart-curve is-primary"/>
    <path d="${path(activeExcess, x, y)}" class="chart-curve is-active"/>
    ${labels}
    <circle class="chart-dot-attach" cx="${xAtt.toFixed(1)}" cy="${yPivot.toFixed(1)}" r="3.8" aria-hidden="true"/>
    <circle class="chart-dot-ring" cx="${xLim.toFixed(1)}" cy="${markerY.toFixed(1)}" r="8.5" aria-hidden="true"/>
    <circle class="chart-dot" cx="${xLim.toFixed(1)}" cy="${markerY.toFixed(1)}" r="4.4" aria-hidden="true"/>
    <circle class="chart-handle-hit" data-handle="attach" cx="${xAtt.toFixed(1)}" cy="${yPivot.toFixed(1)}" r="22" aria-hidden="true"/>
    <circle class="chart-handle-hit" data-handle="limit" cx="${xLim.toFixed(1)}" cy="${markerY.toFixed(1)}" r="22" aria-hidden="true"/>
    ${showAttLabel ? `<text class="chart-text is-attachment" x="${attLabelX.toFixed(1)}" y="14" text-anchor="middle">${attText}</text>` : ''}
    <text class="chart-text is-active" x="${labelX.toFixed(1)}" y="14" text-anchor="middle">${markerLabel}</text>`;
  return plot;
}

function renderSeverity(svg, plotWidth, distributions, tailPeaks, density, tail, attach, limit, survival) {
  const narrow = (plotWidth || 540) < 420;
  const plot = getPlot(svg, plotWidth, {
    start: 0,
    end: PDF_MAX,
    left: survival ? 41 : 10,
    right: 12,
    low: 0,
    high: survival ? 1 : tailPeaks[tail] * 1.08,
  });
  const { x, y, top, bottom, left, right } = plot;
  const ticks = narrow
    ? [0, 500_000, PDF_MAX]
    : [0, 250_000, 500_000, 750_000, PDF_MAX];
  const points = distributions[tail];

  function area(from, to) {
    const interior = points.filter(([value]) => value > from && value < to);
    const shape = [
      [from, 0],
      [from, density(tail, from)],
      ...interior,
      [to, density(tail, to)],
      [to, 0],
    ];
    return `${path(shape, x, y)} Z`;
  }

  const xAtt = x(attach);
  const xLim = x(limit);
  const yAtt = y(density(tail, attach));
  const yLim = y(density(tail, limit));
  const topLabel = `Cap ${compactDollars(limit)}`;
  const placeTopRight = xLim < left + (right - left) * 0.68;
  const topLabelX = placeTopRight ? Math.min(xLim + 6, right) : Math.max(xLim - 6, left);
  const topLabelAnchor = placeTopRight ? 'start' : 'end';

  const attLabel =
    !narrow && xLim - xAtt > 72
      ? `<text class="chart-text is-attachment" x="${(xAtt + 5).toFixed(1)}" y="14" text-anchor="start">${compactDollars(attach)}</text>`
      : '';

  svg.innerHTML = `
    ${chartLabels(survival ? 'Chance of exceeding each amount' : 'Claim size density',
      survival ? 'Area between the markers is expected payment in the layer.' : 'Area between the markers is the probability of a claim ending in this range.')}
    ${survival ? [0, .25, .5, .75, 1].map(v => `<text class="chart-text" text-anchor="end" x="${left-5}" y="${y(v)+4}">${v*100}%</text>`).join('') : ''}
    <path d="${area(0, attach)}" class="area-primary"/>
    <path d="${area(attach, limit)}" class="area-excess"/>
    ${axes(plot, ticks)}
    <path d="${path(points, x, y)}" class="chart-curve is-active"/>
    <line class="chart-marker attachment" x1="${xAtt.toFixed(1)}" y1="${top}" x2="${xAtt.toFixed(1)}" y2="${bottom}"/>
    <line class="chart-marker" x1="${xLim.toFixed(1)}" y1="${top}" x2="${xLim.toFixed(1)}" y2="${bottom}"/>
    <circle class="chart-dot-attach" cx="${xAtt.toFixed(1)}" cy="${yAtt.toFixed(1)}" r="3.8" aria-hidden="true"/>
    <circle class="chart-dot-ring" cx="${xLim.toFixed(1)}" cy="${yLim.toFixed(1)}" r="8" aria-hidden="true"/>
    <circle class="chart-dot" cx="${xLim.toFixed(1)}" cy="${yLim.toFixed(1)}" r="4.2" aria-hidden="true"/>
    <circle class="chart-handle-hit" data-handle="attach" cx="${xAtt.toFixed(1)}" cy="${yAtt.toFixed(1)}" r="22" aria-hidden="true"/>
    <circle class="chart-handle-hit" data-handle="limit" cx="${xLim.toFixed(1)}" cy="${yLim.toFixed(1)}" r="22" aria-hidden="true"/>
    ${attLabel}
    <text class="chart-text is-active" x="${topLabelX.toFixed(1)}" y="14" text-anchor="${topLabelAnchor}">${topLabel}</text>`;
  return plot;
}

function showModel(exports) {
  const {
    limited_expected_value: lnLev,
    expected_layer: lnExpectedLayer,
    simulated_layer: lnSimulatedLayer,
    exceedance_prob: lnExceedanceProb,
    severity_pdf: lnDensity,
    spliced_limited_expected_value: spLev,
    spliced_expected_layer: spExpectedLayer,
    spliced_simulated_layer: spSimulatedLayer,
    spliced_exceedance_prob: spExceedanceProb,
    spliced_severity_pdf: spDensity,
    spliced_threshold: spThreshold,
  } = exports;
  if (![lnLev, lnExpectedLayer, lnSimulatedLayer, lnExceedanceProb, lnDensity].every(fn => typeof fn === 'function')) {
    throw new Error('Model exports are incomplete');
  }
  const hasSpliced = [spLev, spExpectedLayer, spSimulatedLayer, spExceedanceProb, spDensity].every(
    fn => typeof fn === 'function',
  );

  const shell = byId('excess-layers');
  const dualRange = byId('dual-range');
  const attachSlider = byId('layer-attach');
  const limitSlider = byId('layer-top');
  const svg = byId('severity-chart');
  const chartTitleLabel = byId('chart-title-label');
  const tailButtons = [...document.querySelectorAll('[data-tail]')];
  const modelButtons = [...document.querySelectorAll('[data-severity-model]')];
  const bodyButtons = [...document.querySelectorAll('[data-body]')];
  const bodySeverityRow = byId('body-severity-row');
  const bodyShapeLabel = byId('body-shape-label');
  const tailLabel = byId('tail-label');
  const viewButtons = [...document.querySelectorAll('[data-chart-view]')];
  const tickButtons = [...document.querySelectorAll('[data-limit-jump]')];
  const layerRows = [...document.querySelectorAll('[data-layer-row]')];

  let model = 'lognormal';
  let body = 1;
  let tail = 1;
  let view = 'ilf';

  const activeLev = (t, l) => (model === 'spliced' && hasSpliced ? spLev(body, t, l) : lnLev(t, l));
  const activeExpectedLayer = (t, a, l, k) =>
    model === 'spliced' && hasSpliced ? spExpectedLayer(body, t, a, l, k) : lnExpectedLayer(t, a, l, k);
  const activeSimulatedLayer = (t, a, l, k) =>
    model === 'spliced' && hasSpliced ? spSimulatedLayer(body, t, a, l, k) : lnSimulatedLayer(t, a, l, k);
  const activeExceedanceProb = (t, x) =>
    model === 'spliced' && hasSpliced ? spExceedanceProb(body, t, x) : lnExceedanceProb(t, x);
  const activeDensity = (t, x) =>
    model === 'spliced' && hasSpliced ? spDensity(body, t, x) : lnDensity(t, x);

  const pdfCache = new Map();
  function ensurePdfData() {
    const key = model === 'spliced' ? `spliced:${body}` : 'lognormal';
    if (pdfCache.has(key)) return pdfCache.get(key);
    const pdfGrid = [];
    for (let loss = 0; loss <= 60_000; loss += 2_500) pdfGrid.push(loss);
    for (let loss = 65_000; loss <= PDF_MAX; loss += 5_000) pdfGrid.push(loss);
    const distributions = TAILS.map((_, tailIndex) =>
      pdfGrid.map(loss => [loss, activeDensity(tailIndex, loss)]),
    );
    const tailPeaks = distributions.map(points =>
      Math.max(...points.map(([, value]) => value)),
    );
    const entry = { distributions, tailPeaks };
    pdfCache.set(key, entry);
    return entry;
  }

  let ilf = 1 + activeExpectedLayer(1, 100_000, 350_000, 1) / activeExpectedLayer(1, 100_000, 350_000, 0);
  let plotWidth = 540;
  let lastPlot = { width: 540, left: 51, right: 474, start: 0, end: MAX_LIMIT };
  const fromInput = byId('attach-input');
  const toInput = byId('top-input');
  const lock = byId('width-lock');
  let lockedWidth = 0;
  const survivalCache = new Map();
  const simExcessCache = new Map();
  let mcTimer = null;
  let rafId = null;
  let sliderTrackTimer;
  let latestSummary = '';
  let summaryTimer;

  function syncSliderVisual(attach, limit) {
    const span = MAX_LIMIT - MIN_VALUE;
    const attachPct = ((attach - MIN_VALUE) / span) * 100;
    const limitPct = ((limit - MIN_VALUE) / span) * 100;
    if (dualRange) {
      dualRange.style.setProperty('--attach-pct', `${attachPct.toFixed(2)}%`);
      dualRange.style.setProperty('--limit-pct', `${limitPct.toFixed(2)}%`);
    }
    // Keep the attachment thumb on top if it approaches the right end so it stays grabbable
    attachSlider.classList.toggle('is-top-thumb', attach >= MAX_LIMIT - LIMIT_STEP * 3);
  }

  function draw() {
    const attach = attachSlider.valueAsNumber;
    const limit = limitSlider.valueAsNumber;
    const key = byId('curve-key');
    key.hidden = view !== 'ilf';
    const note = byId('plot-note');
    if (view === 'ilf') {
      lastPlot = renderIlf(svg, plotWidth, activeLev, tail, attach, limit, ilf);
      chartTitleLabel.textContent = 'Loss-only ILF';
      key.innerHTML = TAILS.map((name, i) => `<span class="ref-${i}${tail === i ? ' current' : ''}">${name}</span>`).join('');
      note.textContent = `All curves use ${compactDollars(attach)} as their base. The selected curve reaches ${ratio(ilf)} at ${compactDollars(limit)}.`;
    } else {
      const survival = view === 'survival';
      const { distributions, tailPeaks } = ensurePdfData();
      let curves = distributions;
      if (survival) {
        const cacheKey = `${model}-${body}-${tail}`;
        if (!survivalCache.has(cacheKey)) {
          survivalCache.set(cacheKey, distributions[tail].map(([x]) => [x, activeExceedanceProb(tail, x)]));
        }
        curves = { [tail]: survivalCache.get(cacheKey) };
      }
      lastPlot = renderSeverity(svg, plotWidth, curves, tailPeaks, survival ? activeExceedanceProb : activeDensity, tail, attach, limit, survival);
      chartTitleLabel.textContent = survival ? 'Chance of exceeding' : 'Claim density';
      note.textContent = survival
        ? 'The shaded area between the markers equals expected layer loss per claim. The plot ends at $1M.'
        : `${chance(activeExceedanceProb(tail,attach)-activeExceedanceProb(tail,limit))} of claims end between the markers. Area measures probability. Density rescales by peak and stops at $1M.`;
    }
  }

  function updateMc(attach, limit, excess) {
    const key = `${model}:${body}:${tail}:${attach}:${limit}`;
    if (!simExcessCache.has(key)) {
      const mean = activeSimulatedLayer(tail, attach, limit, 1);
      simExcessCache.set(key, {mean, hits: exports.simulation_hits(), se: exports.simulation_se()});
    }
    const {mean, hits, se} = simExcessCache.get(key);
    const expected = activeExceedanceProb(tail,attach) * 65536;
    const sparse = hits < 30 || expected < 30 || excess <= 0;
    const delta = (mean-excess) / excess;
    const comparison = Math.abs(delta) < .0005 ? 'Within 0.05% of formula' : `${delta > 0 ? '+' : ''}${(100*delta).toFixed(1)}% vs. formula`;
    byId('sim-check').textContent = money(mean);
    byId('sim-delta').textContent = sparse
      ? `Sparse sample · ${hits} ${hits === 1 ? 'hit' : 'hits'} (${expected.toFixed(2)} expected)`
      : comparison;
    byId('mc-details').textContent = `${hits.toLocaleString('en-US')} hits vs. ${expected.toFixed(2)} expected. ` +
      (sparse ? 'Too few hits for a stable comparison.' : `Estimated sampling SE ${money(se)} per claim. This checks the implementation under the selected assumptions.`);
  }

  function auditLayer() {
    if (!byId('method-drawer').open) return;
    const a = attachSlider.valueAsNumber;
    const b = limitSlider.valueAsNumber;
    const rows = TAILS.map((name,i) => [name, model === 'spliced' ? PARETO_ALPHAS[i] : TAIL_SIGMAS[i],
      ratio(activeLev(i,b)/activeLev(i,a)),money(activeExpectedLayer(i,a,b,1)),
      chance(activeExceedanceProb(i,a)),chance(activeExceedanceProb(i,b))]);
    byId('curve-data').replaceChildren(dataTable('Compare at the same attachment and top', ['Tail','Parameter','ILF','Per claim','Reach','Exhaust'],rows));
  }
  byId('method-drawer').addEventListener('toggle',auditLayer);

  function announceResults() {
    const summaryEl = byId('results-summary');
    if (summaryEl && latestSummary) {
      clearTimeout(summaryTimer);
      summaryTimer = setTimeout(() => {
        if (!byId('slide-ilf').hidden && summaryEl.textContent !== latestSummary) summaryEl.textContent = latestSummary;
      }, 250);
    }
  }

  function update({ announce = false, immediateMc = true } = {}) {
    const attach = attachSlider.valueAsNumber;
    const limit = limitSlider.valueAsNumber;
    const width = Math.max(LIMIT_STEP, limit - attach);
    syncSliderVisual(attach, limit);

    const primary = activeExpectedLayer(tail, attach, limit, 0);
    const excess = activeExpectedLayer(tail, attach, limit, 1);
    const above = Math.max(0, GROUND_UP_MEAN - primary - excess);
    ilf = 1 + excess / primary;

    const pAtt = activeExceedanceProb(tail, attach);
    const pTop = activeExceedanceProb(tail, limit);
    const layerRate = excess / width;
    const avgHit = pAtt > 1e-9 ? excess / pAtt : 0;
    const shorthand = `${compactDollars(width)} above ${compactDollars(attach)}`;
    fromInput.value = attach / 1000;
    toInput.value = limit / 1000;
    byId('amount-error').textContent = '';
    fromInput.removeAttribute('aria-invalid');
    toInput.removeAttribute('aria-invalid');

    byId('layer-shorthand').textContent = shorthand;
    byId('attach-value').textContent = compactDollars(attach);
    byId('top-value').textContent = compactDollars(limit);
    attachSlider.setAttribute('aria-valuetext', dollars.format(attach));
    limitSlider.setAttribute('aria-valuetext', dollars.format(limit));

    byId('primary-range').textContent = `$0–${compactDollars(attach)}`;
    byId('excess-range').textContent = `${compactDollars(attach)}–${compactDollars(limit)}`;
    byId('above-range').textContent = `>${compactDollars(limit)}`;
    byId('tail-sigma').textContent = TAILS[tail];
    if (bodyShapeLabel) {
      bodyShapeLabel.textContent = BODIES[body];
    }

    byId('loss-primary').textContent = dollars.format(primary);
    const formattedExcess = money(excess);
    byId('loss-excess').textContent = formattedExcess;
    byId('loss-excess-key').textContent = formattedExcess;
    byId('loss-above').textContent = money(above);
    byId('pierce-att').textContent = chance(pAtt);
    byId('pierce-top').textContent = chance(pTop);

    byId('ilf').textContent = ratio(ilf);
    byId('ilf-sub').textContent = `${compactDollars(limit)} vs. ${compactDollars(attach)} base`;
    byId('layer-rate').textContent = chance(layerRate);
    byId('burn-sub').textContent = `${compactDollars(width)} of cover`;
    byId('avg-hit').textContent = dollars.format(avgHit);
    byId('avg-hit-sub').textContent = `Above ${compactDollars(attach)}`;

    const pctPrimary = (primary / GROUND_UP_MEAN) * 100;
    const pctExcess = (excess / GROUND_UP_MEAN) * 100;
    const pctAbove = Math.max(0, 100 - pctPrimary - pctExcess);
    const setSeg = (id, pct) => {
      const el = byId(id);
      el.style.width = `${pct.toFixed(2)}%`;
    };
    setSeg('bar-primary', pctPrimary);
    setSeg('bar-excess', pctExcess);
    setSeg('bar-above', pctAbove);
    byId('pct-primary').textContent = chance(primary / GROUND_UP_MEAN);
    byId('pct-excess').textContent = chance(excess / GROUND_UP_MEAN);
    byId('pct-above').textContent = chance(above / GROUND_UP_MEAN);
    byId('layer-mini').textContent = `${money(excess)} per claim · ILF ${ratio(ilf)}`;
    byId('layer-story').textContent = `${chance(pAtt)} of claims reach this layer, with an average payment of ${money(avgHit)} when triggered. ${chance(pTop)} of all claims exhaust the ${compactDollars(width)} limit.`;
    const spliced = model === 'spliced';
    const splice = spliced ? spThreshold(body,tail) : 0;
    byId('severity-title').textContent = spliced ? 'Gamma–Pareto splice' : 'Lognormal loss';
    byId('splice-note').hidden = !spliced;
    byId('lognormal-math').hidden = spliced;
    if (spliced) byId('splice-note').textContent = `The truncated Gamma body (${BODY_SHAPES[body]}) meets the Pareto tail (${PARETO_ALPHAS[tail]}) at ${money(splice)}. ${chance(activeExceedanceProb(tail,splice))} of claims exceed the splice. The splice is at 1.4 × shape × scale. The densities match there and the distribution is scaled to a $100,000 mean.`;
    byId('layer-math').textContent = `Capped loss L(x) = E[min(X, x)]. ${money(primary + excess)} ÷ ${money(primary)} = ${ratio(ilf)}. Their difference is ${formattedExcess} per claim, including claims below attachment. Reach and exhaust probabilities refer to all claims. Displayed values are rounded.`;
    const moderate = activeExpectedLayer(1,attach,limit,1);
    const diff = excess - moderate;
    const baseline = tail === 1 ? 'Moderate tail' :
      `${money(Math.abs(diff))} ${diff > 0 ? 'more' : 'less'} per claim than the moderate tail (${money(moderate)})`;
    const shape = spliced ? `Gamma k = ${BODY_SHAPES[body].slice(4)}, Pareto ${PARETO_ALPHAS[tail]} · splice ${money(splice)}` : `Lognormal ${TAIL_SIGMAS[tail]}`;
    const insight = spliced && activeExpectedLayer(2,attach,limit,1) < moderate
      ? 'The heavier tail pays less here. The fixed mean shifts the splice, and losses above the top cannot increase the payout.'
      : lock.checked ? 'Width is fixed. Moving either point moves both.' : 'Moving attachment alone changes both the width and the ILF base.';
    byId('layer-compare').textContent = `${shape} · ${baseline}. ${insight}`;
    auditLayer();
    if (immediateMc) updateScenario(0,{
      a: attach === 100000 ? null : attach, b: limit === 350000 ? null : limit,
      model: spliced ? model : null, k: spliced && body !== 1 ? body : null,
      tail: tail === 1 ? null : tail, view: view === 'ilf' ? null : view, lock: lock.checked ? 1 : null,
    }, `${shape} · ${shorthand} · top ${compactDollars(limit)} · synthetic $100k mean · excludes ALAE, treaty terms and pricing loads.`);

    clearTimeout(mcTimer);
    if (immediateMc) {
      updateMc(attach, limit, excess);
    } else {
      mcTimer = setTimeout(() => updateMc(attach, limit, excess), 75);
    }

    draw();

    latestSummary = `${shape}. ${shorthand}. ILF ${ratio(ilf)}. Layer loss ${formattedExcess} per claim.`;
    if (announce) {
      announceResults();
    }
  }

  function scheduleDragUpdate() {
    if (rafId !== null) return;
    rafId = window.requestAnimationFrame(() => {
      rafId = null;
      update({ announce: false, immediateMc: false });
    });
  }

  function flushCommit() {
    if (rafId !== null) {
      window.cancelAnimationFrame(rafId);
      rafId = null;
    }
    update({ announce: true, immediateMc: true });
  }

  function scheduleSliderTrack(control) {
    const attach = attachSlider.valueAsNumber;
    const limit = limitSlider.valueAsNumber;
    clearTimeout(sliderTrackTimer);
    sliderTrackTimer = setTimeout(() => {
      track('lab_interact', {
        control,
        value: `${compactDollars(limit - attach)} xs ${compactDollars(attach)}`,
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limit),
      });
    }, 600);
  }

  function setHandle(which, rawValue, control, commit = false) {
    const snapped = Math.min(
      MAX_LIMIT,
      Math.max(MIN_VALUE, Math.round(rawValue / LIMIT_STEP) * LIMIT_STEP),
    );
    if (lock.checked) {
      const start = Math.max(MIN_VALUE, Math.min(MAX_LIMIT - lockedWidth, which === 'attach' ? snapped : snapped - lockedWidth));
      attachSlider.value = start;
      limitSlider.value = start + lockedWidth;
    } else if (which === 'attach') {
      const clamped = Math.min(snapped, limitSlider.valueAsNumber - LIMIT_STEP);
      if (!commit && clamped === attachSlider.valueAsNumber) return;
      attachSlider.value = String(clamped);
    } else {
      const clamped = Math.max(snapped, attachSlider.valueAsNumber + LIMIT_STEP);
      if (!commit && clamped === limitSlider.valueAsNumber) return;
      limitSlider.value = String(clamped);
    }
    if (commit) flushCommit();
    else scheduleDragUpdate();
    trackLabEngagement(control);
    scheduleSliderTrack(control);
  }

  function applyTail(nextTail) {
    tail = nextTail;
    tailButtons.forEach(option => option.setAttribute('aria-pressed', String(Number(option.dataset.tail) === tail)));
  }

  function applySeverityModel(nextModel) {
    if (nextModel === 'spliced' && !hasSpliced) return;
    model = nextModel === 'spliced' ? 'spliced' : 'lognormal';
    const isSpliced = model === 'spliced';
    modelButtons.forEach(btn =>
      btn.setAttribute('aria-pressed', String(btn.dataset.severityModel === model)),
    );
    if (bodySeverityRow) bodySeverityRow.hidden = !isSpliced;
    if (tailLabel) tailLabel.textContent = isSpliced ? 'Pareto tail (α)' : 'Lognormal tail (σ)';
    tailButtons.forEach((btn, idx) => {
      btn.textContent = isSpliced ? PARETO_BTN_LABELS[idx] : LOGNORMAL_BTN_LABELS[idx];
      btn.title = isSpliced
        ? `${TAILS[idx]} Pareto tail (${PARETO_ALPHAS[idx]})`
        : `${TAILS[idx]} Lognormal tail (${TAIL_SIGMAS[idx]})`;
      btn.setAttribute(
        'aria-label',
        isSpliced
          ? `${TAILS[idx]} Pareto tail, alpha ${PARETO_ALPHAS[idx].slice(4)}`
          : `${TAILS[idx]} Lognormal tail, sigma ${TAIL_SIGMAS[idx].slice(4)}`,
      );
    });
  }

  function applyBody(nextBody) {
    body = nextBody;
    bodyButtons.forEach(btn =>
      btn.setAttribute('aria-pressed', String(Number(btn.dataset.body) === body)),
    );
  }

  modelButtons.forEach(button =>
    button.addEventListener('click', () => {
      applySeverityModel(button.dataset.severityModel);
      trackLabEngagement('severity_model');
      track('lab_interact', {
        control: 'severity_model',
        value: model,
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limitSlider.valueAsNumber),
      });
      flushCommit();
    }),
  );

  bodyButtons.forEach(button =>
    button.addEventListener('click', () => {
      applyBody(Number(button.dataset.body));
      trackLabEngagement('body');
      track('lab_interact', {
        control: 'body',
        value: `gamma-${body}`,
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limitSlider.valueAsNumber),
      });
      flushCommit();
    }),
  );

  lock.addEventListener('change', () => {
    lockedWidth = limitSlider.valueAsNumber - attachSlider.valueAsNumber;
    flushCommit();
  });
  for (const [which, slider, field] of [['attach', attachSlider, fromInput], ['limit', limitSlider, toInput]]) {
    slider.addEventListener('input', () => {
      if (lock.checked) {
        setHandle(which, slider.valueAsNumber, 'locked');
        return;
      }
      slider.value = which === 'attach'
        ? Math.min(slider.valueAsNumber, limitSlider.valueAsNumber - LIMIT_STEP)
        : Math.max(slider.valueAsNumber, attachSlider.valueAsNumber + LIMIT_STEP);
      scheduleDragUpdate();
      trackLabEngagement('slider_' + which);
      scheduleSliderTrack('slider_' + which);
    });
    slider.addEventListener('change', flushCommit);
    const validate = () => {
      const target = field.valueAsNumber * 1000;
      const a = which === 'attach' ? target : lock.checked ? target - lockedWidth : attachSlider.valueAsNumber;
      const b = which === 'limit' ? target : lock.checked ? target + lockedWidth : limitSlider.valueAsNumber;
      const valid = field.validity.valid && a >= MIN_VALUE && b <= MAX_LIMIT && b > a;
      field.setAttribute('aria-invalid',String(!valid));
      byId('amount-error').textContent = valid ? '' : 'Use $25k steps from $25k to $1M with the top above attachment. Results use the last valid layer.';
      return valid;
    };
    field.addEventListener('input', validate);
    field.addEventListener('change', () => {
      if (validate()) setHandle(which, field.valueAsNumber * 1000, 'amount', true);
    });
    field.addEventListener('blur', () => {
      field.value = slider.valueAsNumber / 1000;
      field.removeAttribute('aria-invalid');
      byId('amount-error').textContent = '';
    });
  }

  // Click anywhere on dual-range track to snap the nearer thumb
  dualRange?.addEventListener('pointerdown', event => {
    if (event.target === attachSlider || event.target === limitSlider) return;
    const rect = dualRange.getBoundingClientRect();
    if (!rect.width) return;
    const frac = Math.min(1, Math.max(0, (event.clientX - rect.left) / rect.width));
    const val = MIN_VALUE + frac * (MAX_LIMIT - MIN_VALUE);
    const dAttach = Math.abs(val - attachSlider.valueAsNumber);
    const dLimit = Math.abs(val - limitSlider.valueAsNumber);
    setHandle(dAttach <= dLimit ? 'attach' : 'limit', val, 'slider_track', true);
  });

  tickButtons.forEach(btn => {
    btn.addEventListener('click', () => {
      const val = Number(btn.dataset.limitJump);
      const dAttach = Math.abs(val - attachSlider.valueAsNumber);
      const dLimit = Math.abs(val - limitSlider.valueAsNumber);
      const target = val === MIN_VALUE ? 'attach' : val === MAX_LIMIT ? 'limit' : dAttach <= dLimit ? 'attach' : 'limit';
      setHandle(target, val, 'slider_tick', true);
    });
  });

  tailButtons.forEach(button =>
    button.addEventListener('click', () => {
      applyTail(Number(button.dataset.tail));
      trackLabEngagement('tail');
      track('lab_interact', {
        control: 'tail',
        value: TAILS[tail].toLowerCase(),
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limitSlider.valueAsNumber),
      });
      flushCommit();
    }),
  );

  function setView(nextView, trackEvent = true) {
    view = nextView;
    viewButtons.forEach(option => option.setAttribute('aria-pressed', String(option.dataset.chartView === view)));
    if (trackEvent) {
      trackLabEngagement('view');
      track('lab_interact', {
        control: 'view',
        value: view,
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limitSlider.valueAsNumber),
      });
    }
    if (trackEvent) flushCommit();
  }

  viewButtons.forEach(button =>
    button.addEventListener('click', () => setView(button.dataset.chartView, true)),
  );

  // Direct pointer scrubbing on the SVG plot for BOTH Attachment & Limit handles
  let dragState = null;
  function valueFromPointer(event) {
    const rect = svg.getBoundingClientRect();
    if (!rect.width) return null;
    const svgX = ((event.clientX - rect.left) / rect.width) * lastPlot.width;
    const span = Math.max(1, lastPlot.right - lastPlot.left);
    const frac = Math.min(1, Math.max(0, (svgX - lastPlot.left) / span));
    return lastPlot.start + frac * (lastPlot.end - lastPlot.start);
  }

  svg.addEventListener('pointerdown', event => {
    if (event.button !== 0 && event.pointerType === 'mouse') return;
    const val = valueFromPointer(event);
    if (val === null) return;
    const hitTarget = event.target.closest?.('.chart-handle-hit');
    const explicitHandle = hitTarget?.dataset.handle;
    const dAttach = Math.abs(val - attachSlider.valueAsNumber);
    const dLimit = Math.abs(val - limitSlider.valueAsNumber);
    const handle = explicitHandle || (dAttach <= dLimit ? 'attach' : 'limit');
    const isTouch = event.pointerType === 'touch';
    const immediate = !isTouch || Boolean(explicitHandle);
    dragState = {
      pointerId: event.pointerId,
      handle,
      startX: event.clientX,
      startY: event.clientY,
      active: immediate,
      moved: false,
    };
    if (immediate) {
      try {
        svg.setPointerCapture(event.pointerId);
      } catch {}
      setHandle(handle, val, 'chart_drag', false);
      dragState.moved = true;
    }
  });

  svg.addEventListener('pointermove', event => {
    if (!dragState || event.pointerId !== dragState.pointerId) return;
    if (!dragState.active) {
      const dx = Math.abs(event.clientX - dragState.startX);
      const dy = Math.abs(event.clientY - dragState.startY);
      if (dx < 6 && dy < 6) return;
      if (dy >= dx) {
        dragState = null;
        return;
      }
      dragState.active = true;
      try {
        svg.setPointerCapture(event.pointerId);
      } catch {}
    }
    const next = valueFromPointer(event);
    if (next !== null) {
      setHandle(dragState.handle, next, 'chart_drag', false);
      dragState.moved = true;
    }
  });

  const endDrag = event => {
    if (dragState && event.pointerId === dragState.pointerId) {
      const shouldCommit = dragState.moved;
      dragState = null;
      if (shouldCommit) flushCommit();
    }
  };
  svg.addEventListener('pointerup', endDrag);
  svg.addEventListener('pointercancel', endDrag);

  // Cross-hover highlighting between Ledger rows, proportion bar, and PDF shading
  layerRows.forEach(row => {
    const layer = row.dataset.layerRow;
    row.addEventListener('mouseenter', () => {
      if (shell) shell.dataset.hoverLayer = layer;
    });
    row.addEventListener('mouseleave', () => {
      if (shell) delete shell.dataset.hoverLayer;
    });
  });

  function restore(read) {
    const isPoint = v => v >= MIN_VALUE && v <= MAX_LIMIT && v % LIMIT_STEP === 0;
    const a = read('a',100000,isPoint);
    const b = read('b',350000,isPoint);
    attachSlider.value = a < b ? a : 100000;
    limitSlider.value = a < b ? b : 350000;
    lockedWidth = limitSlider.valueAsNumber - attachSlider.valueAsNumber;
    lock.checked = read('lock',0,[0,1]) === 1;
    applySeverityModel(read('model','lognormal',['lognormal','spliced']));
    applyBody(read('k',1,[0,1,2]));
    applyTail(read('tail',1,[0,1,2]));
    setView(read('view','ilf',['ilf','pdf','survival']),false);
    flushCommit();
  }
  plotWidth = Math.round(svg.getBoundingClientRect().width) || 540;
  restore(settings(0));
  byId('slide-ilf').addEventListener('resetlab', () => restore((key, fallback) => fallback));

  new ResizeObserver(entries => {
    const nextWidth = Math.round(entries[0]?.contentRect.width || 0);
    if (nextWidth > 0 && nextWidth !== plotWidth) {
      plotWidth = nextWidth;
      draw();
    }
  }).observe(svg);

  labController = {
    applyPreset(attach, limit, tailIndex, name, control = 'preset') {
      lock.checked = false;
      applySeverityModel('lognormal');
      applyBody(1);
      setView('ilf', false);
      applyTail(tailIndex);
      attachSlider.value = String(attach);
      limitSlider.value = String(limit);
      trackLabEngagement(control);
      track('lab_interact', {
        control,
        value: name,
        tail: TAILS[tail].toLowerCase(),
        limit: compactDollars(limit),
      });
      flushCommit();
    },
    toggleView() {
      setView(view === 'ilf' ? 'pdf' : view === 'pdf' ? 'survival' : 'ilf', true);
    },
  };

  shell.querySelectorAll('button:disabled, input:disabled').forEach(control => {
    control.disabled = false;
  });
  if (!hasSpliced) {
    modelButtons.forEach(btn => {
      if (btn.dataset.severityModel === 'spliced') btn.disabled = true;
    });
  }
  shell.dataset.ready = '';
}

initTheme();
initAnalytics();
initCopyEmail();
initNavInert();
initScrollOrientation();
initReveal();
initMethodologyDrawer();
initPrintButton();
initCommandPalette();

const entryHash = window.location.hash.replace(/^#/, '').slice(0, 24) || 'none';
let wasmReady = 'no';

try {
  showModel(await loadModel());
  wasmReady = 'yes';
} catch (error) {
  console.error('Excess layer model failed to load', error);
  captureError(error, { component: 'wasm-lab' });
  const status = byId('model-status');
  status.textContent = 'The simulator could not load. Showing the $350k limit and Moderate tail baseline. Reload the page to try again.';
  status.hidden = false;
}

identifySession({
  theme: document.documentElement.dataset.theme || 'light',
  viewport: getViewportTier(),
  entry_hash: entryHash,
  channel: deriveChannel(),
  wasm_ready: wasmReady,
});
