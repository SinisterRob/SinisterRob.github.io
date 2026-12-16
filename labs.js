// Each lab owns its parameters. The active lab alone owns the address bar.
const tabs = [...document.querySelectorAll('[role="tab"]')];
const panels = tabs.map((tab) => document.getElementById(tab.getAttribute('aria-controls')));
const initial = new URL(location.href);
const start = initial.pathname.includes('/reserving') || initial.searchParams.get('lab') === 'reserving'
  || initial.hash === '#reserving-lab' ? 1 : 0;
const routes = ['/', '/reserving/'];
const titles = [
  'Robert Jurgens, FCAS | Captive Insurance, Pricing & Reserving',
  'Loss Reserving & Mack Variability Simulator | Robert Jurgens, FCAS',
];
const scenarios = [null, null];
let current = start;

export function settings(index) {
  const params = start === index ? initial.searchParams : new URLSearchParams();
  return (key, fallback, options) => {
    const value = params.get(key);
    if (!value) return fallback;
    if (Array.isArray(options)) return options.find((v) => String(v) === value) ?? fallback;
    const number = Number(value);
    return Number.isFinite(number) && options(number) ? number : fallback;
  };
}

function scenarioUrl(index, share = false) {
  const url = new URL(routes[index], initial.origin);
  const state = scenarios[index];
  if (state) {
    for (const [key, value] of Object.entries(state)) {
      if (value != null) url.searchParams.set(key, value);
    }
  } else if (index === start) {
    url.search = initial.search;
  }
  url.hash = share ? 'lab' : location.hash;
  return url;
}

const shareStatus = document.getElementById('share-status');
const fallback = document.getElementById('share-url');
let clearStatus;
let pendingWrite;
let lastWrite = -Infinity;
let lastRoute = location.pathname + location.search;

// Browsers limit history writes during sustained input. Keep the chart, print
// brief and copy action current even when the address bar needs to catch up.
function syncUrl(immediate = false, retries = 2) {
  clearTimeout(pendingWrite);
  const url = scenarioUrl(current);
  if (location.href === url.href) return;
  const wait = 400 - (performance.now() - lastWrite);
  if (!immediate && wait > 0) {
    pendingWrite = setTimeout(() => syncUrl(), wait);
    return;
  }
  try {
    history.replaceState(history.state, '', url);
    lastRoute = url.pathname + url.search;
    lastWrite = performance.now();
  } catch (error) {
    if (error.name !== 'SecurityError') throw error;
    if (retries > 0) pendingWrite = setTimeout(() => syncUrl(false, retries - 1), 1500);
  }
}

function clearFeedback() {
  clearTimeout(clearStatus);
  fallback.hidden = true;
  shareStatus.textContent = '';
}

export function updateScenario(index, state, label) {
  scenarios[index] = state;
  panels[index].querySelector('.print-scenario').textContent = label;
  if (current === index) {
    clearFeedback();
    syncUrl();
  }
}

export function selectLab(index, focus = true) {
  current = index;
  tabs.forEach((tab, i) => {
    tab.setAttribute('aria-selected', String(i === index));
    tab.tabIndex = i === index ? 0 : -1;
    panels[i].hidden = i !== index;
  });
  document.title = titles[index];
  if (focus) tabs[index].focus({ preventScroll: true });
  clearFeedback();
  syncUrl(true);
}

tabs.forEach((tab, index) => {
  tab.addEventListener('click', () => selectLab(index));
  tab.addEventListener('keydown', (event) => {
    if (!['ArrowLeft', 'ArrowRight', 'Home', 'End'].includes(event.key)) return;
    event.preventDefault();
    selectLab(event.key === 'Home' ? 0 : event.key === 'End' ? 1 : 1 - index);
  });
});
selectLab(start, false);

// Back across section anchors can also restore an earlier model or assumptions.
window.addEventListener('popstate', () => {
  if (location.pathname + location.search !== lastRoute) {
    clearTimeout(pendingWrite);
    location.reload();
  }
});

document.getElementById('share-case').addEventListener('click', async () => {
  const link = scenarioUrl(current, true).href;
  clearTimeout(clearStatus);
  fallback.hidden = true;
  try {
    await navigator.clipboard.writeText(link);
    if (link !== scenarioUrl(current, true).href) return;
    shareStatus.textContent = 'Scenario link copied';
  } catch {
    if (link !== scenarioUrl(current, true).href) return;
    shareStatus.textContent = 'Copy the selected link';
    fallback.value = link;
    fallback.hidden = false;
    fallback.select();
  }
  clearStatus = setTimeout(() => {
    shareStatus.textContent = '';
  }, 4000);
});
document.getElementById('reset-case').addEventListener('click', () => {
  panels[current].dispatchEvent(new Event('resetlab'));
  fallback.hidden = true;
  shareStatus.textContent = 'Default example restored';
  clearTimeout(clearStatus);
  clearStatus = setTimeout(() => {
    shareStatus.textContent = '';
  }, 3000);
});

const help = document.getElementById('definition');
document.querySelectorAll('.info-tip').forEach((button) => {
  button.addEventListener('click', () => {
    document.getElementById('definition-title').textContent = button.getAttribute('aria-label');
    document.getElementById('definition-text').textContent = button.dataset.tip;
    help.showModal();
  });
});
help.addEventListener('click', (e) => {
  if (e.target === help) help.close();
});

const menu = document.getElementById('menu-toggle');
const nav = document.getElementById('mobile-nav');
function toggleMenu(open) {
  menu.setAttribute('aria-expanded', String(open));
  nav.hidden = !open;
}
menu.addEventListener('click', () => toggleMenu(nav.hidden));
document.addEventListener('click', (e) => {
  if (!nav.hidden && !menu.contains(e.target)) toggleMenu(false);
});
document.addEventListener('keydown', (e) => {
  if (e.key === 'Escape' && !nav.hidden) {
    toggleMenu(false);
    menu.focus();
  }
});
document.querySelector('.site-header').addEventListener('focusout', (e) => {
  if (!e.currentTarget.contains(e.relatedTarget)) toggleMenu(false);
});
window.addEventListener('beforeprint', () => {
  document.getElementById('print-date').textContent = new Date().toLocaleDateString('en-US', {
    dateStyle: 'medium',
  });
});

export function dataTable(title, columns, rows) {
  const region = document.createElement('div');
  region.className = 'audit-table';
  region.tabIndex = 0;
  region.setAttribute('role', 'region');
  region.setAttribute('aria-label', title);
  const table = document.createElement('table');
  table.createCaption().textContent = title;
  const head = table.createTHead().insertRow();
  columns.forEach((value) => {
    const th = document.createElement('th');
    th.scope = 'col';
    th.textContent = value;
    head.append(th);
  });
  const body = table.createTBody();
  rows.forEach((values) => {
    const tr = body.insertRow();
    values.forEach((value, i) => {
      const cell = document.createElement(i ? 'td' : 'th');
      if (!i) cell.scope = 'row';
      cell.textContent = value;
      tr.append(cell);
    });
  });
  region.append(table);
  return region;
}
