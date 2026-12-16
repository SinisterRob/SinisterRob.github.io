import { settings, updateScenario, dataTable } from './labs.js?v=20261215b';

const byId = id => document.getElementById(id);

const DATASETS = {
  raa: {
    name: 'RAA',
    fullName: 'Mack (1993) RAA 10×10 GL reinsurance',
    paid: false,
    unitScale: 1000, // published values in $000s
    aPrioriElr: 0.72,
    triangle: [
      [5012, 8269, 10907, 11805, 13539, 16181, 18009, 18608, 18662, 18834],
      [106, 4285, 5396, 10666, 13782, 15599, 15496, 16169, 16704],
      [3410, 8992, 13873, 16141, 18735, 22214, 22863, 23466],
      [5655, 11555, 15766, 21266, 23425, 26083, 27067],
      [1092, 9565, 15836, 22169, 25955, 26180],
      [1513, 6445, 11702, 12935, 15852],
      [557, 4020, 10946, 12314],
      [1351, 6947, 13112],
      [3133, 5395],
      [2063],
    ],
    // Illustrative earned premium scaled to mature accident-year volume ($000s)
    premium: [26000, 27500, 29000, 30500, 32000, 33000, 34000, 35000, 36000, 37000],
  },
  genins: {
    name: 'GenIns',
    fullName: 'Taylor & Ashe / England & Verrall 10×10 GenIns',
    paid: true,
    unitScale: 1, // published values in dollars
    aPrioriElr: 0.70,
    triangle: [
      [357848, 1124788, 1735330, 2218270, 2745596, 3319994, 3466336, 3606286, 3833515, 3901463],
      [352118, 1236139, 2170033, 3353322, 3799067, 4120063, 4647867, 4914039, 5339085],
      [290507, 1292306, 2218525, 3235179, 3985995, 4132918, 4628910, 4909315],
      [310608, 1418858, 2195047, 3757447, 4029929, 4381982, 4588268],
      [443160, 1136350, 2128333, 2897821, 3402672, 3873311],
      [396132, 1333217, 2180715, 2985752, 3691712],
      [440832, 1288463, 2419861, 3483130],
      [359480, 1421128, 2864498],
      [376686, 1363294],
      [344014],
    ],
    premium: [5800000, 6200000, 6500000, 6800000, 7000000, 7200000, 7400000, 7600000, 7800000, 8000000],
  },
  auto: {
    name: 'US Auto',
    startYear: 1998,
    fullName: 'Friedland (2010) US Industry Auto 10×10 Paid',
    paid: true,
    unitScale: 1000, // published values in $000s
    aPrioriElr: 0.68,
    triangle: [
      [18539254, 33231039, 40062008, 43892039, 45896535, 46765422, 47221322, 47446877, 47555456, 47644187],
      [20410193, 36090684, 43259402, 47159241, 49208532, 50162043, 50625757, 50878808, 51000534],
      [22120843, 38976014, 46389282, 50562385, 52735280, 53740101, 54284334, 54533225],
      [22992259, 40096198, 47767835, 52093916, 54363436, 55378801, 55878421],
      [24092782, 41795313, 49903803, 54352884, 56754376, 57807215],
      [24084451, 41399612, 49070332, 53584201, 55930654],
      [24369770, 41489863, 49236678, 53774672],
      [25100697, 42702229, 50644994],
      [25608776, 43606497],
      [27229969],
    ],
    premium: [68574209, 68544981, 68907977, 72544955, 79228887, 86643542, 91763523, 94115312, 95272279, 95176240],
  },
};

const METHOD_NAMES = {
  cl: 'Chain Ladder',
  bf: 'Bornhuetter–Ferguson',
  cc: 'Cape Cod',
};

const METHOD_SHORT = {
  cl: 'CL',
  bf: 'BF',
  cc: 'Cape Cod',
};

function fmtCompactCurrency(rawValue, unitScale) {
  const value = rawValue * unitScale;
  const abs = Math.abs(value);
  const sign = value < 0 ? '−' : '';
  if (abs >= 1e9) return `${sign}$${(abs / 1e9).toFixed(1)}B`;
  if (abs >= 1e6) return `${sign}$${(abs / 1e6).toFixed(1)}M`;
  if (abs >= 1e3) return `${sign}$${(abs / 1e3).toFixed(0)}k`;
  return `${sign}$${Math.round(abs)}`;
}

function fmtAxisCurrency(rawValue, unitScale) {
  const value = rawValue * unitScale;
  const abs = Math.abs(value);
  const sign = value < 0 ? '−' : '';
  if (abs >= 1e9) return `${sign}$${(abs / 1e9).toFixed(1).replace(/\.0$/, '')}B`;
  if (abs >= 1e6) return `${sign}$${(abs / 1e6).toFixed(1).replace(/\.0$/, '')}M`;
  if (abs >= 1e3) return `${sign}$${(abs / 1e3).toFixed(0)}k`;
  return `${sign}$${Math.round(abs)}`;
}

function fmtPct(v) {
  return `${(v * 100).toFixed(1)}%`;
}

function fmtFactor(v) {
  return `${v.toFixed(2)}×`;
}

function fmtElrInput(elr) {
  const pct = elr * 100;
  return Number.isInteger(Math.round(pct * 10) / 10)
    ? String(Math.round(pct))
    : pct.toFixed(1).replace(/\.0$/, '');
}

// ---- Reserving WASM Loader & Interactive Charts ----

async function loadReservingWasm() {
  const url = new URL('./reserving_kernels.wasm', import.meta.url);
  if (typeof WebAssembly.instantiateStreaming === 'function') {
    try {
      const { instance } = await WebAssembly.instantiateStreaming(fetch(url));
      return instance.exports;
    } catch {
      // Fallback when server lacks application/wasm MIME type.
    }
  }
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Reserving WASM request returned ${response.status}`);
  const { instance } = await WebAssembly.instantiate(await response.arrayBuffer());
  return instance.exports;
}

function computeCashFlows(n, resArr, cdfArr) {
  const pct = cdfArr.map(c => (c > 0 ? Math.min(1, 1 / c) : 1));
  let cy1 = 0;
  let cy2 = 0;
  for (let i = 0; i < n; i++) {
    const k = n - 1 - i;
    const unrep = 1 - pct[k];
    if (unrep <= 1e-12 || !Number.isFinite(resArr[i]) || resArr[i] === 0) continue;
    const p1 = k + 1 < n ? pct[k + 1] : pct[n - 1];
    const p2 = k + 2 < n ? pct[k + 2] : pct[n - 1];
    const w1 = Math.min(1, Math.max(0, p1 - pct[k]) / unrep);
    const w2 = Math.min(1 - w1, Math.max(0, p2 - p1) / unrep);
    cy1 += resArr[i] * w1;
    cy2 += resArr[i] * w2;
  }
  const total = resArr.reduce((a, b) => a + b, 0);
  const m6Inc = 0.5 * cy1;
  const m12Inc = 0.5 * cy1;
  const m18Inc = 0.5 * cy2;
  const m18Cum = cy1 + m18Inc;
  const remInc = total - m18Cum;
  return {
    total,
    rows: [
      { id: '6m', bar: 'res-bar-m6', inc: m6Inc, cum: m6Inc },
      { id: '12m', bar: 'res-bar-m12', inc: m12Inc, cum: cy1 },
      { id: '18m', bar: 'res-bar-m18', inc: m18Inc, cum: m18Cum },
      { id: 'rem', bar: 'res-bar-m18p', inc: remInc, cum: total },
    ],
  };
}

function renderUltimateChart(svg, plotWidth, { reported, reserves, se, unitScale, ds, basis, clUltimate }) {
  const width = Math.max(260, Math.round(plotWidth || 540));
  const height = width < 380 ? 176 : 236;
  const top = 29;
  const bottom = height - 26;
  const left = 58;
  const right = width - 14;
  svg.setAttribute('viewBox', `0 0 ${width} ${height}`);

  const n = reported.length;
  const maxVal = Math.max(
    ...clUltimate,
    ...reported.map((rep, i) => rep + Math.max(0, reserves[i]) + (Number.isFinite(se[i]) ? se[i] : 0)),
    1,
  );
  // Nice rounded ceiling for clean actuarial axis ticks without excessive headroom
  const rawStep = (maxVal * 1.06) / 4;
  const mag = 10 ** Math.floor(Math.log10(Math.max(1e-6, rawStep)));
  const norm = rawStep / mag;
  const stepMult =
    norm <= 1 ? 1 :
    norm <= 1.25 ? 1.25 :
    norm <= 1.5 ? 1.5 :
    norm <= 2 ? 2 :
    norm <= 2.5 ? 2.5 :
    norm <= 3 ? 3 :
    norm <= 4 ? 4 :
    norm <= 5 ? 5 :
    norm <= 7.5 ? 7.5 : 10;
  const niceStep = stepMult * mag;
  const yMax = niceStep * 4;
  // Preserve the actual arithmetic endpoints, even below zero on immature years.
  const low = Math.min(0, ...se.map((error, i) => reported[i] + reserves[i] - error));
  const yMin = Math.floor(low / niceStep) * niceStep;
  const y = val => bottom - ((val - yMin) / (yMax - yMin)) * (bottom - top);
  const ticks = Array.from({ length: 5 - Math.round(yMin / niceStep) }, (_, i) => yMin + niceStep * i);
  const grid = ticks
    .map(
      t => `
      <line class="chart-grid" x1="${left}" y1="${y(t).toFixed(1)}" x2="${right}" y2="${y(t).toFixed(1)}"/>
      <text class="chart-text" x="${left - 6}" y="${(y(t) + 3.5).toFixed(1)}" text-anchor="end">${t === 0 ? '$0' : fmtAxisCurrency(t, unitScale)}</text>`,
    )
    .join('');

  const plotW = right - left;
  const slot = plotW / n;
  const barW = Math.max(10, Math.min(28, slot * 0.62));

  const bars = reported
    .map((rep, i) => {
      const ibnr = Math.max(0, reserves[i]);
      const ult = rep + ibnr;
      const seVal = Number.isFinite(se[i]) ? se[i] : 0;
      const cx = left + slot * (i + 0.5);
      const bx = cx - barW / 2;
      const yRep = y(rep);
      const yUlt = y(ult);
      const hRep = Math.max(0, y(0) - yRep);
      const hIbnr = Math.max(0, yRep - yUlt);

      let whisker = '';
      if (seVal > 0) {
        const yHi = y(Math.min(yMax, ult + seVal));
        const yLo = y(ult - seVal);
        whisker = `
          <line class="chart-whisker" x1="${cx.toFixed(1)}" y1="${yHi.toFixed(1)}" x2="${cx.toFixed(1)}" y2="${yLo.toFixed(1)}"/>
          <line class="chart-whisker" x1="${(cx - 4).toFixed(1)}" y1="${yHi.toFixed(1)}" x2="${(cx + 4).toFixed(1)}" y2="${yHi.toFixed(1)}"/>
          <line class="chart-whisker" x1="${(cx - 4).toFixed(1)}" y1="${yLo.toFixed(1)}" x2="${(cx + 4).toFixed(1)}" y2="${yLo.toFixed(1)}"/>`;
      }

      const spacing = slot < 23 ? 3 : slot < (ds.startYear ? 35 : 25) ? 2 : 1;
      const showLabel = i % spacing === 0;
      const year = ds.startYear ? ds.startYear + i : `Y${i + 1}`;
      const labelX = ds.startYear ? Math.max(left + 16, Math.min(width - 17, cx)) : cx;
      const xLabel = showLabel
        ? `<text class="chart-text" x="${labelX.toFixed(1)}" y="${bottom + 17}" text-anchor="middle">${year}</text>`
        : '';

      return `
        <g class="chart-bar-group">
          <title>${year} · ${basis.observed} ${fmtCompactCurrency(rep, unitScale)} · ${basis.remaining} ${fmtCompactCurrency(ibnr, unitScale)} · Ultimate ${fmtCompactCurrency(ult, unitScale)}${seVal > 0 ? ` · Mack SE ±${fmtCompactCurrency(seVal, unitScale)}` : ''}</title>
          <rect class="chart-bar-reported" x="${bx.toFixed(1)}" y="${yRep.toFixed(1)}" width="${barW.toFixed(1)}" height="${hRep.toFixed(1)}" rx="1.5"/>
          ${hIbnr > 0.3 ? `<rect class="chart-bar-ibnr" x="${bx.toFixed(1)}" y="${yUlt.toFixed(1)}" width="${barW.toFixed(1)}" height="${hIbnr.toFixed(1)}" rx="1.5"/>` : ''}
          ${whisker}
        </g>
        ${xLabel}`;
    })
    .join('');

  svg.innerHTML = `
    <title id="res-chart-title">Ultimate loss by accident year · ${ds.name}</title>
    <desc id="res-chart-desc">${basis.observed} and ${basis.remaining}. ${se.length ? 'Whiskers show one Mack prediction standard error in each direction.' : ''} Values are available in the accident-year table.</desc>
    ${grid}
    <line class="chart-baseline" x1="${left}" y1="${y(0)}" x2="${right}" y2="${y(0)}"/>
    ${bars}
    <text class="chart-text is-attachment" x="${left}" y="17">■ ${basis.observed}</text>
    <text class="chart-text is-active" x="${left + 90}" y="17">■ ${basis.remaining}</text>`;
  return yMax;
}

function renderPatternChart(svg, plotWidth, { cdfs, tail, ds, basis }) {
  const width = Math.max(260, Math.round(plotWidth || 540));
  const height = width < 380 ? 176 : 236;
  const top = 22;
  const bottom = height - 26;
  const left = 44;
  const right = width - 18;
  svg.setAttribute('viewBox', `0 0 ${width} ${height}`);

  const n = cdfs.length;
  // Emergence % reported at each development age (1..n), plus Ultimate = 100%
  const pctReported = cdfs.map(c => (c > 0 ? Math.min(1, 1 / c) : 1));
  const x = idx => left + (idx / (n - 1)) * (right - left);
  const y = pct => bottom - pct * (bottom - top);

  const yTicks = [0, 0.25, 0.5, 0.75, 1];
  const grid = yTicks
    .map(
      t => `
      <line class="${t === 1 ? 'chart-pivot-line' : 'chart-grid'}" x1="${left}" y1="${y(t).toFixed(1)}" x2="${right}" y2="${y(t).toFixed(1)}"/>
      <text class="chart-text" x="${left - 6}" y="${(y(t) + 3.5).toFixed(1)}" text-anchor="end">${Math.round(t * 100)}%</text>`,
    )
    .join('');

  const pts = pctReported.map((p, i) => [x(i), y(p)]);
  const linePath = pts.map(([px, py], i) => `${i ? 'L' : 'M'} ${px.toFixed(1)} ${py.toFixed(1)}`).join(' ');
  const areaPath = `M ${left.toFixed(1)} ${bottom.toFixed(1)} ${pts.map(([px, py]) => `L ${px.toFixed(1)} ${py.toFixed(1)}`).join(' ')} L ${right.toFixed(1)} ${bottom.toFixed(1)} Z`;

  const xLabels = [0, 2, 4, 6, 9]
    .filter(i => i < n)
    .map((i, idx, arr) => {
      const anchor = idx === 0 ? 'start' : idx === arr.length - 1 ? 'end' : 'middle';
      return `<text class="chart-text" x="${x(i).toFixed(1)}" y="${bottom + 17}" text-anchor="${anchor}">${(i + 1) * 12}m</text>`;
    })
    .join('');

  const dots = pts
    .map(
      ([px, py], i) =>
        `<circle class="${i === n - 1 ? 'chart-dot' : 'chart-dot-attach'}" cx="${px.toFixed(1)}" cy="${py.toFixed(1)}" r="${i === n - 1 ? 4.4 : 3.2}"><title>${(i + 1) * 12}m: ${fmtPct(pctReported[i])} ${basis.verb} (CDF ${cdfs[i].toFixed(3)}×)</title></circle>`,
    )
    .join('');

  svg.innerHTML = `
    <title id="res-chart-title">Cumulative loss emergence pattern</title>
    <desc id="res-chart-desc">Percent ${basis.verb} by development age for ${ds.name} with ${fmtFactor(tail)} tail factor.</desc>
    ${grid}
    <path d="${areaPath}" class="area-primary"/>
    <line class="chart-baseline" x1="${left}" y1="${bottom}" x2="${right}" y2="${bottom}"/>
    ${xLabels}
    <path d="${linePath}" class="chart-curve is-active"/>
    <circle class="chart-dot-ring" cx="${x(n - 1).toFixed(1)}" cy="${y(pctReported.at(-1)).toFixed(1)}" r="8.5" aria-hidden="true"/>
    ${dots}`;
}

const sum = array => array.reduce((a, b) => a + b, 0);
const amount = value => value.toLocaleString('en-US', { maximumFractionDigits: 2 });
const basisFor = ds => ds.paid
  ? { observed: 'Paid', remaining: 'Unpaid', verb: 'paid', title: 'Total unpaid', share: 'Unpaid share' }
  : { observed: 'Reported', remaining: 'IBNR', verb: 'reported', title: 'IBNR', share: 'Unreported share' };

function explain(id, title, explanation) {
  const label = byId(id + '-label');
  label.textContent = title;
  const tip = label.nextElementSibling;
  tip.setAttribute('aria-label', title);
  tip.dataset.tip = explanation;
}

function showAudit({ ds, n, tail, bfElr, reported, ultArr, resArr, seArr, cdfArr, ccElr }, method) {
  const basis = basisFor(ds);
  const units = ds.unitScale === 1000 ? '$000s' : 'dollars';
  const cl = method === 'cl';
  const year = i => ds.startYear ? ds.startYear + i : `Y${i + 1}`;
  const premium = ds.premium;
  const used = sum(premium.map((v, i) => v / cdfArr[n - 1 - i]));
  const c = cdfArr[0];
  const newest = n - 1;
  const prior = method === 'bf' ? bfElr : ccElr;
  const clNewest = reported[newest] * (c - 1);
  const scale = v => fmtCompactCurrency(v, ds.unitScale);
  const delta = resArr[newest] - clNewest;
  byId('res-worked').textContent = `${year(newest)} at 12 months is ${fmtPct(1/c)} ${basis.verb}. Chain ladder develops ${scale(reported[newest])} by ${c.toFixed(4)}×, leaving ${scale(clNewest)}. ` +
    (cl ? 'The youngest years typically have the most development left.' :
      `${METHOD_SHORT[method]} uses ${scale(premium[newest])} premium × ${fmtPct(prior)} ELR × ${fmtPct(1 - 1/c)} remaining = ${scale(resArr[newest])} (${scale(delta)} vs. chain ladder).`);
  byId('premium-note').textContent = `${ds.fullName}. All amounts below in ${units}. ${ds.startYear ? 'US Auto earned premium from the industry example' : 'Illustrative earned premium'}, total ${amount(sum(premium))}. Cape Cod ELR = ${amount(sum(reported))} ${basis.verb} / ${amount(used)} used-up premium = ${fmtPct(ccElr)}. BF assumes ${fmtPct(bfElr)} for all years. Products use unrounded inputs.`;
  const ages = cdfArr.map((_, i) => `${12*(i+1)}m`);
  const tables = byId('res-tables');
  tables.replaceChildren(
    dataTable(`Accident years · ${METHOD_NAMES[method]} · ${units}`,
      ['Year', 'Age', basis.observed, 'Premium', 'To ultimate', 'Ultimate', basis.remaining, ...(cl ? ['Mack SE', 'Lower (−1 SE)', 'Upper (+1 SE)'] : [])],
      reported.map((v, i) => [year(i), ages[n-1-i], amount(v), amount(premium[i]), cdfArr[n-1-i].toFixed(5), amount(ultArr[i]), amount(resArr[i]),
        ...(cl ? [amount(seArr[i]), amount(ultArr[i]-seArr[i]), amount(ultArr[i]+seArr[i])] : [])])),
    dataTable(`Development pattern · tail ${fmtFactor(tail)}`, ['Age', 'Next factor', 'To ultimate', `% ${basis.verb}`],
      cdfArr.map((v,i) => [ages[i], i === n-1 ? `${fmtFactor(tail)} tail` : (v / cdfArr[i+1]).toFixed(5), v.toFixed(5), fmtPct(1/v)])),
    dataTable(`Cumulative ${basis.verb} triangle · ${units}`, ['Year', ...ages],
      ds.triangle.map((row,i) => [year(i), ...ages.map((_,j) => j < row.length ? amount(row[j]) : '—')]))
  );
}

function initReservingLab(exports) {
  const shell = byId('reserving-lab');
  const svg = byId('reserving-chart');
  const tailSlider = byId('res-tail-slider');
  const tailRange = byId('res-tail-range');
  const methodSub = byId('res-method-sub');
  const elrWrap = byId('res-elr-wrap');
  const elrInput = byId('res-elr-input');
  const datasetButtons = [...document.querySelectorAll('[data-res-dataset]')];
  const methodButtons = [...document.querySelectorAll('[data-res-method]')];
  const viewButtons = [...document.querySelectorAll('[data-res-view]')];
  const tailJumpButtons = [...document.querySelectorAll('[data-tail-jump]')];
  const horizonRows = [...document.querySelectorAll('[data-res-horizon]')];
  const horizonSegs = [...document.querySelectorAll('[data-res-seg]')];

  if (!shell || !svg || !tailSlider) return;

  const nMax = exports.rk_n_max();
  const stride = exports.rk_tri_stride();

  const read = settings(1);
  let datasetKey = read('data', 'raa', Object.keys(DATASETS));
  let method = read('method', 'cl', Object.keys(METHOD_NAMES));
  let chartView = read('view', 'ultimate', ['ultimate', 'pattern']);
  tailSlider.value = read('tail', 1, n => n >= 1 && n <= 1.2).toFixed(2);
  let plotWidth = 540;
  const bfElrByDataset = Object.fromEntries(
    Object.entries(DATASETS).map(([key, ds]) => [key, ds.aPrioriElr]),
  );

  bfElrByDataset[datasetKey] = Number(read('elr', DATASETS[datasetKey].aPrioriElr * 100, n => n >= 1 && n <= 250).toFixed(1)) / 100;
  const audit = byId('res-audit');
  audit.hidden = false;
  let result;
  let announceTimer;
  audit.addEventListener('toggle', () => {
    if (audit.open) showAudit(result, method);
  });

  function activeBfElr() {
    return bfElrByDataset[datasetKey] ?? DATASETS[datasetKey].aPrioriElr;
  }

  function syncElrInput() {
    if (!elrInput || document.activeElement === elrInput) return;
    elrInput.value = fmtElrInput(activeBfElr());
  }

  function runKernels() {
    const ds = DATASETS[datasetKey];
    const n = ds.triangle.length;
    const tail = tailSlider.valueAsNumber;
    const bfElr = activeBfElr();

    // Write triangle & premium into WASM static buffers
    const triBuf = new Float64Array(exports.memory.buffer, exports.rk_tri_ptr(), nMax * nMax);
    triBuf.fill(NaN);
    const reported = [];
    for (let i = 0; i < n; i++) {
      const row = ds.triangle[i];
      for (let j = 0; j < row.length; j++) {
        triBuf[i * stride + j] = row[j];
      }
      reported.push(row[row.length - 1]);
    }
    const premBuf = new Float64Array(exports.memory.buffer, exports.rk_prem_ptr(), nMax);
    premBuf.fill(0);
    for (let i = 0; i < n; i++) premBuf[i] = ds.premium[i];

    // Always run Mack first to obtain volume-weighted LDFs, CDFs, and distribution-free SEs
    const totalSe = exports.rk_mack(n, tail);
    const seArr = [...new Float64Array(exports.memory.buffer, exports.rk_se_ptr(), n)];
    const cdfArr = [...new Float64Array(exports.memory.buffer, exports.rk_cdf_ptr(), n)];

    // Compute Cape Cod implied ELR for the footer check (and for CC method)
    const ccElr = exports.rk_cape_cod_elr(n, tail);

    // Run selected reserving method
    if (method === 'bf') {
      exports.rk_bf_expected_from_premium(n, bfElr);
      exports.rk_bf(n, tail);
    } else if (method === 'cc') {
      exports.rk_cape_cod(n, tail);
    } else {
      exports.rk_chain_ladder(n, tail);
    }

    const ultArr = [...new Float64Array(exports.memory.buffer, exports.rk_ult_ptr(), n)];
    const resArr = [...new Float64Array(exports.memory.buffer, exports.rk_res_ptr(), n)];

    return { ds, n, tail, bfElr, reported, ultArr, resArr, seArr, cdfArr, totalSe, ccElr };
  }

  function draw() {
    const {ds, reported, resArr, seArr, cdfArr, tail} = result;
    const basis = basisFor(ds);
    const cl = method === 'cl';
    const clUltimate = reported.map((v,i) => v * cdfArr[reported.length-1-i]);
    const ultimate = chartView === 'ultimate';
    byId('res-chart-label').textContent = `${ultimate ? 'Ultimate by year' : 'Development'} · ${ds.name}`;
    if (ultimate) {
      const max = renderUltimateChart(svg, plotWidth, {
        reported, reserves: resArr, se: cl ? seArr : [], unitScale: ds.unitScale, ds, basis, clUltimate,
      });
      byId('res-chart-hint').textContent = `Axis top ${fmtAxisCurrency(max,ds.unitScale)} · auto`;
      const negative = seArr.some((v,i) => v > reported[i]+resArr[i]);
      byId('res-plot-note').textContent = cl
        ? 'Whiskers show ±1 Mack prediction SE at a fixed tail.' + (negative ? ' A negative lower endpoint shows the size of the error, not a payment forecast.' : ' This is not a confidence interval.')
        : 'Point estimates only. Mack uncertainty applies to chain ladder.';
    } else {
      renderPatternChart(svg, plotWidth, {cdfs: cdfArr, tail, ds, basis});
      byId('res-chart-hint').textContent = `Share ${basis.verb} by age`;
      byId('res-plot-note').textContent = `${fmtPct(1 / cdfArr[0])} ${basis.verb} at 12 months and ${fmtPct(1 / cdfArr.at(-1))} at 120 months with a ${fmtFactor(tail)} tail.`;
    }
  }

  function update(announce = true) {
    result = runKernels();
    const {ds, n, tail, bfElr, reported, ultArr, resArr, cdfArr, totalSe, ccElr} = result;
    const basis = basisFor(ds);
    const cl = method === 'cl';
    const totalRes = sum(resArr);
    const totalUlt = sum(ultArr);
    const clRes = sum(reported.map((v,i) => v * (cdfArr[n-1-i]-1)));
    const baseline = cl ? totalUlt / tail - sum(reported) : clRes;
    const money = value => fmtCompactCurrency(value,ds.unitScale);
    const bfElrLabel = `${fmtElrInput(bfElr)}%`;
    tailRange.style.setProperty('--tail-pct', `${((tail-1)*500).toFixed(1)}%`);
    datasetButtons.forEach(b => b.setAttribute('aria-pressed', String(b.dataset.resDataset === datasetKey)));
    methodButtons.forEach(b => b.setAttribute('aria-pressed', String(b.dataset.resMethod === method)));
    viewButtons.forEach(b => b.setAttribute('aria-pressed', String(b.dataset.resView === chartView)));
    byId('res-tail-value').textContent = fmtFactor(tail);
    tailSlider.setAttribute('aria-valuetext', `${fmtFactor(tail)} tail factor`);
    byId('res-cdf-readout').textContent = fmtFactor(cdfArr[0]);

    const isBf = method === 'bf';
    if (methodSub) {
      methodSub.hidden = isBf;
      methodSub.textContent = isBf ? `BF (${bfElrLabel} ELR)` : METHOD_NAMES[method];
    }
    if (elrWrap) elrWrap.hidden = !isBf;
    syncElrInput();

    byId('res-ibnr').textContent = fmtCompactCurrency(totalRes, ds.unitScale);
    byId('reserve-sub').textContent = isBf
      ? `BF ${bfElrLabel} · Tail ${fmtFactor(tail)}`
      : `${METHOD_SHORT[method]} · Tail ${fmtFactor(tail)}`;
    byId('res-ultimate').textContent = fmtCompactCurrency(totalUlt, ds.unitScale);
    explain('reserve', basis.title, ds.paid ? 'Ultimate less paid to date. Includes case reserves and IBNR.' : 'Incurred but not reported (IBNR) here means ultimate less reported incurred loss, including development on known claims.');
    explain('remaining', basis.share, `${basis.remaining} as a fraction of ultimate loss.`);
    byId('ultimate-sub').textContent = `${basis.observed} + ${basis.remaining}`;
    byId('remaining-sub').textContent = `${basis.remaining} / ultimate`;
    explain('risk', cl ? 'Mack prediction SE' : isBf ? 'Assumed ELR' : 'Implied ELR', cl
      ? 'Chain-ladder prediction standard error combines process and parameter risk. CV divides SE by the chain-ladder reserve. Tail selection risk is excluded.'
      : isBf ? 'Expected loss ratio applied to earned premiums for every year.' : 'Observed losses divided by used-up premium, weighted by development.');
    byId('res-se').textContent = cl ? money(totalSe) : fmtPct(isBf ? bfElr : ccElr);
    byId('risk-sub').textContent = cl ? `CV ${fmtPct(totalSe / totalRes)}` : isBf ? 'All years' : 'Used-up premium';
    byId('res-unreported').textContent = fmtPct(totalRes / totalUlt);
    byId('reserve-mini').textContent = `${basis.title} · ${money(totalRes)}`;
    const inputBasis = `${ds.name} · ${ds.paid ? 'Paid' : 'Incurred'} triangle in ${ds.unitScale === 1000 ? '$000s' : 'dollars'}`;
    const source = ds.startYear ? '1998–2007 · Industry premium' : 'Illustrative premium for BF and Cape Cod';
    byId('reserve-story').textContent = `${inputBasis} · ${source}. ${ds.paid ? 'Unpaid includes case reserves and IBNR.' : 'IBNR includes future changes on known claims.'}`;
    const diff = totalRes - baseline;
    const delta = Math.abs(diff) < 0.00001 ? 'Baseline ·' : `${money(Math.abs(diff))} (${fmtPct(Math.abs(diff)/baseline)}) ${diff > 0 ? 'higher' : 'lower'}`;
    byId('reserve-compare').textContent = `${delta}${delta === 'Baseline ·' ? '' : ' versus'} ${cl ? 'chain ladder without a tail' : 'chain ladder at the same tail'} (${money(baseline)}). ` +
      (cl ? `Each 0.01 of tail adds ${money(totalUlt/tail*0.01)} to this reserve.` : `The youngest year is ${fmtPct(1/cdfArr[0])} ${basis.verb}. ${METHOD_SHORT[method]} applies the expected loss ratio to the remaining share of premium.`);
    byId('runoff-title').textContent = ds.paid ? 'Payment runoff' : 'Incurred emergence';
    document.querySelector('.cf-table').setAttribute('aria-label', byId('runoff-title').textContent + ' by period');
    byId('res-meta-check').textContent = ds.paid ? 'Illustrative payments. The last period includes all later runoff.' : 'Case reserve changes count here. These amounts are not a payment schedule.';
    const cf = computeCashFlows(n, resArr, cdfArr);
    byId('runoff-key').textContent = cf.rows.map((row,i) =>
      `${['0–6','6–12','12–18','18+'][i]} mo ${fmtPct(row.inc / cf.total)}`).join(' · ');
    const absCfTotal = Math.max(
      1e-9,
      cf.rows.reduce((acc, row) => acc + Math.max(0, row.inc), 0),
    );
    cf.rows.forEach(row => {
      const cumPct = cf.total > 0 ? row.cum / cf.total : 0;
      byId(`res-cf-${row.id}-inc`).textContent = fmtCompactCurrency(row.inc, ds.unitScale);
      byId(`res-cf-${row.id}-cum`).textContent = fmtCompactCurrency(row.cum, ds.unitScale);
      byId(`res-cf-${row.id}-pct`).textContent = cf.total > 0 ? fmtPct(cumPct) : '—';
      const barEl = byId(row.bar);
      if (barEl) {
        const sharePct = (Math.max(0, row.inc) / absCfTotal) * 100;
        barEl.style.width = `${sharePct.toFixed(1)}%`;
        barEl.textContent = '';
      }
    });

    draw();
    if (audit.open) showAudit(result, method);
    const description = `${inputBasis} · ${source} · ${METHOD_NAMES[method]} · tail ${fmtFactor(tail)}${cl ? ' · Mack SE conditional on fixed tail' : ' · ELR ' + (isBf ? bfElrLabel : fmtPct(ccElr))} · Illustrative development, linear half-years.`;
    updateScenario(1, {
      data: datasetKey === 'raa' ? null : datasetKey, method: cl ? null : method,
      tail: tail === 1 ? null : tail, elr: bfElr === ds.aPrioriElr ? null : fmtElrInput(bfElr),
      view: chartView === 'ultimate' ? null : chartView,
    },description);
    clearTimeout(announceTimer);
    if (announce) announceTimer = setTimeout(() => {
      if (byId('slide-reserving').hidden) return;
      byId('res-results-summary').textContent = `${inputBasis}, ${METHOD_NAMES[method]}, tail ${fmtFactor(tail)}. ${basis.title} ${money(totalRes)}.${cl ? ' Mack SE ' + money(totalSe) : ''}`;
    }, 300);
  }

  function clearError() {
    elrInput.removeAttribute('aria-invalid');
    byId('elr-error').textContent = '';
  }
  function choose(nextData, nextMethod) {
    datasetKey = nextData;
    method = nextMethod;
    clearError();
    elrInput.value = fmtElrInput(activeBfElr());
    update();
  }
  byId('slide-reserving').addEventListener('resetlab', () => {
    Object.entries(DATASETS).forEach(([key, ds]) => { bfElrByDataset[key] = ds.aPrioriElr; });
    chartView = 'ultimate';
    tailSlider.value = '1';
    choose('raa', 'cl');
  });
  datasetButtons.forEach(b => b.addEventListener('click', () => choose(b.dataset.resDataset, method)));
  methodButtons.forEach(b => b.addEventListener('click', () => choose(datasetKey, b.dataset.resMethod)));
  elrInput.addEventListener('input', () => {
    if (!elrInput.validity.valid || !Number.isFinite(elrInput.valueAsNumber)) {
      elrInput.setAttribute('aria-invalid','true');
      byId('elr-error').textContent = `Enter 1–250% in steps of 0.1. Results still use ${fmtElrInput(activeBfElr())}%.`;
      return;
    }
    clearError();
    bfElrByDataset[datasetKey] = elrInput.valueAsNumber / 100;
    update();
  });
  elrInput.addEventListener('blur', () => {
    elrInput.value = fmtElrInput(activeBfElr());
    clearError();
  });

  viewButtons.forEach(btn => {
    btn.addEventListener('click', () => {
      chartView = btn.dataset.resView;
      viewButtons.forEach(b => b.setAttribute('aria-pressed', String(b === btn)));
      update();
    });
  });

  tailSlider.addEventListener('input', () => update());

  tailJumpButtons.forEach(btn => {
    btn.addEventListener('click', () => {
      tailSlider.value = btn.dataset.tailJump;
      update();
    });
  });

  [...horizonRows, ...horizonSegs].forEach(el => {
    const horizon = el.dataset.resHorizon || el.dataset.resSeg;
    el.addEventListener('mouseenter', () => {
      shell.dataset.hoverHorizon = horizon;
    });
    el.addEventListener('mouseleave', () => {
      delete shell.dataset.hoverHorizon;
    });
  });

  plotWidth = Math.round(svg.getBoundingClientRect().width) || 540;
  update(false);

  new ResizeObserver(entries => {
    const nextWidth = Math.round(entries[0]?.contentRect.width || 0);
    if (nextWidth > 0 && nextWidth !== plotWidth) {
      plotWidth = nextWidth;
      draw();
    }
  }).observe(svg);

  shell.querySelectorAll('button:disabled, input:disabled').forEach(control => {
    control.disabled = false;
  });
  shell.dataset.ready = '';
}

try {
  initReservingLab(await loadReservingWasm());
} catch (error) {
  console.error('Reserving WASM kernel failed to load', error);
  const status = byId('reserving-status');
  if (status) {
    status.textContent = 'The reserving simulator could not load. Showing Mack (1993) RAA baseline values.';
    status.hidden = false;
  }
}
