/*!
 * Lumen study story - front end.
 * One file, no dependencies. Reads the JSON payload written by
 * lumen::story_data() from the script element #lumen-story-data and renders
 * the story into the element #lumen-story. Every statistic is computed here, in the
 * browser, so the Shiny app, the Quarto document and the standalone HTML file
 * always agree.
 *
 * Sections of this file:
 *   1. DOM + formatting helpers      5. Charts
 *   2. Statistics                    6. Story sections
 *   3. Data model                    7. Filters, drawer, Shiny, boot
 *   4. State, views, UI controls
 */
(function () {
  'use strict';

  /* =========================================================================
   * 1. DOM + formatting helpers
   * ======================================================================= */
  var SVGNS = 'http://www.w3.org/2000/svg';

  function setAttrs(el, attrs) {
    if (!attrs) return el;
    Object.keys(attrs).forEach(function (k) {
      var v = attrs[k];
      if (v == null || v === false) return;
      if (k === 'class') el.setAttribute('class', v);
      else if (k === 'text') el.textContent = v;
      else if (k === 'html') el.innerHTML = v;
      else if (k === 'style' && typeof v === 'object') Object.keys(v).forEach(function (p) {
        if (p.indexOf('--') === 0) el.style.setProperty(p, v[p]); else el.style[p] = v[p];
      });
      else if (k.slice(0, 2) === 'on' && typeof v === 'function') el.addEventListener(k.slice(2), v);
      else el.setAttribute(k, v === true ? '' : v);
    });
    return el;
  }
  function append(el, kids) {
    kids.forEach(function (c) {
      if (c == null || c === false) return;
      if (Array.isArray(c)) append(el, c);
      else if (typeof c === 'string' || typeof c === 'number') el.appendChild(document.createTextNode(String(c)));
      else el.appendChild(c);
    });
    return el;
  }
  function h(tag, attrs) { return append(setAttrs(document.createElement(tag), attrs), [].slice.call(arguments, 2)); }
  function s(tag, attrs) { return append(setAttrs(document.createElementNS(SVGNS, tag), attrs), [].slice.call(arguments, 2)); }
  function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); return el; }
  function esc(x) {
    return String(x == null ? '' : x).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }
  function clamp(x, a, b) { return x < a ? a : x > b ? b : x; }
  function debounce(fn, ms) {
    var t; return function () { var a = arguments, self = this; clearTimeout(t); t = setTimeout(function () { fn.apply(self, a); }, ms); };
  }
  function range(n) { var r = []; for (var i = 0; i < n; i++) r.push(i); return r; }
  function sum(a) { var t = 0; for (var i = 0; i < a.length; i++) t += a[i]; return t; }
  function arr(v) { return Array.isArray(v) ? v : v == null ? [] : [v]; }
  function isNum(x) { return typeof x === 'number' && isFinite(x); }
  var reducedMotion = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  var fmt = {
    int: function (n) { return n == null ? '\u2013' : Math.round(n).toLocaleString('en-US'); },
    pct: function (p, d) { return p == null || !isFinite(p) ? '\u2013' : (100 * p).toFixed(d == null ? 0 : d) + '%'; },
    num: function (x, d) { return x == null || !isFinite(x) ? '\u2013' : Number(x).toFixed(d == null ? 1 : d); },
    sig: function (x) {
      if (x == null || !isFinite(x)) return '\u2013';
      if (Number.isInteger(x)) return Math.abs(x) >= 10000 ? fmt.int(x) : String(x);
      var a = Math.abs(x);
      return a >= 100 ? x.toFixed(0) : a >= 10 ? x.toFixed(1) : a >= 1 ? x.toFixed(2) : x.toPrecision(2);
    },
    p: function (p) {
      if (p == null || !isFinite(p)) return 'p = \u2013';
      return p < 0.001 ? 'p < 0.001' : 'p = ' + (p < 0.01 ? p.toFixed(3) : p.toFixed(2));
    },
    pp: function (d) { // percentage points, signed
      if (d == null || !isFinite(d)) return '\u2013';
      var v = Math.round(100 * d * 10) / 10;
      return (v > 0 ? '+' : v < 0 ? '\u2212' : '') + Math.abs(v).toFixed(Math.abs(v) < 10 ? 1 : 0);
    }
  };

  // Readable labels ---------------------------------------------------------
  var SMALL_WORDS = { or: 1, of: 1, and: 1, the: 1, 'in': 1, to: 1, not: 1, 'for': 1, by: 1, a: 1, an: 1, on: 1, 'with': 1, at: 1 };
  function isShouty(x) { return /[A-Z]{2}/.test(x) && x === x.toUpperCase() && x.replace(/[^A-Za-z]/g, '').length > 3; }
  function titleCase(x) {
    return x.toLowerCase().replace(/[A-Za-z][^\s\/\-(]*/g, function (w, i) {
      return i > 0 && SMALL_WORDS[w] ? w : w.charAt(0).toUpperCase() + w.slice(1);
    });
  }
  // lower-case the first letter for use inside a sentence, but leave acronyms
  // ("NYHA class", "CV death") and codes alone
  function lc(x) { x = String(x == null ? '' : x); return /^[A-Z][a-z]/.test(x) ? x.charAt(0).toLowerCase() + x.slice(1) : x; }
  function sentenceCase(x) { var l = x.toLowerCase(); return l.charAt(0).toUpperCase() + l.slice(1); }
  var COUNTRIES = {
    ARG: ['Argentina', 'AR'], AUS: ['Australia', 'AU'], AUT: ['Austria', 'AT'], BEL: ['Belgium', 'BE'], BGR: ['Bulgaria', 'BG'],
    BRA: ['Brazil', 'BR'], CAN: ['Canada', 'CA'], CHE: ['Switzerland', 'CH'], CHL: ['Chile', 'CL'], CHN: ['China', 'CN'],
    COL: ['Colombia', 'CO'], CZE: ['Czechia', 'CZ'], DEU: ['Germany', 'DE'], DNK: ['Denmark', 'DK'], EGY: ['Egypt', 'EG'],
    ESP: ['Spain', 'ES'], FIN: ['Finland', 'FI'], FRA: ['France', 'FR'], GBR: ['United Kingdom', 'GB'], GRC: ['Greece', 'GR'],
    HKG: ['Hong Kong', 'HK'], HUN: ['Hungary', 'HU'], IND: ['India', 'IN'], IRL: ['Ireland', 'IE'], ISR: ['Israel', 'IL'],
    ITA: ['Italy', 'IT'], JPN: ['Japan', 'JP'], KEN: ['Kenya', 'KE'], KOR: ['South Korea', 'KR'], MEX: ['Mexico', 'MX'],
    NGA: ['Nigeria', 'NG'], NLD: ['Netherlands', 'NL'], NOR: ['Norway', 'NO'], NZL: ['New Zealand', 'NZ'], PAK: ['Pakistan', 'PK'],
    PER: ['Peru', 'PE'], PHL: ['Philippines', 'PH'], POL: ['Poland', 'PL'], PRT: ['Portugal', 'PT'], ROU: ['Romania', 'RO'],
    RUS: ['Russia', 'RU'], SAU: ['Saudi Arabia', 'SA'], SGP: ['Singapore', 'SG'], SRB: ['Serbia', 'RS'], SWE: ['Sweden', 'SE'],
    THA: ['Thailand', 'TH'], TUR: ['Turkey', 'TR'], TWN: ['Taiwan', 'TW'], UKR: ['Ukraine', 'UA'], USA: ['United States', 'US'],
    VNM: ['Vietnam', 'VN'], ZAF: ['South Africa', 'ZA'],
    ARE: ['United Arab Emirates', 'AE'], BGD: ['Bangladesh', 'BD'], CRI: ['Costa Rica', 'CR'], DOM: ['Dominican Republic', 'DO'],
    ECU: ['Ecuador', 'EC'], EST: ['Estonia', 'EE'], ETH: ['Ethiopia', 'ET'], GEO: ['Georgia', 'GE'], GHA: ['Ghana', 'GH'],
    GTM: ['Guatemala', 'GT'], HRV: ['Croatia', 'HR'], IDN: ['Indonesia', 'ID'], JOR: ['Jordan', 'JO'], KAZ: ['Kazakhstan', 'KZ'],
    KWT: ['Kuwait', 'KW'], LBN: ['Lebanon', 'LB'], LKA: ['Sri Lanka', 'LK'], LTU: ['Lithuania', 'LT'], LVA: ['Latvia', 'LV'],
    MAR: ['Morocco', 'MA'], MYS: ['Malaysia', 'MY'], PAN: ['Panama', 'PA'], QAT: ['Qatar', 'QA'], SVK: ['Slovakia', 'SK'],
    SVN: ['Slovenia', 'SI'], TUN: ['Tunisia', 'TN'], UGA: ['Uganda', 'UG'], URY: ['Uruguay', 'UY']
  };
  function flag(iso2) {
    if (!iso2 || !/^[A-Z]{2}$/.test(iso2)) return '';
    return String.fromCodePoint(0x1F1E6 + iso2.charCodeAt(0) - 65, 0x1F1E6 + iso2.charCodeAt(1) - 65);
  }
  var VALUE_LABELS = {
    SEX: { F: 'Female', M: 'Male', U: 'Unknown', UNDIFFERENTIATED: 'Undifferentiated' },
    _YN: { Y: 'Yes', N: 'No' },
    _RSP: { CR: 'Complete response', PR: 'Partial response', SD: 'Stable disease', PD: 'Progressive disease',
      NE: 'Not evaluable', 'NON CR/PD': 'Non-CR / non-PD', 'NON-CR/NON-PD': 'Non-CR / non-PD', NA: 'Not assessed', MISSING: 'Missing' }
  };
  var VAR_LABELS = {
    AGE: 'Age', AGEGR1: 'Age group', SEX: 'Sex', RACE: 'Race', ETHNIC: 'Ethnicity', COUNTRY: 'Country',
    REGION1: 'Region', STRATA1: 'Stratification factor 1', STRATA2: 'Stratification factor 2',
    BMRKR1: 'Biomarker 1', BMRKR2: 'Biomarker 2', EOSSTT: 'Study status', DCSREAS: 'Reason for leaving the study',
    DTHFL: 'Died', DTHCAT: 'Death category'
  };
  function prettyValue(code, v) {
    if (v == null) return 'Missing';
    v = String(v);
    var map = VALUE_LABELS[code];
    if (map && map[v] != null) return map[v];
    if ((v === 'Y' || v === 'N') && /FL$/.test(code || '')) return VALUE_LABELS._YN[v];
    if (code === 'COUNTRY' && COUNTRIES[v]) return COUNTRIES[v][0];
    v = v.replace(/>=/g, '\u2265').replace(/<=/g, '\u2264');
    if (/^<\s?\d/.test(v)) v = 'Under ' + v.replace(/^<\s?/, '');
    else if (/^\u2265\s?\d/.test(v)) v = v.replace(/^\u2265\s?/, '') + ' and older';
    if (code === 'DCSREAS' || code === 'EOSSTT') return isShouty(v) ? sentenceCase(v) : v;
    return isShouty(v) || /^(LOW|HIGH|MILD|NONE|YES|NO)$/.test(v) ? titleCase(v) : v;
  }
  function prettyTerm(v) { return v && isShouty(v) ? sentenceCase(v) : v; }
  function prettyLabel(code, label) {
    if (VAR_LABELS[code]) return VAR_LABELS[code];
    label = label || code;
    return isShouty(label) ? sentenceCase(label) : label;
  }
  function shortArm(label) {
    var x = String(label).replace(/^\s*[A-Z0-9]{1,3}\s*[:.)-]\s+/, '');
    return x || String(label);
  }
  function plural(n, one, many) { return fmt.int(n) + ' ' + (n === 1 ? one : (many || one + 's')); }
  function listText(items) {
    if (items.length < 2) return items.join('');
    return items.slice(0, -1).join(', ') + ' and ' + items[items.length - 1];
  }

  // Colours ------------------------------------------------------------------
  var ARM_PALETTE = ['#0A84FF', '#BF5AF2', '#FF9F0A', '#30D158', '#FF375F', '#64D2FF', '#5E5CE6', '#AC8E68'];
  var COMPARATOR_COLOR = '#8E8E93';
  var CAT_PALETTE = ['#0A84FF', '#FF9F0A', '#30D158', '#BF5AF2', '#FF375F', '#64D2FF', '#FFD60A', '#5E5CE6', '#AC8E68', '#8E8E93', '#66D4CF', '#FF6961'];
  var RSP_COLORS = { CR: '#248A3D', PR: '#34C759', SD: '#FFCC00', 'NON CR/PD': '#FFD60A', 'NON-CR/NON-PD': '#FFD60A',
    PD: '#FF3B30', NE: '#C7C7CC', NA: '#D1D1D6', MISSING: '#D1D1D6', Y: '#34C759', N: '#C7C7CC' };
  var GRADE_COLORS = ['#D9D9DE', '#FFE08A', '#FFB340', '#FF7A45', '#FF3B30', '#9E1C1C'];
  function hexRgb(hex) {
    var v = parseInt(hex.slice(1), 16);
    return [(v >> 16) & 255, (v >> 8) & 255, v & 255];
  }
  function rgba(hex, a) { var c = hexRgb(hex); return 'rgba(' + c[0] + ',' + c[1] + ',' + c[2] + ',' + a + ')'; }

  // Scales -------------------------------------------------------------------
  function linear(d0, d1, r0, r1) {
    var span = d1 - d0 || 1;
    var f = function (x) { return r0 + (x - d0) / span * (r1 - r0); };
    f.invert = function (y) { return d0 + (y - r0) / (r1 - r0) * span; };
    return f;
  }
  function niceStep(span, count) {
    var step = Math.pow(10, Math.floor(Math.log10(span / count)));
    var err = count / span * step;
    if (err <= 0.15) step *= 10; else if (err <= 0.35) step *= 5; else if (err <= 0.75) step *= 2;
    return step;
  }
  function ticks(lo, hi, count) {
    if (!(hi > lo)) return [lo];
    var step = niceStep(hi - lo, count || 5), out = [];
    for (var v = Math.ceil(lo / step - 1e-9) * step; v <= hi + step * 1e-9; v += step) out.push((Math.round(v / step) * step) || 0);
    out.step = step;
    return out;
  }
  function tickFmt(list) { // label formatter with just enough decimals for the tick step
    var st = list.step || 1, d = st >= 1 ? 0 : Math.min(4, Math.ceil(-Math.log10(st) - 1e-9));
    return function (v) { return Math.abs(v) >= 1000 && d === 0 ? fmt.int(v) : v.toFixed(d); };
  }
  function niceMax(x, count) { if (!(x > 0)) return 1; var st = niceStep(x, count || 5); return Math.ceil(x / st - 1e-9) * st; }

  /* =========================================================================
   * 2. Statistics
   * ======================================================================= */
  var Z95 = 1.959963984540054;

  function erfc(x) { // W. J. Cody-style rational approximation (|error| < 1.2e-7)
    var z = Math.abs(x), t = 1 / (1 + 0.5 * z);
    var r = t * Math.exp(-z * z - 1.26551223 + t * (1.00002368 + t * (0.37409196 + t * (0.09678418 + t * (-0.18628806 +
      t * (0.27886807 + t * (-1.13520398 + t * (1.48851587 + t * (-0.82215223 + t * 0.17087277)))))))));
    return x >= 0 ? r : 2 - r;
  }
  function normCdf(x) { return 0.5 * erfc(-x / Math.SQRT2); }
  function lnGamma(z) {
    var g = 7, c = [0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313, -176.61502916214059,
      12.507343278686905, -0.13857109526572012, 9.9843695780195716e-6, 1.5056327351493116e-7];
    if (z < 0.5) return Math.log(Math.PI / Math.sin(Math.PI * z)) - lnGamma(1 - z);
    z -= 1;
    var x = c[0];
    for (var i = 1; i < g + 2; i++) x += c[i] / (z + i);
    var t = z + g + 0.5;
    return 0.5 * Math.log(2 * Math.PI) + (z + 0.5) * Math.log(t) - t + Math.log(x);
  }
  function gammaQ(a, x) { // regularised upper incomplete gamma Q(a, x)
    if (x <= 0) return 1;
    var gln = lnGamma(a), i;
    if (x < a + 1) {
      var ap = a, del = 1 / a, tot = del;
      for (i = 0; i < 500; i++) { ap += 1; del *= x / ap; tot += del; if (Math.abs(del) < Math.abs(tot) * 1e-14) break; }
      return 1 - tot * Math.exp(-x + a * Math.log(x) - gln);
    }
    var b = x + 1 - a, c = 1e300, d = 1 / b, hh = d;
    for (i = 1; i < 500; i++) {
      var an = -i * (i - a); b += 2;
      d = an * d + b; if (Math.abs(d) < 1e-300) d = 1e-300;
      c = b + an / c; if (Math.abs(c) < 1e-300) c = 1e-300;
      d = 1 / d; var del2 = d * c; hh *= del2;
      if (Math.abs(del2 - 1) < 1e-14) break;
    }
    return Math.exp(-x + a * Math.log(x) - gln) * hh;
  }
  function chisqP(x, df) { return x > 0 && df > 0 ? gammaQ(df / 2, x / 2) : 1; }
  function tQuantile(df) { // two-sided 95% quantile of Student's t (Cornish-Fisher expansion)
    if (!(df > 0)) return NaN;
    if (df === 1) return 12.706; if (df === 2) return 4.303;
    var z = Z95, z3 = z * z * z, z5 = z3 * z * z, z7 = z5 * z * z;
    return z + (z3 + z) / (4 * df) + (5 * z5 + 16 * z3 + 3 * z) / (96 * df * df) +
      (3 * z7 + 19 * z5 + 17 * z3 - 15 * z) / (384 * df * df * df);
  }
  function solve(A, b) { // Gaussian elimination with partial pivoting; returns x or null
    var n = b.length, M = A.map(function (r, i) { return r.slice().concat([b[i]]); });
    for (var c = 0; c < n; c++) {
      var p = c;
      for (var r = c + 1; r < n; r++) if (Math.abs(M[r][c]) > Math.abs(M[p][c])) p = r;
      if (Math.abs(M[p][c]) < 1e-12) return null;
      var tmp = M[c]; M[c] = M[p]; M[p] = tmp;
      for (r = 0; r < n; r++) {
        if (r === c) continue;
        var f = M[r][c] / M[c][c];
        for (var k = c; k <= n; k++) M[r][k] -= f * M[c][k];
      }
    }
    return M.map(function (r, i) { return r[n] / r[i]; });
  }
  function quantile(sorted, q) {
    if (!sorted.length) return NaN;
    var pos = (sorted.length - 1) * q, lo = Math.floor(pos), hi = Math.ceil(pos);
    return sorted[lo] + (sorted[hi] - sorted[lo]) * (pos - lo);
  }
  function numSort(a) { return a.slice().sort(function (x, y) { return x - y; }); }
  function summary(values) {
    var v = numSort(values.filter(isNum)), n = v.length;
    if (!n) return { n: 0 };
    var mean = sum(v) / n, ss = 0;
    for (var i = 0; i < n; i++) ss += (v[i] - mean) * (v[i] - mean);
    var sd = n > 1 ? Math.sqrt(ss / (n - 1)) : 0, se = n > 1 ? sd / Math.sqrt(n) : 0, tq = n > 1 ? tQuantile(n - 1) : 0;
    return { n: n, mean: mean, sd: sd, se: se, lo: mean - tq * se, hi: mean + tq * se, min: v[0], max: v[n - 1],
      q1: quantile(v, 0.25), median: quantile(v, 0.5), q3: quantile(v, 0.75) };
  }

  // Kaplan-Meier with Greenwood variance ("plain" CI, as survival::survfit(conf.type = "plain"))
  function kaplanMeier(times, events) {
    var n = times.length, ord = range(n).sort(function (a, b) { return times[a] - times[b]; });
    var out = { n: n, events: 0, t: [0], s: [1], lo: [1], hi: [1], risk: [n], cens: [], tmax: 0 };
    var atRisk = n, S = 1, gw = 0, i = 0;
    while (i < n) {
      var t = times[ord[i]], d = 0, c = 0;
      while (i < n && times[ord[i]] === t) { if (events[ord[i]]) d++; else c++; i++; }
      if (d > 0) {
        S *= 1 - d / atRisk;
        gw = atRisk > d ? gw + d / (atRisk * (atRisk - d)) : gw;
        var se = S > 0 ? S * Math.sqrt(gw) : 0;
        out.t.push(t); out.s.push(S); out.lo.push(clamp(S - Z95 * se, 0, 1)); out.hi.push(clamp(S + Z95 * se, 0, 1));
        out.risk.push(atRisk); out.events += d;
      }
      if (c > 0) out.cens.push([t, S]);
      atRisk -= d + c;
      out.tmax = t;
    }
    var firstBelow = function (a) { for (var k = 0; k < a.length; k++) if (a[k] <= 0.5) return out.t[k]; return null; };
    out.median = firstBelow(out.s);
    out.medianLo = firstBelow(out.lo);
    out.medianHi = firstBelow(out.hi);
    out.at = function (tt) { // S(t) (step function, right-continuous)
      var k = 0; while (k + 1 < out.t.length && out.t[k + 1] <= tt) k++;
      return { s: out.s[k], lo: out.lo[k], hi: out.hi[k] };
    };
    return out;
  }
  function atRisk(times, t) { var c = 0; for (var i = 0; i < times.length; i++) if (times[i] >= t) c++; return c; }

  // Log-rank test for k groups (groups coded 0..k-1)
  function logRank(times, events, groups, k) {
    var n = times.length, ord = range(n).sort(function (a, b) { return times[a] - times[b]; });
    var nr = new Array(k).fill(0), O = new Array(k).fill(0), E = new Array(k).fill(0);
    var V = range(k).map(function () { return new Array(k).fill(0); });
    for (var i = 0; i < n; i++) nr[groups[i]]++;
    var present = range(k).filter(function (g) { return nr[g] > 0; });
    if (present.length < 2) return null;
    i = 0;
    while (i < n) {
      var t = times[ord[i]], d = new Array(k).fill(0), c = new Array(k).fill(0);
      while (i < n && times[ord[i]] === t) { var j = ord[i]; if (events[j]) d[groups[j]]++; else c[groups[j]]++; i++; }
      var D = sum(d), N = sum(nr);
      if (D > 0) {
        for (var g = 0; g < k; g++) {
          O[g] += d[g]; E[g] += D * nr[g] / N;
          if (N > 1) for (var hh = 0; hh < k; hh++) {
            V[g][hh] += D * (N - D) / (N - 1) * (nr[g] / N) * ((g === hh ? 1 : 0) - nr[hh] / N);
          }
        }
      }
      for (g = 0; g < k; g++) nr[g] -= d[g] + c[g];
    }
    var use = present.slice(0, -1);
    var U = use.map(function (g) { return O[g] - E[g]; });
    var Vs = use.map(function (g) { return use.map(function (hh) { return V[g][hh]; }); });
    var x = solve(Vs, U);
    if (!x) return null;
    var chi = 0; for (var m = 0; m < U.length; m++) chi += U[m] * x[m];
    return { chi2: chi, df: use.length, p: chisqP(chi, use.length), observed: O, expected: E };
  }

  // Cox proportional hazards, one binary covariate, Efron ties (as survival::coxph default)
  function coxBinary(times, events, x) {
    var n = times.length, ord = range(n).sort(function (a, b) { return times[a] - times[b]; });
    var nev = [0, 0];
    for (var q = 0; q < n; q++) if (events[q]) nev[x[q] ? 1 : 0]++;
    if (nev[0] + nev[1] < 2 || !sum(x) || sum(x) === n) return null;
    function evaluate(beta) {
      var eb = Math.exp(beta), S0 = 0, S1 = 0, ll = 0, U = 0, I = 0, i = n - 1;
      while (i >= 0) {
        var t = times[ord[i]], e0 = 0, e1 = 0, d = 0, sx = 0;
        while (i >= 0 && times[ord[i]] === t) {
          var j = ord[i], w = x[j] ? eb : 1;
          S0 += w; S1 += x[j] ? w : 0;
          if (events[j]) { d++; e0 += w; e1 += x[j] ? w : 0; sx += x[j] ? 1 : 0; }
          i--;
        }
        if (d > 0) {
          ll += beta * sx; U += sx;
          for (var l = 0; l < d; l++) {
            var f = l / d, a = S0 - f * e0, b = S1 - f * e1, r = b / a;
            ll -= Math.log(a); U -= r; I += r - r * r;
          }
        }
      }
      return { ll: ll, U: U, I: I };
    }
    var beta = 0, cur = evaluate(0), it;
    for (it = 0; it < 50; it++) {
      if (!(cur.I > 1e-12)) return null;
      var step = clamp(cur.U / cur.I, -5, 5), next = evaluate(beta + step), halve = 0;
      while (next.ll < cur.ll - 1e-10 && halve++ < 20) { step /= 2; next = evaluate(beta + step); }
      beta += step; cur = next;
      if (Math.abs(step) < 1e-9) break;
    }
    if (!isFinite(beta) || Math.abs(beta) > 15 || !(cur.I > 1e-12)) return null;
    var se = 1 / Math.sqrt(cur.I);
    return { beta: beta, se: se, hr: Math.exp(beta), lo: Math.exp(beta - Z95 * se), hi: Math.exp(beta + Z95 * se),
      p: 2 * (1 - normCdf(Math.abs(beta / se))), events: nev };
  }

  // Proportions: Wilson score interval; differences: Newcombe hybrid score interval
  function wilson(x, n) {
    if (!n) return { x: x, n: 0, p: null, lo: null, hi: null };
    var p = x / n, z = Z95, z2 = z * z, den = 1 + z2 / n, c = (p + z2 / (2 * n)) / den;
    var hw = z * Math.sqrt(p * (1 - p) / n + z2 / (4 * n * n)) / den;
    return { x: x, n: n, p: p, lo: Math.max(0, c - hw), hi: Math.min(1, c + hw) };
  }
  function newcombe(x1, n1, x2, n2) {
    if (!n1 || !n2) return null;
    var a = wilson(x1, n1), b = wilson(x2, n2), d = a.p - b.p;
    return { d: d, lo: d - Math.sqrt(Math.pow(a.p - a.lo, 2) + Math.pow(b.hi - b.p, 2)),
      hi: d + Math.sqrt(Math.pow(a.hi - a.p, 2) + Math.pow(b.p - b.lo, 2)) };
  }
  function pearson(x, y) {
    var n = x.length; if (n < 4) return null;
    var mx = sum(x) / n, my = sum(y) / n, sxy = 0, sxx = 0, syy = 0;
    for (var i = 0; i < n; i++) { sxy += (x[i] - mx) * (y[i] - my); sxx += (x[i] - mx) * (x[i] - mx); syy += (y[i] - my) * (y[i] - my); }
    if (!sxx || !syy) return null;
    var r = sxy / Math.sqrt(sxx * syy), z = 0.5 * Math.log((1 + r) / (1 - r)) * Math.sqrt(n - 3);
    return { r: r, p: 2 * (1 - normCdf(Math.abs(z))), slope: sxy / sxx, intercept: my - sxy / sxx * mx, n: n };
  }
  function kruskal(groups) { // groups: arrays of numbers
    var all = [];
    groups.forEach(function (g, gi) { g.forEach(function (v) { all.push([v, gi]); }); });
    var n = all.length, k = groups.filter(function (g) { return g.length; }).length;
    if (n < 3 || k < 2) return null;
    all.sort(function (a, b) { return a[0] - b[0]; });
    var ranks = new Array(groups.length).fill(0), tie = 0, i = 0;
    while (i < n) {
      var j = i; while (j + 1 < n && all[j + 1][0] === all[i][0]) j++;
      var rk = (i + j) / 2 + 1, t = j - i + 1; tie += t * t * t - t;
      for (var m = i; m <= j; m++) ranks[all[m][1]] += rk;
      i = j + 1;
    }
    var H = 0;
    groups.forEach(function (g, gi) { if (g.length) H += ranks[gi] * ranks[gi] / g.length; });
    H = 12 / (n * (n + 1)) * H - 3 * (n + 1);
    var corr = 1 - tie / (n * n * n - n); if (corr > 0) H /= corr;
    return { H: H, df: k - 1, p: chisqP(H, k - 1) };
  }
  function chisqTest(table) { // rows x cols counts
    var R = table.length, C = table[0].length, rs = table.map(sum), cs = range(C).map(function (c) {
      return sum(table.map(function (r) { return r[c]; }));
    }), n = sum(rs), chi = 0;
    var rr = rs.filter(function (v) { return v > 0; }).length, cc = cs.filter(function (v) { return v > 0; }).length;
    if (rr < 2 || cc < 2) return null;
    for (var i = 0; i < R; i++) for (var j = 0; j < C; j++) {
      var e = rs[i] * cs[j] / n; if (e > 0) chi += (table[i][j] - e) * (table[i][j] - e) / e;
    }
    return { chi2: chi, df: (rr - 1) * (cc - 1), p: chisqP(chi, (rr - 1) * (cc - 1)) };
  }

  /* =========================================================================
   * 3. Data model
   * ======================================================================= */
  function timeScale(unit) { // -> factor converting to months
    var u = String(unit || 'DAYS').toUpperCase();
    if (/YEAR/.test(u)) return 12;
    if (/MONTH/.test(u)) return 1;
    if (/WEEK/.test(u)) return 7 / 30.4375;
    if (/HOUR/.test(u)) return 1 / (24 * 30.4375);
    return 1 / 30.4375;
  }
  var ENDPOINT_TEXT = {
    OS: { name: 'Overall survival', short: 'Survival', event: 'death', alive: 'Still alive', died: 'died' },
    PFS: { name: 'Progression-free survival', short: 'Progression-free', event: 'disease progression or death', alive: 'Alive without progression', died: 'progressed or died' },
    EFS: { name: 'Event-free survival', short: 'Event-free', event: 'an event', alive: 'Event-free', died: 'had an event' },
    DFS: { name: 'Disease-free survival', short: 'Disease-free', event: 'recurrence or death', alive: 'Disease-free', died: 'had recurrence or died' },
    CRSD: { name: 'Duration of response', short: 'Response duration', event: 'loss of response', alive: 'Still responding', died: 'lost their response' },
    TTP: { name: 'Time to progression', short: 'Time to progression', event: 'progression', alive: 'Progression-free', died: 'progressed' }
  };
  function endpointText(p) {
    var known = ENDPOINT_TEXT[p.code];
    if (known) return known;
    var name = prettyTerm(p.label) || p.code;
    return { name: name, short: name, event: 'an event', alive: 'Without event', died: 'had an event' };
  }

  function prepare(raw) {
    var meta = raw.meta || {}, subj = raw.subjects || {};
    var ids = arr(subj.id), N = ids.length;
    var D = { raw: raw, meta: meta, N: N, ids: ids };
    var toInt = function (v, fill) { var a = new Int32Array(N); for (var i = 0; i < N; i++) a[i] = v[i] == null ? fill : v[i]; return a; };
    D.arm = toInt(arr(subj.arm), -1);
    D.actarm = toInt(arr(subj.actarm).length ? arr(subj.actarm) : arr(subj.arm), -1);
    D.saf = toInt(arr(subj.saf).length ? arr(subj.saf) : new Array(N).fill(1), 0);
    D.itt = toInt(arr(subj.itt).length ? arr(subj.itt) : new Array(N).fill(1), 0);

    var labels = arr(raw.arms);
    var refIdx = labels.indexOf(meta.reference_arm);
    var k = 0;
    D.arms = labels.map(function (label, i) {
      var isRef = i === refIdx && labels.length > 1;
      var sh = arr(raw.arm_short)[i], col = arr(raw.arm_colors)[i];
      var color = isRef ? COMPARATOR_COLOR : ARM_PALETTE[(k++) % ARM_PALETTE.length];
      return { i: i, label: String(label), short: sh ? String(sh) : shortArm(label), ref: isRef,
        color: col && /^#[0-9A-Fa-f]{6}$/.test(col) ? col : color };
    });
    var planned = {}; for (var i = 0; i < N; i++) if (D.arm[i] >= 0) planned[D.arm[i]] = 1;
    D.plannedArms = D.arms.filter(function (a) { return planned[a.i]; }).map(function (a) { return a.i; });
    D.ref = refIdx >= 0 ? refIdx : D.plannedArms[D.plannedArms.length - 1];

    // subject variables
    D.vars = {};
    var rv = subj.vars || {};
    Object.keys(rv).forEach(function (code) {
      var v = rv[code], values = arr(v.values);
      var entry = { code: code, label: v.display_label || prettyLabel(code, v.label), rawLabel: v.label, type: v.type === 'num' ? 'num' : 'cat', values: values };
      if (entry.type === 'cat') {
        entry.levels = arr(v.levels);
        entry.display = v.display ? arr(v.display).map(String) : entry.levels.map(function (l) { return prettyValue(code, l); });
      }
      D.vars[code] = entry;
    });
    D.roles = meta.roles && !Array.isArray(meta.roles) ? meta.roles : {};
    D.role = function (r) { return D.vars[D.roles[r]] || null; };

    // time to event
    D.tte = arr(raw.tte).map(function (p) {
      var f = timeScale(p.unit), time = new Float64Array(N), ev = new Int8Array(N), tv = arr(p.time), evv = arr(p.event);
      for (var i = 0; i < N; i++) {
        var t = tv[i], e = evv[i];
        time[i] = t == null || e == null ? NaN : t * f; ev[i] = e == null ? -1 : e;
      }
      var txt = Object.assign({}, endpointText(p), p.text && !Array.isArray(p.text) ? p.text : {});
      return { code: p.code, label: p.label, time: time, event: ev, text: txt };
    });
    D.tteBy = {}; D.tte.forEach(function (p) { D.tteBy[p.code] = p; });
    D.primaryTTE = D.tteBy[meta.primary_endpoint] ? meta.primary_endpoint : (D.tte[0] && D.tte[0].code);

    // response
    D.rsp = arr(raw.rsp).map(function (p) {
      var cats = arr(p.cats), resp = arr(p.responders), values = arr(p.values), labels = arr(p.labels);
      return { code: p.code, label: p.label, cats: cats, display: cats.map(function (c, k) { return labels[k] ? String(labels[k]) : prettyValue('_RSP', c); }),
        kicker: p.kicker, title: p.title, sub: p.sub, responded: p.responded, journey: p.journey,
        colors: cats.map(function (c, i) { return RSP_COLORS[c] || CAT_PALETTE[i % CAT_PALETTE.length]; }),
        isResp: cats.map(function (c) { return resp.indexOf(c) >= 0; }),
        responders: resp, values: values, name: rspName(p) };
    });
    D.rspBy = {}; D.rsp.forEach(function (p) { D.rspBy[p.code] = p; });
    D.primaryRSP = D.rspBy[meta.primary_response] ? meta.primary_response : (D.rsp[0] && D.rsp[0].code);

    // adverse events
    var ae = raw.ae;
    if (ae && arr(ae.subj).length) {
      var n = arr(ae.subj).length, opt = function (x) { x = arr(x); return x.length === n ? x : null; };
      D.ae = { n: n, subj: arr(ae.subj), term: arr(ae.term), soc: arr(ae.soc),
        terms: arr(ae.terms).map(prettyTerm), socs: arr(ae.socs).map(prettyTerm), termSoc: arr(ae.term_soc),
        grade: opt(ae.grade), ser: opt(ae.ser), rel: opt(ae.rel), wd: opt(ae.withdrawn), day: opt(ae.day), end: opt(ae.end),
        severity: ae.grade_scale === 'severity' };
      var A = D.ae;
      A.count = new Int32Array(N); A.maxGrade = new Int8Array(N); A.anySer = new Int8Array(N);
      A.bySubj = range(N).map(function () { return []; });
      for (i = 0; i < n; i++) {
        var sj = A.subj[i]; if (sj == null || sj < 0 || sj >= N) continue;
        A.count[sj]++; A.bySubj[sj].push(i);
        var g = A.grade && A.grade[i] != null ? A.grade[i] : 0;
        if (g > A.maxGrade[sj]) A.maxGrade[sj] = g;
        if (A.ser && A.ser[i]) A.anySer[sj] = 1;
      }
    } else D.ae = null;

    // measurements over time
    var meas = function (list) {
      return arr(list).map(function (p) {
        return { code: p.code, label: prettyTerm(p.label || p.code), unit: p.unit, domain: p.domain || 'Lab',
          visits: arr(p.visits), visitLabels: arr(p.visits).map(visitLabel), base: p.base == null ? null : p.base,
          subj: arr(p.subj), visit: arr(p.visit), aval: arr(p.aval), chg: arr(p.chg), nr: p.nr ? arr(p.nr) : null,
          lo: isNum(p.lo) ? p.lo : null, hi: isNum(p.hi) ? p.hi : null };
      }).filter(function (p) { return p.subj.length > 0; });
    };
    D.meas = meas(raw.meas); D.qs = meas(raw.qs);

    // derived subject-level outcomes (used by the journey and the explorer)
    D.derived = {};
    var prim = D.tteBy[D.primaryTTE];
    if (prim) {
      D.derived._TTE = { code: '_TTE', label: prim.text.name + ' time (months)', type: 'num',
        values: Array.prototype.map.call(prim.time, function (t) { return isNaN(t) ? null : Math.round(t * 10) / 10; }) };
      D.derived._EVT = { code: '_EVT', label: 'Had the event (' + lc(prim.text.short) + ')', type: 'cat',
        levels: ['N', 'Y'], display: ['No', 'Yes'], values: Array.prototype.map.call(prim.event, function (e) { return e < 0 ? null : e; }) };
    }
    var rp = D.rspBy[D.primaryRSP];
    if (rp) {
      D.derived._RSP = { code: '_RSP', label: rp.name, type: 'cat', levels: rp.cats, display: rp.display, values: rp.values };
      D.derived._RESP = { code: '_RESP', label: 'Responded to treatment', type: 'cat', levels: ['N', 'Y'], display: ['No', 'Yes'],
        values: rp.values.map(function (v) { return v == null ? null : rp.isResp[v] ? 1 : 0; }) };
    }
    if (D.ae) {
      D.derived._NAE = { code: '_NAE', label: 'Number of adverse events', type: 'num', values: Array.prototype.slice.call(D.ae.count) };
      if (D.ae.grade) D.derived._MAXGR = { code: '_MAXGR', label: D.ae.severity ? 'Worst adverse event severity' : 'Worst adverse event grade', type: 'cat',
        levels: D.ae.severity ? ['0', '1', '2', '3'] : ['0', '1', '2', '3', '4', '5'], display: gradeNames(D.ae.severity),
        values: Array.prototype.slice.call(D.ae.maxGrade) };
      if (D.ae.ser) D.derived._SAE = { code: '_SAE', label: 'Had a serious adverse event', type: 'cat', levels: ['N', 'Y'],
        display: ['No', 'Yes'], values: Array.prototype.slice.call(D.ae.anySer) };
    }
    D.allVars = Object.assign({}, D.vars, D.derived);
    D.armVar = { code: '_ARM', label: 'Treatment group', type: 'cat', levels: D.arms.map(function (a) { return a.label; }),
      display: D.arms.map(function (a) { return a.short; }), values: Array.prototype.slice.call(D.arm),
      colors: D.arms.map(function (a) { return a.color; }) };
    D.allVars._ARM = D.armVar;

    var country = D.role('country');
    D.nCountries = country ? new Set(country.values.filter(function (v) { return v != null; })).size : null;
    D.notes = meta.notes && !Array.isArray(meta.notes) ? meta.notes : {};
    D.profile = meta.profile && !Array.isArray(meta.profile) ? meta.profile : null;
    return D;
  }
  function gradeNames(severity) {
    return severity ? ['None', 'Mild', 'Moderate', 'Severe'] : ['None', 'Grade 1', 'Grade 2', 'Grade 3', 'Grade 4', 'Grade 5'];
  }
  function gradeLabel(g) { return g ? gradeNames(D.ae && D.ae.severity)[g] || 'Grade ' + g : 'None'; }
  function rspName(p) {
    if (p.name) return String(p.name);
    if (p.code === 'BESRSPI' || /best/i.test(p.label || '')) return 'Best overall response';
    return prettyTerm(p.label || p.code);
  }
  function visitLabel(v) {
    var m = /^WEEK\s+(\d+)(\s+DAY\s+\d+)?$/i.exec(v);
    if (m) return 'Week ' + m[1];
    m = /^CYCLE\s+(\d+)\s+DAY\s+(\d+)$/i.exec(v);
    if (m) return 'C' + m[1] + ' D' + m[2];
    return isShouty(v) ? titleCase(v) : v;
  }

  /* =========================================================================
   * 3b. Study engine: simulated patients + fictitious study designs
   *
   * Everything that makes a fictitious study happens here, in the browser,
   * so the Shiny app, the Quarto document and the HTML file offer the same
   * Study setup and rebuild a study in a fraction of a second:
   *   simulateBase(n, seed)   synthetic patients, shaped like random.cdisc.data
   *                           (same layout as lumen::story_data())
   *   buildStudy(base, setup) applies a disease-area profile (profiles.json):
   *                           re-randomisation, countries, population, labels,
   *                           event / response rates, disposition, showcase effects
   * ======================================================================= */
  var PROFILES = null;
  var EFFECT_STRENGTH = { none: 0, weaker: 0.5, designed: 1, stronger: 1.5 };

  function mulberry(seed) {
    var st = (seed >>> 0) || 1;
    return function () {
      st = (st + 0x6D2B79F5) >>> 0;
      var t = st;
      t = Math.imul(t ^ (t >>> 15), t | 1);
      t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  }
  function allocateCounts(w, n) { // largest remainder
    var tot = sum(w), raw = w.map(function (x) { return x / tot * n; }), cnt = raw.map(Math.floor), left = n - sum(cnt);
    raw.map(function (x, i) { return [x - cnt[i], i]; }).sort(function (a, b) { return b[0] - a[0]; })
      .slice(0, left).forEach(function (p) { cnt[p[1]]++; });
    return cnt;
  }
  function sig4(x) { return x == null || !isFinite(x) ? null : +Number(x).toPrecision(4); }

  // ---- synthetic patients ---------------------------------------------------
  function simulateBase(N, seed) {
    var rnd = mulberry(seed || 2025);
    var norm = function () { var u = 0, v = 0; while (!u) u = rnd(); while (!v) v = rnd(); return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v); };
    var pick = function (w) { var t = sum(w), r = rnd() * t; for (var i = 0; i < w.length; i++) { r -= w[i]; if (r <= 0) return i; } return w.length - 1; };
    var expo = function (rate) { return -Math.log(1 - rnd()) / rate; };
    var pois = function (lam) { var L = Math.exp(-lam), k = 0, p = 1; do { k++; p *= rnd(); } while (p > L); return k - 1; };
    var i, j;
    var arm = [], age = [], agegr = [], sex = [], race = [], country = [], region = [], s1 = [], s2 = [], b1 = [], b2 = [], ids = [];
    var countryL = ['USA', 'DEU', 'JPN', 'BRA', 'GBR', 'CHN', 'FRA', 'CAN', 'ESP', 'AUS'];
    var regionOf = ['North America', 'Europe', 'Asia-Pacific', 'Latin America', 'Europe', 'Asia-Pacific', 'Europe', 'North America', 'Europe', 'Asia-Pacific'];
    var regionL = ['Asia-Pacific', 'Europe', 'Latin America', 'North America'];
    for (i = 0; i < N; i++) {
      var c = pick([14, 11, 10, 9, 9, 10, 9, 9, 10, 9]);
      ids.push('AB12345-' + countryL[c] + '-' + String(i + 1).padStart(4, '0'));
      arm.push(i % 3);
      var a = Math.max(20, Math.round(36 + 8 * norm())); age.push(a); agegr.push(a < 45 ? 0 : 1);
      sex.push(pick([54, 46])); race.push(pick([50, 20, 18, 8, 1, 1, 1, 1]));
      country.push(c); region.push(regionL.indexOf(regionOf[c]));
      s1.push(pick([1, 1, 1])); s2.push(pick([1, 1]));
      b1.push(Math.round((2 + Math.abs(6 * norm())) * 100) / 100); b2.push(pick([1, 1, 1]));
    }
    for (i = N - 1; i > 0; i--) { j = Math.floor(rnd() * (i + 1)); var tmp = arm[i]; arm[i] = arm[j]; arm[j] = tmp; }
    // time to event (days): no treatment effect, like random.cdisc.data; profiles add showcase effects
    var tte = [['OS', 'Overall Survival', 1 / 900], ['PFS', 'Progression Free Survival', 1 / 420], ['EFS', 'Event Free Survival', 1 / 380],
      ['CRSD', 'Duration of Confirmed Response by Investigator', 1 / 300]].map(function (p) {
      var time = [], event = [];
      for (var q = 0; q < N; q++) {
        var frail = 1 + 0.15 * (b2[q] - 1) - 0.004 * (age[q] - 36), t = expo(p[2] * frail), cen = 200 + rnd() * 1600;
        time.push(Math.round(Math.min(t, cen) * 100) / 100); event.push(t <= cen ? 1 : 0);
      }
      return { code: p[0], label: p[1], unit: 'DAYS', time: time, event: event };
    });
    var os = tte[0], eos = [], dcs = [], dth = [];
    for (i = 0; i < N; i++) {
      var died = os.event[i] === 1; dth.push(died ? 1 : 0);
      if (died) { eos.push(1); dcs.push(1); } else { var e = pick([62, 20, 18]); eos.push(e); dcs.push(e === 1 ? [0, 2, 3, 4, 5, 6][pick([6, 4, 2, 2, 1, 4])] : null); }
    }
    var cats = ['CR', 'PR', 'SD', 'PD', 'NE'];
    var rsp = [['BESRSPI', 'Best Confirmed Overall Response by Investigator'], ['INVET', 'Investigator End Of Induction Response']].map(function (p) {
      return { code: p[0], label: p[1], cats: cats, responders: ['CR', 'PR'], values: arm.map(function () { return pick([18, 32, 26, 18, 6]); }) };
    });
    // adverse events (the decoded names of lumen::ae_dictionary())
    var terms = ['Cerebrovascular accident', 'Diarrhoea', 'Fatigue', 'Headache', 'Hypersensitivity', 'Hypertension', 'Hypotension', 'Myocardial infarction', 'Nausea', 'Pneumonia'];
    var socs = ['Cardiac disorders', 'Gastrointestinal disorders', 'General disorders and administration site conditions', 'Immune system disorders',
      'Infections and infestations', 'Nervous system disorders', 'Vascular disorders'];
    var termSoc = [5, 1, 2, 5, 3, 6, 6, 0, 1, 4], tw = [3, 9, 8, 9, 4, 6, 5, 2, 8, 5];
    var ae = { subj: [], term: [], soc: [], terms: terms, socs: socs, term_soc: termSoc, grade: [], grade_scale: 'toxicity', ser: [], rel: [], withdrawn: [], day: [], end: [] };
    for (i = 0; i < N; i++) {
      var k = pois(2.6);
      for (j = 0; j < k; j++) {
        var tt = pick(tw), g = 1 + pick([40, 30, 18, 8, 2 + (tt === 7 || tt === 0 ? 6 : 0)]), d0 = Math.round(1 + rnd() * Math.min(700, os.time[i]));
        ae.subj.push(i); ae.term.push(tt); ae.soc.push(termSoc[tt]); ae.grade.push(g);
        ae.ser.push(g >= 4 || rnd() < 0.08 ? 1 : 0); ae.rel.push(rnd() < 0.35 ? 1 : 0); ae.withdrawn.push(g >= 3 && rnd() < 0.3 ? 1 : 0);
        ae.day.push(d0); ae.end.push(d0 + Math.round(2 + rnd() * 40));
      }
    }
    var visits = ['SCREENING', 'BASELINE', 'WEEK 1 DAY 8', 'WEEK 2 DAY 15', 'WEEK 3 DAY 22', 'WEEK 4 DAY 29', 'WEEK 5 DAY 36'];
    var mk = function (code, label, unit, domain, mean, sd, lo, hi, vis, base) {
      var out = { code: code, label: label, unit: unit, domain: domain, visits: vis, base: base, subj: [], visit: [], aval: [], chg: [], nr: lo != null ? [] : null, lo: lo, hi: hi };
      for (var q = 0; q < N; q++) {
        var indiv = mean + sd * norm(), bv = null;
        for (var v = 0; v < vis.length; v++) {
          if (rnd() < 0.04) continue;
          var val = sig4(Math.max(mean * 0.05, indiv + 0.03 * Math.max(0, v - Math.max(0, base)) * sd + 0.45 * sd * norm()));
          if (v === base) bv = val;
          out.subj.push(q); out.visit.push(v); out.aval.push(val);
          out.chg.push(base == null ? sig4(val - mean) : v >= base && bv != null ? sig4(val - bv) : null);
          if (out.nr) out.nr.push(val < lo ? -1 : val > hi ? 1 : 0);
        }
      }
      return out;
    };
    var meas = [
      mk('ALT', 'Alanine Aminotransferase Measurement', 'U/L', 'Lab', 28, 9, 7, 40, visits, 1),
      mk('CRP', 'C-Reactive Protein Measurement', 'mg/L', 'Lab', 6, 2.4, 0, 10, visits, 1),
      mk('IGA', 'Immunoglobulin A Measurement', 'g/L', 'Lab', 2.6, 0.7, 0.8, 3.8, visits, 1),
      mk('DIABP', 'Diastolic Blood Pressure', 'mmHg', 'Vital sign', 78, 9, 60, 90, visits, 1),
      mk('PULSE', 'Pulse Rate', 'beats/min', 'Vital sign', 72, 10, 60, 100, visits, 1),
      mk('SYSBP', 'Systolic Blood Pressure', 'mmHg', 'Vital sign', 122, 13, 90, 140, visits, 1),
      mk('WEIGHT', 'Weight', 'kg', 'Vital sign', 68, 12, null, null, visits, 1),
      mk('HR', 'Heart Rate', 'beats/min', 'ECG', 72, 10, 60, 100, visits, 1),
      mk('QT', 'QT Duration', 'msec', 'ECG', 400, 22, 350, 450, visits, 1)];
    var qv = ['WEEK 1 DAY 8', 'WEEK 2 DAY 15', 'WEEK 3 DAY 22'];
    var qs = [['FKSI-FWB', 'FKSI-FWB Functional Well-Being', 18, 4], ['FKSI-TSE', 'FKSI-TSE Treatment Side Effects', 9, 3], ['BFIALL', 'BFI All Questions', 40, 9]]
      .map(function (q) { var m = mk(q[0], q[1], null, 'Questionnaire', q[2], q[3], null, null, qv, null); m.base = null; return m; });
    var cat = function (levels, values, label) { return { label: label, type: 'cat', levels: levels, values: values }; };
    return {
      meta: { schema: 1, study_id: 'AB12345', n: N, source: 'simulated', is_synthetic: true, simulated: { N: N, seed: seed },
        filters: ['SEX', 'AGE', 'AGEGR1', 'RACE', 'REGION1', 'BMRKR2', 'STRATA1', 'STRATA2'],
        subgroups: ['SEX', 'AGEGR1', 'RACE', 'REGION1', 'BMRKR2', 'STRATA1', 'STRATA2'],
        roles: { age: 'AGE', agegr: 'AGEGR1', sex: 'SEX', race: 'RACE', country: 'COUNTRY', region: 'REGION1', status: 'EOSSTT', reason: 'DCSREAS', death: 'DTHFL' },
        reference_arm: 'B: Placebo', primary_endpoint: 'OS', primary_response: 'BESRSPI', notes: {} },
      arms: ['A: Drug X', 'B: Placebo', 'C: Combination'],
      subjects: { id: ids, arm: arm, actarm: arm.slice(), saf: arm.map(function () { return 1; }), itt: arm.map(function () { return 1; }),
        vars: {
          AGE: { label: 'Age', type: 'num', values: age },
          AGEGR1: cat(['<45', '>=45'], agegr, 'Age Group'),
          SEX: cat(['F', 'M'], sex, 'Sex'),
          RACE: cat(['ASIAN', 'BLACK OR AFRICAN AMERICAN', 'WHITE', 'AMERICAN INDIAN OR ALASKA NATIVE', 'MULTIPLE', 'NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER', 'OTHER', 'UNKNOWN'], race, 'Race'),
          COUNTRY: cat(countryL, country, 'Country'),
          REGION1: cat(regionL, region, 'Geographic Region 1'),
          STRATA1: cat(['A', 'B', 'C'], s1, 'Stratification Factor 1'),
          STRATA2: cat(['S1', 'S2'], s2, 'Stratification Factor 2'),
          BMRKR1: { label: 'Continuous Level Biomarker 1', type: 'num', values: b1 },
          BMRKR2: cat(['LOW', 'MEDIUM', 'HIGH'], b2, 'Categorical Level Biomarker 2'),
          EOSSTT: cat(['COMPLETED', 'DISCONTINUED', 'ONGOING'], eos, 'End of Study Status'),
          DCSREAS: cat(['ADVERSE EVENT', 'DEATH', 'LACK OF EFFICACY', 'PHYSICIAN DECISION', 'PROTOCOL VIOLATION', 'WITHDRAWAL BY PARENT/GUARDIAN', 'WITHDRAWAL BY SUBJECT'], dcs, 'Reason for Discontinuation from Study'),
          DTHFL: cat(['N', 'Y'], dth, 'Subject Death Flag') } },
      tte: tte, rsp: rsp, ae: ae, meas: meas, qs: qs
    };
  }

  // ---- setup ------------------------------------------------------------------
  // area: profile key, 'none' or 'auto'; source: 'simulated' or 'file'
  function normalizeSetup(setup, base) {
    setup = Object.assign({}, setup || {});
    var fileHasPatients = base && base.subjects && arr(base.subjects.id).length > 0;
    var fileSynthetic = !base || !base.meta || base.meta.is_synthetic !== false;
    if (!setup.source) setup.source = fileHasPatients && !setup.simulate ? 'file' : 'simulated';
    if (!fileHasPatients) setup.source = 'simulated';
    // more patients than a synthetic file holds: they are simulated (real data are never padded)
    if (setup.source === 'file' && fileSynthetic && +setup.patients > arr(base.subjects.id).length) setup.source = 'simulated';
    var prof = function (k) { return PROFILES && PROFILES.profiles[k]; };
    if (!setup.area || setup.area === 'auto') setup.area = setup.source === 'simulated' || fileSynthetic ? 'oncology' : 'none';
    if (setup.area !== 'none' && !prof(setup.area)) setup.area = 'none';
    if (setup.source === 'file' && !fileSynthetic) setup.area = 'none'; // real data are shown as they are
    var p = prof(setup.area);
    setup.arms = setup.arms ? clamp(Math.round(+setup.arms), 2, 4) : p ? p.default_arms : 3;
    if (['design', 'equal', '2:1'].indexOf(setup.allocation) < 0) setup.allocation = 'design';
    if (!EFFECT_STRENGTH.hasOwnProperty(setup.effect)) setup.effect = 'designed';
    setup.countries = setup.countries === 'auto' || setup.countries == null || setup.countries === '' ? 'auto' : clamp(Math.round(+setup.countries) || 1, 1, 200);
    setup.seed = isFinite(+setup.seed) && setup.seed !== '' && setup.seed != null ? Math.round(+setup.seed) : 20250101;
    var nFile = fileHasPatients ? arr(base.subjects.id).length : null;
    if (setup.source === 'simulated') setup.patients = clamp(Math.round(+setup.patients || (p ? p.patients : 387)), 20, 1500);
    else setup.patients = setup.patients ? clamp(Math.round(+setup.patients), 20, nFile) : p ? Math.min(p.patients, nFile) : nFile;
    ['drug', 'study_name'].forEach(function (f) { setup[f] = setup[f] ? String(setup[f]).trim().slice(0, 60) : ''; });
    delete setup.simulate;
    return setup;
  }
  function makeStudy(base, setup) {
    setup = normalizeSetup(setup, base);
    var t0 = performance.now();
    var d = setup.source === 'simulated' ? simulateBase(setup.patients, setup.seed) : JSON.parse(JSON.stringify(base));
    // page settings of the file (also for simulated patients): notes, theme, Shiny configuration, ...
    if (setup.source === 'simulated' && base && base.meta) ['notes', 'teal_url', 'theme', 'mode', 'shiny', 'max_n', 'generated', 'version', 'filters', 'subgroups']
      .forEach(function (f) { if (base.meta[f] != null && !(Array.isArray(base.meta[f]) && !base.meta[f].length && f !== 'notes')) d.meta[f] = base.meta[f]; });
    if (setup.area !== 'none') d = buildStudy(d, setup);
    if (base && base.meta && (base.meta.keep_title || base.meta.title_fixed) && base.meta.title) { // a title given in R wins
      d.meta.title = base.meta.title;
      if (base.meta.subtitle) d.meta.subtitle = base.meta.subtitle;
      if (d.meta.profile) d.meta.profile.title = base.meta.title;
    }
    if (setup.source === 'file' && setup.patients < arr(d.subjects.id).length) {
      var r0 = mulberry(setup.seed ^ 0x5bd1e995), keep = range(arr(d.subjects.id).length);
      for (var i = keep.length - 1; i > 0; i--) { var j = Math.floor(r0() * (i + 1)), t = keep[i]; keep[i] = keep[j]; keep[j] = t; }
      subsetPayload(d, keep.slice(0, setup.patients).sort(function (a, b) { return a - b; }));
    }
    d.meta.setup = setup;
    d.meta.build_ms = Math.round(performance.now() - t0);
    return d;
  }

  function subsetPayload(d, keep) { // keep: sorted indices; 0-based codes renumbered everywhere
    var code = new Array(arr(d.subjects.id).length).fill(null);
    keep.forEach(function (i, j) { code[i] = j; });
    var pickA = function (a) { return Array.isArray(a) ? keep.map(function (i) { return a[i]; }) : a; };
    ['id', 'arm', 'actarm', 'saf', 'itt'].forEach(function (f) { d.subjects[f] = pickA(d.subjects[f]); });
    Object.keys(d.subjects.vars || {}).forEach(function (v) { d.subjects.vars[v].values = pickA(arr(d.subjects.vars[v].values)); });
    arr(d.tte).forEach(function (p) { p.time = pickA(arr(p.time)); p.event = pickA(arr(p.event)); });
    arr(d.rsp).forEach(function (p) { p.values = pickA(arr(p.values)); });
    var records = function (x, fields) {
      var subj = arr(x.subj), rows = [];
      subj.forEach(function (sj, i) { if (code[sj] != null) rows.push(i); });
      fields.forEach(function (f) { if (Array.isArray(x[f])) { var a = x[f]; x[f] = rows.map(function (i) { return a[i]; }); } });
      x.subj = rows.map(function (i) { return code[subj[i]]; });
    };
    if (d.ae) records(d.ae, ['term', 'soc', 'grade', 'ser', 'rel', 'withdrawn', 'day', 'end']);
    arr(d.meas).concat(arr(d.qs)).forEach(function (p) { records(p, ['visit', 'aval', 'chg', 'nr']); });
    d.meta.n = keep.length;
  }

  // ---- fictitious study ---------------------------------------------------------
  function buildStudy(d, setup) {
    var prof = PROFILES.profiles[setup.area], S = PROFILES;
    var runif = mulberry((setup.seed ^ 0x2545F491) >>> 0);
    var shuffle = function (a) { for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(runif() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; };
    var pickN = function (ix, m) { return shuffle(ix.slice()).slice(0, Math.max(0, Math.min(ix.length, Math.round(m)))); };
    var g = EFFECT_STRENGTH[setup.effect];
    var i, j;
    ['id', 'arm', 'actarm', 'saf', 'itt'].forEach(function (f) { d.subjects[f] = arr(d.subjects[f]); });

    // trial size (file data: a random subset)
    var n0 = d.subjects.id.length;
    if (setup.patients < n0) subsetPayload(d, pickN(range(n0), setup.patients).sort(function (a, b) { return a - b; }));
    var n = d.subjects.id.length;

    // arms: the setup's number of arms in rank order; ratios; effects borrowed through like/strength
    var arms = prof.arms.filter(function (a) { return a.rank <= setup.arms; });
    var keys = arms.map(function (a) { return a.key; });
    var ratio = arms.map(function (a) { return setup.allocation === 'equal' ? 1 : setup.allocation === '2:1' ? (a.key === prof.reference ? 1 : 2) : (a.ratio || 1); });
    var byKey = {}; prof.arms.forEach(function (a) { byKey[a.key] = a; });
    var eff = function (spec, key, kind) { // effect of an arm, scaled by the setup's treatment effect
      if (!spec) return null;
      var a = byKey[key], v = spec[key], st = 1;
      if (v == null && a && a.like && spec[a.like] != null) { v = spec[a.like]; st = a.strength; }
      if (v == null) return null;
      st *= g;
      if (kind === 'k') return Math.pow(v, st);
      return v * st;
    };
    var strata = d.subjects.vars.STRATA1 ? arr(d.subjects.vars.STRATA1.values).map(function (v) { return v == null ? -1 : v; }) : new Array(n).fill(0);
    var arm = new Array(n).fill(0);
    Array.from(new Set(strata)).forEach(function (st) {
      var ix = shuffle(range(n).filter(function (q) { return strata[q] === st; }));
      var perm = shuffle(range(keys.length)), cnt = allocateCounts(perm.map(function (q) { return ratio[q]; }), ix.length), k = 0;
      perm.forEach(function (a, q) { for (var c = 0; c < cnt[q]; c++) arm[ix[k++]] = a; });
    });
    var rename = drugRenamer(prof.drug, setup.drug);
    d.arms = arms.map(function (a) { return rename(a.label); });
    d.arm_short = arms.map(function (a) { return rename(a.short); });
    d.arm_colors = arms.map(function (a) { return a.color || null; });
    d.subjects.arm = arm; d.subjects.actarm = arm.slice();
    var key = arm.map(function (a) { return keys[a]; });

    // countries: about one per 10 patients (or the setup's number), core countries first
    var nCountry = setup.countries === 'auto' ? Math.ceil(n / 10) + Math.floor(runif() * 3) : setup.countries;
    var countries = chooseCountries(prof, Math.max(1, Math.min(n, nCountry)));
    var core = Object.keys(prof.countries), coreMin = Math.min.apply(null, core.map(function (c) { return prof.countries[c]; }));
    var w = countries.map(function (c, q) { return prof.countries[c] != null ? prof.countries[c] : coreMin * 0.85 * Math.pow(0.95, q - core.length); });
    var cnt = allocateCounts(w, n);
    for (i = 0; i < cnt.length; i++) if (!cnt[i]) { var big = cnt.indexOf(Math.max.apply(null, cnt)); cnt[big]--; cnt[i]++; }
    var order = shuffle(range(n)), country = new Array(n), k2 = 0;
    countries.forEach(function (c, q) { for (var z = 0; z < cnt[q]; z++) country[order[k2++]] = c; });
    var region = country.map(function (c) { return S.regions[c]; }), rlev = Array.from(new Set(region)).sort();
    d.subjects.vars.COUNTRY = { label: 'Country', type: 'cat', levels: countries, values: country.map(function (c) { return countries.indexOf(c); }) };
    d.subjects.vars.REGION1 = { label: 'Region', type: 'cat', levels: rlev, values: region.map(function (r) { return rlev.indexOf(r); }) };
    var known = ['WHITE', 'BLACK OR AFRICAN AMERICAN', 'ASIAN', 'AMERICAN INDIAN OR ALASKA NATIVE', 'MULTIPLE', 'NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER', 'OTHER', 'UNKNOWN'];
    var pickW = function (wt) { var ks = Object.keys(wt), tot = sum(ks.map(function (x) { return wt[x]; })), u = runif() * tot; for (var q = 0; q < ks.length; q++) { u -= wt[ks[q]]; if (u <= 0) return ks[q]; } return ks[ks.length - 1]; };
    var race = country.map(function (c, q) { return pickW(S.race.countries[c] || S.race.regions[region[q]]); });
    var rl = known.filter(function (r) { return race.indexOf(r) >= 0; });
    d.subjects.vars.RACE = { label: 'Race', type: 'cat', levels: rl, values: race.map(function (r) { return rl.indexOf(r); }) };
    if (d.subjects.vars.ETHNIC) d.subjects.vars.ETHNIC = { label: d.subjects.vars.ETHNIC.label, type: 'cat', levels: ['HISPANIC OR LATINO', 'NOT HISPANIC OR LATINO', 'NOT REPORTED'],
      values: region.map(function (r) { var p = S.hispanic[r] != null ? S.hispanic[r] : 0.02, u = runif(); return u < p ? 0 : u < p + 0.02 ? 2 : 1; }) };
    d.subjects.id = country.map(function (c, q) { return prof.id_prefix + '-' + c + '-' + String(q + 1).padStart(4, '0'); });

    // population
    var pop = prof.population || {};
    if (pop.age && d.subjects.vars.AGE) {
      var ages = arr(d.subjects.vars.AGE.values), v = ages.filter(isNum), m = sum(v) / v.length;
      var sd = Math.sqrt(sum(v.map(function (x) { return (x - m) * (x - m); })) / Math.max(1, v.length - 1)) || 1;
      d.subjects.vars.AGE.values = ages.map(function (x) { return isNum(x) ? Math.round(Math.min(pop.age.max, Math.max(pop.age.min, pop.age.mean + (x - m) / sd * pop.age.sd))) : null; });
      if (pop.age_cut) d.subjects.vars.AGEGR1 = { label: 'Age Group', type: 'cat', levels: ['<' + pop.age_cut, '>=' + pop.age_cut],
        values: d.subjects.vars.AGE.values.map(function (x) { return x == null ? null : x >= pop.age_cut ? 1 : 0; }) };
    }
    if (pop.female != null && d.subjects.vars.SEX) {
      var fem = new Set(pickN(range(n), pop.female * n));
      d.subjects.vars.SEX = { label: d.subjects.vars.SEX.label, type: 'cat', levels: ['F', 'M'], values: range(n).map(function (q) { return fem.has(q) ? 0 : 1; }) };
    }
    Object.keys(prof.vars).forEach(function (vn) {
      var spec = prof.vars[vn], x = d.subjects.vars[vn]; if (!x) return;
      x.display_label = spec.label;
      if (x.type === 'cat' && spec.levels && spec.levels.length === arr(x.levels).length) { x.levels = spec.levels.slice(); x.display = spec.levels.slice(); }
      else if (x.type === 'num' && spec.scale != null) x.values = arr(x.values).map(function (y) { return isNum(y) ? sig4(y * spec.scale + (spec.shift || 0)) : null; });
    });
    delete d.subjects.vars.DTHFL; delete d.subjects.vars.DTHCAT;

    // trial duration
    var scale = prof.time_scale == null ? 1 : prof.time_scale;
    if (scale !== 1) {
      arr(d.tte).forEach(function (p) { p.time = arr(p.time).map(function (t) { return isNum(t) ? Math.round(t * scale * 100) / 100 : null; }); });
      if (d.ae) ['day', 'end'].forEach(function (f) { if (Array.isArray(d.ae[f])) d.ae[f] = d.ae[f].map(function (x) { return isNum(x) ? Math.round(x * scale) : null; }); });
    }

    // endpoints: realistic event rate, then effects (k > 1: hazard ratio about 1/k; k < 1: harm)
    var followUp = function (t, pool) {
      var lo = 0, hi = pool.length; while (lo < hi) { var mid = (lo + hi) >> 1; if (pool[mid] < t) lo = mid + 1; else hi = mid; }
      var later = pool.length - lo;
      return later > 0 ? pool[Math.min(pool.length - 1, lo + Math.max(1, Math.ceil(runif() * later)) - 1)] : t;
    };
    d.tte = arr(d.tte);
    d.tte.forEach(function (p) {
      var spec = prof.tte[p.code]; if (!spec) return;
      p.label = spec.label || p.label;
      p.text = { name: spec.name, short: spec.short, event: spec.event, headline: spec.headline || spec.event, alive: spec.alive, died: spec.died };
      p.time = arr(p.time); p.event = arr(p.event);
      var ok = p.time.map(function (t, q) { return isNum(t) && p.event[q] != null; });
      var rows = function (a, ev) { var out = []; for (var q = 0; q < n; q++) if (ok[q] && key[q] === a && (ev == null || p.event[q] === ev)) out.push(q); return out; };
      var censorLater = function (ix, pool) { ix.forEach(function (q) { p.time[q] = Math.round(followUp(p.time[q], pool) * 100) / 100; p.event[q] = 0; }); };
      var pool0 = function () { return p.time.filter(function (t, q) { return ok[q] && p.event[q] === 0; }).sort(function (a, b) { return a - b; }); };
      if (spec.rate != null) {
        var nOk = ok.filter(Boolean).length, obs = p.event.filter(function (e, q) { return ok[q] && e === 1; }).length / Math.max(1, nOk);
        if (obs > spec.rate) { var pl = pool0(); keys.forEach(function (a) { var ev = rows(a, 1); censorLater(pickN(ev, ev.length * (1 - spec.rate / obs)), pl); }); }
      }
      var pool = pool0();
      keys.forEach(function (a) {
        var k = eff(spec.effect, a, 'k'); if (k == null || k === 1) return;
        var ev = rows(a, 1);
        if (k > 1 && pool.length) censorLater(pickN(ev, ev.length * (1 - 1 / k)), pool);
        else if (k < 1) pickN(rows(a, 0), ev.length * (1 / k - 1)).forEach(function (q) { p.time[q] = Math.round(p.time[q] * (0.1 + 0.9 * runif()) * 100) / 100; p.event[q] = 1; });
      });
    });

    // disposition
    var dsp = prof.disposition, st = d.subjects.vars.EOSSTT;
    if (dsp && st) {
      var status = new Array(n).fill(null), reason = new Array(n).fill(null);
      var drawReason = function (q) { // reason weights, multiplied by arm factors (scaled by the treatment effect)
        var wt = Object.assign({}, dsp.reasons);
        Object.keys(dsp.arm_factor || {}).forEach(function (r) {
          var spec = dsp.arm_factor[r], a = byKey[key[q]], f = spec[key[q]], s0 = 1;
          if (f == null && a && a.like && spec[a.like] != null) { f = spec[a.like]; s0 = a.strength; }
          if (wt[r] != null && f != null) wt[r] *= Math.max(0.05, 1 + (f - 1) * s0 * g);
        });
        return pickW(wt);
      };
      var ep = d.tte.filter(function (p) { return p.code === dsp.endpoint; })[0];
      if (ep) ep.event.forEach(function (e, q) { if (e === 1) { status[q] = 'DISCONTINUED'; reason[q] = dsp.endpoint_reason || drawReason(q); } });
      for (i = 0; i < n; i++) if (status[i] == null) status[i] = pickW(dsp.status);
      for (i = 0; i < n; i++) if (status[i] === 'DISCONTINUED' && reason[i] == null) reason[i] = drawReason(i);
      var ls = ['COMPLETED', 'ONGOING', 'DISCONTINUED'].filter(function (x) { return status.indexOf(x) >= 0; });
      var lr = [dsp.endpoint_reason].concat(Object.keys(dsp.reasons)).filter(function (x, q, a) { return x && a.indexOf(x) === q && reason.indexOf(x) >= 0; });
      d.subjects.vars.EOSSTT = { label: st.label, type: 'cat', levels: ls, values: status.map(function (x) { return ls.indexOf(x); }) };
      d.subjects.vars.DCSREAS = { label: (d.subjects.vars.DCSREAS || {}).label || 'Reason for Discontinuation from Study', type: 'cat', levels: lr,
        values: reason.map(function (x) { return x == null ? null : lr.indexOf(x); }) };
    }

    // response: placebo-level rate, then effects
    d.rsp = arr(d.rsp);
    d.rsp.forEach(function (p) {
      var spec = prof.rsp[p.code]; if (!spec) return;
      ['name', 'kicker', 'title', 'sub', 'responded', 'journey'].forEach(function (f) { if (spec[f] != null) p[f] = spec[f]; });
      p.cats = arr(p.cats); p.values = arr(p.values);
      if (p.cats.indexOf('PR') >= 0 && p.cats.indexOf('SD') >= 0) {
        ['CR', 'PD'].forEach(function (c) { if (p.cats.indexOf(c) < 0) p.cats.push(c); });
        var isR = function (v) { return v != null && (p.cats[v] === 'CR' || p.cats[v] === 'PR'); };
        var rowsA = function (a) { var out = []; for (var q = 0; q < n; q++) if (key[q] === a && p.values[q] != null) out.push(q); return out; };
        if (spec.rate != null) {
          var valid = p.values.filter(function (v) { return v != null; }), obs = valid.filter(isR).length / Math.max(1, valid.length);
          keys.forEach(function (a) {
            var r = rowsA(a);
            if (obs > spec.rate) { var rs = r.filter(function (q) { return isR(p.values[q]); }); pickN(rs, rs.length * (1 - spec.rate / obs)).forEach(function (q) { p.values[q] = p.cats.indexOf('SD'); }); }
            else if (obs < spec.rate && obs < 1) {
              var non = r.filter(function (q) { return p.cats[p.values[q]] === 'SD' || p.cats[p.values[q]] === 'PD'; });
              pickN(non, r.length * (spec.rate - obs) / (1 - obs)).forEach(function (q) { p.values[q] = p.cats.indexOf('PR'); });
            }
          });
        }
        var step = { CR: 'PR', PR: 'SD', SD: 'PD' };
        keys.forEach(function (a) {
          var e = eff(spec.effect, a, 'share'); if (!e) return;
          var r = rowsA(a), chosen = pickN(r, r.length * Math.min(0.95, Math.abs(e))), promote = new Set(pickN(chosen, chosen.length / 3));
          chosen.forEach(function (q) {
            var c = p.cats[p.values[q]], nc = c;
            if (e > 0) nc = c === 'PD' || c === 'SD' ? 'PR' : c === 'PR' && promote.has(q) ? 'CR' : c;
            else nc = step[c] || c;
            p.values[q] = p.cats.indexOf(nc);
          });
        });
        p.responders = p.cats.filter(function (c) { return c === 'CR' || c === 'PR'; });
      }
      if (spec.labels) p.labels = p.cats.map(function (c) { return spec.labels[c] || c; });
    });

    // adverse events: fewer events of a term in some arms, then relabel terms and body systems
    var ae = d.ae, aspec = prof.ae;
    if (ae && aspec) {
      ['subj', 'term', 'soc', 'grade', 'ser', 'rel', 'withdrawn', 'day', 'end'].forEach(function (f) { if (ae[f] != null) ae[f] = arr(ae[f]); });
      ae.terms = arr(ae.terms); ae.socs = arr(ae.socs); ae.term_soc = arr(ae.term_soc);
      var keepAE = ae.subj.map(function () { return true; });
      aspec.effects.forEach(function (e) {
        var code = ae.terms.indexOf(e.term); if (code < 0) return;
        var rws = []; ae.term.forEach(function (t, q) { if (t === code) rws.push(q); });
        var pats = Array.from(new Set(rws.map(function (q) { return ae.subj[q]; }))), gone = new Set();
        keys.forEach(function (a) {
          // drop share: the arm's own value, or interpolated between the reference arm and the arm it is like
          var q = e.drop[a], ar = byKey[a];
          if (q == null && ar.like) q = (e.drop[prof.reference] || 0) * (1 - ar.strength) + (e.drop[ar.like] || 0) * ar.strength;
          if (q == null) return;
          q = Math.min(0.95, Math.max(0, q * g));
          var mine = pats.filter(function (sj) { return key[sj] === a; });
          pickN(mine, mine.length * q).forEach(function (sj) { gone.add(sj); });
        });
        rws.forEach(function (q) { if (gone.has(ae.subj[q])) keepAE[q] = false; });
      });
      ['subj', 'term', 'soc', 'grade', 'ser', 'rel', 'withdrawn', 'day', 'end'].forEach(function (f) { if (Array.isArray(ae[f])) ae[f] = ae[f].filter(function (x, q) { return keepAE[q]; }); });
      var newTerm = ae.terms.map(function (t) { return aspec.terms[t] ? aspec.terms[t][0] : t; });
      var newSoc = ae.terms.map(function (t, q) { return aspec.terms[t] ? aspec.terms[t][1] : ae.socs[ae.term_soc[q]]; });
      var terms = Array.from(new Set(newTerm)).sort(), socs = Array.from(new Set(newSoc)).sort(), rec = ae.term.map(function (t) { return newTerm[t]; });
      ae.terms = terms; ae.socs = socs;
      ae.term = rec.map(function (t) { return terms.indexOf(t); });
      ae.soc = rec.map(function (t) { return socs.indexOf(newSoc[newTerm.indexOf(t)]); });
      ae.term_soc = terms.map(function (t) { return socs.indexOf(newSoc[newTerm.indexOf(t)]); });
    }

    // measurements: effect growing to the last visit ('mult': relative, 'add': points)
    var ramp = function (p, spec, type) {
      if (!spec || !spec.effect) return;
      var nv = arr(p.visits).length, base = p.base == null ? -1 : p.base, subj = arr(p.subj), visit = arr(p.visit);
      p.aval = arr(p.aval); p.chg = arr(p.chg); if (p.nr) p.nr = arr(p.nr);
      subj.forEach(function (sj, q) {
        var f = eff(spec.effect, key[sj], 'value') || 0, wv = nv - 1 > base ? Math.max(0, (visit[q] - base) / (nv - 1 - base)) : 0, a = p.aval[q];
        if (!f || !wv || !isNum(a)) return;
        var nw = type === 'mult' ? a * (1 + f * wv) : a + f * wv;
        if (isNum(p.chg[q])) p.chg[q] = sig4(p.chg[q] + nw - a);
        p.aval[q] = sig4(nw);
        if (p.nr && p.lo != null && p.hi != null) p.nr[q] = nw < p.lo ? -1 : nw > p.hi ? 1 : 0;
      });
    };
    d.meas = arr(d.meas); d.qs = arr(d.qs);
    d.meas.forEach(function (p) { ramp(p, prof.meas[p.code], 'mult'); });
    if (d.qs.some(function (p) { return prof.qs[p.code]; })) {
      d.qs = d.qs.filter(function (p) { return prof.qs[p.code]; });
      d.qs.forEach(function (p) { p.label = prof.qs[p.code].label; ramp(p, prof.qs[p.code], 'add'); });
    }

    // study description
    var label = function (k) { return d.arms[keys.indexOf(k)]; };
    var ratioText = ratio.join(':');
    var design = String(prof.design).replace(/Randomised [0-9:]+/, 'Randomised ' + ratioText);
    if (setup.arms !== prof.default_arms) design = design.replace(/, dose-ranging/, '');
    var title = setup.study_name || prof.title;
    d.meta.study_id = prof.study_id;
    d.meta.profile = { key: setup.area, area: prof.area, disease: prof.disease, phase: prof.phase, design: design, allocation: ratioText,
      title: title, subtitle: rename(prof.subtitle), drug: setup.drug || prof.drug,
      reference_arm: label(prof.reference), focus_arm: label(prof.focus), n_countries: countries.length,
      showcase: g === 0 ? ['No treatment effects were added: the treatments do not differ, apart from chance.'] :
        prof.showcase.map(rename).concat(g !== 1 ? ['Treatment effects were made ' + (g > 1 ? 'stronger' : 'weaker') + ' than designed (Study setup).'] : []) };
    Object.assign(d.meta, { reference_arm: label(prof.reference), focus_arm: label(prof.focus), title: title, subtitle: rename(prof.subtitle),
      primary_endpoint: prof.primary_endpoint, primary_response: prof.primary_response, n: n });
    d.meta.roles = Object.assign({}, d.meta.roles, { country: 'COUNTRY', region: 'REGION1', agegr: 'AGEGR1', sex: 'SEX', age: 'AGE', race: 'RACE' });
    delete d.meta.roles.death;
    d.tte.sort(function (a, b) { return (a.code === prof.primary_endpoint ? -1 : 0) - (b.code === prof.primary_endpoint ? -1 : 0); });
    return d;
  }

  // countries: the profile's core countries, then the pool by region (weighted round-robin)
  function chooseCountries(prof, count) {
    var core = Object.keys(prof.countries);
    if (count <= core.length) return core.slice(0, count);
    var out = core.slice(), queues = {}, turn = [3, 2, 2, 1, 1];
    prof.extend.forEach(function (r) { queues[r] = arr(PROFILES.pool[r]).filter(function (c) { return out.indexOf(c) < 0; }); });
    while (out.length < count) {
      var added = false;
      prof.extend.forEach(function (r, q) {
        for (var t = 0; t < turn[q] && out.length < count && queues[r].length; t++) { out.push(queues[r].shift()); added = true; }
      });
      if (!added) break;
    }
    return out;
  }
  function drugRenamer(from, to) {
    if (!to || !from || to === from) return function (x) { return x; };
    var code = /[0-9]/.test(to) || to === to.toUpperCase();
    var lower = code ? to : to.charAt(0).toLowerCase() + to.slice(1), upper = code ? to : to.charAt(0).toUpperCase() + to.slice(1);
    var abbrev = new RegExp('\\b(' + from.slice(0, 4) + '[a-z]{0,3})\\b', 'g');
    return function (x) {
      if (x == null) return x;
      return String(x).replace(new RegExp(from, 'g'), upper).replace(new RegExp(from.toLowerCase(), 'g'), lower)
        .replace(abbrev, function (w) { return from.indexOf(w) === 0 && w.length >= 4 ? upper : w; });
    };
  }

  /* =========================================================================
   * 4. State, views, UI controls
   * ======================================================================= */
  var D = null, root = null, state = null, views = [], cleanups = [], visibleObs = null, quiet = false;
  var maskCache = null;

  function initialState() {
    var active = D.plannedArms.filter(function (a) { return a !== D.ref; });
    var focus = D.arms.filter(function (a) { return a.label === D.meta.focus_arm && active.indexOf(a.i) >= 0; })[0];
    return {
      filters: {}, ref: D.ref, focus: focus ? focus.i : active.length ? active[0] : D.ref,
      endpoint: D.primaryTTE, rsp: D.primaryRSP, version: 0
    };
  }
  function emit() {
    state.version++; maskCache = null;
    views.forEach(function (v) { v.dirty = true; if (v.visible) scheduleRender(v); });
    syncHash();
  }
  function setState(patch) { Object.assign(state, patch); emit(); }
  var pending = [];
  function scheduleRender(v) {
    if (pending.indexOf(v) >= 0) return;
    pending.push(v);
    if (pending.length === 1) requestAnimationFrame(function () {
      var list = pending; pending = [];
      list.forEach(function (w) { if (w.dirty && w.el.isConnected) { w.dirty = false; try { w.render(); } catch (e) { reportError(e, w.el); } } });
    });
  }
  function reportError(e, el) {
    if (window.console) console.error('[lumen story]', e);
    if (el) { clear(el); el.appendChild(h('div', { 'class': 'ls-empty' }, 'This view could not be drawn: ' + e.message)); }
  }
  // A view re-renders when the state changes, but only while (nearly) visible.
  function view(el, render) {
    var v = { el: el, render: render, dirty: true, visible: false };
    views.push(v);
    (el.__lumenViews = el.__lumenViews || []).push(v);
    visibleObs.observe(el);
    return v;
  }
  function refresh(v) { v.dirty = true; if (v.visible) scheduleRender(v); }

  // Filters ------------------------------------------------------------------
  function mask() {
    if (maskCache) return maskCache;
    var m = new Uint8Array(D.N).fill(1);
    Object.keys(state.filters).forEach(function (code) {
      var f = state.filters[code], v = D.allVars[code]; if (!v) return;
      for (var i = 0; i < D.N; i++) {
        if (!m[i]) continue;
        var x = v.values[i];
        if (f.type === 'cat') { if (x == null || !f.set[x]) m[i] = 0; }
        else if (x == null || x < f.min || x > f.max) m[i] = 0;
      }
    });
    maskCache = m;
    return m;
  }
  function nFiltered() { var m = mask(), c = 0; for (var i = 0; i < m.length; i++) c += m[i]; return c; }
  function hasFilters() { return Object.keys(state.filters).length > 0; }
  function filterSummary() {
    return Object.keys(state.filters).map(function (code) {
      var f = state.filters[code], v = D.allVars[code];
      if (!v) return '';
      if (f.type === 'num') return v.label + ' ' + fmt.sig(f.min) + '\u2013' + fmt.sig(f.max);
      var lv = Object.keys(f.set).map(function (k) { return v.display[k]; });
      return lv.length <= 2 ? lv.join(' or ') : v.label + ': ' + lv.length + ' groups';
    }).filter(Boolean);
  }
  function toggleCatFilter(code, level) {
    var f = Object.assign({}, state.filters), cur = f[code];
    if (cur && cur.type === 'cat' && cur.set[level] && Object.keys(cur.set).length === 1) delete f[code];
    else { var set = {}; set[level] = 1; f[code] = { type: 'cat', set: set }; }
    setState({ filters: f });
  }

  // Cohorts: filtered subjects of a population, grouped by arm ----------------
  // kind: 'itt' (planned arm, efficacy), 'saf' (actual arm, safety), 'all'
  function cohort(kind) {
    var m = mask(), grp = kind === 'saf' ? D.actarm : D.arm, flag = kind === 'saf' ? D.saf : kind === 'itt' ? D.itt : null;
    var idx = [], byArm = {};
    for (var i = 0; i < D.N; i++) {
      if (!m[i] || (flag && !flag[i]) || grp[i] < 0) continue;
      idx.push(i);
      (byArm[grp[i]] = byArm[grp[i]] || []).push(i);
    }
    var order = D.arms.map(function (a) { return a.i; }).filter(function (a) { return byArm[a]; });
    return { kind: kind, idx: idx, group: grp, byArm: byArm, arms: order, n: idx.length };
  }
  function comparisonArms(c) { // active arms to compare with the reference, focus arm first
    var list = c.arms.filter(function (a) { return a !== state.ref; });
    list.sort(function (a, b) { return (a === state.focus ? -1 : 0) - (b === state.focus ? -1 : 0); });
    return list;
  }
  function armName(i) { return D.arms[i] ? D.arms[i].short : '?'; }
  function armColor(i) { return D.arms[i] ? D.arms[i].color : COMPARATOR_COLOR; }

  // Share links: state in the URL hash ----------------------------------------
  var SETUP_KEYS = { area: 'a', source: 'src', patients: 'n', arms: 'k', allocation: 'al', countries: 'co', effect: 'ef', seed: 'sd', drug: 'dr', study_name: 'sn' };
  function setupDiffers() { // is the study different from the one the file was made with?
    var a = normalizeSetup(currentSetup(), BASE), b = normalizeSetup(BASE && BASE.meta && BASE.meta.setup || {}, BASE);
    return Object.keys(SETUP_KEYS).some(function (k) { return String(a[k]) !== String(b[k]); });
  }
  function encodeState(withSetup) {
    var f = {};
    Object.keys(state.filters).forEach(function (k) {
      var x = state.filters[k];
      f[k] = x.type === 'cat' ? Object.keys(x.set).map(Number) : [x.min, x.max];
    });
    var o = { f: f, r: state.ref, c: state.focus, e: state.endpoint, p: state.rsp };
    if (withSetup || setupDiffers()) {
      var st = currentSetup(), cs = {};
      Object.keys(SETUP_KEYS).forEach(function (k) { if (st[k] != null && st[k] !== '') cs[SETUP_KEYS[k]] = st[k]; });
      o.s = cs;
    }
    try { return btoa(unescape(encodeURIComponent(JSON.stringify(o)))).replace(/=+$/, ''); } catch (e) { return ''; }
  }
  // -> { state: view state (needs D), setup: study setup or null }
  function decodeState(str) {
    var o;
    try { o = JSON.parse(decodeURIComponent(escape(atob(str)))); } catch (e) { return { state: {}, setup: null }; }
    var setup = null;
    if (o.s && typeof o.s === 'object') {
      setup = {};
      Object.keys(SETUP_KEYS).forEach(function (k) { if (o.s[SETUP_KEYS[k]] != null) setup[k] = o.s[SETUP_KEYS[k]]; });
    }
    var out = {};
    if (D) {
      if (o.f) {
        out.filters = {};
        Object.keys(o.f).forEach(function (k) {
          var v = D.allVars[k], x = o.f[k]; if (!v || !Array.isArray(x)) return;
          if (v.type === 'cat') { var set = {}; x.forEach(function (l) { set[l] = 1; }); out.filters[k] = { type: 'cat', set: set }; }
          else out.filters[k] = { type: 'num', min: +x[0], max: +x[1] };
        });
      }
      if (D.arms[o.r]) out.ref = o.r;
      if (D.arms[o.c]) out.focus = o.c;
      if (D.tteBy[o.e]) out.endpoint = o.e;
      if (D.rspBy[o.p]) out.rsp = o.p;
    }
    return { state: out, setup: setup };
  }
  var syncHash = debounce(function () {
    if (!state || !history.replaceState) return;
    var base = location.href.replace(/#.*$/, '');
    var dflt = !hasFilters() && state.ref === D.ref && state.endpoint === D.primaryTTE && state.rsp === D.primaryRSP &&
      state.focus === initialState().focus && !setupDiffers();
    try { history.replaceState(null, '', dflt ? base : base + '#lumen=' + encodeState()); } catch (e) { /* sandboxed */ }
  }, 250);
  function shareLink() { return location.href.replace(/#.*$/, '') + '#lumen=' + encodeState(true); }

  // UI controls --------------------------------------------------------------
  function segmented(options, value, onChange, attrs) {
    var wrap = h('div', Object.assign({ 'class': 'ls-seg', role: 'tablist' }, attrs || {}));
    var thumb = h('span', { 'class': 'ls-seg-thumb' });
    wrap.appendChild(thumb);
    var buttons = options.map(function (o) {
      var b = h('button', { type: 'button', role: 'tab', 'class': 'ls-seg-btn', 'aria-selected': String(o.value === value),
        onclick: function () { if (o.value !== value) { value = o.value; place(); onChange(o.value); } } }, o.label);
      wrap.appendChild(b);
      return b;
    });
    function place() {
      buttons.forEach(function (b, i) {
        var on = options[i].value === value;
        b.setAttribute('aria-selected', String(on)); b.classList.toggle('on', on);
        if (on && b.offsetWidth) { thumb.style.width = b.offsetWidth + 'px'; thumb.style.transform = 'translateX(' + (b.offsetLeft - 3) + 'px)'; thumb.style.opacity = 1; }
      });
    }
    requestAnimationFrame(place);
    if (window.ResizeObserver) { var ro = new ResizeObserver(function () { place(); }); ro.observe(wrap); cleanups.push(function () { ro.disconnect(); }); }
    wrap.set = function (v) { value = v; place(); };
    return wrap;
  }
  function select(options, value, onChange, attrs) {
    var el = h('select', Object.assign({ 'class': 'ls-select', onchange: function () { onChange(el.value); } }, attrs || {}));
    options.forEach(function (o) {
      if (o.group) {
        var g = h('optgroup', { label: o.group });
        o.options.forEach(function (x) { g.appendChild(h('option', { value: x.value, selected: String(x.value) === String(value) }, x.label)); });
        el.appendChild(g);
      } else el.appendChild(h('option', { value: o.value, selected: String(o.value) === String(value) }, o.label));
    });
    return h('label', { 'class': 'ls-select-wrap' }, el);
  }
  function toggle(label, on, onChange) {
    var input = h('input', { type: 'checkbox', checked: on, onchange: function () { onChange(input.checked); } });
    return h('label', { 'class': 'ls-switch' }, input, h('span', { 'class': 'ls-switch-track' }, h('span', { 'class': 'ls-switch-knob' })), h('span', null, label));
  }
  function controlRow() { return h('div', { 'class': 'ls-controls' }, [].slice.call(arguments)); }
  function control(label, el) { return h('div', { 'class': 'ls-control' }, h('span', { 'class': 'ls-control-label' }, label), el); }
  function legend(items) {
    return h('div', { 'class': 'ls-legend' }, items.map(function (it) {
      return h('span', { 'class': 'ls-legend-item' }, h('i', { style: { background: it.color } }), it.label);
    }));
  }
  function armOptions(list) { return list.map(function (a) { return { value: a, label: D.arms[a].short }; }); }

  // Tooltip --------------------------------------------------------------------
  var tip = null;
  function showTip(html, x, y) {
    if (!tip) return;
    tip.innerHTML = html; tip.classList.add('on');
    var w = tip.offsetWidth, hh = tip.offsetHeight, vw = window.innerWidth, vh = window.innerHeight;
    var left = x + 16, top = y + 16;
    if (left + w > vw - 8) left = x - w - 16;
    if (top + hh > vh - 8) top = y - hh - 16;
    tip.style.transform = 'translate(' + Math.max(8, left) + 'px,' + Math.max(8, top) + 'px)';
  }
  function hideTip() { if (tip) tip.classList.remove('on'); }
  function tipRow(color, label, value) {
    return '<div class="ls-tip-row"><i style="background:' + color + '"></i><span>' + esc(label) + '</span><b>' + esc(value) + '</b></div>';
  }
  // mouse moves and touches (a touch shows the read-out; scrolling still works)
  function onPoint(el, fn) {
    el.addEventListener('mousemove', fn);
    var touch = function (e) { var p = e.touches && e.touches[0]; if (p) fn({ clientX: p.clientX, clientY: p.clientY, target: e.target }); };
    el.addEventListener('touchstart', touch, { passive: true });
    el.addEventListener('touchmove', touch, { passive: true });
    el.addEventListener('touchend', function () { setTimeout(function () { el.dispatchEvent(new Event('mouseleave')); }, 2200); }, { passive: true });
  }
  function hoverTip(el, fn) {
    onPoint(el, function (e) { var c = fn(e); if (c) showTip(c, e.clientX, e.clientY); else hideTip(); });
    el.addEventListener('mouseleave', hideTip);
  }

  function toast(msg) {
    var t = root.querySelector('.ls-toast'); if (!t) return;
    t.textContent = msg; t.classList.add('on');
    clearTimeout(t.__h); t.__h = setTimeout(function () { t.classList.remove('on'); }, 2600);
  }

  // Count-up numbers ---------------------------------------------------------
  function countUp(el, to, opts) {
    opts = opts || {};
    var dec = opts.decimals || 0, suffix = opts.suffix || '';
    var show = function (v) { el.textContent = (dec ? v.toFixed(dec) : fmt.int(v)) + suffix; };
    if (reducedMotion || !isNum(to)) { el.textContent = isNum(to) ? (dec ? to.toFixed(dec) : fmt.int(to)) + suffix : '\u2013'; return; }
    var from = isNum(el.__val) ? el.__val : 0, t0 = null, dur = opts.duration || 1100;
    el.__val = to;
    function step(ts) {
      if (!t0) t0 = ts;
      var p = Math.min(1, (ts - t0) / dur), e = 1 - Math.pow(1 - p, 3);
      show(from + (to - from) * e);
      if (p < 1) requestAnimationFrame(step);
    }
    requestAnimationFrame(step);
  }

  // Smooth value changes: elements are rebuilt on every render, so remember the
  // last style per key and transition from it (CSS transitions do the rest).
  var morphMemo = {};
  function morph(el, key, props) {
    var prev = morphMemo[key], keys = Object.keys(props);
    morphMemo[key] = props;
    if (reducedMotion || quiet) { keys.forEach(function (k) { el.style[k] = props[k]; }); return el; }
    keys.forEach(function (k) { el.style[k] = prev && prev[k] != null ? prev[k] : k === 'width' ? '0%' : props[k]; });
    requestAnimationFrame(function () { requestAnimationFrame(function () { keys.forEach(function (k) { el.style[k] = props[k]; }); }); });
    return el;
  }

  // Scroll reveal --------------------------------------------------------------
  var revealObs = null;
  function reveal(el, delay) {
    el.classList.add('ls-reveal');
    if (delay) el.style.transitionDelay = delay + 'ms';
    if (revealObs) revealObs.observe(el); else el.classList.add('in');
    return el;
  }

  /* =========================================================================
   * 5. Charts
   * ======================================================================= */
  function svgBox(box, W, H, label) {
    return s('svg', { 'class': 'ls-svg', viewBox: '0 0 ' + W + ' ' + H, width: W, height: H, role: 'img', 'aria-label': label || '' });
  }
  function drawIn(paths, delay) { // line drawing animation
    if (reducedMotion || quiet) return;
    paths.forEach(function (p, i) {
      var len = p.getTotalLength ? p.getTotalLength() : 0; if (!len) return;
      p.style.strokeDasharray = len + ' ' + len; p.style.strokeDashoffset = len;
      p.getBoundingClientRect();
      p.style.transition = 'stroke-dashoffset 1.4s cubic-bezier(.3,.7,.2,1) ' + ((delay || 0) + i * 120) + 'ms';
      p.style.strokeDashoffset = '0';
      setTimeout(function () { p.style.strokeDasharray = ''; p.style.transition = ''; }, 1700 + (delay || 0) + i * 120);
    });
  }
  function fadeIn(el, delay) {
    if (reducedMotion || quiet) return el;
    el.style.opacity = 0; el.style.transition = 'opacity .6s ease ' + (delay || 0) + 'ms';
    requestAnimationFrame(function () { requestAnimationFrame(function () { el.style.opacity = 1; }); });
    return el;
  }
  function stepPath(fit, x, y, key, tEnd) {
    var d = 'M' + x(0).toFixed(1) + ',' + y(1).toFixed(1), a = fit[key || 's'];
    for (var k = 1; k < fit.t.length; k++) d += 'H' + x(fit.t[k]).toFixed(1) + 'V' + y(a[k]).toFixed(1);
    return d + 'H' + x(tEnd == null ? fit.tmax : tEnd).toFixed(1);
  }
  function bandPath(fit, x, y, tEnd) {
    var up = 'M' + x(0) + ',' + y(fit.hi[0]), k;
    for (k = 1; k < fit.t.length; k++) up += 'H' + x(fit.t[k]) + 'V' + y(fit.hi[k]);
    up += 'H' + x(tEnd);
    var lo = 'V' + y(fit.lo[fit.lo.length - 1]);
    for (k = fit.t.length - 1; k >= 1; k--) lo += 'H' + x(fit.t[k]) + 'V' + y(fit.lo[k - 1]);
    return up + lo + 'H' + x(0) + 'Z';
  }

  // Kaplan-Meier chart with hover read-out and numbers at risk
  function kmChart(box, o) {
    clear(box);
    var W = Math.max(280, box.clientWidth || 600), compact = !!o.compact;
    var curves = o.curves.filter(function (c) { return c.fit && c.fit.n > 0; });
    if (!curves.length) { box.appendChild(h('div', { 'class': 'ls-empty' }, 'No patients in this selection.')); return; }
    var tmax = Math.max.apply(null, curves.map(function (c) { return c.fit.tmax; })) || 1;
    var riskRows = compact || o.noRisk ? 0 : curves.length;
    var plotH = o.height || (compact ? 120 : Math.max(240, Math.min(400, W * 0.5)));
    var m = compact ? { l: 2, r: 2, t: 4, b: 4 } : { l: 44, r: 16, t: 12, b: 42 };
    var H = plotH + (riskRows ? 26 + riskRows * 20 : 0);
    var x = linear(0, tmax, m.l, W - m.r), y = linear(0, 1, plotH - m.b, m.t);
    var svg = svgBox(box, W, H, o.label);
    var xt = ticks(0, tmax, Math.max(3, Math.round(W / 95)));
    if (!compact) {
      var g = s('g', { 'class': 'ls-axis' });
      [0, 0.25, 0.5, 0.75, 1].forEach(function (v) {
        g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: y(v), y2: y(v), 'class': v === 0 ? 'ls-axis-base' : 'ls-gridline' }));
        g.appendChild(s('text', { x: m.l - 8, y: y(v) + 4, 'text-anchor': 'end' }, fmt.pct(v)));
      });
      xt.forEach(function (v) { g.appendChild(s('text', { x: x(v), y: plotH - m.b + 18, 'text-anchor': 'middle' }, fmt.int(v))); });
      g.appendChild(s('text', { x: (m.l + W - m.r) / 2, y: plotH - 6, 'text-anchor': 'middle', 'class': 'ls-axis-title' }, o.xLabel || 'Months'));
      svg.appendChild(g);
    }
    var lines = [];
    curves.forEach(function (c) {
      if (o.showCI && !compact) svg.appendChild(fadeIn(s('path', { d: bandPath(c.fit, x, y, c.fit.tmax), fill: rgba(c.color, 0.13), stroke: 'none' }), 500));
    });
    // median guides
    if (!compact && o.showMedian !== false) {
      var meds = curves.filter(function (c) { return c.fit.median != null; });
      if (meds.length) {
        var mx = Math.max.apply(null, meds.map(function (c) { return c.fit.median; }));
        svg.appendChild(fadeIn(s('line', { x1: m.l, x2: x(mx), y1: y(0.5), y2: y(0.5), 'class': 'ls-guide' }), 900));
        meds.forEach(function (c) {
          svg.appendChild(fadeIn(s('line', { x1: x(c.fit.median), x2: x(c.fit.median), y1: y(0.5), y2: y(0), 'class': 'ls-guide', style: { stroke: c.color } }), 900));
        });
      }
    }
    curves.forEach(function (c) {
      var p = s('path', { d: stepPath(c.fit, x, y), fill: 'none', stroke: c.color, 'stroke-width': compact ? 2 : 2.5, 'stroke-linejoin': 'round', 'class': 'ls-km-line' });
      svg.appendChild(p); lines.push(p);
      if (o.showCens && !compact && c.fit.cens.length) {
        var d = c.fit.cens.map(function (q) { return 'M' + x(q[0]).toFixed(1) + ',' + (y(q[1]) - 4).toFixed(1) + 'v8'; }).join('');
        svg.appendChild(fadeIn(s('path', { d: d, stroke: c.color, 'stroke-width': 1.2, opacity: 0.7 }), 1200));
      }
    });
    // numbers at risk
    if (riskRows) {
      var rg = s('g', { 'class': 'ls-axis ls-risk' });
      rg.appendChild(s('text', { x: 0, y: plotH + 8, 'class': 'ls-axis-title', 'text-anchor': 'start' }, 'Patients still being followed'));
      curves.forEach(function (c, ci) {
        var yy = plotH + 30 + ci * 20;
        rg.appendChild(s('circle', { cx: 6, cy: yy - 4, r: 4, fill: c.color }));
        xt.forEach(function (v) {
          if (v > tmax + 1e-9) return;
          rg.appendChild(s('text', { x: x(v), y: yy, 'text-anchor': 'middle' }, fmt.int(atRisk(c.times, v))));
        });
      });
      svg.appendChild(rg);
    }
    // hover
    if (!compact) {
      var guide = s('line', { y1: m.t, y2: plotH - m.b, 'class': 'ls-hover-line', opacity: 0 });
      var dots = curves.map(function (c) { return s('circle', { r: 5, fill: c.color, stroke: 'var(--ls-card)', 'stroke-width': 2, opacity: 0 }); });
      svg.appendChild(guide); dots.forEach(function (d) { svg.appendChild(d); });
      var hit = s('rect', { x: m.l, y: m.t, width: W - m.l - m.r, height: plotH - m.t - m.b, fill: 'transparent' });
      svg.appendChild(hit);
      onPoint(hit, function (e) {
        var r = svg.getBoundingClientRect(), px = (e.clientX - r.left) * (W / r.width), t = clamp(x.invert(px), 0, tmax);
        guide.setAttribute('x1', x(t)); guide.setAttribute('x2', x(t)); guide.setAttribute('opacity', 1);
        var html = '<div class="ls-tip-title">At ' + fmt.num(t, 1) + ' months</div>';
        curves.forEach(function (c, i) {
          var on = t <= c.fit.tmax, sv = c.fit.at(t);
          dots[i].setAttribute('cx', x(t)); dots[i].setAttribute('cy', y(sv.s)); dots[i].setAttribute('opacity', on ? 1 : 0);
          html += tipRow(c.color, c.label, on ? fmt.pct(sv.s) : 'no longer followed');
        });
        showTip(html + '<div class="ls-tip-foot">' + esc(o.yLabel || 'Probability without event') + '</div>', e.clientX, e.clientY);
      });
      hit.addEventListener('mouseleave', function () { hideTip(); guide.setAttribute('opacity', 0); dots.forEach(function (d) { d.setAttribute('opacity', 0); }); });
    }
    box.appendChild(svg);
    if (o.animate !== false) drawIn(lines);
  }

  // Mean (95% CI) over visits per arm, optional individual trajectories
  function lineChart(box, o) {
    clear(box);
    var W = Math.max(280, box.clientWidth || 600), H = o.height || Math.max(240, Math.min(380, W * 0.46));
    var m = { l: 52, r: 16, t: 14, b: 40 }, nv = o.visits.length;
    if (!nv || !o.series.some(function (se) { return se.points.length; })) { box.appendChild(h('div', { 'class': 'ls-empty' }, 'No measurements for this selection.')); return; }
    var lo = Infinity, hi = -Infinity;
    o.series.forEach(function (se) { se.points.forEach(function (p) { lo = Math.min(lo, p.lo, p.mean); hi = Math.max(hi, p.hi, p.mean); }); });
    if (o.indiv && o.indivRange) { lo = Math.min(lo, o.indivRange[0]); hi = Math.max(hi, o.indivRange[1]); }
    if (o.band) { lo = Math.min(lo, o.band[0]); hi = Math.max(hi, o.band[1]); }
    if (o.zero) { lo = Math.min(lo, 0); hi = Math.max(hi, 0); }
    if (!(hi > lo)) { hi = lo + 1; lo -= 1; }
    var pad = (hi - lo) * 0.08; lo -= pad; hi += pad;
    var step = (W - m.l - m.r) / Math.max(1, nv - (nv > 1 ? 1 : 0)) ;
    var xv = function (v) { return nv > 1 ? m.l + 14 + v * ((W - m.l - m.r - 28) / (nv - 1)) : (m.l + W - m.r) / 2; };
    var y = linear(lo, hi, H - m.b, m.t);
    var svg = svgBox(box, W, H, o.label), g = s('g', { 'class': 'ls-axis' });
    if (o.band) svg.appendChild(s('rect', { x: m.l, width: W - m.l - m.r, y: y(o.band[1]), height: Math.max(0, y(o.band[0]) - y(o.band[1])), 'class': 'ls-normal-band' }));
    var yt = ticks(lo, hi, 5), yf = tickFmt(yt);
    yt.forEach(function (v) {
      g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: y(v), y2: y(v), 'class': Math.abs(v) < 1e-12 && o.zero ? 'ls-axis-base' : 'ls-gridline' }));
      g.appendChild(s('text', { x: m.l - 8, y: y(v) + 4, 'text-anchor': 'end' }, yf(v)));
    });
    var every = Math.max(1, Math.ceil(nv / Math.max(2, Math.floor(W / 80))));
    o.visits.forEach(function (v, i) { if (i % every === 0) g.appendChild(s('text', { x: xv(i), y: H - m.b + 18, 'text-anchor': 'middle' }, v)); });
    if (o.yLabel) g.appendChild(s('text', { x: 12, y: m.t + 2, 'class': 'ls-axis-title', 'text-anchor': 'start', transform: '' }, ''));
    svg.appendChild(g);
    if (o.band) svg.appendChild(s('text', { x: m.l + 8, y: Math.min(H - m.b, y(o.band[0])) - 7, 'text-anchor': 'start', 'class': 'ls-band-label' }, 'Normal range'));
    if (o.indiv) o.indiv.forEach(function (ind) {
      svg.appendChild(fadeIn(s('path', { d: ind.d(xv, y), fill: 'none', stroke: ind.color, 'stroke-width': 1, opacity: 0.16 }), 200));
    });
    var k = o.series.length, dodge = Math.min(8, step * 0.08), lines = [];
    o.series.forEach(function (se, si) {
      var off = (si - (k - 1) / 2) * dodge, pts = se.points;
      if (!pts.length) return;
      var gg = s('g');
      pts.forEach(function (p) {
        gg.appendChild(s('line', { x1: xv(p.v) + off, x2: xv(p.v) + off, y1: y(p.lo), y2: y(p.hi), stroke: se.color, 'stroke-width': 2, opacity: 0.45, 'stroke-linecap': 'round' }));
      });
      svg.appendChild(fadeIn(gg, 700));
      var d = pts.map(function (p, i) { return (i ? 'L' : 'M') + (xv(p.v) + off).toFixed(1) + ',' + y(p.mean).toFixed(1); }).join('');
      var path = s('path', { d: d, fill: 'none', stroke: se.color, 'stroke-width': 2.5, 'stroke-linejoin': 'round', 'stroke-linecap': 'round' });
      svg.appendChild(path); lines.push(path);
      var dg = s('g');
      pts.forEach(function (p) { dg.appendChild(s('circle', { cx: xv(p.v) + off, cy: y(p.mean), r: 3.5, fill: 'var(--ls-card)', stroke: se.color, 'stroke-width': 2 })); });
      svg.appendChild(fadeIn(dg, 900));
    });
    var hit = s('rect', { x: m.l, y: m.t, width: W - m.l - m.r, height: H - m.t - m.b, fill: 'transparent' });
    svg.appendChild(hit);
    onPoint(hit, function (e) {
      var r = svg.getBoundingClientRect(), px = (e.clientX - r.left) * (W / r.width), best = 0, bd = Infinity;
      for (var i = 0; i < nv; i++) { var dd = Math.abs(xv(i) - px); if (dd < bd) { bd = dd; best = i; } }
      var html = '<div class="ls-tip-title">' + esc(o.visits[best]) + '</div>';
      o.series.forEach(function (se) {
        var p = se.points.filter(function (q) { return q.v === best; })[0];
        html += tipRow(se.color, se.label, p ? fmt.sig(p.mean) + '  (n=' + p.n + ')' : '\u2013');
      });
      showTip(html + '<div class="ls-tip-foot">' + esc(o.yLabel || '') + ' \u00b7 mean (95% CI)</div>', e.clientX, e.clientY);
    });
    hit.addEventListener('mouseleave', hideTip);
    box.appendChild(svg);
    drawIn(lines);
  }

  // Simple 3-column Sankey
  function sankey(box, o) {
    clear(box);
    var W = Math.max(300, box.clientWidth || 700), H = o.height || 320, nodeW = 12, gap = 10, cols = o.columns.length;
    var total = sum(o.columns[0].map(function (nd) { return nd.value; }));
    if (!total) { box.appendChild(h('div', { 'class': 'ls-empty' }, 'No patients in this selection.')); return; }
    var labelW = Math.min(170, W * 0.22);
    var colX = o.columns.map(function (c, i) { return labelW * (i === 0 ? 1 : 0) + i * ((W - labelW * 2 - nodeW) / (cols - 1)) + (i === 0 ? 0 : labelW * 0); });
    colX = o.columns.map(function (c, i) { return labelW + i * ((W - 2 * labelW - nodeW) / (cols - 1)); });
    var nodes = {};
    o.columns.forEach(function (col, ci) {
      var vals = col.filter(function (nd) { return nd.value > 0; });
      var tot = sum(vals.map(function (nd) { return nd.value; }));
      var scale = (H - gap * Math.max(0, vals.length - 1) - 8) / Math.max(total, tot), yy = 4 + (H - 8 - (tot * scale + gap * (vals.length - 1))) / 2;
      vals.forEach(function (nd) {
        nodes[nd.id] = { nd: nd, x: colX[ci], y: yy, h: nd.value * scale, outY: yy, inY: yy, col: ci };
        yy += nd.value * scale + gap;
      });
      col.scale = scale;
    });
    var svg = svgBox(box, W, H, o.label);
    var lg = s('g');
    var links = o.links.filter(function (l) { return nodes[l.from] && nodes[l.to] && l.value > 0; }).map(function (l) {
      var a = nodes[l.from], b = nodes[l.to];
      return { l: l, a: a, b: b, th: l.value * o.columns[a.col].scale };
    });
    // stack bands at each node in the order of the node they connect to (no needless crossings)
    var byFrom = {}, byTo = {};
    links.forEach(function (k) { (byFrom[k.l.from] = byFrom[k.l.from] || []).push(k); (byTo[k.l.to] = byTo[k.l.to] || []).push(k); });
    Object.keys(byFrom).forEach(function (id) { var y0 = nodes[id].y; byFrom[id].sort(function (p, q) { return p.b.y - q.b.y; }).forEach(function (k) { k.y0 = y0; y0 += k.th; }); });
    Object.keys(byTo).forEach(function (id) { var y1 = nodes[id].y; byTo[id].sort(function (p, q) { return p.a.y - q.a.y; }).forEach(function (k) { k.y1 = y1; y1 += k.th; }); });
    links.forEach(function (k) {
      var x0 = k.a.x + nodeW, x1 = k.b.x, mx = (x0 + x1) / 2, y0 = k.y0, y1 = k.y1, th = k.th, a = k.a, b = k.b, l = k.l;
      var d = 'M' + x0 + ',' + y0 + 'C' + mx + ',' + y0 + ' ' + mx + ',' + y1 + ' ' + x1 + ',' + y1 +
        'V' + (y1 + th) + 'C' + mx + ',' + (y1 + th) + ' ' + mx + ',' + (y0 + th) + ' ' + x0 + ',' + (y0 + th) + 'Z';
      var p = s('path', { d: d, fill: l.color, 'class': 'ls-sankey-link' });
      onPoint(p, function (e) {
        showTip('<div class="ls-tip-title">' + esc(a.nd.label) + ' \u2192 ' + esc(b.nd.label) + '</div>' +
          tipRow(l.color, 'Patients', fmt.int(l.value) + ' (' + fmt.pct(l.value / a.nd.value) + ' of ' + esc(a.nd.label) + ')'), e.clientX, e.clientY);
      });
      p.addEventListener('mouseleave', hideTip);
      lg.appendChild(p);
    });
    svg.appendChild(fadeIn(lg, 300));
    var maxChars = Math.max(8, Math.floor((labelW - 16) / 7.2)), labels = [];
    Object.keys(nodes).forEach(function (id) {
      var nd = nodes[id], right = nd.col === cols - 1, left = nd.col === 0;
      svg.appendChild(s('rect', { x: nd.x, y: nd.y, width: nodeW, height: Math.max(1, nd.h), rx: 3, fill: nd.nd.color }));
      if (nd.h >= 11 || right) labels.push({ nd: nd, x: left ? nd.x - 10 : nd.x + nodeW + 10, y: nd.y + nd.h / 2 + 4, anchor: left ? 'end' : 'start', col: nd.col });
    });
    // push overlapping labels apart within each column
    range(cols).forEach(function (ci) {
      var col = labels.filter(function (q) { return q.col === ci; }).sort(function (p, q) { return p.y - q.y; });
      for (var i = 1; i < col.length; i++) if (col[i].y - col[i - 1].y < 15) col[i].y = col[i - 1].y + 15;
      var over = col.length ? col[col.length - 1].y - (H - 4) : 0;
      if (over > 0) col.forEach(function (q) { q.y -= over; });
    });
    labels.forEach(function (q) {
      var txt = q.col === 1 ? q.nd.nd.label : truncate(q.nd.nd.label, maxChars);
      svg.appendChild(s('text', { x: q.x, y: q.y, 'text-anchor': q.anchor, 'class': 'ls-sankey-label' },
        s('title', null, q.nd.nd.label + ': ' + q.nd.nd.value), s('tspan', { 'font-weight': 600 }, txt), s('tspan', { 'class': 'ls-muted-fill' }, '  ' + fmt.int(q.nd.nd.value))));
    });
    box.appendChild(svg);
  }

  // Hazard-ratio gauge (log scale) used by the verdict cards
  function hrGauge(res, good, bad, key) {
    var lo = 0.25, hi = 4, pos = function (v) { return clamp((Math.log(v) - Math.log(lo)) / (Math.log(hi) - Math.log(lo)), 0, 1) * 100; };
    var el = h('div', { 'class': 'ls-gauge' },
      h('div', { 'class': 'ls-gauge-track' },
        h('span', { 'class': 'ls-gauge-one', style: { left: pos(1) + '%' } }),
        res ? morph(h('span', { 'class': 'ls-gauge-ci' }), 'gci|' + key, { left: pos(res.lo) + '%', width: Math.max(0.5, pos(res.hi) - pos(res.lo)) + '%' }) : null,
        res ? morph(h('span', { 'class': 'ls-gauge-dot' }), 'gd|' + key, { left: pos(res.hr) + '%' }) : null),
      h('div', { 'class': 'ls-gauge-labels' }, h('span', null, '\u2190 favours ' + good), h('span', null, 'favours ' + bad + ' \u2192')));
    return el;
  }

  /* =========================================================================
   * 6. Story sections
   * ======================================================================= */
  // Memoised computations (cleared whenever the state changes) ---------------
  var memoStore = {}, memoVersion = -1;
  function memo(key, fn) {
    if (memoVersion !== state.version) { memoStore = {}; memoVersion = state.version; }
    if (!(key in memoStore)) memoStore[key] = fn();
    return memoStore[key];
  }
  function tteByArm(code, c) {
    return memo('tte|' + code + '|' + c.kind, function () {
      var p = D.tteBy[code];
      return c.arms.map(function (a) {
        var ix = c.byArm[a].filter(function (i) { return !isNaN(p.time[i]) && p.event[i] >= 0; });
        var times = ix.map(function (i) { return p.time[i]; }), ev = ix.map(function (i) { return p.event[i]; });
        return { arm: a, idx: ix, times: times, events: ev, fit: kaplanMeier(times, ev), color: armColor(a), label: armName(a) };
      });
    });
  }
  function compareTTE(code, c, arm, ref, keep) {
    var p = D.tteBy[code], ix = (c.byArm[arm] || []).concat(c.byArm[ref] || []).filter(function (i) {
      return !isNaN(p.time[i]) && p.event[i] >= 0 && (!keep || keep(i));
    });
    var t = ix.map(function (i) { return p.time[i]; }), e = ix.map(function (i) { return p.event[i]; });
    var x = ix.map(function (i) { return c.group[i] === arm ? 1 : 0; });
    var n1 = sum(x), n0 = x.length - n1;
    return { n: [n1, n0], ev: [sum(e.filter(function (v, k) { return x[k]; })), sum(e.filter(function (v, k) { return !x[k]; }))],
      cox: n1 && n0 ? coxBinary(t, e, x) : null, lr: n1 && n0 ? logRank(t, e, x.map(function (v) { return 1 - v; }), 2) : null };
  }
  function verdict(res, ep) {
    if (!res || !res.cox) return { tone: 'neutral', head: 'Too few events to compare', sub: 'More follow-up or a broader selection is needed.' };
    var r = res.cox, lower = Math.round((1 - r.hr) * 100), higher = Math.round((r.hr - 1) * 100);
    var est = 'Hazard ratio ' + r.hr.toFixed(2) + ' (95% CI ' + r.lo.toFixed(2) + '\u2013' + r.hi.toFixed(2) + ')';
    var ev = ep.headline || ep.event;
    if (r.hi < 1) return { tone: 'good', head: lower + '% lower risk of ' + ev, sub: est, pct: lower };
    if (r.lo > 1) return { tone: 'bad', head: (r.hr >= 2 ? r.hr.toFixed(1) + ' times the risk of ' : higher + '% higher risk of ') + ev, sub: est, pct: -higher };
    return { tone: 'neutral', head: 'No clear difference', sub: est + ' \u2014 includes no difference (1.00).', pct: 0 };
  }
  function rspByArm(code, c) {
    return memo('rsp|' + code + '|' + c.kind, function () {
      var p = D.rspBy[code];
      return c.arms.map(function (a) {
        var counts = new Array(p.cats.length).fill(0), n = 0, x = 0;
        c.byArm[a].forEach(function (i) { var v = p.values[i]; if (v == null) return; counts[v]++; n++; if (p.isResp[v]) x++; });
        return { arm: a, counts: counts, n: n, x: x, ci: wilson(x, n) };
      });
    });
  }
  function aeRate(c, arm, pred) { // subjects with >=1 matching AE / subjects in arm
    var A = D.ae, ids = c.byArm[arm] || [], x = 0;
    ids.forEach(function (i) { if (A.bySubj[i].some(pred)) x++; });
    return wilson(x, ids.length);
  }

  // Building blocks -----------------------------------------------------------
  function section(id, eyebrow, title, lead, cls) {
    var leadEl = h('p', { 'class': 'ls-lead' }, lead || '');
    var wrap = h('div', { 'class': 'ls-wrap' });
    var head = reveal(h('header', { 'class': 'ls-head' }, h('p', { 'class': 'ls-eyebrow' }, eyebrow), h('h2', { 'class': 'ls-title' }, title), leadEl));
    wrap.appendChild(head);
    var el = h('section', { 'class': 'ls-section ' + (cls || ''), id: id, 'data-nav': id }, wrap);
    el.body = h('div', { 'class': 'ls-grid' }); wrap.appendChild(el.body);
    el.lead = leadEl;
    return el;
  }
  function card(o) {
    var body = h('div', { 'class': 'ls-card-body' });
    var insight = h('p', { 'class': 'ls-insight', 'aria-live': 'polite' });
    var el = h('article', { 'class': 'ls-card span-' + (o.span || 12) + (o.cls ? ' ' + o.cls : '') },
      h('header', { 'class': 'ls-card-head' },
        h('div', null, o.kicker ? h('p', { 'class': 'ls-kicker' }, o.kicker) : null, h('h3', null, o.title), o.sub ? h('p', { 'class': 'ls-card-sub' }, o.sub) : null),
        o.controls || null),
      body, insight);
    el.body = body; el.insight = insight;
    return reveal(el);
  }
  function setInsight(el, html) { el.innerHTML = html ? '<span class="ls-spark" aria-hidden="true"></span><span>' + html + '</span>' : ''; }
  function noteCard(key) {
    var txt = D.notes[key];
    if (!txt) return null;
    return reveal(h('aside', { 'class': 'ls-card span-12 ls-note' },
      h('p', { 'class': 'ls-kicker' }, 'Note from the study team'),
      String(txt).split(/\n\s*\n/).map(function (p) { return h('p', null, p); })));
  }
  function b(x) { return '<b>' + esc(x) + '</b>'; }
  function explain(title, paras) {
    return h('details', { 'class': 'ls-explain' }, h('summary', null, title), paras.map(function (x) { return h('p', { html: x }); }));
  }
  function armB(a) { return '<b style="color:' + armColor(a) + '">' + esc(armName(a)) + '</b>'; }

  // Navigation + hero ---------------------------------------------------------
  var NAV = [['ls-glance', 'Overview'], ['ls-journey', 'Journey'], ['ls-population', 'Patients'],
    ['ls-efficacy', 'Efficacy'], ['ls-safety', 'Safety'], ['ls-explore', 'Explore']];
  function buildNav() {
    var links = NAV.filter(function (n) { return root.querySelector('#' + n[0]); }).map(function (n) {
      return h('a', { href: '#' + n[0], 'data-target': n[0], onclick: function (e) { e.preventDefault(); scrollToId(n[0]); } }, n[1]);
    });
    var themeBtn = h('button', { type: 'button', 'class': 'ls-icon-btn', 'aria-label': 'Toggle dark mode', title: 'Light / dark',
      onclick: function () { setTheme(root.getAttribute('data-theme') === 'dark' ? 'light' : 'dark'); } },
      h('span', { 'class': 'ls-i-theme' }));
    var saveBtn = h('button', { type: 'button', 'class': 'ls-pill-btn', title: 'Download this story as a single HTML file', onclick: saveStandalone }, 'Save');
    var pdfBtn = h('button', { type: 'button', 'class': 'ls-pill-btn', title: 'This story as a journal-style article, to save as PDF', onclick: function () { openArticle(); } }, 'PDF');
    var setupBtn = PROFILES ? h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent ls-setup-btn', title: 'Change the disease area, patients, arms, countries \u2014 or load your own data',
      onclick: function () { openSetup(); } }, h('span', { 'class': 'ls-i-gear', 'aria-hidden': 'true' }), h('span', null, 'Study setup')) : null;
    var menuBtn = h('button', { type: 'button', 'class': 'ls-icon-btn ls-menu-btn', 'aria-label': 'Menu', onclick: function () { openMenu(links); } }, h('span', { 'class': 'ls-i-menu' }));
    var nav = h('nav', { 'class': 'ls-nav', 'aria-label': 'Story chapters' },
      h('div', { 'class': 'ls-nav-inner' },
        h('a', { 'class': 'ls-brand', href: '#ls-top', onclick: function (e) { e.preventDefault(); scrollToId('ls-top'); } },
          h('span', { 'class': 'ls-logo', 'aria-hidden': 'true' }), h('span', null, D.meta.study_id || 'Study')),
        h('div', { 'class': 'ls-nav-links' }, links),
        h('div', { 'class': 'ls-nav-actions' },
          D.profile ? h('button', { type: 'button', 'class': 'ls-badge', title: 'A fictitious study built on synthetic data, with treatment effects added for demonstration. Click to change it.',
            onclick: function () { openSetup(); } }, 'Fictitious study') :
            D.meta.is_synthetic ? h('span', { 'class': 'ls-badge', title: 'Synthetic data: for demonstration only' }, 'Synthetic data') : null,
          setupBtn, saveBtn, pdfBtn, themeBtn, menuBtn)));
    var progress = h('div', { 'class': 'ls-progress' }, h('span'));
    // scroll spy + progress
    var onScroll = function () {
      var y = window.scrollY, doc = document.documentElement, max = doc.scrollHeight - window.innerHeight;
      progress.firstChild.style.transform = 'scaleX(' + clamp(max > 0 ? y / max : 0, 0, 1) + ')';
      nav.classList.toggle('ls-nav-solid', y > 40);
      var active = null;
      links.forEach(function (a) { var t = root.querySelector('#' + a.getAttribute('data-target')); if (t && t.getBoundingClientRect().top < window.innerHeight * 0.4) active = a; });
      links.forEach(function (a) { a.classList.toggle('on', a === active); });
    };
    window.addEventListener('scroll', onScroll, { passive: true });
    cleanups.push(function () { window.removeEventListener('scroll', onScroll); });
    setTimeout(onScroll, 50);
    return [progress, nav];
  }
  function openMenu(links) {
    var body = h('div', { 'class': 'ls-menu' },
      h('div', { 'class': 'ls-menu-links' }, [['ls-top', 'Top']].concat(NAV).filter(function (n) { return root.querySelector('#' + n[0]); }).map(function (n) {
        return h('button', { type: 'button', 'class': 'ls-menu-link', onclick: function () { closeSheets(); setTimeout(function () { scrollToId(n[0]); }, 300); } }, n[1], h('i', { 'aria-hidden': 'true' }));
      })),
      h('div', { 'class': 'ls-menu-actions' },
        PROFILES ? h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: function () { closeSheets(); setTimeout(function () { openSetup(); }, 300); } }, 'Study setup') : null,
        h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { closeSheets(); copyLink(); } }, 'Share link'),
        h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { closeSheets(); saveStandalone(); } }, 'Save as HTML'),
        h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { setTheme(root.getAttribute('data-theme') === 'dark' ? 'light' : 'dark'); } }, 'Light / dark')));
    sheet(D.meta.title || D.meta.study_id || 'Study', 'Jump to a chapter', body);
  }
  function scrollToId(id) {
    var t = root.querySelector('#' + id); if (!t) return;
    window.scrollTo({ top: t.getBoundingClientRect().top + window.scrollY - (id === 'ls-top' ? 0 : 56), behavior: reducedMotion ? 'auto' : 'smooth' });
  }
  function medianFollowUp() { // reverse Kaplan-Meier on the primary endpoint
    var p = D.tteBy[D.primaryTTE]; if (!p) return null;
    var t = [], e = [];
    for (var i = 0; i < D.N; i++) if (!isNaN(p.time[i]) && p.event[i] >= 0) { t.push(p.time[i]); e.push(p.event[i] ? 0 : 1); }
    return t.length ? kaplanMeier(t, e).median : null;
  }
  function buildHero() {
    var m = D.meta, nArms = D.plannedArms.length;
    var title = m.title ? h('h1', { 'class': 'ls-hero-title' }, h('span', { 'class': 'ls-grad' }, m.title)) :
      h('h1', { 'class': 'ls-hero-title' }, 'Study ' + (m.study_id || ''), h('br'), h('span', { 'class': 'ls-grad' }, 'Every patient. Every outcome.'));
    var counts = plural(D.N, 'patient') + ', ' + plural(nArms, 'treatment group') +
      (D.nCountries ? ', ' + plural(D.nCountries, 'country', 'countries') : '') +
      '. Scroll to follow their journey \u2014 then explore the results yourself.';
    var sub = m.subtitle ? [h('span', { 'class': 'ls-hero-lede' }, m.subtitle), ' ', counts] : counts;
    var pr = D.profile;
    var eyebrow = pr ? [pr.area, pr.phase, pr.disease].filter(Boolean).join(' \u00b7 ') :
      'Study ' + (m.study_id || '') + (m.is_synthetic ? ' \u00b7 synthetic data for demonstration' : ' \u00b7 clinical trial data');
    var fu = medianFollowUp();
    var stats = [
      { v: D.N, l: 'patients' },
      { v: nArms, l: 'treatment groups' },
      D.nCountries ? { v: D.nCountries, l: 'countries' } : null,
      fu ? { v: fu, l: 'months median follow-up', d: 1 } : D.ae ? { v: D.ae.n, l: 'adverse events recorded' } : null
    ].filter(Boolean);
    var statEls = stats.map(function (st) {
      var num = h('span', { 'class': 'ls-stat-num' }, '0');
      var el = h('div', { 'class': 'ls-stat' }, num, h('span', { 'class': 'ls-stat-label' }, st.l));
      el.__go = function () { countUp(num, st.v, { decimals: st.d || 0, duration: 1400 }); };
      return el;
    });
    var hero = h('header', { 'class': 'ls-hero', id: 'ls-top' },
      h('div', { 'class': 'ls-hero-bg', 'aria-hidden': 'true' }, h('i'), h('i'), h('i')),
      h('div', { 'class': 'ls-hero-inner' },
        h('p', { 'class': 'ls-eyebrow ls-hero-eyebrow' }, eyebrow),
        title,
        h('p', { 'class': 'ls-hero-sub' }, sub),
        pr ? h('p', { 'class': 'ls-hero-note' }, [pr.design, m.study_id].filter(Boolean).join(' \u00b7 ') +
          '. A fictitious study: synthetic patients, with treatment effects added to showcase the story.') : null,
        h('div', { 'class': 'ls-stats' }, statEls),
        heroSetup(),
        h('button', { type: 'button', 'class': 'ls-scroll-cue', onclick: function () { scrollToId('ls-glance'); } },
          h('span', null, 'Begin'), h('i', { 'aria-hidden': 'true' }))));
    setTimeout(function () { statEls.forEach(function (e, i) { setTimeout(e.__go, 250 + i * 120); }); }, 200);
    return hero;
  }

  function heroSetup() {
    if (!PROFILES) return null;
    var cur = currentSetup(), info = baseInfo();
    if (info.real && cur.source === 'file') {
      return h('div', { 'class': 'ls-hero-setup' }, h('p', { 'class': 'ls-hero-setup-label' }, 'Your study data, shown as they are.'),
        h('button', { type: 'button', 'class': 'ls-link', onclick: function () { openSetup(); } }, 'Study setup: load other data or build a fictitious demo study \u2192'));
    }
    return h('div', { 'class': 'ls-hero-setup' },
      h('p', { 'class': 'ls-hero-setup-label' }, 'A fictitious study you can reshape. Try another disease area:'),
      h('div', { 'class': 'ls-chips ls-hero-chips' }, Object.keys(PROFILES.profiles).map(function (k) {
        var pf = PROFILES.profiles[k];
        return h('button', { type: 'button', 'class': 'ls-chip' + (k === cur.area ? ' on' : ''), title: pf.title + ' \u00b7 ' + pf.disease, 'aria-pressed': String(k === cur.area),
          onclick: function () {
            if (k === cur.area) return;
            rebuild(Object.assign({}, cur, { area: k, arms: null, patients: null, drug: '', study_name: '', source: info.real ? 'simulated' : cur.source }));
          } }, pf.area);
      })),
      h('button', { type: 'button', 'class': 'ls-link ls-hero-more', onclick: function () { openSetup(); } }, 'More options: patients, treatment groups, countries, effects, names \u2014 or your own data \u2192'));
  }

  // At a glance (bento) --------------------------------------------------------
  function comparisonPicker(onChange) {
    var planned = D.plannedArms;
    if (planned.length < 2) return null;
    var focusSel = select(armOptions(planned.filter(function (a) { return a !== state.ref; })), state.focus, function (v) { setState({ focus: +v }); });
    var refSel = select(armOptions(planned), state.ref, function (v) {
      v = +v; var patch = { ref: v };
      if (state.focus === v) patch.focus = planned.filter(function (a) { return a !== v; })[0];
      setState(patch); if (onChange) onChange();
    });
    return h('div', { 'class': 'ls-compare' }, h('span', null, 'Comparing'), focusSel, h('span', null, 'with'), refSel);
  }
  function buildGlance() {
    var sec = section('ls-glance', 'At a glance', 'The results, in plain language.',
      'The key findings of the study. Every number updates as you filter the patients (button at the bottom).');
    var pickerSlot = h('div', { 'class': 'ls-glance-compare' });
    sec.querySelector('.ls-head').appendChild(pickerSlot);
    var grid = sec.body; grid.classList.add('ls-bento');
    var tiles = [];
    function tile(span, target, cls) {
      var el = reveal(h('div', { role: 'link', tabindex: '0', 'class': 'ls-tile span-' + span + (cls ? ' ' + cls : ''),
        onclick: function () { scrollToId(target); }, onkeydown: function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); scrollToId(target); } } }));
      grid.appendChild(el); tiles.push(el); return el;
    }
    var tEff = D.tte.length ? tile(6, 'ls-efficacy', 'ls-tile-hero') : null;
    var tMed = D.tte.length ? tile(3, 'ls-efficacy') : null;
    var tRsp = D.rsp.length ? tile(3, 'ls-efficacy') : null;
    var tSae = D.ae ? tile(4, 'ls-safety') : null;
    var tTop = D.ae ? tile(4, 'ls-safety') : null;
    var tPop = tile(tiles.length ? 4 : 12, 'ls-population');
    var note = noteCard('overview'); if (note) grid.appendChild(note);

    view(sec, function () {
      clear(pickerSlot).appendChild((D.tte.length || D.rsp.length || D.ae) && comparisonPicker() || h('span'));
      var itt = cohort('itt'), saf = cohort('saf'), f = state.focus, r = state.ref;
      var same = f === r, single = D.plannedArms.length < 2;
      // one number per tile when there is nothing to compare
      var pair = function (vf, vr) {
        return same ? [h('span', { style: { color: armColor(f) } }, vf)] :
          [h('span', { style: { color: armColor(f) } }, vf), h('span', { 'class': 'ls-vs' }, 'vs'), h('span', { style: { color: armColor(r) } }, vr)];
      };
      var onArms = function (pre) { return same ? pre + ' ' + armB(f) : pre + ' ' + armB(f) + ' vs ' + armB(r); };
      if (tEff) {
        var ep = D.tteBy[state.endpoint].text, cmp = same ? null : compareTTE(state.endpoint, itt, f, r), v = verdict(cmp, ep);
        if (same) {
          var one = tteByArm(state.endpoint, itt).filter(function (q) { return q.arm === f; })[0];
          v = { tone: 'neutral', head: one && one.fit.median != null ? fmt.num(one.fit.median) + ' months' : 'Median not reached',
            sub: single ? 'Median ' + lc(ep.short) + ' in this single-arm study.' : 'Choose two different groups to compare.' };
        }
        var mini = h('div', { 'class': 'ls-tile-chart' });
        clear(tEff).appendChild(h('div', { 'class': 'ls-tile-top' },
          h('p', { 'class': 'ls-kicker' }, ep.name), h('p', { 'class': 'ls-tile-big tone-' + v.tone }, v.head),
          h('p', { 'class': 'ls-tile-text', html: same ? esc(v.sub) : 'Patients on ' + armB(f) + ' compared with ' + armB(r) + '. ' + esc(v.sub) }),
          legend(tteByArm(state.endpoint, itt).map(function (q) { return { color: q.color, label: q.label }; }))));
        tEff.appendChild(mini);
        requestAnimationFrame(function () {
          kmChart(mini, { compact: true, height: 150, curves: tteByArm(state.endpoint, itt) });
        });
      }
      if (tMed) {
        var by = tteByArm(state.endpoint, itt), mf = by.filter(function (q) { return q.arm === f; })[0], mr = by.filter(function (q) { return q.arm === r; })[0];
        var mtxt = function (q) { return q && q.fit.median != null ? fmt.num(q.fit.median) : 'NR'; };
        clear(tMed).appendChild(h('div', null,
          h('p', { 'class': 'ls-kicker' }, 'Median ' + lc(D.tteBy[state.endpoint].text.short)),
          h('p', { 'class': 'ls-tile-big' }, pair(mtxt(mf), mtxt(mr))),
          h('p', { 'class': 'ls-tile-text', html: onArms('months,') + '. By this time, half of the patients had ' +
            esc(D.tteBy[state.endpoint].text.died) + '. NR = not yet reached.' })));
      }
      if (tRsp) {
        var rs = rspByArm(state.rsp, itt), rf = rs.filter(function (q) { return q.arm === f; })[0], rr = rs.filter(function (q) { return q.arm === r; })[0];
        clear(tRsp).appendChild(h('div', null,
          h('p', { 'class': 'ls-kicker' }, D.rspBy[state.rsp].kicker || 'Responded to treatment'),
          h('p', { 'class': 'ls-tile-big' }, pair(rf ? fmt.pct(rf.ci.p) : '\u2013', rr ? fmt.pct(rr.ci.p) : '\u2013')),
          h('p', { 'class': 'ls-tile-text', html: onArms(esc(D.rspBy[state.rsp].responded || 'had a complete or partial response') + ' on') + '.' }),
          miniBars(rs.map(function (q) { return { v: q.ci.p, color: armColor(q.arm), label: armName(q.arm), key: q.arm }; }), 'g-rsp', true)));
      }
      if (tSae) {
        var pred = D.ae.ser ? function (k) { return D.ae.ser[k]; } : function (k) { return D.ae.grade && D.ae.grade[k] >= 3; };
        var what = D.ae.ser ? 'a serious adverse event' : D.ae.severity ? 'a severe adverse event' : 'a severe adverse event (grade 3+)';
        var rates = saf.arms.map(function (a) { return { arm: a, ci: aeRate(saf, a, pred) }; });
        var sf = rates.filter(function (q) { return q.arm === f; })[0], sr = rates.filter(function (q) { return q.arm === r; })[0];
        clear(tSae).appendChild(h('div', null,
          h('p', { 'class': 'ls-kicker' }, 'Safety'),
          h('p', { 'class': 'ls-tile-big' }, pair(sf ? fmt.pct(sf.ci.p) : '\u2013', sr ? fmt.pct(sr.ci.p) : '\u2013')),
          h('p', { 'class': 'ls-tile-text', html: onArms('had ' + esc(what) + ' on') + ' (safety population).' }),
          miniBars(rates.map(function (q) { return { v: q.ci.p, color: armColor(q.arm), label: armName(q.arm), key: q.arm }; }), 'g-sae', true)));
      }
      if (tTop) {
        var ids = saf.byArm[f] || [], cnt = {}, A = D.ae;
        ids.forEach(function (i) { var seen = {}; A.bySubj[i].forEach(function (k) { if (!seen[A.term[k]]) { seen[A.term[k]] = 1; cnt[A.term[k]] = (cnt[A.term[k]] || 0) + 1; } }); });
        var top = Object.keys(cnt).sort(function (a, b2) { return cnt[b2] - cnt[a]; })[0];
        clear(tTop).appendChild(h('div', null,
          h('p', { 'class': 'ls-kicker' }, 'Most common adverse event'),
          h('p', { 'class': 'ls-tile-big ls-tile-word' }, top != null ? A.terms[top] : 'None'),
          h('p', { 'class': 'ls-tile-text', html: top != null ? 'reported by ' + b(fmt.pct(cnt[top] / ids.length)) + ' of patients on ' + armB(f) + '. The most frequent on this treatment:' : 'No adverse events in this selection.' }),
          miniBars(Object.keys(cnt).sort(function (a, b2) { return cnt[b2] - cnt[a]; }).slice(0, 4).map(function (t) {
            return { v: cnt[t] / ids.length, color: armColor(f), label: A.terms[t], key: t };
          }), 'g-top', true)));
      }
      var n = nFiltered(), ageV = D.role('age'), sexV = D.role('sex'), m = mask();
      var ages = ageV ? ageV.values.filter(function (v, i) { return m[i] && v != null; }) : [];
      var fem = sexV ? sexV.levels.indexOf('F') : -1, nf = 0;
      if (fem >= 0) for (var i = 0; i < D.N; i++) if (m[i] && sexV.values[i] === fem) nf++;
      clear(tPop).appendChild(h('div', null,
        h('p', { 'class': 'ls-kicker' }, hasFilters() ? 'Your selection' : 'Who took part'),
        h('p', { 'class': 'ls-tile-big' }, fmt.int(n), h('span', { 'class': 'ls-unit' }, ' patients')),
        h('p', { 'class': 'ls-tile-text', html: (ages.length ? 'Median age ' + b(fmt.num(summary(ages).median, 0)) + '. ' : '') +
          (fem >= 0 && n ? b(fmt.pct(nf / n)) + ' women. ' : '') + (D.nCountries ? 'From ' + b(D.nCountries) + ' countries.' : '') }),
        ages.length ? miniHist(ages) : null));
    });
    return sec;
  }
  function miniHist(values) {
    var lo = Math.floor(Math.min.apply(null, values) / 5) * 5, hi = Math.max.apply(null, values), nb = Math.max(1, Math.floor((hi - lo) / 5) + 1);
    var cnt = new Array(nb).fill(0); values.forEach(function (v) { cnt[Math.min(nb - 1, Math.floor((v - lo) / 5))]++; });
    var max = Math.max.apply(null, cnt);
    return h('div', { 'class': 'ls-minihist', title: 'Age distribution' }, cnt.map(function (c, i) {
      return h('span', { title: (lo + 5 * i) + '\u2013' + (lo + 5 * i + 4) + ': ' + c }, morph(h('i'), 'g-age|' + (lo + 5 * i), { height: (100 * c / max) + '%' }));
    }), h('em', null, lo), h('em', null, lo + 5 * nb - 1));
  }
  function miniBars(items, key, absolute) {
    var max = absolute ? 1 : Math.max.apply(null, items.map(function (it) { return it.v || 0; }).concat([0.01]));
    return h('div', { 'class': 'ls-minibars' }, items.map(function (it, i) {
      return h('div', { 'class': 'ls-minibar' }, h('span', { 'class': 'ls-minibar-label', title: it.label }, it.label),
        h('span', { 'class': 'ls-minibar-track' }, morph(h('span', { 'class': 'ls-minibar-fill', style: { background: it.color } }), key + '|' + (it.key != null ? it.key : i), { width: (100 * (it.v || 0) / max) + '%' })),
        h('span', { 'class': 'ls-minibar-val' }, fmt.pct(it.v)));
    }));
  }

  // The journey: one dot per patient, re-arranged as the reader scrolls ----------
  function buildJourney() {
    var el = h('section', { 'class': 'ls-journey', id: 'ls-journey', 'data-nav': 'ls-journey' });
    var canvas = h('canvas', { 'class': 'ls-j-canvas', 'aria-label': 'One dot per patient' });
    var labels = h('div', { 'class': 'ls-j-labels' });
    var leg = h('div', { 'class': 'ls-j-legend' });
    var stage = h('div', { 'class': 'ls-j-stage' }, canvas, labels, leg);
    var sticky = h('div', { 'class': 'ls-j-sticky' }, stage);
    var stepsBox = h('div', { 'class': 'ls-j-steps' });
    stepsBox.appendChild(reveal(h('header', { 'class': 'ls-head ls-j-intro' },
      h('p', { 'class': 'ls-eyebrow' }, 'The journey'), h('h2', { 'class': 'ls-title' }, 'Every dot is a patient.'),
      h('p', { 'class': 'ls-lead' }, 'Scroll to follow them through the study. Hover over a dot to meet someone; click to open their full record. ' +
        'At first the colours are only decoration; from step 2 on they carry meaning (treatment group, a characteristic, response, events, side effects), explained by the labels and key on the picture.'))));
    el.appendChild(h('div', { 'class': 'ls-j-body' }, sticky, stepsBox));

    var subgroupVars = arr(D.meta.subgroups).filter(function (c) { return D.vars[c] && D.vars[c].type === 'cat'; });
    var who = { attr: subgroupVars[0] || null };
    var prim = D.tteBy[D.primaryTTE], rp = D.rspBy[D.primaryRSP];
    var steps = [
      { key: 'all' }, { key: 'arms' },
      who.attr && D.plannedArms.length > 1 ? { key: 'who' } : null,
      rp ? { key: 'response' } : null,
      prim ? { key: 'event' } : null,
      D.ae && D.ae.grade ? { key: 'safety' } : null
    ].filter(Boolean);
    var current = 0;
    var stepEls = steps.map(function (st, i) {
      var box = h('div', { 'class': 'ls-j-step', 'data-step': i }, h('div', { 'class': 'ls-j-card' }));
      stepsBox.appendChild(box);
      return box;
    });

    // dot state
    var N = D.N, X = new Float32Array(N), Y = new Float32Array(N), C = new Float32Array(N * 4), R = new Float32Array(N);
    var X0 = new Float32Array(N), Y0 = new Float32Array(N), C0 = new Float32Array(N * 4), R0 = new Float32Array(N);
    var X1 = new Float32Array(N), Y1 = new Float32Array(N), C1 = new Float32Array(N * 4), R1 = new Float32Array(N), delay = new Float32Array(N);
    var ctx = canvas.getContext('2d'), W = 0, H = 0, dpr = 1, t0 = 0, anim = false, hover = -1, first = true;
    for (var i = 0; i < N; i++) { X[i] = Math.random() * 600; Y[i] = Math.random() * 400; C[i * 4 + 3] = 0; }

    function resize() {
      var r = stage.getBoundingClientRect();
      dpr = Math.min(2, window.devicePixelRatio || 1); W = r.width; H = r.height;
      canvas.width = Math.round(W * dpr); canvas.height = Math.round(H * dpr);
      canvas.style.width = W + 'px'; canvas.style.height = H + 'px';
      layout(false);
    }
    var gradStops = [hexRgb('#0A84FF'), hexRgb('#5E5CE6'), hexRgb('#BF5AF2'), hexRgb('#FF375F')];
    function gradAt(f) {
      var p = clamp(f, 0, 0.9999) * (gradStops.length - 1), k = Math.floor(p), t = p - k, a = gradStops[k], c2 = gradStops[k + 1];
      return [a[0] + (c2[0] - a[0]) * t, a[1] + (c2[1] - a[1]) * t, a[2] + (c2[2] - a[2]) * t];
    }

    // what each step shows: groups, colour + sort order per patient, labels, legend
    function spec(key) {
      var m = mask(), dark = root.getAttribute('data-theme') === 'dark';
      var none = dark ? [72, 72, 74] : [210, 210, 215];
      var include = function (i) { return m[i] && D.arm[i] >= 0; };
      var base = { group: function (i) { return D.arm[i]; }, include: include, order: function () { return 0; }, alpha: function () { return 1; } };
      if (key === 'all') return Object.assign(base, { group: function () { return 0; }, single: true, color: null,
        label: function (g, ids) { return { title: fmt.int(ids.length), sub: 'patients' }; } });
      if (key === 'arms') return Object.assign(base, { color: function (i) { return hexRgb(armColor(D.arm[i])); },
        label: function (g, ids) { return { title: armName(g), sub: plural(ids.length, 'patient'), color: armColor(g) }; },
        legend: null });
      if (key === 'who') {
        var v = D.vars[who.attr];
        return Object.assign(base, {
          color: function (i) { var x = v.values[i]; return x == null ? none : hexRgb(CAT_PALETTE[x % CAT_PALETTE.length]); },
          order: function (i) { var x = v.values[i]; return x == null ? 999 : x; },
          label: function (g, ids) {
            var cnt = {}; ids.forEach(function (i) { var x = v.values[i]; if (x != null) cnt[x] = (cnt[x] || 0) + 1; });
            var top = Object.keys(cnt).sort(function (a, b2) { return cnt[b2] - cnt[a]; })[0];
            return { title: armName(g), sub: top != null ? fmt.pct(cnt[top] / ids.length) + ' ' + v.display[top] : '', color: armColor(g) };
          },
          legend: v.levels.map(function (l, k) { return { color: CAT_PALETTE[k % CAT_PALETTE.length], label: v.display[k] }; })
        });
      }
      if (key === 'response') return Object.assign(base, {
        include: function (i) { return include(i) && D.itt[i]; },
        color: function (i) { var x = rp.values[i]; return x == null ? none : hexRgb(rp.colors[x]); },
        order: function (i) { var x = rp.values[i]; return x == null ? 999 : x; },
        label: function (g, ids) {
          var n = 0, x = 0; ids.forEach(function (i) { var q = rp.values[i]; if (q != null) { n++; if (rp.isResp[q]) x++; } });
          return { title: armName(g), sub: n ? fmt.pct(x / n) + ' responded' : 'no data', color: armColor(g) };
        },
        legend: rp.cats.map(function (c, k) { return { color: rp.colors[k], label: rp.display[k] }; })
      });
      if (key === 'event') return Object.assign(base, {
        include: function (i) { return include(i) && D.itt[i]; },
        color: function (i) { return hexRgb(armColor(D.arm[i])); },
        alpha: function (i) { return prim.event[i] === 1 ? 0.16 : 1; },
        order: function (i) { return prim.event[i] === 1 ? 1 : 0; },
        label: function (g, ids) {
          var n = 0, x = 0; ids.forEach(function (i) { if (prim.event[i] >= 0) { n++; if (prim.event[i] === 1) x++; } });
          return { title: armName(g), sub: n ? fmt.pct(x / n) + ' ' + prim.text.died : '', color: armColor(g) };
        },
        legend: [{ color: '#0A84FF', label: prim.text.alive + ' (or no longer followed)' }, { color: rgba('#0A84FF', 0.2), label: 'Had the event: ' + prim.text.died }]
      });
      if (key === 'safety') return Object.assign(base, {
        group: function (i) { return D.actarm[i]; },
        include: function (i) { return m[i] && D.saf[i] && D.actarm[i] >= 0; },
        color: function (i) { var g = D.ae.maxGrade[i]; return g ? hexRgb(GRADE_COLORS[Math.min(5, g)]) : none; },
        order: function (i) { return -D.ae.maxGrade[i]; },
        label: function (g, ids) {
          var x = 0; ids.forEach(function (i) { if (D.ae.maxGrade[i] >= 3) x++; });
          return { title: armName(g), sub: ids.length ? fmt.pct(x / ids.length) + (D.ae.severity ? ' severe' : ' grade 3+') : '', color: armColor(g) };
        },
        legend: (D.ae.severity ? [0, 1, 2, 3] : [0, 1, 2, 3, 4, 5]).map(function (g) { return { color: g ? GRADE_COLORS[g] : (dark ? '#48484A' : '#D2D2D7'), label: g ? gradeLabel(g) : 'No adverse event' }; })
      });
    }

    function layout(animate) {
      if (!W) return;
      var st = spec(steps[current].key), groups = {}, order = [];
      for (var i = 0; i < N; i++) {
        if (!st.include(i)) continue;
        var g = st.group(i); if (!groups[g]) { groups[g] = []; order.push(g); }
        groups[g].push(i);
      }
      order.sort(function (a, b2) { return a - b2; });
      var k = Math.max(1, order.length), narrow = W < 640;
      var padX = narrow ? 12 : 28, top = narrow ? 150 : 120, bottom = narrow ? Math.round(H * 0.5) : 112, gap = narrow ? 14 : 30;
      var availW = W - 2 * padX, availH = H - top - bottom;
      var gw = st.single ? Math.min(availW, availH * 1.6) : (availW - gap * (k - 1)) / k;
      var maxN = Math.max.apply(null, order.map(function (g) { return groups[g].length; }).concat([1]));
      var sp = 26;
      while (sp > 2) { var cols = Math.max(1, Math.floor(gw / sp)); if (Math.ceil(maxN / cols) * sp <= availH) break; sp -= 0.25; }
      cols = Math.max(1, Math.floor(gw / sp));
      var r = Math.max(1, sp * 0.36), labelData = [];
      var x0 = st.single ? (W - gw) / 2 : padX;
      order.forEach(function (g, gi) {
        var ids = groups[g];
        ids.sort(function (a, b2) { return st.order(a) - st.order(b2) || a - b2; });
        var gx = x0 + gi * (gw + gap), used = Math.min(cols, ids.length) * sp, left = gx + (gw - used) / 2;
        var rows = Math.ceil(ids.length / cols);
        ids.forEach(function (id, j) {
          var row = Math.floor(j / cols), col = j % cols;
          X1[id] = left + col * sp + sp / 2; Y1[id] = H - bottom - row * sp - sp / 2; R1[id] = r;
          var c = st.color ? st.color(id) : gradAt((X1[id] - left) / Math.max(1, used));
          C1[id * 4] = c[0]; C1[id * 4 + 1] = c[1]; C1[id * 4 + 2] = c[2]; C1[id * 4 + 3] = st.alpha(id);
          delay[id] = (j / Math.max(1, ids.length)) * 420 + gi * 60;
        });
        var lab = st.label(g, ids);
        lab.x = gx + gw / 2; lab.y = H - bottom - rows * sp - 14; lab.key = st.single ? 'all' : 'g' + g; lab.w = gw + gap * 0.8;
        labelData.push(lab);
      });
      for (i = 0; i < N; i++) if (!st.include(i)) { C1[i * 4 + 3] = 0; X1[i] = X[i]; Y1[i] = Y[i]; R1[i] = R[i]; delay[i] = 0; }
      drawLabels(labelData, st);
      if (animate && !reducedMotion) {
        X0.set(X); Y0.set(Y); C0.set(C); R0.set(R);
        if (first) { for (i = 0; i < N; i++) { X0[i] = X1[i]; Y0[i] = Y1[i] + 40; R0[i] = R1[i]; C0[i * 4] = C1[i * 4]; C0[i * 4 + 1] = C1[i * 4 + 1]; C0[i * 4 + 2] = C1[i * 4 + 2]; C0[i * 4 + 3] = 0; } first = false; }
        t0 = performance.now(); if (!anim) { anim = true; requestAnimationFrame(frame); }
      } else { X.set(X1); Y.set(Y1); C.set(C1); R.set(R1); draw(); }
    }
    function ease(t) { return t < 0.5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2; }
    function frame(now) {
      var done = true, dur = 950;
      for (var i = 0; i < N; i++) {
        var p = clamp((now - t0 - delay[i]) / dur, 0, 1); if (p < 1) done = false;
        var e = ease(p);
        X[i] = X0[i] + (X1[i] - X0[i]) * e; Y[i] = Y0[i] + (Y1[i] - Y0[i]) * e; R[i] = R0[i] + (R1[i] - R0[i]) * e;
        for (var c = 0; c < 4; c++) C[i * 4 + c] = C0[i * 4 + c] + (C1[i * 4 + c] - C0[i * 4 + c]) * e;
      }
      draw();
      if (!done && el.isConnected) requestAnimationFrame(frame); else anim = false;
    }
    function draw() {
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
      ctx.clearRect(0, 0, W, H);
      for (var i = 0; i < N; i++) {
        var a = C[i * 4 + 3]; if (a < 0.01) continue;
        ctx.fillStyle = 'rgba(' + (C[i * 4] | 0) + ',' + (C[i * 4 + 1] | 0) + ',' + (C[i * 4 + 2] | 0) + ',' + a.toFixed(3) + ')';
        ctx.beginPath(); ctx.arc(X[i], Y[i], R[i], 0, 6.2832); ctx.fill();
      }
      if (hover >= 0 && C[hover * 4 + 3] > 0.01) {
        ctx.strokeStyle = root.getAttribute('data-theme') === 'dark' ? '#fff' : '#1d1d1f'; ctx.lineWidth = 2;
        ctx.beginPath(); ctx.arc(X[hover], Y[hover], R[hover] + 3, 0, 6.2832); ctx.stroke();
      }
    }
    var labelEls = {};
    function drawLabels(list, st) {
      var seen = {};
      list.forEach(function (l) {
        var e = labelEls[l.key];
        if (!e) { e = labelEls[l.key] = h('div', { 'class': 'ls-j-label' }, h('b'), h('span')); labels.appendChild(e); }
        seen[l.key] = 1;
        e.firstChild.textContent = l.title; e.lastChild.textContent = l.sub || '';
        e.firstChild.style.color = l.color || '';
        e.classList.toggle('ls-j-label-big', !!st.single);
        e.style.width = st.single ? '' : Math.max(64, l.w).toFixed(0) + 'px';
        e.style.transform = 'translate(-50%, -100%) translate(' + l.x.toFixed(0) + 'px,' + l.y.toFixed(0) + 'px)';
        e.style.opacity = 1;
      });
      Object.keys(labelEls).forEach(function (k) { if (!seen[k]) labelEls[k].style.opacity = 0; });
      clear(leg);
      if (st.legend) leg.appendChild(legend(st.legend));
    }

    // step texts (re-written when filters change)
    function writeSteps() {
      var itt = cohort('itt');
      stepEls.forEach(function (box, i) {
        var key = steps[i].key, c = clear(box.firstChild), n = nFiltered();
        var add = function (kicker, title, html) {
          c.appendChild(h('p', { 'class': 'ls-kicker' }, kicker)); c.appendChild(h('h3', null, title)); c.appendChild(h('p', { html: html }));
        };
        if (key === 'all') add('Step 1', hasFilters() ? fmt.int(n) + ' patients in your selection' : 'Meet the ' + fmt.int(D.N) + ' patients',
          'Each dot is one person who took part in study ' + b(D.meta.study_id || '') + (D.nCountries ? ', across ' + b(D.nCountries) + ' countries' : '') +
          '. Behind every number on this page are people like them. (The colours here are only decoration; in the next steps they mean something.)');
        if (key === 'arms') {
          if (D.plannedArms.length < 2) add('Step 2', 'One treatment', 'Every patient received ' + listText(itt.arms.map(armB)) + '. With no comparison group, results describe this treatment on its own.');
          else add('Step 2', 'Assigned to ' + plural(itt.arms.length, 'group'),
            'Patients were assigned at random' + (D.profile && D.profile.allocation ? ', in a ' + esc(D.profile.allocation) + ' ratio,' : '') +
            ' to ' + listText(itt.arms.map(armB)) + '. Randomisation makes the groups comparable, so differences in outcomes can be attributed to the treatment.');
        }
        if (key === 'who') {
          var v = D.vars[who.attr];
          add('Step 3', 'Balanced by design', 'Within each group, the mix of ' + b(lc(v.label)) + ' is similar. Try another characteristic:');
          c.appendChild(h('div', { 'class': 'ls-chips' }, subgroupVars.map(function (code) {
            return h('button', { type: 'button', 'class': 'ls-chip' + (code === who.attr ? ' on' : ''), onclick: function () { who.attr = code; writeSteps(); layout(true); } }, D.vars[code].label);
          })));
        }
        if (key === 'response') {
          var rs = rspByArm(rp.code, itt).filter(function (q) { return q.n; }).sort(function (a, b2) { return b2.ci.p - a.ci.p; });
          add('Step ' + (i + 1), 'How patients responded', rs.length ? esc(rp.journey || 'Green dots are patients whose disease shrank or disappeared (' + lc(rp.name) + ')') + '. ' +
            armB(rs[0].arm) + ' had the most responders: ' + b(fmt.pct(rs[0].ci.p)) + (function () {
              var cmp = rs.filter(function (q) { return q.arm === state.ref && q.arm !== rs[0].arm; })[0] || (rs.length > 1 ? rs[rs.length - 1] : null);
              return cmp ? ', versus ' + b(fmt.pct(cmp.ci.p)) + ' on ' + armB(cmp.arm) : '';
            })() + '.' : 'No response data in this selection.');
        }
        if (key === 'event') {
          var by = tteByArm(prim.code, itt);
          add('Step ' + (i + 1), prim.text.name, 'Faded dots are patients who ' + esc(prim.text.died) + ' during the study. ' +
            listText(by.map(function (q) { return armB(q.arm) + ' ' + fmt.pct(q.fit.events / Math.max(1, q.fit.n)); })) + '.');
        }
        if (key === 'safety') add('Step ' + (i + 1), 'Side effects, by severity', D.ae.severity ?
          'Each dot is coloured by the most severe adverse event that patient had, from mild (yellow) to severe (orange). Grey means none was reported.' :
          'Each dot is coloured by the worst adverse event that patient had, from mild (grade 1, yellow) to fatal (grade 5, dark red). Grey means none was reported.');
      });
    }

    // interaction
    function pick(e) {
      var r = canvas.getBoundingClientRect(), mx = e.clientX - r.left, my = e.clientY - r.top, best = -1, bd = 1e9;
      for (var i = 0; i < N; i++) {
        if (C[i * 4 + 3] < 0.05) continue;
        var dx = X[i] - mx, dy = Y[i] - my, d = dx * dx + dy * dy;
        if (d < bd) { bd = d; best = i; }
      }
      return best >= 0 && bd <= Math.pow(R[best] + 4, 2) ? best : -1;
    }
    canvas.addEventListener('mousemove', function (e) {
      var p = pick(e);
      if (p !== hover) { hover = p; if (!anim) draw(); }
      canvas.style.cursor = p >= 0 ? 'pointer' : 'default';
      if (p >= 0) showTip(patientTip(p), e.clientX, e.clientY); else hideTip();
    });
    canvas.addEventListener('mouseleave', function () { hover = -1; hideTip(); if (!anim) draw(); });
    canvas.addEventListener('click', function (e) { var p = pick(e); if (p >= 0) openPatient(p); });

    // active step = last card whose top passed 60% of the viewport (step 1 before that)
    var rafId = 0;
    function pickStep() {
      rafId = 0;
      var r = el.getBoundingClientRect();
      if (r.bottom < 0 || r.top > window.innerHeight) return;
      var mobile = window.innerWidth <= 900, lim = window.innerHeight * (mobile ? 0.8 : 0.72), k = 0;
      stepEls.forEach(function (s2, j) { if ((mobile ? s2 : s2.firstChild).getBoundingClientRect().top < lim) k = j; });
      stepEls.forEach(function (s2, j) { s2.classList.toggle('on', j === k); });
      if (k !== current) { current = k; layout(true); }
    }
    var onStepScroll = function () { if (!rafId) rafId = requestAnimationFrame(pickStep); };
    window.addEventListener('scroll', onStepScroll, { passive: true });
    cleanups.push(function () { window.removeEventListener('scroll', onStepScroll); });
    stepEls[0].classList.add('on');

    if (window.ResizeObserver) {
      var ro = new ResizeObserver(debounce(resize, 80)); ro.observe(stage);
      cleanups.push(function () { ro.disconnect(); });
    }
    view(el, function () { writeSteps(); if (!W) resize(); layout(true); });
    el.__relayout = function () { layout(false); };
    return el;
  }

  function patientTip(i) {
    var parts = [], sexV = D.role('sex'), ageV = D.role('age'), ctry = D.role('country');
    if (sexV && sexV.values[i] != null) parts.push(sexV.display[sexV.values[i]]);
    if (ageV && ageV.values[i] != null) parts.push(ageV.values[i] + ' years');
    if (ctry && ctry.values[i] != null) parts.push(ctry.display[ctry.values[i]]);
    var html = '<div class="ls-tip-title">' + esc(shortId(D.ids[i])) + '</div><div class="ls-tip-sub">' + esc(parts.join(' \u00b7 ')) + '</div>';
    html += tipRow(armColor(D.arm[i]), 'Treatment', armName(D.arm[i]));
    var rp = D.rspBy[D.primaryRSP]; if (rp && rp.values[i] != null) html += tipRow(rp.colors[rp.values[i]], 'Response', rp.display[rp.values[i]]);
    if (D.ae) html += tipRow(GRADE_COLORS[Math.min(5, D.ae.maxGrade[i])], 'Adverse events', D.ae.count[i] ? D.ae.count[i] + (D.ae.maxGrade[i] ? ' (worst: ' + gradeLabel(D.ae.maxGrade[i]).toLowerCase() + ')' : '') : 'none');
    return html + '<div class="ls-tip-foot">Click for the full record</div>';
  }
  function shortId(id) { var m = /([A-Za-z0-9]+)$/.exec(String(id)); return 'Patient ' + (m ? m[1] : id); }

  // Who took part ---------------------------------------------------------------
  function buildPopulation() {
    var sec = section('ls-population', 'Who took part', 'The people behind the data.', '');
    var grid = sec.body, ageV = D.role('age'), sexV = D.role('sex'), ctry = D.role('country'), status = D.role('status');
    var cards = [];
    if (ageV) {
      var pyr = card({ span: ctry ? 7 : 12, title: 'Age and sex', sub: 'Number of patients in each age band.' });
      grid.appendChild(pyr);
      view(pyr, function () { renderPyramid(pyr); });
    }
    if (ctry) {
      var cc = card({ span: ageV ? 5 : 12, title: 'Where they came from', sub: 'Patients by country.' });
      grid.appendChild(cc);
      view(cc, function () { renderCountries(cc, ctry); });
    }
    var bal = D.plannedArms.length > 1 ? card({ span: 12, title: 'Comparable groups', sub: 'The make-up of each treatment group. Similar bars mean a fair comparison.', kicker: 'Baseline characteristics' }) :
      card({ span: 12, title: 'Baseline characteristics', sub: 'The make-up of the study population at the start.', kicker: 'Who they were' });
    grid.appendChild(bal);
    view(bal, function () { renderBalance(bal); });
    if (status) {
      var flow = card({ span: 12, title: 'Where patients are now', sub: 'From treatment group to study status and, for those who left, the reason.', kicker: 'Patient flow' });
      grid.appendChild(flow);
      view(flow, function () { renderFlow(flow, status); });
    }
    var note = noteCard('population'); if (note) grid.appendChild(note);
    view(sec.lead, function () {
      var m = mask(), n = nFiltered(), ages = ageV ? ageV.values.filter(function (v, i) { return m[i] && v != null; }) : [];
      var sm = summary(ages), fem = sexV ? sexV.levels.indexOf('F') : -1, nf = 0;
      for (var i = 0; i < D.N; i++) if (m[i] && fem >= 0 && sexV.values[i] === fem) nf++;
      sec.lead.innerHTML = b(fmt.int(n)) + ' patients' + (sm.n ? ', aged ' + b(fmt.num(sm.min, 0)) + ' to ' + b(fmt.num(sm.max, 0)) + ' (median ' + b(fmt.num(sm.median, 0)) + ')' : '') +
        (fem >= 0 && n ? '. ' + b(fmt.pct(nf / n)) + ' are women' : '') + '.';
    });
    return sec;
  }
  function renderPyramid(c) {
    var ageV = D.role('age'), sexV = D.role('sex'), m = mask(), body = clear(c.body);
    var ages = []; for (var i = 0; i < D.N; i++) if (m[i] && ageV.values[i] != null) ages.push(ageV.values[i]);
    if (!ages.length) { body.appendChild(h('div', { 'class': 'ls-empty' }, 'No patients in this selection.')); return; }
    var lo = Math.floor(Math.min.apply(null, ages) / 5) * 5, hi = Math.floor(Math.max.apply(null, ages) / 5) * 5;
    var bins = []; for (var a = hi; a >= lo; a -= 5) bins.push(a);
    var F = sexV ? sexV.levels.indexOf('F') : -1, M = sexV ? sexV.levels.indexOf('M') : -1, twoSided = F >= 0 && M >= 0;
    var cnt = bins.map(function () { return [0, 0]; }), other = 0;
    for (i = 0; i < D.N; i++) {
      if (!m[i] || ageV.values[i] == null) continue;
      var bi = bins.indexOf(Math.floor(ageV.values[i] / 5) * 5), sx = sexV ? sexV.values[i] : null;
      if (!twoSided) cnt[bi][0]++; else if (sx === F) cnt[bi][0]++; else if (sx === M) cnt[bi][1]++; else other++;
    }
    var max = Math.max.apply(null, cnt.map(function (x) { return Math.max(x[0], x[1]); }).concat([1]));
    var rows = h('div', { 'class': 'ls-pyramid' + (twoSided ? '' : ' ls-pyramid-one') });
    if (twoSided) rows.appendChild(h('div', { 'class': 'ls-pyr-row ls-pyr-head' }, h('span', { 'class': 'ls-pyr-f' }, 'Women'), h('span'), h('span', { 'class': 'ls-pyr-m' }, 'Men')));
    bins.forEach(function (bn, k) {
      var bar = function (v, side) {
        return h('div', { 'class': 'ls-pyr-side ls-pyr-' + side },
          morph(h('span', { 'class': 'ls-pyr-bar' }), 'pyr|' + side + '|' + bn, { width: (100 * v / max) + '%' }), h('em', null, v ? fmt.int(v) : ''));
      };
      rows.appendChild(h('div', { 'class': 'ls-pyr-row', title: bn + '\u2013' + (bn + 4) + ' years' },
        twoSided ? bar(cnt[k][0], 'f') : null, h('span', { 'class': 'ls-pyr-age' }, bn + '\u2013' + (bn + 4)), bar(twoSided ? cnt[k][1] : cnt[k][0], twoSided ? 'm' : 'all')));
    });
    body.appendChild(rows);
    var sm = summary(ages);
    setInsight(c.insight, 'Median age ' + b(fmt.num(sm.median, 0)) + ' years (middle half between ' + fmt.num(sm.q1, 0) + ' and ' + fmt.num(sm.q3, 0) + ').' +
      (other ? ' ' + plural(other, 'patient') + ' with another or unknown sex not shown.' : ''));
  }
  function renderCountries(c, ctry) {
    var m = mask(), body = clear(c.body), cnt = {}, n = 0;
    for (var i = 0; i < D.N; i++) if (m[i] && ctry.values[i] != null) { cnt[ctry.values[i]] = (cnt[ctry.values[i]] || 0) + 1; n++; }
    var keys = Object.keys(cnt).sort(function (a, b2) { return cnt[b2] - cnt[a]; });
    var max = keys.length ? cnt[keys[0]] : 1, shown = keys.slice(0, 10), rest = keys.slice(10);
    var list = h('div', { 'class': 'ls-countries' });
    shown.forEach(function (k) {
      var code = ctry.levels[k], iso = COUNTRIES[code];
      list.appendChild(h('button', { type: 'button', 'class': 'ls-country', title: 'Show only patients from ' + ctry.display[k], onclick: function () { toggleCatFilter(ctry.code, +k); } },
        h('span', { 'class': 'ls-flag' }, iso ? flag(iso[1]) : '\u25CF'), h('span', { 'class': 'ls-country-name' }, ctry.display[k]),
        h('span', { 'class': 'ls-country-track' }, morph(h('span'), 'cty|' + k, { width: (100 * cnt[k] / max) + '%' })),
        h('span', { 'class': 'ls-country-n' }, fmt.int(cnt[k]))));
    });
    if (rest.length) list.appendChild(h('p', { 'class': 'ls-muted' }, '+ ' + plural(rest.length, 'more country', 'more countries') + ' (' + fmt.int(sum(rest.map(function (k) { return cnt[k]; }))) + ' patients)'));
    body.appendChild(list);
    setInsight(c.insight, keys.length ? b(fmt.pct(cnt[keys[0]] / n)) + ' of patients came from ' + b(ctry.display[keys[0]]) + '. Click a country to focus on it.' : '');
  }
  function renderBalance(c) {
    var body = clear(c.body), co = cohort('itt'), vars = arr(D.meta.subgroups).concat(['AGE', 'BMRKR1']).filter(function (v, i, a) { return D.vars[v] && a.indexOf(v) === i; });
    if (!co.n) { body.appendChild(h('div', { 'class': 'ls-empty' }, 'No patients in this selection.')); return; }
    var table = h('div', { 'class': 'ls-balance', style: { '--cols': co.arms.length } });
    table.appendChild(h('div', { 'class': 'ls-bal-row ls-bal-head' }, h('span'), co.arms.map(function (a) {
      return h('span', { 'class': 'ls-bal-arm' }, h('i', { style: { background: armColor(a) } }), armName(a), h('em', null, 'n = ' + fmt.int(co.byArm[a].length)));
    })));
    var worst = null;
    vars.forEach(function (code) {
      var v = D.vars[code];
      if (v.type === 'num') {
        var sums = co.arms.map(function (a) { return summary(co.byArm[a].map(function (i) { return v.values[i]; })); });
        var lo = Math.min.apply(null, sums.map(function (q) { return q.min; })), hi = Math.max.apply(null, sums.map(function (q) { return q.max; }));
        var sc = function (x) { return hi > lo ? 100 * (x - lo) / (hi - lo) : 50; };
        table.appendChild(h('div', { 'class': 'ls-bal-row' }, h('span', { 'class': 'ls-bal-var' }, v.label, h('em', null, 'median (middle half)')),
          co.arms.map(function (a, k) {
            var q = sums[k];
            return h('span', { 'class': 'ls-bal-cell' }, q.n ? [
              h('span', { 'class': 'ls-box' }, h('span', { 'class': 'ls-box-whisk', style: { left: sc(q.min) + '%', width: (sc(q.max) - sc(q.min)) + '%' } }),
                h('span', { 'class': 'ls-box-iqr', style: { left: sc(q.q1) + '%', width: Math.max(1, sc(q.q3) - sc(q.q1)) + '%', background: rgba(armColor(a), 0.35), borderColor: armColor(a) } }),
                h('span', { 'class': 'ls-box-med', style: { left: sc(q.median) + '%', background: armColor(a) } })),
              h('span', { 'class': 'ls-bal-num' }, fmt.sig(q.median) + ' (' + fmt.sig(q.q1) + '\u2013' + fmt.sig(q.q3) + ')')] : '\u2013');
          })));
        return;
      }
      var shares = co.arms.map(function (a) {
        var cnt = new Array(v.levels.length).fill(0), n = 0;
        co.byArm[a].forEach(function (i) { var x = v.values[i]; if (x != null) { cnt[x]++; n++; } });
        return { cnt: cnt, n: n };
      });
      // largest between-arm difference in any level, to flag imbalance
      v.levels.forEach(function (l, k) {
        var ps = shares.filter(function (q) { return q.n >= 10; }).map(function (q) { return q.cnt[k] / q.n; });
        if (ps.length > 1) { var d = Math.max.apply(null, ps) - Math.min.apply(null, ps); if (!worst || d > worst.d) worst = { d: d, v: v, k: k }; }
      });
      var used = v.levels.map(function (l, k) { return shares.some(function (q) { return q.cnt[k] > 0; }); });
      table.appendChild(h('div', { 'class': 'ls-bal-row' }, h('span', { 'class': 'ls-bal-var' }, v.label),
        shares.map(function (q, qi) {
          return h('span', { 'class': 'ls-bal-cell' }, h('span', { 'class': 'ls-stack' }, v.levels.map(function (l, k) {
            if (!q.cnt[k]) return null;
            var p = q.cnt[k] / q.n;
            var seg = morph(h('span', { 'class': 'ls-stack-seg', style: { background: CAT_PALETTE[k % CAT_PALETTE.length] } }, p > 0.14 ? fmt.pct(p) : ''), 'bal|' + code + '|' + co.arms[qi] + '|' + k, { width: (100 * p) + '%' });
            hoverTip(seg, function () { return '<div class="ls-tip-title">' + esc(v.display[k]) + '</div>' + tipRow(CAT_PALETTE[k % CAT_PALETTE.length], 'Patients', fmt.int(q.cnt[k]) + ' of ' + fmt.int(q.n) + ' (' + fmt.pct(p, 1) + ')'); });
            return seg;
          })));
        })));
      table.appendChild(h('div', { 'class': 'ls-bal-legend' }, h('span'), legend(v.levels.map(function (l, k) {
        return used[k] ? { color: CAT_PALETTE[k % CAT_PALETTE.length], label: v.display[k] } : null;
      }).filter(Boolean))));
    });
    body.appendChild(table);
    setInsight(c.insight, worst && co.arms.length > 1 ? (worst.d < 0.1 ? 'The groups are well balanced: no characteristic differs by more than ' + b(fmt.pct(Math.max(worst.d, 0.01))) + ' between groups.' :
      'Largest difference: ' + b(worst.v.display[worst.k]) + ' (' + esc(lc(worst.v.label)) + ') varies by ' + b(fmt.pct(worst.d)) + ' between groups' +
      (hasFilters() ? ' \u2014 small selections naturally vary more.' : '.')) : '');
  }
  function renderFlow(c, status) {
    var co = cohort('itt'), reason = D.role('reason');
    var stColors = { COMPLETED: '#30D158', ONGOING: '#0A84FF', DISCONTINUED: '#FF9F0A' };
    var armNodes = co.arms.map(function (a) { return { id: 'a' + a, label: armName(a), value: co.byArm[a].length, color: armColor(a) }; });
    var stCount = {}, links = {}, rCount = {}, rLinks = {};
    co.idx.forEach(function (i) {
      var st = status.values[i]; if (st == null) st = -1;
      stCount[st] = (stCount[st] || 0) + 1;
      var key = 'a' + co.group[i] + '>s' + st; links[key] = (links[key] || 0) + 1;
      if (reason && reason.values[i] != null && st >= 0 && /DISCONT/i.test(status.levels[st])) {
        var rs = reason.values[i]; rCount[rs] = (rCount[rs] || 0) + 1;
        var k2 = 's' + st + '>r' + rs; rLinks[k2] = (rLinks[k2] || 0) + 1;
      }
    });
    var stNodes = Object.keys(stCount).sort(function (a, b2) { return a - b2; }).map(function (k) {
      var lv = k >= 0 ? status.levels[k] : null;
      return { id: 's' + k, label: lv ? status.display[k] : 'Unknown', value: stCount[k], color: stColors[String(lv).toUpperCase()] || '#8E8E93' };
    });
    var rKeys = Object.keys(rCount).sort(function (a, b2) { return rCount[b2] - rCount[a]; });
    var rNodes = rKeys.map(function (k, j) { return { id: 'r' + k, label: reason.display[k], value: rCount[k], color: ['#FF9F0A', '#FF375F', '#BF5AF2', '#5E5CE6', '#64D2FF', '#AC8E68', '#8E8E93'][j % 7] }; });
    var allLinks = Object.keys(links).map(function (k) {
      var p = k.split('>'); return { from: p[0], to: p[1], value: links[k], color: rgba(armColor(+p[0].slice(1)), 0.32) };
    }).concat(Object.keys(rLinks).map(function (k) {
      var p = k.split('>'); return { from: p[0], to: p[1], value: rLinks[k], color: rgba('#FF9F0A', 0.28) };
    }));
    var cols = rNodes.length ? [armNodes, stNodes, rNodes] : [armNodes, stNodes];
    sankey(clear(c.body), { columns: cols, links: allLinks, height: Math.max(300, Math.min(460, 34 * Math.max(armNodes.length, rNodes.length) + 120)), label: 'Patient flow' });
    var disc = stNodes.filter(function (nd) { return /discontinued/i.test(nd.label); })[0];
    setInsight(c.insight, disc && co.n ? b(fmt.pct(disc.value / co.n)) + ' of patients left the study early' +
      (rNodes.length ? '; the most common reason was ' + b(lc(rNodes[0].label)) + ' (' + fmt.int(rNodes[0].value) + ').' : '.') : '');
  }

  // Did it work? -----------------------------------------------------------------
  var kmOpts = { ci: false, cens: true };
  function buildEfficacy() {
    if (!D.tte.length && !D.rsp.length && !D.qs.length) return null;
    var sec = section('ls-efficacy', 'Efficacy', 'Did it work?', '', 'ls-alt');
    var grid = sec.body;
    var ctrlSlot = h('div', { 'class': 'ls-section-controls' });
    sec.querySelector('.ls-head').appendChild(ctrlSlot);
    if (D.tte.length) {
      var km = card({ span: 8, title: 'Survival over time', kicker: 'Kaplan\u2013Meier curve', cls: 'ls-card-km', sub: ' ',
        controls: controlRow(
          toggle('Confidence bands', kmOpts.ci, function (v) { kmOpts.ci = v; refresh(km.__v); }),
          toggle('Censoring marks', kmOpts.cens, function (v) { kmOpts.cens = v; refresh(km.__v); })) });
      var side = h('div', { 'class': 'ls-card span-4 ls-verdicts' });
      grid.appendChild(km); grid.appendChild(reveal(side, 120));
      km.__v = view(km, function () { renderKM(km, side); });
      var fp = D.plannedArms.length < 2 ? null : card({ span: 12, title: 'Is the effect consistent?', kicker: 'Subgroups',
        sub: 'Hazard ratio in each subgroup. Left of the line favours the treatment. Click a row to focus the whole page on that subgroup.' });
      if (fp) { grid.appendChild(fp); view(fp, function () { renderForest(fp); }); }
    }
    if (D.rsp.length) {
      var rc = card({ span: D.qs.length ? 7 : 12, title: 'How patients responded', kicker: 'Response',
        sub: 'Each patient\u2019s best response, from complete response (no detectable disease) to progressive disease (disease grew). Green means the treatment worked.' });
      grid.appendChild(rc);
      view(rc, function () { renderResponse(rc); });
    }
    if (D.qs.length) {
      var qc = card({ span: D.rsp.length ? 5 : 12, title: 'How patients felt', kicker: 'Quality of life',
        sub: 'Average change in questionnaire scores since the start of treatment (0 = no change), with 95% confidence intervals.' });
      grid.appendChild(qc);
      overTime(qc, D.qs, { mode: 'chg', population: 'itt', lockMode: true, compact: true });
    }
    var note = noteCard('efficacy'); if (note) grid.appendChild(note);
    view(ctrlSlot, function () {
      clear(ctrlSlot);
      if (D.tte.length > 1) ctrlSlot.appendChild(segmented(D.tte.map(function (p) { return { value: p.code, label: p.text.short }; }), state.endpoint, function (v) { setState({ endpoint: v }); }, { 'aria-label': 'Endpoint' }));
      var cp = comparisonPicker(); if (cp) ctrlSlot.appendChild(cp);
      var itt = cohort('itt'), ep = D.tteBy[state.endpoint];
      if (ep && state.focus !== state.ref) {
        var v = verdict(compareTTE(state.endpoint, itt, state.focus, state.ref), ep.text);
        sec.lead.innerHTML = 'On ' + esc(lc(ep.text.name)) + ': ' + armB(state.focus) + ' vs ' + armB(state.ref) + ' \u2014 ' +
          '<span class="tone-' + v.tone + '">' + esc(v.head.charAt(0).toLowerCase() + v.head.slice(1)) + '</span>. Intent-to-treat population' + (hasFilters() ? ', your selection' : '') + '.';
      } else sec.lead.textContent = D.plannedArms.length < 2 ? 'A single-arm study: outcomes of everyone treated, without a comparison group.' :
        'Intent-to-treat population: all randomised patients, analysed in the group they were assigned to.';
    });
    return sec;
  }
  function renderKM(c, side) {
    var itt = cohort('itt'), p = D.tteBy[state.endpoint], by = tteByArm(state.endpoint, itt);
    c.querySelector('h3').textContent = p.text.name;
    c.querySelector('.ls-card-sub').textContent = 'Each line shows the share of patients ' + lc(p.text.alive) + ' over time; every step down is a patient who ' +
      p.text.died + '. Higher lines are better.';
    kmChart(c.body, { curves: by, showCI: kmOpts.ci, showCens: kmOpts.cens, xLabel: 'Months since the start of the study', yLabel: p.text.alive, label: p.text.name });
    clear(side);
    side.appendChild(h('p', { 'class': 'ls-kicker' }, 'The verdict'));
    var cmps = comparisonArms(itt).filter(function (a) { return itt.arms.indexOf(state.ref) >= 0; });
    if (!cmps.length) {
      side.appendChild(h('p', { 'class': 'ls-muted' }, D.plannedArms.length < 2 ? 'This is a single-arm study, so there is no comparison group. Median ' +
        lc(p.text.short) + ': ' : 'Select a comparator group that is present in the selection.'));
      if (D.plannedArms.length < 2) by.forEach(function (q) {
        side.appendChild(h('div', { 'class': 'ls-verdict' }, h('p', { 'class': 'ls-verdict-vs', html: armB(q.arm) }),
          h('p', { 'class': 'ls-verdict-head' }, q.fit.median != null ? fmt.num(q.fit.median) + ' months' : 'Not reached'),
          h('p', { 'class': 'ls-verdict-sub' }, q.fit.median != null && q.fit.medianLo != null ? '95% CI ' + fmt.num(q.fit.medianLo) + '\u2013' + (q.fit.medianHi != null ? fmt.num(q.fit.medianHi) : 'NR') : ''),
          h('dl', { 'class': 'ls-verdict-stats' }, h('div', null, h('dt', null, 'Patients with event'), h('dd', null, q.fit.events + '/' + q.fit.n)))));
      });
    }
    cmps.forEach(function (a) {
      var res = compareTTE(state.endpoint, itt, a, state.ref), v = verdict(res, p.text);
      var med = function (arm) { var q = by.filter(function (x) { return x.arm === arm; })[0]; return q && q.fit.median != null ? fmt.num(q.fit.median) : 'NR'; };
      side.appendChild(h('div', { 'class': 'ls-verdict tone-' + v.tone + (a === state.focus ? ' ls-verdict-focus' : '') },
        h('p', { 'class': 'ls-verdict-vs', html: armB(a) + ' <span>vs</span> ' + armB(state.ref) }),
        h('p', { 'class': 'ls-verdict-head' }, v.head),
        hrGauge(res.cox, armName(a), armName(state.ref), a + '|' + state.ref + '|' + state.endpoint),
        h('p', { 'class': 'ls-verdict-sub' }, v.sub),
        h('dl', { 'class': 'ls-verdict-stats' },
          h('div', null, h('dt', null, 'Median, months'), h('dd', null, med(a) + ' vs ' + med(state.ref))),
          h('div', null, h('dt', null, 'Patients with event'), h('dd', null, res.ev[0] + '/' + res.n[0] + ' vs ' + res.ev[1] + '/' + res.n[1])),
          h('div', null, h('dt', null, 'Log-rank test'), h('dd', null, res.lr ? fmt.p(res.lr.p) : '\u2013')))));
    });
    side.appendChild(explain('What do these numbers mean?', [
      '<b>Hazard ratio</b> compares the risk of ' + esc(p.text.event) + ' at any moment between two groups. 0.70 means 30% lower risk; 1.00 means no difference; 1.25 means 25% higher risk.',
      '<b>95% confidence interval</b> is the range of values compatible with the data. If it includes 1.00, the study cannot rule out that there is no difference.',
      '<b>Median</b> is the time by which half of the patients had ' + esc(p.text.died.replace(/^had /, '')) + '. "NR" means fewer than half had, so it is not reached yet.']));
    var best = by.filter(function (q) { return q.fit.median != null; }).sort(function (x, y) { return y.fit.median - x.fit.median; });
    var tm = Math.min.apply(null, by.map(function (q) { return q.fit.tmax; }));
    var t12 = tm >= 12 ? 12 : Math.round(tm / 2);
    setInsight(c.insight, by.length ? 'After ' + b(t12 + ' months') + ', ' + listText(by.map(function (q) { return armB(q.arm) + ' ' + b(fmt.pct(q.fit.at(t12).s)); })) +
      ' of patients were ' + esc(lc(p.text.alive)) + '. Hover over the chart to read any time point.' : '');
  }
  function renderForest(c) {
    var itt = cohort('itt'), code = state.endpoint, arm = state.focus, ref = state.ref, body = clear(c.body);
    if (arm === ref || !itt.byArm[arm] || !itt.byArm[ref]) { body.appendChild(h('div', { 'class': 'ls-empty' }, 'Choose two groups that are both present in the selection.')); setInsight(c.insight, ''); return; }
    c.querySelector('.ls-card-sub').innerHTML = 'Hazard ratio of ' + armB(arm) + ' vs ' + armB(ref) + ' in each subgroup. Left of the line favours ' + armB(arm) + '. Click a row to focus the whole page on that subgroup.';
    var rows = [{ label: 'All patients', res: compareTTE(code, itt, arm, ref), all: true }];
    arr(D.meta.subgroups).forEach(function (vc) {
      var v = D.vars[vc]; if (!v || v.type !== 'cat' || state.filters[vc]) return;
      rows.push({ header: v.label });
      v.levels.forEach(function (l, k) {
        var res = compareTTE(code, itt, arm, ref, function (i) { return v.values[i] === k; });
        if (res.n[0] + res.n[1] < 5) return;
        rows.push({ label: v.display[k], res: res, code: vc, level: k });
      });
    });
    var cis = rows.filter(function (r) { return r.res && r.res.cox; }).map(function (r) { return r.res.cox; });
    var lo = Math.max(0.05, Math.min.apply(null, cis.map(function (x) { return x.lo; }).concat([0.5])));
    var hi = Math.min(20, Math.max.apply(null, cis.map(function (x) { return x.hi; }).concat([2])));
    var L0 = Math.log(lo) - 0.1, L1 = Math.log(hi) + 0.1, pos = function (v) { return clamp((Math.log(v) - L0) / (L1 - L0), 0, 1) * 100; };
    var maxN = Math.max.apply(null, rows.filter(function (r) { return r.res; }).map(function (r) { return r.res.n[0] + r.res.n[1]; }));
    var table = h('div', { 'class': 'ls-forest' });
    var axisTicks = [0.1, 0.25, 0.5, 1, 2, 4, 10].filter(function (t) { return t >= Math.exp(L0) && t <= Math.exp(L1); });
    table.appendChild(h('div', { 'class': 'ls-fr ls-fr-head' }, h('span', null, 'Subgroup'), h('span', { 'class': 'ls-fr-n' }, 'Patients'),
      h('span', { 'class': 'ls-fr-plot' }, h('span', { 'class': 'ls-fr-fav' }, h('b', null, '\u2190 ' + armName(arm) + ' better'), h('b', null, armName(ref) + ' better \u2192'))),
      h('span', { 'class': 'ls-fr-hr' }, 'HR (95% CI)')));
    var better = 0, worse = 0, total = 0;
    rows.forEach(function (r) {
      if (r.header) { table.appendChild(h('div', { 'class': 'ls-fr ls-fr-group' }, h('span', null, r.header))); return; }
      var x = r.res.cox, active = r.code && state.filters[r.code];
      if (x && !r.all) { total++; if (x.hr < 1) better++; else worse++; }
      var plot = h('span', { 'class': 'ls-fr-plot' }, h('span', { 'class': 'ls-fr-one', style: { left: pos(1) + '%' } }),
        x ? morph(h('span', { 'class': 'ls-fr-ci' }), 'frci|' + (r.code || 'all') + '|' + r.level, { left: pos(x.lo) + '%', width: (pos(x.hi) - pos(x.lo)) + '%' }) : null,
        x ? morph(h('span', { 'class': 'ls-fr-dot' + (r.all ? ' ls-fr-diamond' : ''), style: { '--s': (8 + 10 * Math.sqrt((r.res.n[0] + r.res.n[1]) / maxN)) + 'px' } }), 'frd|' + (r.code || 'all') + '|' + r.level, { left: pos(x.hr) + '%' }) : null);
      var row = h(r.all ? 'div' : 'button', { type: r.all ? null : 'button', 'class': 'ls-fr' + (r.all ? ' ls-fr-all' : '') + (active ? ' on' : ''),
        onclick: r.all ? null : function () { toggleCatFilter(r.code, r.level); },
        title: r.all ? null : 'Focus the page on: ' + r.label },
        h('span', { 'class': 'ls-fr-label' }, r.label),
        h('span', { 'class': 'ls-fr-n' }, fmt.int(r.res.n[0]) + ' / ' + fmt.int(r.res.n[1])),
        plot,
        h('span', { 'class': 'ls-fr-hr' }, x ? x.hr.toFixed(2) + ' (' + x.lo.toFixed(2) + '\u2013' + x.hi.toFixed(2) + ')' : 'too few events'));
      table.appendChild(row);
    });
    table.appendChild(h('div', { 'class': 'ls-fr ls-fr-axis' }, h('span'), h('span'), h('span', { 'class': 'ls-fr-plot' }, axisTicks.map(function (t) {
      return h('em', { style: { left: pos(t) + '%' } }, String(t));
    })), h('span')));
    body.appendChild(table);
    setInsight(c.insight, total ? 'The estimate favours ' + armB(arm) + ' in ' + b(better + ' of ' + total) + ' subgroups. Subgroups are small, so wide intervals are expected \u2014 look for consistency rather than single results.' : '');
  }
  function renderResponse(c) {
    var itt = cohort('itt'), body = clear(c.body);
    if (D.rsp.length > 1) {
      var ctl = c.querySelector('.ls-card-head .ls-controls');
      if (!ctl) c.querySelector('.ls-card-head').appendChild(controlRow(select(D.rsp.map(function (p) { return { value: p.code, label: p.name }; }), state.rsp, function (v) { setState({ rsp: v }); })));
    }
    var p = D.rspBy[state.rsp], rs = rspByArm(state.rsp, itt);
    c.querySelector('h3').textContent = p.title || p.name;
    c.querySelector('.ls-kicker').textContent = p.title ? p.name : 'Response';
    if (p.sub) c.querySelector('.ls-card-sub').textContent = p.sub;
    var list = h('div', { 'class': 'ls-rsp' });
    rs.forEach(function (q) {
      list.appendChild(h('div', { 'class': 'ls-rsp-row' },
        h('div', { 'class': 'ls-rsp-label' }, h('b', { style: { color: armColor(q.arm) } }, armName(q.arm)), h('span', null, 'n = ' + fmt.int(q.n))),
        h('div', { 'class': 'ls-rsp-bar' }, p.cats.map(function (cat, k) {
          if (!q.counts[k]) return null;
          var share = q.counts[k] / q.n;
          var seg = morph(h('span', { 'class': 'ls-rsp-seg' + (p.isResp[k] ? ' ls-rsp-yes' : ''), style: { background: p.colors[k] } }, share > 0.08 ? fmt.pct(share) : ''), 'rsp|' + p.code + '|' + q.arm + '|' + k, { width: (100 * share) + '%' });
          hoverTip(seg, function () { return '<div class="ls-tip-title">' + esc(p.display[k]) + '</div>' + tipRow(p.colors[k], armName(q.arm), fmt.int(q.counts[k]) + ' of ' + fmt.int(q.n) + ' (' + fmt.pct(share, 1) + ')'); });
          return seg;
        })),
        h('div', { 'class': 'ls-rsp-orr' }, h('b', null, fmt.pct(q.ci.p)), h('span', null, 'responded'), h('em', null, q.n ? fmt.pct(q.ci.lo) + '\u2013' + fmt.pct(q.ci.hi) : ''))));
    });
    body.appendChild(list);
    body.appendChild(legend(p.cats.map(function (cat, k) { return { color: p.colors[k], label: p.display[k] }; })));
    var ref = rs.filter(function (q) { return q.arm === state.ref; })[0];
    var diffs = rs.filter(function (q) { return q.arm !== state.ref && ref && q.n && ref.n; }).map(function (q) {
      var d = newcombe(q.x, q.n, ref.x, ref.n);
      return armB(q.arm) + ' ' + b(fmt.pp(d.d) + ' points') + ' (95% CI ' + fmt.pp(d.lo) + ' to ' + fmt.pp(d.hi) + ')';
    });
    setInsight(c.insight, diffs.length ? 'Difference in response rate versus ' + armB(state.ref) + ': ' + listText(diffs) + '. Responders: ' + esc(p.cats.filter(function (c, k) { return p.isResp[k]; }).map(function (c) { return lc(p.display[p.cats.indexOf(c)]); }).join(' or ')) + '.' : '');
  }

  // Was it safe? -----------------------------------------------------------------
  var aeView = { sev: 'all', sort: 'freq', soc: null, all: false };
  function buildSafety() {
    if (!D.ae && !D.meas.length) return null;
    var sec = section('ls-safety', 'Safety', 'Was it safe?', '');
    var grid = sec.body;
    var ctrlSlot = h('div', { 'class': 'ls-section-controls' });
    sec.querySelector('.ls-head').appendChild(ctrlSlot);
    view(ctrlSlot, function () { clear(ctrlSlot); var cp = comparisonPicker(); if (cp) ctrlSlot.appendChild(cp); });
    if (D.ae) {
      var ov = card({ span: 12, title: 'Adverse events at a glance', kicker: 'Overview', sub: 'Share of patients with at least one event of each kind.' });
      grid.appendChild(ov);
      view(ov, function () { renderAEOverview(ov); });
      var sevOpts = [{ value: 'all', label: 'All' }];
      if (D.ae.grade) sevOpts.push({ value: 'g3', label: D.ae.severity ? 'Severe' : 'Grade 3+' });
      if (D.ae.ser) sevOpts.push({ value: 'ser', label: 'Serious' });
      if (D.ae.rel) sevOpts.push({ value: 'rel', label: 'Related' });
      var dp = card({ span: 12, title: 'Which adverse events, and how often?', kicker: 'Adverse events by term',
        sub: 'Left: share of patients who had each event. Right: the difference between the two groups compared, with its 95% confidence interval. Red marks events clearly more frequent on the treatment.',
        controls: controlRow(
          control('Show', segmented(sevOpts, aeView.sev, function (v) { aeView.sev = v; refresh(dp.__v); })),
          control('Sort by', segmented([{ value: 'freq', label: 'Most common' }, { value: 'diff', label: 'Biggest difference' }], aeView.sort, function (v) { aeView.sort = v; refresh(dp.__v); }))) });
      grid.appendChild(dp);
      dp.__v = view(dp, function () { renderAEDots(dp); });
    }
    if (D.meas.length) {
      var mc = card({ span: 12, title: 'Labs and vital signs over time', kicker: 'Measurements',
        sub: 'Average value at each visit with its 95% confidence interval. The green band is the normal range, when known.' });
      grid.appendChild(mc);
      overTime(mc, D.meas, { mode: 'aval', population: 'saf' });
    }
    var note = noteCard('safety'); if (note) grid.appendChild(note);
    view(sec.lead, function () {
      var saf = cohort('saf');
      if (!D.ae) { sec.lead.textContent = 'Safety population: patients who received at least one dose, analysed by the treatment they actually received.'; return; }
      var any = saf.arms.map(function (a) { return aeRate(saf, a, function () { return true; }); });
      var p = any.map(function (x) { return x.p; }).filter(isNum);
      sec.lead.innerHTML = 'Between ' + b(fmt.pct(Math.min.apply(null, p))) + ' and ' + b(fmt.pct(Math.max.apply(null, p))) +
        ' of patients in each group reported at least one adverse event. Safety population: everyone who received treatment, by the treatment actually received.';
    });
    return sec;
  }
  function aeCategories() {
    var A = D.ae, cats = [{ key: 'any', label: 'Any adverse event', pred: function () { return true; } }];
    if (A.grade) cats.push({ key: 'g3', label: A.severity ? 'Severe' : 'Severe or worse (grade 3+)', pred: function (k) { return A.grade[k] >= 3; } });
    if (A.ser) cats.push({ key: 'ser', label: 'Serious', pred: function (k) { return A.ser[k] === 1; } });
    if (A.rel) cats.push({ key: 'rel', label: 'Related to treatment', pred: function (k) { return A.rel[k] === 1; } });
    if (A.wd) cats.push({ key: 'wd', label: 'Led to stopping treatment', pred: function (k) { return A.wd[k] === 1; } });
    if (A.grade && !A.severity) cats.push({ key: 'g5', label: 'Fatal (grade 5)', pred: function (k) { return A.grade[k] === 5; } });
    return cats;
  }
  function renderAEOverview(c) {
    var saf = cohort('saf'), body = clear(c.body), cats = aeCategories();
    var table = h('div', { 'class': 'ls-aeo', style: { '--cols': saf.arms.length } });
    table.appendChild(h('div', { 'class': 'ls-aeo-row ls-aeo-head' }, h('span'), saf.arms.map(function (a) {
      return h('span', { 'class': 'ls-bal-arm' }, h('i', { style: { background: armColor(a) } }), armName(a), h('em', null, 'n = ' + fmt.int(saf.byArm[a].length)));
    })));
    var res = {};
    cats.forEach(function (ct) {
      res[ct.key] = saf.arms.map(function (a) { return aeRate(saf, a, ct.pred); });
      table.appendChild(h('div', { 'class': 'ls-aeo-row' }, h('span', { 'class': 'ls-aeo-label' }, ct.label), res[ct.key].map(function (r, k) {
        return h('span', { 'class': 'ls-aeo-cell' }, h('span', { 'class': 'ls-aeo-track' }, morph(h('span', { 'class': 'ls-aeo-fill', style: { background: armColor(saf.arms[k]) } }), 'aeo|' + ct.key + '|' + saf.arms[k], { width: (100 * (r.p || 0)) + '%' })),
          h('span', { 'class': 'ls-aeo-val' }, h('b', null, fmt.pct(r.p)), h('em', null, fmt.int(r.x))));
      })));
    });
    body.appendChild(table);
    var f = saf.arms.indexOf(state.focus), r = saf.arms.indexOf(state.ref), key = res.ser ? 'ser' : res.g3 ? 'g3' : 'any';
    if (f >= 0 && r >= 0 && f !== r) {
      var x = res[key][f], y = res[key][r], d = newcombe(x.x, x.n, y.x, y.n), lab = cats.filter(function (q) { return q.key === key; })[0].label.toLowerCase();
      var clearDiff = d && (d.lo > 0 || d.hi < 0);
      setInsight(c.insight, (key === 'any' ? 'Any' : lab.charAt(0).toUpperCase() + lab.slice(1)) + ' events: ' + armB(state.focus) + ' ' + b(fmt.pct(x.p)) + ' vs ' + armB(state.ref) + ' ' + b(fmt.pct(y.p)) +
        ' (difference ' + fmt.pp(d.d) + ' points, 95% CI ' + fmt.pp(d.lo) + ' to ' + fmt.pp(d.hi) + '). ' + (clearDiff ? 'This difference is larger than chance alone would explain.' : 'This is within the range expected by chance.'));
    } else setInsight(c.insight, '');
  }
  function renderAEDots(c) {
    var saf = cohort('saf'), A = D.ae, body = clear(c.body), f = state.focus, r = state.ref;
    var pred = aeView.sev === 'g3' ? function (k) { return A.grade[k] >= 3; } : aeView.sev === 'ser' ? function (k) { return A.ser[k] === 1; } :
      aeView.sev === 'rel' ? function (k) { return A.rel[k] === 1; } : function () { return true; };
    var nT = A.terms.length, cnt = saf.arms.map(function () { return new Int32Array(nT); }), socCnt = {};
    saf.arms.forEach(function (a, ai) {
      saf.byArm[a].forEach(function (i) {
        var seen = {};
        A.bySubj[i].forEach(function (k) { if (pred(k) && !seen[A.term[k]]) { seen[A.term[k]] = 1; cnt[ai][A.term[k]]++; } });
      });
    });
    var ns = saf.arms.map(function (a) { return saf.byArm[a].length; }), fi = saf.arms.indexOf(f), ri = saf.arms.indexOf(r);
    var rows = [];
    for (var t = 0; t < nT; t++) {
      var tot = sum(cnt.map(function (x) { return x[t]; })); if (!tot) continue;
      var soc = A.termSoc[t]; socCnt[soc] = (socCnt[soc] || 0) + 1;
      if (aeView.soc != null && soc !== aeView.soc) continue;
      var pct = cnt.map(function (x, ai) { return ns[ai] ? x[t] / ns[ai] : 0; });
      var rd = fi >= 0 && ri >= 0 && fi !== ri ? newcombe(cnt[fi][t], ns[fi], cnt[ri][t], ns[ri]) : null;
      rows.push({ t: t, pct: pct, n: cnt.map(function (x) { return x[t]; }), rd: rd, tot: tot / Math.max(1, sum(ns)) });
    }
    rows.sort(aeView.sort === 'diff' ? function (a, b2) { return Math.abs(b2.rd ? b2.rd.d : 0) - Math.abs(a.rd ? a.rd.d : 0); } : function (a, b2) { return b2.tot - a.tot; });
    // body-system chips
    var socs = Object.keys(socCnt).map(Number).sort(function (a, b2) { return A.socs[a] < A.socs[b2] ? -1 : 1; });
    if (socs.length > 1) body.appendChild(h('div', { 'class': 'ls-chips ls-chips-scroll' },
      h('button', { type: 'button', 'class': 'ls-chip' + (aeView.soc == null ? ' on' : ''), onclick: function () { aeView.soc = null; refresh(c.__v); } }, 'All body systems'),
      socs.map(function (sc) {
        return h('button', { type: 'button', 'class': 'ls-chip' + (aeView.soc === sc ? ' on' : ''), onclick: function () { aeView.soc = aeView.soc === sc ? null : sc; refresh(c.__v); } }, A.socs[sc]);
      })));
    if (!rows.length) { body.appendChild(h('div', { 'class': 'ls-empty' }, 'No adverse events of this kind in the selection.')); setInsight(c.insight, ''); return; }
    var shown = aeView.all ? rows : rows.slice(0, 12);
    var pmax = niceMax(Math.max.apply(null, shown.map(function (q) { return Math.max.apply(null, q.pct); })) * 100, 4) / 100;
    var dmax = Math.max(0.05, Math.max.apply(null, shown.map(function (q) { return q.rd ? Math.max(Math.abs(q.rd.lo), Math.abs(q.rd.hi)) : 0; })));
    dmax = niceMax(dmax * 100, 2) / 100;
    var px = function (v) { return 100 * v / pmax; }, dx = function (v) { return 50 + 50 * v / dmax; };
    var table = h('div', { 'class': 'ls-aed' + (fi >= 0 && ri >= 0 && fi !== ri ? '' : ' ls-aed-nodiff') });
    table.appendChild(h('div', { 'class': 'ls-aed-row ls-aed-head' }, h('span', null, 'Adverse event'),
      h('span', { 'class': 'ls-aed-plot' }, 'Patients with the event'),
      h('span', { 'class': 'ls-aed-plot', html: 'Difference: ' + armB(f) + ' \u2212 ' + armB(r) })));
    shown.forEach(function (q) {
      var row = h('div', { 'class': 'ls-aed-row' },
        h('span', { 'class': 'ls-aed-term' }, h('b', null, A.terms[q.t]), h('em', null, A.socs[A.termSoc[q.t]] || '')),
        h('span', { 'class': 'ls-aed-plot ls-aed-inc' }, h('span', { 'class': 'ls-aed-line' }),
          saf.arms.map(function (a, ai) { return morph(h('span', { 'class': 'ls-aed-dot', style: { background: armColor(a) } }), 'aed|' + q.t + '|' + a, { left: px(q.pct[ai]) + '%' }); })),
        h('span', { 'class': 'ls-aed-plot ls-aed-diff' }, h('span', { 'class': 'ls-aed-zero' }),
          q.rd ? morph(h('span', { 'class': 'ls-aed-ci' }), 'aedci|' + q.t, { left: dx(Math.max(-dmax, q.rd.lo)) + '%', width: (dx(Math.min(dmax, q.rd.hi)) - dx(Math.max(-dmax, q.rd.lo))) + '%' }) : null,
          q.rd ? morph(h('span', { 'class': 'ls-aed-dd' + (q.rd.lo > 0 ? ' up' : q.rd.hi < 0 ? ' down' : '') }), 'aedd|' + q.t, { left: dx(q.rd.d) + '%' }) : null));
      hoverTip(row, function () {
        var html = '<div class="ls-tip-title">' + esc(A.terms[q.t]) + '</div>';
        saf.arms.forEach(function (a, ai) { html += tipRow(armColor(a), armName(a), fmt.pct(q.pct[ai], 1) + '  (' + q.n[ai] + '/' + ns[ai] + ')'); });
        if (q.rd) html += '<div class="ls-tip-foot">Difference ' + fmt.pp(q.rd.d) + ' points (95% CI ' + fmt.pp(q.rd.lo) + ' to ' + fmt.pp(q.rd.hi) + ')</div>';
        return html;
      });
      table.appendChild(row);
    });
    table.appendChild(h('div', { 'class': 'ls-aed-row ls-aed-axis' }, h('span'),
      h('span', { 'class': 'ls-aed-plot' }, ticks(0, pmax, 4).map(function (v) { return h('em', { style: { left: px(v) + '%' } }, fmt.pct(v)); })),
      h('span', { 'class': 'ls-aed-plot' }, [-dmax, -dmax / 2, 0, dmax / 2, dmax].map(function (v) { return h('em', { style: { left: dx(v) + '%' } }, v ? fmt.pp(v) : '0'); }))));
    body.appendChild(table);
    body.appendChild(h('div', { 'class': 'ls-aed-foot' }, legend(saf.arms.map(function (a) { return { color: armColor(a), label: armName(a) }; })),
      rows.length > 12 ? h('button', { type: 'button', 'class': 'ls-link', onclick: function () { aeView.all = !aeView.all; refresh(c.__v); } }, aeView.all ? 'Show top 12' : 'Show all ' + rows.length + ' terms') : null));
    body.appendChild(explain('How to read this chart', [
      'Each row is one adverse event. The coloured dots on the left show how many patients in each group reported it at least once.',
      'On the right, the dot is the difference in percentage points between ' + armB(f) + ' and ' + armB(r) + '. The line around it is the 95% confidence interval: if it crosses zero, the difference could be due to chance.',
      'Adverse events are recorded whether or not they are caused by the treatment; "Related" shows those the investigator considered related.']));
    var flagged = rows.filter(function (q) { return q.rd && q.rd.lo > 0; });
    setInsight(c.insight, flagged.length ? listText(flagged.slice(0, 3).map(function (q) { return b(A.terms[q.t]); })) + (flagged.length > 3 ? ' and ' + (flagged.length - 3) + ' more' : '') +
      ' occurred more often on ' + armB(f) + ' than on ' + armB(r) + ' (confidence interval above zero, shown in red).' :
      (fi >= 0 && ri >= 0 && fi !== ri ? 'No adverse event occurred clearly more often on ' + armB(f) + ' than on ' + armB(r) + ' (all confidence intervals include zero).' : ''));
  }

  // Measurements over time (labs, vital signs, ECG, questionnaires) ---------------
  function overTime(c, params, o) {
    var st = { code: params[0].code, mode: o.mode, indiv: false };
    var byCode = {}; params.forEach(function (p) { byCode[p.code] = p; });
    var domains = []; params.forEach(function (p) { if (domains.indexOf(p.domain) < 0) domains.push(p.domain); });
    var opts = domains.length > 1 ? domains.map(function (dm) {
      return { group: dm, options: params.filter(function (p) { return p.domain === dm; }).map(function (p) { return { value: p.code, label: p.label }; }) };
    }) : params.map(function (p) { return { value: p.code, label: p.label }; });
    var ctl = controlRow(select(opts, st.code, function (v) { st.code = v; refresh(vv); }, { 'aria-label': 'Measurement' }),
      o.lockMode ? null : segmented([{ value: 'aval', label: 'Value' }, { value: 'chg', label: 'Change from baseline' }], st.mode, function (v) { st.mode = v; refresh(vv); }),
      toggle('Individual patients', st.indiv, function (v) { st.indiv = v; refresh(vv); }));
    c.querySelector('.ls-card-head').appendChild(ctl);
    var vv = view(c, function () {
      var p = byCode[st.code], co = cohort(o.population), inc = {};
      co.idx.forEach(function (i) { inc[i] = 1; });
      var useChg = st.mode === 'chg' && p.chg.some(isNum);
      var vals = useChg ? p.chg : p.aval, nv = p.visits.length;
      var buckets = {}, indiv = {}, all = [];
      co.arms.forEach(function (a) { buckets[a] = range(nv).map(function () { return []; }); indiv[a] = {}; });
      for (var k = 0; k < p.subj.length; k++) {
        var i = p.subj[k], v = vals[k], vi = p.visit[k];
        if (!inc[i] || !isNum(v) || vi == null) continue;
        if (useChg && p.base != null && vi < p.base) continue;
        var a = co.group[i]; buckets[a][vi].push(v); all.push(v);
        (indiv[a][i] = indiv[a][i] || []).push([vi, v]);
      }
      var series = co.arms.map(function (a) {
        return { arm: a, color: armColor(a), label: armName(a), points: buckets[a].map(function (list, vi) {
          if (list.length < 2) return null;
          var sm = summary(list); return { v: vi, mean: sm.mean, lo: sm.lo, hi: sm.hi, n: sm.n };
        }).filter(Boolean) };
      });
      var sorted = numSort(all), ind = null;
      if (st.indiv) ind = co.arms.map(function (a) {
        var ids = Object.keys(indiv[a]).slice(0, 700);
        return { color: armColor(a), d: function (xv, y) {
          return ids.map(function (i) {
            var pts = indiv[a][i].sort(function (q, r2) { return q[0] - r2[0]; });
            return pts.length > 1 ? pts.map(function (q, j) { return (j ? 'L' : 'M') + xv(q[0]).toFixed(1) + ',' + y(q[1]).toFixed(1); }).join('') : '';
          }).join('');
        } };
      });
      var unit = p.unit ? ' (' + p.unit + ')' : '';
      c.querySelector('h3').textContent = p.label;
      lineChart(c.body, { visits: p.visitLabels, series: series, indiv: ind, indivRange: sorted.length ? [quantile(sorted, 0.01), quantile(sorted, 0.99)] : null,
        band: !useChg && p.lo != null && p.hi != null ? [p.lo, p.hi] : null, zero: useChg, yLabel: (useChg ? 'Change from baseline' : 'Value') + unit,
        height: o.compact ? 260 : null, label: p.label });
      // insight: last visit with data
      var last = -1; series.forEach(function (se) { se.points.forEach(function (q) { if (q.v > last) last = q.v; }); });
      var txt = '';
      if (last >= 0) {
        var at = series.map(function (se) { var q = se.points.filter(function (x) { return x.v === last; })[0]; return q ? armB(se.arm) + ' ' + b(fmt.sig(q.mean)) : null; }).filter(Boolean);
        txt = 'At ' + esc(p.visitLabels[last]) + ', the average ' + (useChg ? 'change from baseline' : 'value') + ' was ' + listText(at) + (p.unit ? ' ' + esc(p.unit) : '') + '.';
      }
      if (p.nr && !useChg && p.nr.some(isNum)) {
        var hiCnt = {}, nCnt = {};
        for (k = 0; k < p.subj.length; k++) {
          i = p.subj[k]; if (!inc[i] || (p.base != null && p.visit[k] <= p.base)) continue;
          var g = co.group[i]; nCnt[g] = nCnt[g] || {}; nCnt[g][i] = 1;
          if (p.nr[k] === 1) { hiCnt[g] = hiCnt[g] || {}; hiCnt[g][i] = 1; }
        }
        var hs = co.arms.filter(function (a) { return nCnt[a]; }).map(function (a) {
          return armB(a) + ' ' + b(fmt.pct(Object.keys(hiCnt[a] || {}).length / Object.keys(nCnt[a]).length));
        });
        if (hs.length) txt += ' Patients with at least one value above the normal range after baseline: ' + listText(hs) + '.';
      }
      setInsight(c.insight, txt);
    });
  }

  // Explore on your own ----------------------------------------------------------
  var ex = null;
  function levelColor(v, k) {
    if (v.colors) return v.colors[k];
    if (v.code === '_RSP') { var rp = D.rspBy[D.primaryRSP]; return rp ? rp.colors[k] : CAT_PALETTE[k % CAT_PALETTE.length]; }
    if (v.code === '_MAXGR') return GRADE_COLORS[k];
    if (v.levels && v.levels.length === 2 && v.levels[0] === 'N' && v.levels[1] === 'Y') {
      return !k ? '#8E8E93' : v.code === '_RESP' ? '#34C759' : v.code === '_EVT' ? '#FF453A' : '#FF9F0A';
    }
    return CAT_PALETTE[k % CAT_PALETTE.length];
  }
  function buildExplore() {
    var sec = section('ls-explore', 'Explore', 'Your turn.', 'Pick any two characteristics or outcomes to see how they relate. Click a dot to open that patient\u2019s record.', 'ls-alt');
    var V = D.allVars, has = function (c) { return !!V[c]; };
    ex = { x: has('AGE') ? 'AGE' : Object.keys(D.vars)[0], y: has('BMRKR1') ? 'BMRKR1' : '', color: '_ARM', pop: 'itt' };
    var group = function (title, codes) { return { group: title, options: codes.filter(has).map(function (c) { return { value: c, label: V[c].label }; }) }; };
    var base = Object.keys(D.vars), outs = Object.keys(D.derived);
    var varOpts = function (withNone) {
      var o = [group('Treatment', ['_ARM']), group('Patient characteristics', base), group('Outcomes', outs)].filter(function (g) { return g.options.length; });
      return withNone ? [{ value: '', label: 'Nothing (distribution only)' }].concat(o) : o;
    };
    var slots = { x: h('span'), y: h('span'), color: h('span') };
    var popSeg = segmented([{ value: 'itt', label: 'Intent-to-treat' }, { value: 'saf', label: 'Safety' }], ex.pop, function (v) { ex.pop = v; refresh(cv); });
    var presets = [
      { label: 'Age vs biomarker', x: 'AGE', y: 'BMRKR1', color: '_ARM' },
      { label: 'Response by treatment', x: '_ARM', y: '_RSP', color: '_RSP' },
      { label: 'Survival time by biomarker', x: 'BMRKR2', y: '_TTE', color: '_EVT' },
      { label: 'Adverse events by age', x: 'AGE', y: '_NAE', color: '_SAE' },
      { label: 'Response by region', x: 'REGION1', y: '_RESP', color: '_RESP' }
    ].filter(function (p) { return has(p.x) && has(p.y) && has(p.color); });
    var chips = h('div', { 'class': 'ls-chips' }, h('span', { 'class': 'ls-control-label' }, 'Try'), presets.map(function (p) {
      return h('button', { type: 'button', 'class': 'ls-chip', onclick: function () { ex.x = p.x; ex.y = p.y; ex.color = p.color; drawControls(); refresh(cv); } }, p.label);
    }));
    var sentence = h('div', { 'class': 'ls-ex-sentence' }, h('span', null, 'Show'), slots.y, h('span', null, 'across'), slots.x, h('span', null, 'coloured by'), slots.color);
    function drawControls() {
      clear(slots.x).appendChild(select(varOpts(false), ex.x, function (v) { ex.x = v; refresh(cv); }));
      clear(slots.y).appendChild(select(varOpts(true), ex.y, function (v) { ex.y = v; refresh(cv); }));
      clear(slots.color).appendChild(select([{ value: '', label: 'Nothing' }].concat(varOpts(false).map(function (g) {
        return { group: g.group, options: g.options.filter(function (o) { return V[o.value].type === 'cat'; }) };
      }).filter(function (g) { return g.options.length; })), ex.color, function (v) { ex.color = v; refresh(cv); }));
    }
    drawControls();
    var c = card({ span: 12, title: '', cls: 'ls-card-explore', controls: null });
    c.querySelector('.ls-card-head').replaceWith(h('div', { 'class': 'ls-ex-head' }, sentence, h('div', { 'class': 'ls-ex-sub' }, chips, control('Population', popSeg))));
    sec.body.appendChild(c);
    var note = noteCard('explore'); if (note) sec.body.appendChild(note);
    var cv = view(c, function () { renderExplore(c); });
    return sec;
  }
  function renderExplore(c) {
    var V = D.allVars, co = cohort(ex.pop), body = clear(c.body);
    var xv = V[ex.x], yv = ex.y ? V[ex.y] : null, cvar = ex.color ? V[ex.color] : null;
    if (!xv) return;
    if (yv && xv.type === 'num' && yv.type === 'cat') { var tmp = xv; xv = yv; yv = tmp; }
    var ids = co.idx.filter(function (i) { return xv.values[i] != null && (!yv || yv.values[i] != null); });
    if (!ids.length) { body.appendChild(h('div', { 'class': 'ls-empty' }, 'No patients with these values in the selection.')); setInsight(c.insight, ''); return; }
    var W = Math.max(300, body.clientWidth || 800), H = Math.max(300, Math.min(480, W * 0.5));
    var m = { l: 56, r: 18, t: 34, b: 64 }, svg = svgBox(body, W, H, 'Explorer chart'), g = s('g', { 'class': 'ls-axis' });
    var colorOf = function (i) { if (!cvar) return '#0A84FF'; var k = cvar.values[i]; return k == null ? '#C7C7CC' : levelColor(cvar, k); };
    var yTitle = function (t) { g.appendChild(s('text', { x: m.l - 44, y: 12, 'class': 'ls-axis-title', 'text-anchor': 'start' }, t)); };
    var xTitle = function (t) { g.appendChild(s('text', { x: (m.l + W - m.r) / 2, y: H - 6, 'class': 'ls-axis-title', 'text-anchor': 'middle' }, t)); };
    var dots = s('g'), pts = [], insight = '';
    var jit = function (i) { var x = Math.sin(i * 12.9898) * 43758.5453; return x - Math.floor(x) - 0.5; };
    if (!yv && xv.type === 'num' || (yv && xv.type === 'num' && yv.type === 'num')) {
      var xs = ids.map(function (i) { return xv.values[i]; }), x0 = Math.min.apply(null, xs), x1 = Math.max.apply(null, xs);
      if (x1 === x0) { x0 -= 1; x1 += 1; }
      var xpad = (x1 - x0) * 0.04, x = linear(x0 - xpad, x1 + xpad, m.l, W - m.r);
      var xtk = ticks(x0, x1, Math.round(W / 110)), xf = tickFmt(xtk);
      xtk.forEach(function (t) { g.appendChild(s('text', { x: x(t), y: H - m.b + 18, 'text-anchor': 'middle' }, xf(t))); });
      xTitle(xv.label);
      if (!yv) { // histogram, stacked by colour
        var nb = Math.min(30, Math.max(8, Math.round(Math.sqrt(ids.length)))), bw = (x1 - x0) / nb || 1;
        var levels = cvar ? cvar.levels.length : 1, hist = range(nb).map(function () { return new Array(levels + 1).fill(0); });
        ids.forEach(function (i) { var bi = Math.min(nb - 1, Math.floor((xv.values[i] - x0) / bw)); var k = cvar ? (cvar.values[i] == null ? levels : cvar.values[i]) : 0; hist[bi][k]++; });
        var hm = niceMax(Math.max.apply(null, hist.map(sum)), 5), y = linear(0, hm, H - m.b, m.t);
        ticks(0, hm, 5).forEach(function (t) { g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: y(t), y2: y(t), 'class': t ? 'ls-gridline' : 'ls-axis-base' })); g.appendChild(s('text', { x: m.l - 8, y: y(t) + 4, 'text-anchor': 'end' }, fmt.int(t))); });
        yTitle('Patients');
        hist.forEach(function (hb, bi) {
          var acc = 0;
          hb.forEach(function (v, k) {
            if (!v) return;
            var col = cvar ? (k === levels ? '#C7C7CC' : levelColor(cvar, k)) : '#0A84FF';
            var r = s('rect', { x: x(x0 + bi * bw) + 1, width: Math.max(1, x(x0 + (bi + 1) * bw) - x(x0 + bi * bw) - 2), y: y(acc + v), height: y(acc) - y(acc + v), fill: col, rx: 2, 'class': 'ls-grow' });
            acc += v; dots.appendChild(r);
          });
        });
        var sm = summary(xs);
        insight = 'Median ' + esc(lc(xv.label)) + ': ' + b(fmt.sig(sm.median)) + ' (middle half ' + fmt.sig(sm.q1) + '\u2013' + fmt.sig(sm.q3) + ', ' + plural(sm.n, 'patient') + ').';
      } else { // scatter
        var ys = ids.map(function (i) { return yv.values[i]; }), y0 = Math.min.apply(null, ys), y1 = Math.max.apply(null, ys);
        if (y1 === y0) { y0 -= 1; y1 += 1; }
        var ypad = (y1 - y0) * 0.05, yy = linear(y0 - ypad, y1 + ypad, H - m.b, m.t);
        var ytk = ticks(y0, y1, 5), yfm = tickFmt(ytk);
        ytk.forEach(function (t) { g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: yy(t), y2: yy(t), 'class': 'ls-gridline' })); g.appendChild(s('text', { x: m.l - 8, y: yy(t) + 4, 'text-anchor': 'end' }, yfm(t))); });
        yTitle(yv.label);
        var disc = function (v) { return v.code === '_NAE' || v.code === 'AGE'; };
        ids.forEach(function (i, k) {
          var px = x(xv.values[i]) + (disc(xv) ? jit(i) * 6 : 0), py = yy(yv.values[i]) + (disc(yv) ? jit(i + 7) * 6 : 0);
          var dot = s('circle', { cx: px, cy: py, r: ids.length > 1500 ? 2.4 : 4, fill: colorOf(i), 'fill-opacity': 0.75, 'class': 'ls-pt', style: reducedMotion ? null : { animationDelay: Math.min(600, k * 1.2) + 'ms' } });
          dot.__i = i; dots.appendChild(dot);
        });
        var pr = pearson(ids.map(function (i) { return xv.values[i]; }), ids.map(function (i) { return yv.values[i]; }));
        if (pr) {
          var xa = x0, xb = x1;
          svg.appendChild(s('line', { x1: x(xa), x2: x(xb), y1: yy(pr.intercept + pr.slope * xa), y2: yy(pr.intercept + pr.slope * xb), 'class': 'ls-trend' }));
          var strength = Math.abs(pr.r) < 0.1 ? 'no meaningful' : Math.abs(pr.r) < 0.3 ? 'a weak' : Math.abs(pr.r) < 0.5 ? 'a moderate' : 'a strong';
          insight = 'There is ' + b(strength) + (Math.abs(pr.r) >= 0.1 ? (pr.r > 0 ? ' positive' : ' negative') : '') + ' relationship between ' + esc(lc(xv.label)) + ' and ' + esc(lc(yv.label)) +
            ' (correlation r = ' + pr.r.toFixed(2) + ', ' + fmt.p(pr.p) + ', ' + plural(pr.n, 'patient') + ').';
        }
      }
    } else if (xv.type === 'cat' && (!yv || yv.type === 'num')) {
      var lv = xv.levels.map(function (l, k) { return k; }).filter(function (k) { return ids.some(function (i) { return xv.values[i] === k; }); });
      var band = (W - m.l - m.r) / lv.length, cx = function (k) { return m.l + band * (lv.indexOf(k) + 0.5); };
      lv.forEach(function (k) { g.appendChild(s('text', { x: cx(k), y: H - m.b + 18, 'text-anchor': 'middle' }, truncate(xv.display[k], Math.floor(band / 7)))); });
      xTitle(xv.label);
      if (!yv) { // bar counts, stacked by colour
        var cnts = lv.map(function (k) { return ids.filter(function (i) { return xv.values[i] === k; }); });
        var bm = niceMax(Math.max.apply(null, cnts.map(function (l) { return l.length; })), 5), by = linear(0, bm, H - m.b, m.t);
        ticks(0, bm, 5).forEach(function (t) { g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: by(t), y2: by(t), 'class': t ? 'ls-gridline' : 'ls-axis-base' })); g.appendChild(s('text', { x: m.l - 8, y: by(t) + 4, 'text-anchor': 'end' }, fmt.int(t))); });
        yTitle('Patients');
        cnts.forEach(function (list, j) {
          var groups = {}; list.forEach(function (i) { var ck = cvar ? cvar.values[i] : 0; groups[ck] = (groups[ck] || 0) + 1; });
          var acc = 0, bwid = Math.min(90, band * 0.6);
          Object.keys(groups).sort().forEach(function (ck) {
            var v = groups[ck], col = cvar ? (ck === 'null' ? '#C7C7CC' : levelColor(cvar, +ck)) : levelColor(xv, lv[j]);
            dots.appendChild(s('rect', { x: cx(lv[j]) - bwid / 2, width: bwid, y: by(acc + v), height: by(acc) - by(acc + v), fill: col, rx: 3, 'class': 'ls-grow' }));
            acc += v;
          });
          g.appendChild(s('text', { x: cx(lv[j]), y: by(acc) - 6, 'text-anchor': 'middle', 'class': 'ls-bar-label' }, fmt.int(acc)));
        });
        insight = 'The largest group is ' + b(xv.display[lv[cnts.map(function (l) { return l.length; }).indexOf(Math.max.apply(null, cnts.map(function (l) { return l.length; })))]]) + '.';
      } else { // box + dots
        var ysv = ids.map(function (i) { return yv.values[i]; }), ya = Math.min.apply(null, ysv), yb = Math.max.apply(null, ysv);
        if (yb === ya) { ya -= 1; yb += 1; }
        var y2 = linear(ya - (yb - ya) * 0.05, yb + (yb - ya) * 0.05, H - m.b, m.t);
        var ytk2 = ticks(ya, yb, 5), yfm2 = tickFmt(ytk2);
        ytk2.forEach(function (t) { g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: y2(t), y2: y2(t), 'class': 'ls-gridline' })); g.appendChild(s('text', { x: m.l - 8, y: y2(t) + 4, 'text-anchor': 'end' }, yfm2(t))); });
        yTitle(yv.label);
        var groupsV = lv.map(function (k) { return ids.filter(function (i) { return xv.values[i] === k; }); });
        var bw2 = Math.min(120, band * 0.6);
        groupsV.forEach(function (list, j) {
          var sm2 = summary(list.map(function (i) { return yv.values[i]; })), cxx = cx(lv[j]), col = xv.colors ? xv.colors[lv[j]] : '#8E8E93';
          var bx = s('g', { 'class': 'ls-boxplot' });
          bx.appendChild(s('line', { x1: cxx, x2: cxx, y1: y2(sm2.min), y2: y2(sm2.max), stroke: col, 'stroke-width': 1.5, opacity: 0.6 }));
          bx.appendChild(s('rect', { x: cxx - bw2 / 2, width: bw2, y: y2(sm2.q3), height: Math.max(1, y2(sm2.q1) - y2(sm2.q3)), rx: 6, fill: rgba(col, 0.12), stroke: col, 'stroke-width': 1.5 }));
          bx.appendChild(s('line', { x1: cxx - bw2 / 2, x2: cxx + bw2 / 2, y1: y2(sm2.median), y2: y2(sm2.median), stroke: col, 'stroke-width': 3 }));
          svg.appendChild(bx);
          list.forEach(function (i, k) {
            var dot = s('circle', { cx: cxx + jit(i) * bw2 * 0.8, cy: y2(yv.values[i]), r: ids.length > 1500 ? 2 : 3.2, fill: colorOf(i), 'fill-opacity': 0.7, 'class': 'ls-pt', style: reducedMotion ? null : { animationDelay: Math.min(600, k * 2) + 'ms' } });
            dot.__i = i; dots.appendChild(dot);
          });
        });
        var kw = kruskal(groupsV.map(function (l) { return l.map(function (i) { return yv.values[i]; }); }));
        var meds = groupsV.map(function (l, j) { return { k: lv[j], m: summary(l.map(function (i) { return yv.values[i]; })).median }; }).sort(function (a, b2) { return b2.m - a.m; });
        insight = 'Highest median ' + esc(lc(yv.label)) + ': ' + b(xv.display[meds[0].k]) + ' (' + fmt.sig(meds[0].m) + ')' + (meds.length > 1 ? '; lowest: ' + b(xv.display[meds[meds.length - 1].k]) + ' (' + fmt.sig(meds[meds.length - 1].m) + ')' : '') +
          '.' + (kw ? ' ' + (kw.p < 0.05 ? 'The groups differ more than chance alone would suggest' : 'Differences are within what chance could produce') + ' (Kruskal\u2013Wallis ' + fmt.p(kw.p) + ').' : '');
      }
    } else { // cat x cat: 100% stacked bars
      var lx = xv.levels.map(function (l, k) { return k; }).filter(function (k) { return ids.some(function (i) { return xv.values[i] === k; }); });
      var ly = yv.levels.map(function (l, k) { return k; }).filter(function (k) { return ids.some(function (i) { return yv.values[i] === k; }); });
      var band2 = (W - m.l - m.r) / lx.length, cx2 = function (j) { return m.l + band2 * (j + 0.5); }, yp = linear(0, 1, H - m.b, m.t);
      [0, 0.25, 0.5, 0.75, 1].forEach(function (t) { g.appendChild(s('line', { x1: m.l, x2: W - m.r, y1: yp(t), y2: yp(t), 'class': t ? 'ls-gridline' : 'ls-axis-base' })); g.appendChild(s('text', { x: m.l - 8, y: yp(t) + 4, 'text-anchor': 'end' }, fmt.pct(t))); });
      yTitle('Share of patients'); xTitle(xv.label);
      var table = lx.map(function (kx) { return ly.map(function (ky) { return ids.filter(function (i) { return xv.values[i] === kx && yv.values[i] === ky; }).length; }); });
      lx.forEach(function (kx, j) {
        var tot = sum(table[j]), acc = 0, bw3 = Math.min(110, band2 * 0.62);
        g.appendChild(s('text', { x: cx2(j), y: H - m.b + 18, 'text-anchor': 'middle' }, truncate(xv.display[kx], Math.floor(band2 / 7))));
        g.appendChild(s('text', { x: cx2(j), y: H - m.b + 32, 'text-anchor': 'middle', 'class': 'ls-muted-fill' }, 'n = ' + tot));
        ly.forEach(function (ky, q) {
          var v = table[j][q]; if (!v) return;
          var p0 = acc / tot, p1 = (acc + v) / tot; acc += v;
          var r = s('rect', { x: cx2(j) - bw3 / 2, width: bw3, y: yp(p1), height: yp(p0) - yp(p1), fill: levelColor(yv, ky), 'class': 'ls-grow' });
          hoverTip(r, function () { return '<div class="ls-tip-title">' + esc(xv.display[kx]) + '</div>' + tipRow(levelColor(yv, ky), yv.display[ky], fmt.int(v) + ' of ' + fmt.int(tot) + ' (' + fmt.pct(v / tot, 1) + ')'); });
          dots.appendChild(r);
          if (yp(p0) - yp(p1) > 16) dots.appendChild(s('text', { x: cx2(j), y: (yp(p0) + yp(p1)) / 2 + 4, 'text-anchor': 'middle', 'class': 'ls-seg-label' }, fmt.pct(v / tot)));
        });
      });
      var ct = chisqTest(table);
      insight = ct ? (ct.p < 0.05 ? 'The distribution of ' + esc(lc(yv.label)) + ' differs between ' + esc(lc(xv.label)) + ' groups more than chance would suggest' :
        'The distribution of ' + esc(lc(yv.label)) + ' is similar across ' + esc(lc(xv.label)) + ' groups') + ' (chi-square ' + fmt.p(ct.p) + ').' : '';
      cvar = yv;
    }
    svg.insertBefore(g, svg.firstChild);
    svg.appendChild(dots);
    dots.addEventListener('mousemove', function (e) { var i = e.target.__i; if (i != null) showTip(patientTip(i), e.clientX, e.clientY); });
    dots.addEventListener('mouseleave', hideTip);
    dots.addEventListener('click', function (e) { var i = e.target.__i; if (i != null) openPatient(i); });
    body.appendChild(svg);
    if (cvar) body.appendChild(legend(cvar.levels.map(function (l, k) { return { color: levelColor(cvar, k), label: cvar.display[k] }; })));
    setInsight(c.insight, insight + ' <span class="ls-muted">Associations are not proof of cause and effect.</span>');
  }
  function truncate(x, n) { x = String(x); return x.length > Math.max(4, n) ? x.slice(0, Math.max(3, n - 1)) + '\u2026' : x; }

  // About the data + methods ---------------------------------------------------------
  function buildMethods() {
    var m = D.meta, src = m.source === 'synthetic' ? 'Synthetic study generated with the random.cdisc.data R package' +
      (m.synthetic ? ' (' + fmt.int(m.synthetic.N) + ' patients, seed ' + m.synthetic.seed + ')' : '') :
      m.source === 'bundled' ? 'Synthetic example study bundled with the random.cdisc.data R package' :
      m.source === 'parquet' ? 'ADaM datasets read from parquet files' + (m.parquet_dir ? ' (' + m.parquet_dir + ')' : '') :
      m.source === 'files' ? 'Your ADaM datasets' + (m.data_dir ? ', read from the folder ' + m.data_dir : '') :
      m.source === 'simulated' ? 'Synthetic patients simulated in your browser (' + fmt.int(D.N) + ' patients, seed ' + (currentSetup().seed) + '), shaped like the random.cdisc.data study' : 'ADaM datasets';
    if (D.profile) src = 'A fictitious ' + lc(D.profile.area) + ' study (' + (D.profile.title || m.study_id) + ') built on ' +
      (m.source === 'simulated' ? 'synthetic patients simulated in your browser (seed ' + currentSetup().seed + ')' : 'synthetic patients from the random.cdisc.data R package' +
      (m.synthetic ? ' (' + fmt.int(m.synthetic.N) + ' patients, seed ' + m.synthetic.seed + ')' : '')) +
      '. The patients were re-randomised to the fictitious treatments (' + (D.profile.design || '') + '); age, sex, countries, race, endpoints, stratification factors and adverse event terms were adapted to the disease, and treatment effects were added for demonstration';
    var item = function (title, paras) { return reveal(h('div', { 'class': 'ls-method' }, h('h4', null, title), paras.map(function (p) { return h('p', { html: p }); }))); };
    var foot = h('footer', { 'class': 'ls-footer', id: 'ls-methods' }, h('div', { 'class': 'ls-wrap' },
      reveal(h('header', { 'class': 'ls-head' }, h('p', { 'class': 'ls-eyebrow' }, 'About this story'), h('h2', { 'class': 'ls-title ls-title-sm' }, 'How to read these numbers.'))),
      h('div', { 'class': 'ls-methods' + (D.profile ? ' ls-methods-5' : '') },
        item('The data', [esc(src) + '.', (m.source === 'simulated' ? 'Generated by the story itself, in the layout of the teal app\u2019s data' :
          m.source === 'files' ? 'Read from your ADaM files (ADSL required; the story shows what the other datasets allow)' :
          'Prepared by the same Lumen pipeline and data contract as the teal analysis app' + (m.data_created ? ' (data built ' + esc(m.data_created) + ')' : '')) +
          '. Story generated ' + esc(m.generated || '') + (m.version ? ' with lumen ' + esc(m.version) : '') + '.',
          m.is_synthetic ? '<b>The data are synthetic.</b> They look like a clinical trial but describe no real patients or medicine.' : '']),
        D.profile ? item('Showcase effects', ['These differences between the treatments were added on purpose, so the story has results to show:']
          .concat(arr(D.profile.showcase).map(function (x) { return '\u2022 ' + esc(x); }))) : null,
        item('Populations', ['<b>Efficacy</b>: intent-to-treat population (ITTFL = Y), by the treatment patients were assigned to.',
          '<b>Safety</b>: safety population (SAFFL = Y), by the treatment patients actually received. Both match the starting populations of the teal app.']),
        item('Methods', ['Survival: Kaplan\u2013Meier estimates; hazard ratios from a Cox model with Efron ties (unstratified); p-values from the log-rank test.',
          'Rates: Wilson 95% confidence intervals; differences between groups: Newcombe intervals. Means: 95% t-intervals. Explorer: Pearson correlation, Kruskal\u2013Wallis and chi-square tests.',
          'Everything is computed in your browser from the study data, so numbers update instantly as you filter.']),
        item('Please keep in mind', ['A confidence interval that includes no difference means the result could be due to chance. Subgroups and filtered selections are smaller, so their results are less certain.',
          'This story is for exploring and communicating results. It does not replace the statistical analysis plan, the validated outputs or the clinical study report.' +
          (m.teal_url ? ' For the full analysis, open the <a href="' + esc(m.teal_url) + '" target="_blank" rel="noopener">teal analysis app</a>.' : '')])),
      h('p', { 'class': 'ls-colophon' }, h('span', { 'class': 'ls-logo', 'aria-hidden': 'true' }), 'Lumen study story \u00b7 built on the teal.gallery analyses \u00b7 ',
        h('button', { type: 'button', 'class': 'ls-link', onclick: saveStandalone }, 'Save as HTML'), ' \u00b7 ',
        h('button', { type: 'button', 'class': 'ls-link', onclick: function () { openArticle(); } }, 'PDF article'))));
    return foot;
  }

  /* =========================================================================
   * 7. Filters, patient drawer, Shiny, boot
   * ======================================================================= */
  function buildLens() {
    var count = h('b'), label = h('span', { 'class': 'ls-lens-label' });
    var reset = h('button', { type: 'button', 'class': 'ls-lens-reset', 'aria-label': 'Show all patients', title: 'Show all patients', onclick: function () { setState({ filters: {} }); } }, '\u00d7');
    var lens = h('div', { 'class': 'ls-lens', role: 'region', 'aria-label': 'Patient filter' },
      h('button', { type: 'button', 'class': 'ls-lens-main', onclick: openSheet }, h('span', { 'class': 'ls-lens-dot' }), count, label, h('span', { 'class': 'ls-lens-cta' }, 'Filter')),
      reset,
      h('button', { type: 'button', 'class': 'ls-lens-share', title: 'Copy a link to this exact view', onclick: copyLink }, 'Share'));
    view(lens, function () {
      var n = nFiltered(), f = hasFilters();
      countUp(count, n, { duration: 500 });
      label.textContent = f ? ' of ' + fmt.int(D.N) + ' patients \u00b7 ' + filterSummary().join(' \u00b7 ') : ' patients \u00b7 everyone';
      lens.classList.toggle('ls-lens-active', f);
    });
    var lensObs = new IntersectionObserver(function (en) { lens.classList.toggle('ls-lens-hidden', en[0].isIntersecting); }, { threshold: 0.35 });
    setTimeout(function () { var hero = root.querySelector('.ls-hero'); if (hero) lensObs.observe(hero); }, 0);
    cleanups.push(function () { lensObs.disconnect(); });
    return lens;
  }
  function copyLink() {
    var link = shareLink();
    var done = function () { toast('Link copied \u2014 it opens this exact view.'); };
    if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(link).then(done, function () { prompt('Copy this link:', link); });
    else prompt('Copy this link:', link);
  }
  function sheet(title, sub, content, footer) {
    var close = function () { wrap.classList.remove('on'); setTimeout(function () { wrap.remove(); }, 350); document.removeEventListener('keydown', onKey); };
    var onKey = function (e) { if (e.key === 'Escape') close(); };
    var wrap = h('div', { 'class': 'ls-sheet-wrap' },
      h('div', { 'class': 'ls-backdrop', onclick: function () { close(); } }),
      h('div', { 'class': 'ls-sheet', role: 'dialog', 'aria-modal': 'true', 'aria-label': title },
        h('header', { 'class': 'ls-sheet-head' }, h('div', null, h('h3', null, title), sub ? h('p', null, sub) : null),
          h('button', { type: 'button', 'class': 'ls-icon-btn', 'aria-label': 'Close', onclick: function () { close(); } }, '\u00d7')),
        h('div', { 'class': 'ls-sheet-body' }, content),
        footer ? h('footer', { 'class': 'ls-sheet-foot' }, footer(close)) : null));
    root.appendChild(wrap);
    document.addEventListener('keydown', onKey);
    requestAnimationFrame(function () { wrap.classList.add('on'); });
    return { el: wrap, close: close };
  }
  function openSheet() {
    var codes = arr(D.meta.filters).filter(function (c) { return D.vars[c]; });
    var extra = ['_RESP', '_SAE', '_MAXGR'].filter(function (c) { return D.allVars[c]; });
    var countEl = h('b');
    var updateCount = function () { countEl.textContent = fmt.int(nFiltered()) + ' of ' + fmt.int(D.N) + ' patients'; };
    var groups = h('div', { 'class': 'ls-filter-groups' });
    function build() {
      clear(groups);
      codes.concat(extra).forEach(function (code) {
        var v = D.allVars[code], f = state.filters[code];
        if (v.type === 'cat') {
          var counts = new Array(v.levels.length).fill(0);
          v.values.forEach(function (x) { if (x != null) counts[x]++; });
          groups.appendChild(h('div', { 'class': 'ls-filter' }, h('p', { 'class': 'ls-filter-title' }, v.label),
            h('div', { 'class': 'ls-chips' }, v.levels.map(function (l, k) {
              if (!counts[k]) return null;
              var on = f && f.set[k];
              return h('button', { type: 'button', 'class': 'ls-chip' + (on ? ' on' : ''), onclick: function () {
                var fl = Object.assign({}, state.filters), cur = fl[code] ? Object.assign({}, fl[code].set) : {};
                if (cur[k]) delete cur[k]; else cur[k] = 1;
                var nsel = Object.keys(cur).length;
                if (!nsel || nsel === counts.filter(Boolean).length) delete fl[code]; else fl[code] = { type: 'cat', set: cur };
                setState({ filters: fl }); build(); updateCount();
              } }, v.display[k], h('em', null, fmt.int(counts[k])));
            }))));
        } else {
          var vals = v.values.filter(isNum), lo = Math.floor(Math.min.apply(null, vals)), hi = Math.ceil(Math.max.apply(null, vals));
          var step = hi - lo > 20 ? 1 : (hi - lo) / 100;
          var a = h('input', { type: 'range', min: lo, max: hi, step: step, value: f ? f.min : lo, 'aria-label': v.label + ' from' });
          var bb = h('input', { type: 'range', min: lo, max: hi, step: step, value: f ? f.max : hi, 'aria-label': v.label + ' to' });
          var out = h('span', { 'class': 'ls-range-out' }), fill = h('span', { 'class': 'ls-range-fill' });
          var apply = debounce(function () {
            var fl = Object.assign({}, state.filters), x = +a.value, y = +bb.value;
            if (x <= lo && y >= hi) delete fl[code]; else fl[code] = { type: 'num', min: Math.min(x, y), max: Math.max(x, y) };
            setState({ filters: fl }); updateCount();
          }, 140);
          var paint = function () {
            var x = Math.min(+a.value, +bb.value), y = Math.max(+a.value, +bb.value);
            out.textContent = fmt.sig(x) + ' \u2013 ' + fmt.sig(y);
            fill.style.left = (100 * (x - lo) / (hi - lo || 1)) + '%'; fill.style.width = (100 * (y - x) / (hi - lo || 1)) + '%';
          };
          a.addEventListener('input', function () { paint(); apply(); }); bb.addEventListener('input', function () { paint(); apply(); });
          paint();
          groups.appendChild(h('div', { 'class': 'ls-filter' }, h('p', { 'class': 'ls-filter-title' }, v.label, out),
            h('div', { 'class': 'ls-range' }, h('span', { 'class': 'ls-range-track' }), fill, a, bb)));
        }
      });
    }
    build(); updateCount();
    sheet('Focus on a group of patients', 'Everything on the page updates as you choose.', groups, function (close) {
      return [countEl, h('span', { 'class': 'ls-spacer' }),
        h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { setState({ filters: {} }); build(); updateCount(); } }, 'Reset'),
        h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: close }, 'Done')];
    });
  }

  // Patient record -------------------------------------------------------------------
  function openPatient(i) {
    hideTip();
    var V = D.vars, parts = [], sexV = D.role('sex'), ageV = D.role('age'), ctry = D.role('country');
    if (sexV && sexV.values[i] != null) parts.push(sexV.display[sexV.values[i]]);
    if (ageV && ageV.values[i] != null) parts.push(ageV.values[i] + ' years');
    if (ctry && ctry.values[i] != null) parts.push((COUNTRIES[ctry.levels[ctry.values[i]]] ? flag(COUNTRIES[ctry.levels[ctry.values[i]]][1]) + ' ' : '') + ctry.display[ctry.values[i]]);
    var planned = D.arm[i], actual = D.actarm[i];
    var body = h('div', { 'class': 'ls-patient' });
    body.appendChild(h('div', { 'class': 'ls-pt-head' }, h('span', { 'class': 'ls-avatar', style: { background: armColor(planned) } }, (sexV && sexV.values[i] != null ? sexV.display[sexV.values[i]].charAt(0) : '\u25CF')),
      h('div', null, h('p', { 'class': 'ls-pt-sub' }, parts.join(' \u00b7 ')),
        h('div', { 'class': 'ls-chips' }, h('span', { 'class': 'ls-tag', style: { '--c': armColor(planned) } }, armName(planned)),
          actual >= 0 && actual !== planned ? h('span', { 'class': 'ls-tag', style: { '--c': armColor(actual) } }, 'received ' + armName(actual)) : null,
          D.itt[i] ? h('span', { 'class': 'ls-tag' }, 'Intent-to-treat') : null, D.saf[i] ? h('span', { 'class': 'ls-tag' }, 'Safety') : null))));
    // outcomes
    var out = h('div', { 'class': 'ls-pt-outcomes' });
    var rp = D.rspBy[D.primaryRSP];
    if (rp && rp.values[i] != null) out.appendChild(h('div', { 'class': 'ls-pt-out' }, h('span', null, rp.name), h('b', { style: { color: rp.colors[rp.values[i]] } }, rp.display[rp.values[i]])));
    D.tte.forEach(function (p) {
      if (isNaN(p.time[i])) return;
      out.appendChild(h('div', { 'class': 'ls-pt-out' }, h('span', null, p.text.name),
        h('b', null, p.event[i] === 1 ? cap(p.text.died) + ' at ' + fmt.num(p.time[i]) + ' months' : 'No event \u00b7 followed ' + fmt.num(p.time[i]) + ' months')));
    });
    body.appendChild(h('h4', null, 'Outcomes')); body.appendChild(out);
    // timeline
    var A = D.ae, evs = A ? A.bySubj[i] : [];
    var tmax = 1;
    D.tte.forEach(function (p) { if (!isNaN(p.time[i])) tmax = Math.max(tmax, p.time[i]); });
    if (A && A.day) evs.forEach(function (k) { if (isNum(A.day[k])) tmax = Math.max(tmax, (A.end && isNum(A.end[k]) ? A.end[k] : A.day[k]) / 30.4375); });
    if (A && A.day && evs.length || D.tte.length) {
      var W = 440, lanes = Math.min(12, evs.length), Hh = 40 + lanes * 16 + D.tte.length * 18, x = linear(0, tmax, 8, W - 8);
      var svg = s('svg', { 'class': 'ls-svg ls-pt-timeline', viewBox: '0 0 ' + W + ' ' + Hh, width: '100%' });
      var g = s('g', { 'class': 'ls-axis' });
      ticks(0, tmax, 5).forEach(function (t) { g.appendChild(s('line', { x1: x(t), x2: x(t), y1: 0, y2: Hh - 22, 'class': 'ls-gridline' })); g.appendChild(s('text', { x: x(t), y: Hh - 6, 'text-anchor': 'middle' }, fmt.int(t))); });
      svg.appendChild(g);
      var yy = 8;
      D.tte.forEach(function (p) {
        if (isNaN(p.time[i])) return;
        svg.appendChild(s('line', { x1: x(0), x2: x(p.time[i]), y1: yy + 5, y2: yy + 5, stroke: armColor(planned), 'stroke-width': 3, 'stroke-linecap': 'round', opacity: 0.6 }));
        svg.appendChild(p.event[i] === 1 ? s('circle', { cx: x(p.time[i]), cy: yy + 5, r: 5, fill: '#FF3B30' }) : s('line', { x1: x(p.time[i]), x2: x(p.time[i]), y1: yy, y2: yy + 10, stroke: armColor(planned), 'stroke-width': 2 }));
        svg.appendChild(s('text', { x: x(0) + 2, y: yy - 1, 'class': 'ls-pt-lane' }, p.text.short));
        yy += 18;
      });
      if (A && A.day) evs.slice(0, 12).forEach(function (k) {
        var d0 = isNum(A.day[k]) ? A.day[k] / 30.4375 : null; if (d0 == null) return;
        var d1 = A.end && isNum(A.end[k]) ? A.end[k] / 30.4375 : d0 + 0.3, gr = A.grade ? A.grade[k] || 0 : 0;
        svg.appendChild(s('rect', { x: x(Math.max(0, d0)), y: yy + 4, width: Math.max(4, x(d1) - x(d0)), height: 10, rx: 5, fill: GRADE_COLORS[Math.min(5, gr)], stroke: A.ser && A.ser[k] ? '#FF3B30' : 'none', 'stroke-width': 1.5 }));
        yy += 16;
      });
      body.appendChild(h('h4', null, 'Timeline ', h('span', { 'class': 'ls-muted' }, 'months since start')));
      body.appendChild(svg);
    }
    if (A) {
      body.appendChild(h('h4', null, 'Adverse events ', h('span', { 'class': 'ls-muted' }, '(' + evs.length + ')')));
      body.appendChild(evs.length ? h('div', { 'class': 'ls-pt-aes' }, evs.slice().sort(function (a, b2) { return (A.day ? (A.day[a] || 0) - (A.day[b2] || 0) : 0); }).map(function (k) {
        var gr = A.grade ? A.grade[k] : null;
        return h('div', { 'class': 'ls-pt-ae' }, h('span', { 'class': 'ls-grade', style: { background: GRADE_COLORS[Math.min(5, gr || 0)] }, title: gradeLabel(gr) }, gr ? (A.severity ? gradeLabel(gr).charAt(0) : 'G' + gr) : '\u2013'),
          h('span', null, h('b', null, A.terms[A.term[k]]), h('em', null, [A.day && isNum(A.day[k]) ? 'day ' + A.day[k] : null, A.ser && A.ser[k] ? 'serious' : null, A.rel && A.rel[k] ? 'related' : null].filter(Boolean).join(' \u00b7 '))));
      })) : h('p', { 'class': 'ls-muted' }, 'No adverse events were reported.'));
    }
    // lab sparklines
    var labs = D.meas.filter(function (p) { return p.domain === 'Lab'; }).slice(0, 4);
    var sparks = labs.map(function (p) {
      var pts = []; for (var k = 0; k < p.subj.length; k++) if (p.subj[k] === i && isNum(p.aval[k])) pts.push([p.visit[k], p.aval[k], p.nr ? p.nr[k] : null]);
      if (pts.length < 2) return null;
      pts.sort(function (a, b2) { return a[0] - b2[0]; });
      var vs = pts.map(function (q) { return q[1]; }), lo = Math.min.apply(null, vs.concat(p.lo != null ? [p.lo] : [])), hi = Math.max.apply(null, vs.concat(p.hi != null ? [p.hi] : []));
      var sx = linear(0, Math.max(1, p.visits.length - 1), 4, 156), sy = linear(lo, hi > lo ? hi : lo + 1, 36, 4);
      var sv = s('svg', { viewBox: '0 0 160 40', width: 160, height: 40, 'class': 'ls-svg' });
      if (p.lo != null && p.hi != null) sv.appendChild(s('rect', { x: 0, width: 160, y: sy(p.hi), height: Math.max(0, sy(p.lo) - sy(p.hi)), 'class': 'ls-normal-band' }));
      sv.appendChild(s('path', { d: pts.map(function (q, j) { return (j ? 'L' : 'M') + sx(q[0]) + ',' + sy(q[1]); }).join(''), fill: 'none', stroke: armColor(planned), 'stroke-width': 2 }));
      pts.forEach(function (q) { sv.appendChild(s('circle', { cx: sx(q[0]), cy: sy(q[1]), r: 2.5, fill: q[2] === 1 ? '#FF3B30' : q[2] === -1 ? '#FF9F0A' : armColor(planned) })); });
      return h('div', { 'class': 'ls-spark-row' }, h('span', null, h('b', null, p.code), h('em', null, fmt.sig(vs[vs.length - 1]) + (p.unit ? ' ' + p.unit : ''))), sv);
    }).filter(Boolean);
    if (sparks.length) { body.appendChild(h('h4', null, 'Lab values over time')); body.appendChild(h('div', { 'class': 'ls-sparks' }, sparks)); }
    // profile
    var prof = h('dl', { 'class': 'ls-pt-profile' });
    Object.keys(V).forEach(function (code) {
      var v = V[code], x = v.values[i]; if (x == null) return;
      prof.appendChild(h('div', null, h('dt', null, v.label), h('dd', null, v.type === 'num' ? fmt.sig(x) : v.display[x])));
    });
    body.appendChild(h('h4', null, 'Profile')); body.appendChild(prof);
    sheet(shortId(D.ids[i]), String(D.ids[i]), body).el.classList.add('ls-drawer');
  }
  function cap(x) { return x.charAt(0).toUpperCase() + x.slice(1); }

  // Study setup: disease area, design and data -------------------------------------------
  var BASE = null; // the study data as embedded (or loaded in Shiny), before any study setup
  var pendingNonce = null;
  function currentSetup() { return (D && D.meta.setup) || {}; }
  function baseInfo() {
    var m = BASE && BASE.meta || {}, n = BASE && BASE.subjects ? arr(BASE.subjects.id).length : 0;
    var real = m.is_synthetic === false;
    var label = !n ? '' : real ? 'Your study data' + (m.data_dir ? ' (' + m.data_dir + ')' : '') :
      m.source === 'synthetic' ? 'Synthetic study from random.cdisc.data' : 'Example study from random.cdisc.data';
    return { n: n, real: real, label: label };
  }
  function rebuild(setup, after) {
    busy(true, 'Building the study\u2026', true);
    setTimeout(function () {
      try {
        var raw = makeStudy(BASE, setup);
        mount(root, raw, { keepScroll: window.scrollY, fresh: true });
        busy(false);
        var pr = D.profile;
        toast((pr ? pr.title + ' \u00b7 ' + pr.area : 'Study') + ': ' + plural(D.N, 'patient') + ', ' + plural(D.plannedArms.length, 'group') +
          (D.nCountries ? ', ' + plural(D.nCountries, 'country', 'countries') : '') + ' \u00b7 built in ' + (D.meta.build_ms < 1000 ? Math.max(1, D.meta.build_ms) + ' ms' : fmt.num(D.meta.build_ms / 1000, 1) + ' s'));
        if (after) after();
      } catch (e) { busy(false); if (window.console) console.error(e); toast('The study could not be built: ' + e.message); }
    }, 30);
  }
  function areaCards(value, onPick) {
    var cards = [{ key: 'none', area: 'No disease area', title: 'Generic labels', disease: 'The synthetic data as generated (Drug X, Placebo, Combination)' }]
      .concat(Object.keys(PROFILES ? PROFILES.profiles : {}).map(function (k) { var p = PROFILES.profiles[k]; return { key: k, area: p.area, title: p.title, disease: p.disease }; }));
    return h('div', { 'class': 'ls-area-grid', role: 'radiogroup', 'aria-label': 'Disease area' }, cards.map(function (c) {
      return h('button', { type: 'button', role: 'radio', 'aria-checked': String(c.key === value), 'class': 'ls-area' + (c.key === value ? ' on' : '') + (c.key === 'none' ? ' ls-area-none' : ''),
        onclick: function () { onPick(c.key); } },
        h('b', null, c.area), h('span', null, c.title), h('em', null, c.disease));
    }));
  }
  function field(label, hint, control) {
    return h('div', { 'class': 'ls-field' }, h('div', { 'class': 'ls-field-head' }, h('p', { 'class': 'ls-filter-title' }, label), hint ? h('p', { 'class': 'ls-field-hint', html: hint }) : null), control);
  }
  function numberBox(value, min, max, onChange, attrs) {
    var el = h('input', Object.assign({ type: 'number', 'class': 'ls-input', min: min, max: max, step: 1, value: value, inputmode: 'numeric' }, attrs || {}));
    el.addEventListener('change', function () { var v = clamp(Math.round(+el.value || min), min, max); el.value = v; onChange(v); });
    return el;
  }
  function openSetup(focusData) {
    var info = baseInfo(), shinyCfg = D.meta.shiny || null, inShiny = D.meta.mode === 'shiny' && window.Shiny && shinyCfg;
    var draft = normalizeSetup(currentSetup(), BASE);
    var maxN = Math.min((shinyCfg && shinyCfg.max_n) || D.meta.max_n || 1500, 1500);
    var body = h('div', { 'class': 'ls-setup' });
    function prof() { return PROFILES && PROFILES.profiles[draft.area]; }
    function set(patch, redraw) { Object.assign(draft, patch); if (redraw !== false) render(); }
    function render() {
      clear(body);
      var p = prof(), fictitious = !!p;
      // 1. disease area
      body.appendChild(h('section', { 'class': 'ls-setup-sec' },
        h('h4', null, 'Disease area'),
        h('p', { 'class': 'ls-muted' }, 'Each area is a fictitious but realistic study: treatments, endpoints, countries, patients and showcase results. Pick one, then adjust the design.'),
        areaCards(draft.area, function (k) {
          var q = PROFILES && PROFILES.profiles[k];
          set({ area: k, arms: q ? q.default_arms : draft.arms, patients: q ? (draft.source === 'simulated' ? q.patients : Math.min(q.patients, info.n)) : draft.patients,
            source: info.real && k !== 'none' ? 'simulated' : draft.source, drug: '', study_name: '' });
        })));
      // 2. patients
      var srcOpts = [{ value: 'simulated', label: 'Simulated (instant)' }];
      if (info.n) srcOpts.push({ value: 'file', label: info.real ? 'Your data' : 'From this file' });
      // real data: a subset of the patients; otherwise up to maxN (beyond the file, patients are simulated)
      var nMax = draft.source === 'file' && info.real ? info.n : maxN;
      var nRange = h('input', { type: 'range', min: 20, max: nMax, step: 1, value: draft.patients, 'aria-label': 'Number of patients' });
      var beyondFile = function () { return draft.source === 'file' && !info.real && draft.patients > info.n; };
      var toSimulated = function () { if (beyondFile()) set({ source: 'simulated' }); };
      var nBox = numberBox(draft.patients, 20, nMax, function (v) { draft.patients = v; nRange.value = v; hint(); toSimulated(); });
      nRange.addEventListener('input', function () { draft.patients = +nRange.value; nBox.value = nRange.value; hint(); });
      nRange.addEventListener('change', toSimulated);
      var countryHint = h('span'), nHint = h('p', { 'class': 'ls-field-hint' });
      function nText() {
        if (draft.source !== 'file') return 'From 20 to ' + fmt.int(maxN) + '.';
        if (info.real) return 'Up to ' + fmt.int(info.n) + ' (a random subset of your data).';
        return beyondFile() ? 'More than the ' + fmt.int(info.n) + ' patients of the file: they will be simulated.' :
          'From 20 to ' + fmt.int(maxN) + '. Up to ' + fmt.int(info.n) + ' come from the file; more are simulated.';
      }
      function hint() {
        countryHint.textContent = 'about ' + fmt.int(Math.ceil(draft.patients / 10)) + '\u2013' + fmt.int(Math.ceil(draft.patients / 10) + 2);
        nHint.textContent = nText();
      }
      hint();
      body.appendChild(h('section', { 'class': 'ls-setup-sec' },
        h('h4', null, 'Patients'),
        info.n ? field('Where the patients come from', draft.source === 'file' ? (info.real ? 'Your study data are shown as they are: no fictitious labels or effects.' :
          esc(info.label) + ', ' + fmt.int(info.n) + ' patients, prepared by the same R pipeline as the teal app.') :
          'New synthetic patients, generated in your browser in a moment. Same seed, same study.',
          segmented(srcOpts, draft.source, function (v) {
            var q = prof();
            set({ source: v, patients: v === 'file' ? Math.min(info.n, q ? q.patients : info.n) : q ? q.patients : draft.patients,
              area: v === 'file' && info.real ? 'none' : draft.area });
          })) : null,
        h('div', { 'class': 'ls-field' }, h('div', { 'class': 'ls-field-head' }, h('p', { 'class': 'ls-filter-title' }, 'Number of patients'), nHint),
          h('div', { 'class': 'ls-range-row' }, h('div', { 'class': 'ls-range ls-range-single' }, nRange), nBox)),
        field('Random seed', 'Changes who the patients are and how they are assigned. The same seed always gives the same study.',
          h('div', { 'class': 'ls-seed' }, numberBox(draft.seed, 0, 2147483647, function (v) { draft.seed = v; }),
            h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { set({ seed: Math.floor(Math.random() * 999983) }); } }, 'New seed')))));
      // 3. design (fictitious studies)
      if (fictitious) {
        var customCountries = draft.countries !== 'auto';
        var cBox = numberBox(customCountries ? draft.countries : Math.ceil(draft.patients / 10), 1, Math.min(draft.patients, 200), function (v) { draft.countries = v; });
        cBox.disabled = !customCountries;
        var poolSize = PROFILES ? Object.keys(PROFILES.regions).length : 78;
        body.appendChild(h('section', { 'class': 'ls-setup-sec' },
          h('h4', null, 'Study design'),
          field('Treatment groups', (function () {
            var byRank = p.arms.slice().sort(function (a, b) { return a.rank - b.rank; });
            return '2: ' + esc(byRank[1].short) + ' vs ' + esc(byRank[0].short.toLowerCase()) + '. 3 adds ' + esc(byRank[2].short) + '; 4 adds ' + esc(byRank[3].short) + '.';
          })(),
            segmented([2, 3, 4].map(function (k) { return { value: k, label: k + (k === p.default_arms ? ' (study)' : '') }; }), draft.arms, function (v) { set({ arms: v }); })),
          field('Allocation', 'How many patients each group gets. The study design of ' + esc(p.title) + ' is ' + esc(p.allocation) + '.',
            segmented([{ value: 'design', label: 'Study design' }, { value: 'equal', label: 'Equal' }, { value: '2:1', label: '2 : 1 vs placebo' }], draft.allocation, function (v) { set({ allocation: v }, false); })),
          field('Countries', 'Automatic: at least one country per 10 patients (' + '<span class="ls-country-hint"></span>' + '), up to ' + poolSize + ', starting with the countries typical of the disease area.',
            h('div', { 'class': 'ls-seed' }, segmented([{ value: 'auto', label: 'Automatic' }, { value: 'custom', label: 'Choose' }], customCountries ? 'custom' : 'auto', function (v) {
              if (v === 'auto') { draft.countries = 'auto'; cBox.disabled = true; } else { draft.countries = +cBox.value; cBox.disabled = false; cBox.focus(); }
            }), cBox)),
          field('Treatment effect', 'How different the treatments are. \u201cNone\u201d is a study where the drug does not work: every difference is chance.',
            segmented([{ value: 'none', label: 'None' }, { value: 'weaker', label: 'Weaker' }, { value: 'designed', label: 'As designed' }, { value: 'stronger', label: 'Stronger' }], draft.effect, function (v) { set({ effect: v }, false); }))));
        body.querySelector('.ls-country-hint').appendChild(countryHint);
        body.appendChild(h('section', { 'class': 'ls-setup-sec' },
          h('h4', null, 'Names'),
          h('div', { 'class': 'ls-two' },
            field('Study name', null, h('input', { type: 'text', 'class': 'ls-input ls-input-wide', value: draft.study_name, placeholder: p.title, maxlength: 60,
              oninput: function (e) { draft.study_name = e.target.value; } })),
            field('Drug name', null, h('input', { type: 'text', 'class': 'ls-input ls-input-wide', value: draft.drug, placeholder: p.drug, maxlength: 40,
              oninput: function (e) { draft.drug = e.target.value; } })))));
      }
      // 4. your own data
      body.appendChild(dataSection(inShiny, shinyCfg));
      if (focusData) { var ds = body.querySelector('.ls-setup-data'); if (ds) setTimeout(function () { ds.scrollIntoView({ block: 'start' }); }, 350); focusData = false; }
    }
    render();
    sheet('Study setup', 'Reshape this fictitious study or load your own data. It rebuilds in a moment, with the same options in the app, the report and the HTML file.', body, function (close) {
      return [h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () { draft = normalizeSetup(BASE && BASE.meta && BASE.meta.setup || {}, BASE); render(); } }, 'Reset'),
        h('span', { 'class': 'ls-spacer' }),
        h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: close }, 'Cancel'),
        h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: function () { close(); rebuild(draft); } }, 'Build the study')];
    }).el.classList.add('ls-sheet-setup');
  }
  function codeLine(code) {
    return h('div', { 'class': 'ls-code' }, h('code', null, code), h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: function () {
      var done = function () { toast('Copied.'); };
      if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(code).then(done, function () { prompt('Copy:', code); }); else prompt('Copy:', code);
    } }, 'Copy'));
  }
  function dataSection(inShiny, cfg) {
    var sec = h('section', { 'class': 'ls-setup-sec ls-setup-data' }, h('h4', null, 'Your own study data'),
      h('p', { 'class': 'ls-muted' }, 'Use ADaM datasets (ADSL required; ADTTE, ADRS, ADAE, ADLB, ADVS, ADEG and ADQS when available) as parquet, SAS (.sas7bdat, .xpt) or csv files, one file per dataset, named like adsl.sas7bdat. Real data are shown as they are.'));
    if (inShiny && (cfg.upload || cfg.folder)) {
      if (cfg.upload) sec.appendChild(field('Upload files', 'Select all the files of the study at once' + (cfg.max_upload_mb ? ' (up to ' + cfg.max_upload_mb + ' MB)' : '') + '.',
        h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: function () {
          var inp = document.getElementById('lumen_story_files');
          if (!inp) { toast('File upload is not available.'); return; }
          inp.onchange = function () { if (inp.files && inp.files.length) { closeSheets(); busy(true, 'Reading ' + plural(inp.files.length, 'file') + '\u2026'); } };
          inp.click();
        } }, 'Choose files\u2026')));
      if (cfg.folder) {
        var path = h('input', { type: 'text', 'class': 'ls-input ls-input-wide', placeholder: cfg.data_root ? cfg.data_root + '/my-study' : '/path/to/adam', value: cfg.data_root || '' });
        sec.appendChild(field('Folder on the server', cfg.data_root ? 'A folder inside ' + esc(cfg.data_root) + '.' : 'The folder with the study files, as seen by the computer running the app.',
          h('div', { 'class': 'ls-seed' }, path, h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: function () {
            if (!path.value.trim()) { path.focus(); return; }
            pendingNonce = String(Date.now());
            window.Shiny.setInputValue('lumen_story_request', { action: 'folder', path: path.value.trim(), nonce: pendingNonce }, { priority: 'event' });
            closeSheets(); busy(true, 'Reading the study files\u2026');
          } }, 'Load'))));
      }
    } else {
      sec.appendChild(h('p', { 'class': 'ls-muted' }, inShiny ? 'Loading data is switched off in this app.' :
        'This page runs without a server, so it cannot read data files itself. In R, point the story at your folder:'));
      if (!inShiny) {
        sec.appendChild(codeLine('lumen::export_story_html("study.html", data_dir = "path/to/adam")'));
        sec.appendChild(h('p', { 'class': 'ls-muted' }, 'or explore the data in the app, where you can also upload files:'));
        sec.appendChild(codeLine('lumen::run_story(data_dir = "path/to/adam")'));
      }
    }
    return sec;
  }
  function closeSheets() { [].forEach.call(root.querySelectorAll('.ls-sheet-wrap'), function (w) { w.classList.remove('on'); setTimeout(function () { w.remove(); }, 350); }); }
  function busy(on, msg, quick) {
    var el = root.querySelector('.ls-busy');
    if (on && !el) {
      el = h('div', { 'class': 'ls-busy' }, h('div', { 'class': 'ls-busy-card' }, h('span', { 'class': 'ls-busy-ring' }), h('p', null, msg || 'Working\u2026'),
        quick ? null : h('p', { 'class': 'ls-muted' }, 'This can take a few seconds.')));
      root.appendChild(el); requestAnimationFrame(function () { el.classList.add('on'); });
    }
    if (!on && el) { el.classList.remove('on'); setTimeout(function () { el.remove(); }, 300); }
  }
  function onShinyMessage(msg) {
    if (pendingNonce && msg.nonce && msg.nonce !== pendingNonce) return;
    busy(false);
    if (!msg.ok) { toast('Could not load the study: ' + (msg.message || 'unknown error')); return; }
    var data; try { data = JSON.parse(msg.json); } catch (e) { toast('The study data could not be read.'); return; }
    start(root, data, data.meta && data.meta.setup || { source: 'file' }, { keepScroll: 0, fresh: true });
    toast('Loaded ' + (D.meta.data_dir ? D.meta.data_dir + ': ' : 'the study: ') + plural(D.N, 'patient') + ', ' + plural(D.plannedArms.length, 'group') + '.');
  }

  // Article: the story as a journal-style PDF ------------------------------------------
  // A print layout built from the same numbers as the page, in the manner of a journal
  // article (Nature, Science, JAMA): title and standfirst, key points, structured
  // abstract, then participants, the patient journey (one panel per step), efficacy,
  // safety and measurements, with numbered figures and three-line tables, methods and
  // article information. It always uses the light "paper" style, follows the current
  // study, comparison and filters, and is opened as a preview ("PDF" button) that the
  // browser saves as PDF (print dialog), or printed headlessly by lumen::export_story_pdf().
  var ART = { host: null, style: null, auto: false };
  function artPct(x, n, d) { return n ? fmt.int(x) + ' (' + (100 * x / n).toFixed(d == null ? 1 : d) + ')' : '\u2013'; }
  function artCI(lo, hi, d, pct) {
    var f = function (v) { return v == null || !isFinite(v) ? 'NR' : pct ? (100 * v).toFixed(d == null ? 1 : d) : Number(v).toFixed(d == null ? 2 : d); };
    return f(lo) + '\u2013' + f(hi);
  }
  function artMed(fit) {
    if (!fit || !fit.n) return '\u2013';
    if (fit.median == null) return 'NR';
    return fmt.num(fit.median) + ' (' + (fit.medianLo != null ? fmt.num(fit.medianLo) : 'NR') + '\u2013' + (fit.medianHi != null ? fmt.num(fit.medianHi) : 'NR') + ')';
  }
  function artHeadN(name, n) { return [name, h('br'), h('span', { 'class': 'lsa-n' }, '(n = ' + fmt.int(n) + ')')]; }
  function artP(p) { return p == null || !isFinite(p) ? '\u2013' : p < 0.001 ? '<.001' : p < 0.01 ? p.toFixed(3).replace(/^0/, '') : p.toFixed(2).replace(/^0/, ''); }
  function artPlain(html) { var t = document.createElement('div'); t.innerHTML = html; return t.textContent; }
  function artTitle() {
    var m = D.meta;
    return m.title || (D.profile && D.profile.title) || ('Study ' + (m.study_id || ''));
  }

  // a three-line table: head = [labels], rows = [{ label, cells, group, indent, strong }]
  function artTable(no, caption, head, rows, notes, opts) {
    opts = opts || {};
    var table = h('table', { 'class': 'lsa-tab' + (opts.cls ? ' ' + opts.cls : '') },
      h('thead', null, h('tr', null, head.map(function (x, j) { return h('th', { 'class': j ? 'lsa-num' : null }, x); }))),
      h('tbody', null, rows.map(function (r) {
        if (r.group) return h('tr', { 'class': 'lsa-group' }, h('td', { colspan: head.length }, r.group));
        return h('tr', { 'class': (r.indent ? 'lsa-indent' : '') + (r.strong ? ' lsa-strong' : '') },
          h('td', null, r.label), r.cells.map(function (c) { return h('td', { 'class': 'lsa-num' }, c == null ? '\u2013' : c); }));
      })));
    return h('figure', { 'class': 'lsa-table' + (opts.wide ? '' : '') },
      h('figcaption', null, h('b', null, 'Table ' + no + '. '), caption), table,
      notes && notes.length ? h('p', { 'class': 'lsa-tnote' }, notes.join(' ')) : null);
  }
  function artFigure(no, title, legendText, content, opts) {
    opts = opts || {};
    return h('figure', { 'class': 'lsa-fig' + (opts.cls ? ' ' + opts.cls : '') }, content,
      h('figcaption', null, h('b', null, 'Figure ' + no + '. '), h('b', { 'class': 'lsa-figtitle' }, title), Array.isArray(legendText) ? legendText : legendText ? ' ' + legendText : ''));
  }
  function artSvg(W, H, label) {
    return s('svg', { 'class': 'lsa-svg', viewBox: '0 0 ' + W + ' ' + H, width: W, height: H, role: 'img', 'aria-label': label || '',
      preserveAspectRatio: 'xMinYMin meet' });
  }
  function artText(svg, x, y, txt, attrs) { var t = s('text', Object.assign({ x: x, y: y }, attrs || {}), String(txt)); svg.appendChild(t); return t; }
  function artLine(svg, x1, y1, x2, y2, attrs) { svg.appendChild(s('line', Object.assign({ x1: x1, y1: y1, x2: x2, y2: y2 }, attrs || {}))); }
  function artFit(txt, max) { txt = String(txt); return txt.length > max ? txt.slice(0, Math.max(1, max - 1)) + '\u2026' : txt; }

  // Kaplan-Meier curves with the numbers at risk under the axis
  function artKM(curves, o) {
    o = o || {};
    curves = curves.filter(function (c) { return c.fit && c.fit.n > 0; });
    var W = o.width || 640, left = o.small ? 64 : 92, right = 14, top = 22, ph = o.small ? 150 : 220;
    var riskH = 14 + 12 * curves.length, H = top + ph + 30 + riskH + 4;
    var svg = artSvg(W, H, o.label);
    if (!curves.length) return svg;
    var tmax = Math.max.apply(null, curves.map(function (c) { return c.fit.tmax; })) || 1;
    var tk = ticks(0, tmax, o.small ? 4 : 7), tEnd = Math.max(tmax, tk[tk.length - 1] || tmax);
    // the y axis starts above 0 when every curve stays high (the ticks say where it starts)
    var minS = Math.min.apply(null, curves.map(function (c) { return Math.min.apply(null, c.fit.s); }));
    var y0 = minS > 0.55 ? Math.max(0, Math.floor((minS - 0.06) * 10) / 10) : 0;
    var x = linear(0, tEnd, left, W - right), y = linear(y0, 1, top + ph, top);
    var ytk = y0 ? ticks(y0, 1, 4) : [0, 0.25, 0.5, 0.75, 1];
    ytk.forEach(function (v) {
      artLine(svg, left, y(v), W - right, y(v), { 'class': v > y0 + 1e-9 ? 'lsa-grid' : 'lsa-axis' });
      artText(svg, left - 6, y(v) + 3, Math.round(v * 100), { 'class': 'lsa-tick', 'text-anchor': 'end' });
    });
    if (y0) svg.appendChild(s('path', { d: 'M' + (left - 4) + ',' + (top + ph - 9) + 'l8,-4M' + (left - 4) + ',' + (top + ph - 5) + 'l8,-4', stroke: '#6b6860', 'stroke-width': 0.8 }));   // axis break
    artText(svg, 12, top + ph / 2, o.yLabel || 'Probability, %', { 'class': 'lsa-axis-title', transform: 'rotate(-90 12 ' + (top + ph / 2) + ')', 'text-anchor': 'middle' });
    artLine(svg, left, top, left, top + ph, { 'class': 'lsa-axis' });
    tk.forEach(function (t) {
      artLine(svg, x(t), top + ph, x(t), top + ph + 3, { 'class': 'lsa-axis' });
      artText(svg, x(t), top + ph + 13, fmt.int(t), { 'class': 'lsa-tick', 'text-anchor': 'middle' });
    });
    artText(svg, (left + W - right) / 2, top + ph + 26, o.xLabel || 'Time since the start of the study, months', { 'class': 'lsa-axis-title', 'text-anchor': 'middle' });
    curves.forEach(function (c) {
      svg.appendChild(s('path', { d: stepPath(c.fit, x, y, 's', c.fit.tmax), fill: 'none', stroke: c.color, 'stroke-width': 1.4, 'stroke-linejoin': 'round' }));
      var cens = c.fit.cens.length > 400 ? c.fit.cens.filter(function (q, i) { return i % Math.ceil(c.fit.cens.length / 400) === 0; }) : c.fit.cens;
      var d = cens.map(function (q) { return 'M' + x(q[0]).toFixed(1) + ',' + (y(q[1]) - 2.5).toFixed(1) + 'v5'; }).join('');
      if (d) svg.appendChild(s('path', { d: d, stroke: c.color, 'stroke-width': 0.8 }));
    });
    // key, above the plot
    var kx = left;
    curves.forEach(function (c) {
      var lbl = artFit(c.label, o.small ? 14 : 28);
      artLine(svg, kx, 7, kx + 12, 7, { stroke: c.color, 'stroke-width': 1.8 });
      artText(svg, kx + 15, 10, lbl, { 'class': 'lsa-key' });
      kx += 24 + lbl.length * (o.small ? 3.9 : 4.1);
    });
    if (o.note) artText(svg, left + 8, top + ph - 8, o.note, { 'class': 'lsa-key lsa-key-note' });
    // numbers at risk
    var ry = top + ph + 42;
    artText(svg, 0, ry, 'No. at risk', { 'class': 'lsa-risk-head' });
    curves.forEach(function (c, i) {
      var yy = ry + 13 + i * 12;
      artText(svg, 0, yy, artFit(c.label, o.small ? 10 : 16), { 'class': 'lsa-risk-label', fill: c.color });
      tk.forEach(function (t) { artText(svg, x(t), yy, fmt.int(atRisk(c.times, t)), { 'class': 'lsa-risk', 'text-anchor': 'middle' }); });
    });
    return svg;
  }

  // forest plot: rows = [{ label, header, res: compareTTE(), all }]
  function artForest(rows, armA, armB) {
    var rowH = 15, W = 640, top = 30, left = 262, plotW = 240, nCol = 236, hrCol = 528;
    var data = rows.filter(function (r) { return r.header || (r.res && r.res.cox); });
    var H = top + data.length * rowH + 30, svg = artSvg(W, H, 'Subgroup hazard ratios');
    var cis = data.filter(function (r) { return r.res; }).map(function (r) { return r.res.cox; });
    var lo = Math.max(0.05, Math.min.apply(null, cis.map(function (c) { return c.lo; }).concat([0.5])));
    var hi = Math.min(20, Math.max.apply(null, cis.map(function (c) { return c.hi; }).concat([2])));
    var L0 = Math.log(lo) - 0.08, L1 = Math.log(hi) + 0.08, px = function (v) { return left + (clamp(Math.log(v), L0, L1) - L0) / (L1 - L0) * plotW; };
    artText(svg, 0, 12, 'Subgroup', { 'class': 'lsa-col-head' });
    artText(svg, nCol, 12, 'No. of patients', { 'class': 'lsa-col-head', 'text-anchor': 'end' });
    artText(svg, nCol, 23, armName(armA) + ' / ' + armName(armB), { 'class': 'lsa-tick', 'text-anchor': 'end' });
    artText(svg, hrCol, 12, 'HR (95% CI)', { 'class': 'lsa-col-head' });
    var maxN = Math.max.apply(null, data.filter(function (r) { return r.res; }).map(function (r) { return r.res.n[0] + r.res.n[1]; }).concat([1]));
    artLine(svg, px(1), top - 4, px(1), top + data.length * rowH, { 'class': 'lsa-axis' });
    data.forEach(function (r, i) {
      var yy = top + i * rowH + 10;
      if (r.header) { artText(svg, 0, yy, r.header, { 'class': 'lsa-row-head' }); return; }
      var c = r.res.cox;
      artText(svg, r.all ? 0 : 10, yy, artFit(r.label, 36), { 'class': r.all ? 'lsa-row-head' : 'lsa-row' });
      artText(svg, nCol, yy, fmt.int(r.res.n[0]) + ' / ' + fmt.int(r.res.n[1]), { 'class': 'lsa-row', 'text-anchor': 'end' });
      artLine(svg, px(c.lo), yy - 3.5, px(c.hi), yy - 3.5, { stroke: '#3a3834', 'stroke-width': 1 });
      if (r.all) svg.appendChild(s('path', { d: 'M' + px(c.hr) + ',' + (yy - 8) + 'l5,4.5l-5,4.5l-5,-4.5z', fill: '#1c1b18' }));
      else { var sz = 2 + 4 * Math.sqrt((r.res.n[0] + r.res.n[1]) / maxN); svg.appendChild(s('rect', { x: px(c.hr) - sz / 2, y: yy - 3.5 - sz / 2, width: sz, height: sz, fill: armColor(armA) })); }
      artText(svg, hrCol, yy, c.hr.toFixed(2) + ' (' + c.lo.toFixed(2) + '\u2013' + c.hi.toFixed(2) + ')', { 'class': 'lsa-row' });
    });
    var ay = top + data.length * rowH + 4;
    artLine(svg, left, ay, left + plotW, ay, { 'class': 'lsa-axis' });
    [0.1, 0.25, 0.5, 1, 2, 4, 10].filter(function (t) { return Math.log(t) >= L0 && Math.log(t) <= L1; }).forEach(function (t) {
      artLine(svg, px(t), ay, px(t), ay + 3, { 'class': 'lsa-axis' });
      artText(svg, px(t), ay + 12, String(t), { 'class': 'lsa-tick', 'text-anchor': 'middle' });
    });
    artText(svg, px(1) - 6, ay + 24, '\u2190 Favours ' + armName(armA), { 'class': 'lsa-tick', 'text-anchor': 'end' });
    artText(svg, px(1) + 6, ay + 24, 'Favours ' + armName(armB) + ' \u2192', { 'class': 'lsa-tick' });
    return svg;
  }

  // one panel of the journey: groups of dots (one per patient, or per few patients)
  function artDots(groups, o) {
    o = o || {};
    var W = o.width || 300, H = o.height || 190, labelH = 30, gap = 12, k = Math.max(1, groups.length);
    var nmax = Math.max.apply(null, groups.map(function (g) { return g.items.length; }).concat([1]));
    var unit = nmax > 700 ? Math.ceil(nmax / 600) : 1;
    var gw = (W - gap * (k - 1)) / k, gh = H - labelH - 4, pitch = 1.6;
    for (var p = 12; p >= 1.6; p -= 0.1) { if (Math.floor(gw / p) * Math.floor(gh / p) >= Math.ceil(nmax / unit)) { pitch = p; break; } }
    // no more height than the dots need (small studies)
    var rowsUsed = Math.ceil(Math.ceil(nmax / unit) / Math.max(1, Math.floor(gw / pitch)));
    H = Math.min(H, Math.ceil(labelH + 4 + rowsUsed * pitch + 4));
    var svg = artSvg(W, H, o.label), r = Math.max(0.55, pitch * 0.39);
    groups.forEach(function (g, gi) {
      var x0 = gi * (gw + gap), cols = Math.max(1, Math.floor(gw / pitch));
      var items = unit > 1 ? g.items.filter(function (q, i) { return i % unit === 0; }) : g.items;
      var used = Math.min(cols, items.length), xoff = x0 + (gw - used * pitch) / 2;
      items.forEach(function (it, i) {
        var cx = xoff + (i % cols) * pitch + pitch / 2, cy = labelH + 4 + Math.floor(i / cols) * pitch + pitch / 2;
        svg.appendChild(s('circle', { cx: cx.toFixed(1), cy: cy.toFixed(1), r: r.toFixed(2), fill: it.color, 'fill-opacity': it.alpha == null ? 1 : it.alpha }));
      });
      artText(svg, x0 + gw / 2, 11, artFit(g.label, Math.max(8, Math.floor(gw / 5.6))), { 'class': 'lsa-dot-label', 'text-anchor': 'middle', fill: g.color || null });
      if (g.sub) artText(svg, x0 + gw / 2, 23, artFit(g.sub, Math.max(8, Math.floor(gw / 4.9))), { 'class': 'lsa-dot-sub', 'text-anchor': 'middle' });
    });
    svg.__unit = unit;
    return svg;
  }
  function artKeyRow(items) {
    return h('p', { 'class': 'lsa-keyrow' }, items.map(function (it) {
      return h('span', null, h('i', { style: { background: it.color, opacity: it.alpha == null ? 1 : it.alpha } }), it.label);
    }));
  }

  // the journey, step by step, as a multi-panel figure
  function artJourney(itt) {
    var m = mask(), panels = [], letters = 'abcdefgh';
    var subgroupVars = arr(D.meta.subgroups).filter(function (c) { return D.vars[c] && D.vars[c].type === 'cat'; });
    var who = subgroupVars[0] ? D.vars[subgroupVars[0]] : null, prim = D.tteBy[D.primaryTTE], rp = D.rspBy[D.primaryRSP];
    var grad = [hexRgb('#0A84FF'), hexRgb('#5E5CE6'), hexRgb('#BF5AF2'), hexRgb('#FF375F')];
    var gradAt = function (f) {
      var q = clamp(f, 0, 0.9999) * (grad.length - 1), k = Math.floor(q), t = q - k, a = grad[k], c2 = grad[k + 1];
      return 'rgb(' + [0, 1, 2].map(function (j) { return Math.round(a[j] + (c2[j] - a[j]) * t); }).join(',') + ')';
    };
    var byArm = function (include, grp, color, order, alpha) {
      var groups = {}, list = [];
      for (var i = 0; i < D.N; i++) {
        if (!m[i] || !include(i)) continue;
        var g = grp(i); if (g < 0) continue;
        if (!groups[g]) { groups[g] = []; list.push(g); }
        groups[g].push(i);
      }
      list.sort(function (a, b2) { return a - b2; });
      return list.map(function (g) {
        var ids = groups[g].slice().sort(function (a, b2) { return order(a) - order(b2) || a - b2; });
        return { arm: g, ids: ids, label: armName(g), color: armColor(g), items: ids.map(function (i) { return { color: color(i), alpha: alpha ? alpha(i) : 1 }; }) };
      });
    };
    var add = function (title, groups, caption, key) { panels.push({ title: title, groups: groups, caption: caption, key: key }); };
    // a: everyone
    var all = []; for (var i = 0; i < D.N; i++) if (m[i] && D.arm[i] >= 0) all.push(i);
    add('Every dot is a patient', [{ label: fmt.int(all.length) + ' patients', color: null, items: all.map(function (i, j) { return { color: gradAt(j / Math.max(1, all.length - 1)) }; }) }],
      'The ' + fmt.int(all.length) + ' patients' + (hasFilters() ? ' of the selection' : '') + ' of study ' + (D.meta.study_id || '') +
      (D.nCountries ? ', from ' + plural(D.nCountries, 'country', 'countries') : '') + '. Colours are decoration only in this panel.');
    // b: treatment groups
    var g2 = byArm(function (i) { return true; }, function (i) { return D.arm[i]; }, function (i) { return armColor(D.arm[i]); }, function () { return 0; });
    g2.forEach(function (g) { g.sub = plural(g.ids.length, 'patient'); });
    add(D.plannedArms.length < 2 ? 'One treatment' : 'Assigned to ' + plural(g2.length, 'group'), g2,
      D.plannedArms.length < 2 ? 'Every patient received ' + listText(g2.map(function (g) { return g.label; })) + '; there is no comparison group.' :
        'Patients were assigned' + (D.profile && D.profile.allocation ? ' in a ' + D.profile.allocation + ' ratio' : '') + ' to ' +
        listText(g2.map(function (g) { return g.label + ' (' + fmt.int(g.ids.length) + ')'; })) + '.');
    // c: a characteristic, by group
    if (who && D.plannedArms.length > 1) {
      var g3 = byArm(function () { return true; }, function (i) { return D.arm[i]; },
        function (i) { var x = who.values[i]; return x == null ? '#D2D0CA' : CAT_PALETTE[x % CAT_PALETTE.length]; },
        function (i) { var x = who.values[i]; return x == null ? 999 : x; });
      g3.forEach(function (g) {
        var cnt = {}; g.ids.forEach(function (i) { var x = who.values[i]; if (x != null) cnt[x] = (cnt[x] || 0) + 1; });
        var top = Object.keys(cnt).sort(function (a, b2) { return cnt[b2] - cnt[a]; })[0];
        g.sub = top != null ? fmt.pct(cnt[top] / g.ids.length) + ' ' + who.display[top] : '';
      });
      add('Balanced by design', g3, 'Within each group, the mix of ' + lc(who.label) + ' is similar: randomisation makes the groups comparable.',
        who.levels.map(function (l, k) { return { color: CAT_PALETTE[k % CAT_PALETTE.length], label: who.display[k] }; }));
    }
    // d: response
    if (rp) {
      var g4 = byArm(function (i) { return D.itt[i]; }, function (i) { return D.arm[i]; },
        function (i) { var x = rp.values[i]; return x == null ? '#D2D0CA' : rp.colors[x]; },
        function (i) { var x = rp.values[i]; return x == null ? 999 : x; });
      g4.forEach(function (g) {
        var n = 0, x = 0; g.ids.forEach(function (i) { var q = rp.values[i]; if (q != null) { n++; if (rp.isResp[q]) x++; } });
        g.sub = n ? fmt.pct(x / n) + ' responded' : 'no data';
      });
      add('How patients responded', g4, (rp.journey || 'Green dots are patients whose disease shrank or disappeared') + ' (' + lc(rp.name) + ').',
        rp.cats.map(function (c, k) { return { color: rp.colors[k], label: rp.display[k] }; }));
    }
    // e: events
    if (prim) {
      var g5 = byArm(function (i) { return D.itt[i] && prim.event[i] >= 0; }, function (i) { return D.arm[i]; }, function (i) { return armColor(D.arm[i]); },
        function (i) { return prim.event[i] === 1 ? 1 : 0; }, function (i) { return prim.event[i] === 1 ? 0.2 : 1; });
      g5.forEach(function (g) { var x = 0; g.ids.forEach(function (i) { if (prim.event[i] === 1) x++; }); g.sub = fmt.pct(x / Math.max(1, g.ids.length)) + ' ' + (prim.text.died.length > 18 ? 'had the event' : prim.text.died); });
      add(prim.text.name, g5, 'Faded dots are patients who ' + prim.text.died + ' during the study; solid dots are ' + lc(prim.text.alive) + ' (or no longer followed).',
        [{ color: '#6E6C66', label: prim.text.alive }, { color: '#6E6C66', alpha: 0.2, label: 'Had the event' }]);
    }
    // f: adverse events by severity
    if (D.ae && D.ae.grade) {
      var g6 = byArm(function (i) { return D.saf[i]; }, function (i) { return D.actarm[i]; },
        function (i) { var g = D.ae.maxGrade[i]; return g ? GRADE_COLORS[Math.min(5, g)] : '#D2D0CA'; }, function (i) { return -D.ae.maxGrade[i]; });
      g6.forEach(function (g) { var x = 0; g.ids.forEach(function (i) { if (D.ae.maxGrade[i] >= 3) x++; }); g.sub = fmt.pct(x / Math.max(1, g.ids.length)) + (D.ae.severity ? ' severe' : ' grade 3+'); });
      add('Side effects, by severity', g6, 'Each dot is coloured by the most severe adverse event that patient had' + (D.ae.severity ? ', from mild to severe' : ', from grade 1 to grade 5 (fatal)') +
        '; grey means none was reported. Safety population, by the treatment received.',
        (D.ae.severity ? [0, 1, 2, 3] : [0, 1, 2, 3, 4, 5]).map(function (g) { return { color: g ? GRADE_COLORS[g] : '#D2D0CA', label: g ? gradeLabel(g) : 'None' }; }));
    }
    var unit = 1;
    var wide = panels.some(function (p) { return p.groups.length > 3; });   // many groups: one panel per row
    var grid = h('div', { 'class': 'lsa-panels' + (wide ? ' lsa-panels-wide' : '') }, panels.map(function (p, k) {
      var svg = artDots(p.groups, { width: wide ? 640 : 300, height: wide ? 170 : 200, label: p.title });
      unit = Math.max(unit, svg.__unit || 1);
      return h('div', { 'class': 'lsa-panel' }, h('p', { 'class': 'lsa-panel-title' }, h('b', null, letters[k]), ' ', p.title), svg, p.key ? artKeyRow(p.key) : null);
    }));
    var legendTxt = panels.map(function (p, k) { return h('span', null, ' ', h('b', null, letters[k] + ','), ' ' + p.caption); });
    return { el: grid, legend: legendTxt, unit: unit, n: panels.length };
  }

  // mean with 95% CI per visit, one panel per measurement
  function artMeas(p, co, mode) {
    var W = 200, H = 150, left = 34, right = 6, top = 8, bottom = 30;
    var useChg = mode === 'chg' && p.chg.some(isNum), vals = useChg ? p.chg : p.aval, nv = p.visits.length;
    var inc = {}; co.idx.forEach(function (i) { inc[i] = 1; });
    var buckets = {}; co.arms.forEach(function (a) { buckets[a] = range(nv).map(function () { return []; }); });
    for (var k = 0; k < p.subj.length; k++) {
      var i = p.subj[k], v = vals[k], vi = p.visit[k];
      if (!inc[i] || !isNum(v) || vi == null) continue;
      if (useChg && p.base != null && vi < p.base) continue;
      buckets[co.group[i]][vi].push(v);
    }
    var series = co.arms.map(function (a) {
      return { arm: a, pts: buckets[a].map(function (l, vi) { if (l.length < 2) return null; var sm = summary(l); return { v: vi, m: sm.mean, lo: sm.lo, hi: sm.hi }; }).filter(Boolean) };
    });
    var used = {}; series.forEach(function (se) { se.pts.forEach(function (q) { used[q.v] = 1; }); });
    var vis = Object.keys(used).map(Number).sort(function (a, b2) { return a - b2; });
    var svg = artSvg(W, H, p.label);
    if (!vis.length) return svg;
    var lo = Infinity, hi = -Infinity;
    series.forEach(function (se) { se.pts.forEach(function (q) { lo = Math.min(lo, q.lo); hi = Math.max(hi, q.hi); }); });
    if (useChg) { lo = Math.min(lo, 0); hi = Math.max(hi, 0); }
    if (!(hi > lo)) { hi = lo + 1; }
    var tk = ticks(lo, hi, 4), y = linear(Math.min(lo, tk[0]), Math.max(hi, tk[tk.length - 1]), H - bottom, top);
    var x = function (vi) { var j = vis.indexOf(vi); return vis.length < 2 ? (left + W - right) / 2 : left + 6 + j / (vis.length - 1) * (W - right - left - 12); };
    var tf = tickFmt(tk);
    tk.forEach(function (t) { artLine(svg, left, y(t), W - right, y(t), { 'class': t === 0 && useChg ? 'lsa-axis' : 'lsa-grid' }); artText(svg, left - 4, y(t) + 3, tf(t), { 'class': 'lsa-tick', 'text-anchor': 'end' }); });
    // visit labels that do not collide: the first, the last and evenly spaced ones in between
    var lastX = -1e9, lab = [];
    vis.forEach(function (vi, j) { lab.push({ vi: vi, j: j, x: x(vi), t: artFit(p.visitLabels[vi], 10) }); });
    var keep = lab.filter(function (q, j) { return j === 0 || j === lab.length - 1; });
    var minGap = 40, nMid = Math.max(0, Math.floor((W - left - right) / minGap) - 2), stepJ = Math.max(1, Math.ceil((lab.length - 1) / (nMid + 1)));
    for (var jj = stepJ; jj < lab.length - 1; jj += stepJ) if (lab[lab.length - 1].x - lab[jj].x >= minGap) keep.push(lab[jj]);
    keep.sort(function (a, b2) { return a.x - b2.x; }).forEach(function (q, j, all) {
      if (q.x - lastX < minGap && j !== all.length - 1) return;
      lastX = q.x;
      artText(svg, q.x, H - bottom + 11, q.t, { 'class': 'lsa-tick', 'text-anchor': j === 0 && q.x - left < 20 ? 'start' : j === all.length - 1 ? 'end' : 'middle' });
    });
    var many = vis.length > 8;
    series.forEach(function (se) {
      var col = armColor(se.arm);
      if (se.pts.length > 1) {   // 95% CI as a band, the mean as a line
        svg.appendChild(s('path', { d: se.pts.map(function (q, j) { return (j ? 'L' : 'M') + x(q.v).toFixed(1) + ',' + y(q.hi).toFixed(1); }).join('') +
          se.pts.slice().reverse().map(function (q) { return 'L' + x(q.v).toFixed(1) + ',' + y(q.lo).toFixed(1); }).join('') + 'Z', fill: col, 'fill-opacity': 0.13, stroke: 'none' }));
        svg.appendChild(s('path', { d: se.pts.map(function (q, j) { return (j ? 'L' : 'M') + x(q.v).toFixed(1) + ',' + y(q.m).toFixed(1); }).join(''), fill: 'none', stroke: col, 'stroke-width': 1.1, 'stroke-linejoin': 'round' }));
      }
      se.pts.forEach(function (q) {
        if (se.pts.length < 2) artLine(svg, x(q.v), y(q.lo), x(q.v), y(q.hi), { stroke: col, 'stroke-width': 0.8 });
        if (!many) svg.appendChild(s('circle', { cx: x(q.v).toFixed(1), cy: y(q.m).toFixed(1), r: 1.6, fill: col }));
      });
    });
    artText(svg, left, H - 4, (useChg ? 'Change from baseline' : 'Mean') + (p.unit ? ', ' + p.unit : ''), { 'class': 'lsa-axis-title' });
    return svg;
  }

  // most common adverse events: share per group and the difference between the two compared
  function artAE(saf, focus, ref) {
    var A = D.ae, nT = A.terms.length, ns = saf.arms.map(function (a) { return saf.byArm[a].length; });
    var cnt = saf.arms.map(function () { return new Int32Array(nT); });
    saf.arms.forEach(function (a, ai) {
      saf.byArm[a].forEach(function (i) { var seen = {}; A.bySubj[i].forEach(function (k) { if (!seen[A.term[k]]) { seen[A.term[k]] = 1; cnt[ai][A.term[k]]++; } }); });
    });
    var rows = [];
    for (var t = 0; t < nT; t++) {
      var tot = sum(cnt.map(function (x) { return x[t]; })); if (tot) rows.push({ t: t, tot: tot });
    }
    rows.sort(function (a, b2) { return b2.tot - a.tot; });
    rows = rows.slice(0, 15);
    var fi = saf.arms.indexOf(focus), ri = saf.arms.indexOf(ref), two = fi >= 0 && ri >= 0 && fi !== ri;
    var rowH = 15, top = 30, W = 640, left = 190, pw = two ? 220 : 400, dl = left + pw + 40, dw = W - dl - 10, H = top + rows.length * rowH + 36;
    var svg = artSvg(W, H, 'Most common adverse events');
    var maxP = Math.max.apply(null, rows.map(function (r) { return Math.max.apply(null, cnt.map(function (c, ai) { return ns[ai] ? c[r.t] / ns[ai] : 0; })); }).concat([0.05]));
    var xs = linear(0, niceMax(maxP, 4), left, left + pw), ptk = ticks(0, niceMax(maxP, 4), 4);
    artText(svg, 0, 12, 'Adverse event', { 'class': 'lsa-col-head' });
    artText(svg, left, 12, 'Patients with the event, %', { 'class': 'lsa-col-head' });
    var diffs = two ? rows.map(function (r) { return newcombe(cnt[fi][r.t], ns[fi], cnt[ri][r.t], ns[ri]); }) : [];
    var dmax = two ? Math.max.apply(null, diffs.map(function (d) { return d ? Math.max(Math.abs(d.lo), Math.abs(d.hi)) : 0; }).concat([0.05])) : 0;
    var dtk = two ? ticks(-niceMax(dmax, 2), niceMax(dmax, 2), 4) : [];
    var xd = two ? linear(dtk[0], dtk[dtk.length - 1], dl, dl + dw) : null;
    if (two) artText(svg, dl, 12, 'Difference (95% CI), % points', { 'class': 'lsa-col-head' });
    if (two) artText(svg, dl, 23, armName(focus) + ' \u2212 ' + armName(ref), { 'class': 'lsa-tick' });
    rows.forEach(function (r, i) {
      var yy = top + i * rowH + 8;
      if (i % 2 === 0) svg.appendChild(s('rect', { x: 0, y: yy - 9, width: W, height: rowH, fill: 'rgba(45,40,28,.035)' }));
      artText(svg, 0, yy + 3, artFit(A.terms[r.t], 34), { 'class': 'lsa-row' });
      artLine(svg, left, yy, left + pw, yy, { 'class': 'lsa-grid' });
      saf.arms.forEach(function (a, ai) {
        var pv = ns[ai] ? cnt[ai][r.t] / ns[ai] : 0;
        svg.appendChild(s('circle', { cx: xs(pv).toFixed(1), cy: yy, r: 3, fill: armColor(a), 'fill-opacity': 0.9 }));
      });
      if (two && diffs[i]) {
        var d = diffs[i];
        artLine(svg, xd(d.lo), yy, xd(d.hi), yy, { stroke: '#3a3834', 'stroke-width': 0.9 });
        svg.appendChild(s('circle', { cx: xd(d.d).toFixed(1), cy: yy, r: 2.4, fill: d.lo > 0 ? '#C8372D' : d.hi < 0 ? '#1F8A4C' : '#3a3834' }));
      }
    });
    var ay = top + rows.length * rowH + 2;
    artLine(svg, left, ay, left + pw, ay, { 'class': 'lsa-axis' });
    ptk.forEach(function (t) { artText(svg, xs(t), ay + 12, Math.round(100 * t), { 'class': 'lsa-tick', 'text-anchor': 'middle' }); });
    if (two) {
      artLine(svg, xd(0), top - 4, xd(0), ay, { 'class': 'lsa-axis' });
      artLine(svg, dl, ay, dl + dw, ay, { 'class': 'lsa-axis' });
      dtk.forEach(function (t) { artText(svg, xd(t), ay + 12, (t > 0 ? '+' : '') + Math.round(100 * t), { 'class': 'lsa-tick', 'text-anchor': 'middle' }); });
    }
    return { svg: svg, rows: rows, cnt: cnt, ns: ns };
  }

  // patient flow, CONSORT-style: included -> assigned -> treated -> status (and reasons)
  function artFlow(itt, status) {
    var reason = D.role('reason'), k = itt.arms.length, W = 640, gap = 14, bw = (W - gap * (k - 1)) / k;
    var boxes = itt.arms.map(function (a) {
      var ids = itt.byArm[a], treated = ids.filter(function (i) { return D.saf[i]; }).length, st = {}, rs = {};
      ids.forEach(function (i) {
        var v = status.values[i]; st[v == null ? -1 : v] = (st[v == null ? -1 : v] || 0) + 1;
        if (v != null && /DISCONT/i.test(status.levels[v]) && reason && reason.values[i] != null) rs[reason.values[i]] = (rs[reason.values[i]] || 0) + 1;
      });
      var narrow = bw < 170;
      var lines = [{ t: armName(a), cls: 'lsa-flow-arm', color: armColor(a) }, { t: 'Assigned, n = ' + fmt.int(ids.length) }, { t: (narrow ? 'Treated' : 'Received treatment') + ', n = ' + fmt.int(treated) }];
      Object.keys(st).sort(function (x, y) { return x - y; }).forEach(function (v) {
        lines.push({ t: (v >= 0 ? status.display[v] : 'Status unknown') + ', n = ' + fmt.int(st[v]) + (narrow ? '' : ' (' + fmt.pct(st[v] / Math.max(1, ids.length)) + ')'), cls: 'lsa-flow-st' });
        if (v >= 0 && /DISCONT/i.test(status.levels[v])) {
          var keys = Object.keys(rs).sort(function (x, y) { return rs[y] - rs[x]; });
          keys.slice(0, 5).forEach(function (r) { lines.push({ t: artFit(reason.display[r], Math.floor(bw / 5.2) - 6) + ', n = ' + fmt.int(rs[r]), cls: 'lsa-flow-r' }); });
          if (keys.length > 5) lines.push({ t: 'Other reasons, n = ' + fmt.int(sum(keys.slice(5).map(function (r) { return rs[r]; }))), cls: 'lsa-flow-r' });
        }
      });
      return lines;
    });
    var maxL = Math.max.apply(null, boxes.map(function (b2) { return b2.length; })), lh = 12.5, top = 58, bh = 14 + maxL * lh, H = top + bh + 4;
    var svg = artSvg(W, H, 'Patient flow');
    var tw = 260;
    svg.appendChild(s('rect', { x: (W - tw) / 2, y: 2, width: tw, height: 26, rx: 2, 'class': 'lsa-box' }));
    artText(svg, W / 2, 19, fmt.int(itt.n) + ' patients included' + (hasFilters() ? ' (selection)' : ''), { 'class': 'lsa-flow-top', 'text-anchor': 'middle' });
    artLine(svg, W / 2, 28, W / 2, 42, { 'class': 'lsa-axis' });
    if (k > 1) artLine(svg, bw / 2, 42, W - bw / 2, 42, { 'class': 'lsa-axis' });
    boxes.forEach(function (lines, j) {
      var x0 = j * (bw + gap);
      artLine(svg, x0 + bw / 2, 42, x0 + bw / 2, top, { 'class': 'lsa-axis' });
      svg.appendChild(s('rect', { x: x0, y: top, width: bw, height: bh, rx: 2, 'class': 'lsa-box' }));
      lines.forEach(function (l, li) {
        var ind = l.cls === 'lsa-flow-r' ? 18 : 8, chars = Math.floor((bw - ind - 4) / (l.cls === 'lsa-flow-r' ? 3.6 : 3.9));
        artText(svg, x0 + ind, top + 15 + li * lh, artFit(l.t, chars), { 'class': l.cls || 'lsa-flow-line', fill: l.color || null });
      });
    });
    return svg;
  }

  function buildArticle() {
    var m = D.meta, itt = cohort('itt'), saf = cohort('saf'), figN = 0, tabN = 0;
    var nFig = function () { return ++figN; }, nTab = function () { return ++tabN; };
    var ref = state.ref, arms2 = itt.arms.length > 1 && itt.arms.indexOf(ref) >= 0;
    var focus = arms2 ? (itt.arms.indexOf(state.focus) >= 0 && state.focus !== ref ? state.focus : itt.arms.filter(function (a) { return a !== ref; })[0]) : itt.arms[0];
    var others = arms2 ? itt.arms.filter(function (a) { return a !== ref; }) : [];
    var prim = D.tteBy[D.primaryTTE], rp = D.rspBy[D.primaryRSP];
    var ageV = D.role('age'), sexV = D.role('sex'), status = D.role('status');
    var mk = mask(), nSel = nFiltered();
    var ages = ageV ? ageV.values.filter(function (v, i) { return mk[i] && v != null; }) : [], sm = summary(ages);
    var fem = sexV ? sexV.levels.indexOf('F') : -1, nf = 0;
    if (fem >= 0) for (var i = 0; i < D.N; i++) if (mk[i] && sexV.values[i] === fem) nf++;
    var title = artTitle(), date = new Date();
    var dateTxt = date.toLocaleDateString('en-GB', { day: 'numeric', month: 'long', year: 'numeric' });

    // key results, shared by the key points, the abstract and the text
    var km = prim ? tteByArm(prim.code, itt) : [];
    var kmOf = function (a) { return km.filter(function (q) { return q.arm === a; })[0]; };
    var cmp = prim && arms2 ? compareTTE(prim.code, itt, focus, ref) : null;
    var vd = cmp ? verdict(cmp, prim.text) : null;
    var rs = rp ? rspByArm(rp.code, itt) : [], rsOf = function (a) { return rs.filter(function (q) { return q.arm === a; })[0]; };
    var cats = D.ae ? aeCategories() : [];
    var aeMain = D.ae ? (cats.filter(function (c) { return c.key === 'ser'; })[0] || cats.filter(function (c) { return c.key === 'g3'; })[0] || cats[0]) : null;
    var aeRates = aeMain ? saf.arms.map(function (a) { return { arm: a, ci: aeRate(saf, a, aeMain.pred) }; }) : [];
    var hrTxt = function (c) { return c ? 'HR ' + c.hr.toFixed(2) + ' (95% CI ' + c.lo.toFixed(2) + '\u2013' + c.hi.toFixed(2) + ')' : 'too few events for a hazard ratio'; };
    var medTxt = function (a) { var q = kmOf(a); return q && q.fit.median != null ? fmt.num(q.fit.median) + ' months' : 'not reached'; };

    var art = h('article', { 'class': 'lsa', lang: 'en' });
    // ---- front page --------------------------------------------------------------------------
    art.appendChild(h('header', { 'class': 'lsa-masthead' },
      h('span', null, 'Lumen \u00b7 Clinical study story'),
      h('span', null, [D.profile ? 'Fictitious study' : m.is_synthetic ? 'Synthetic data' : 'Study data', m.study_id ? 'Study ' + m.study_id : null, dateTxt].filter(Boolean).join(' \u00b7 '))));
    art.appendChild(h('p', { 'class': 'lsa-type' }, D.plannedArms.length > 1 ? 'Original investigation \u00b7 Comparative study' : 'Original investigation \u00b7 Single-group study'));
    art.appendChild(h('h1', { 'class': 'lsa-title' }, title));
    var deck = [];
    if (vd && prim) deck.push('In ' + plural(itt.n, 'patient') + ' assigned to ' + listText(itt.arms.map(armName)) + ', ' + lc(prim.text.name) + ' with ' + armName(focus) +
      ' versus ' + armName(ref) + ': ' + lc(vd.head) + ' (' + hrTxt(cmp.cox) + ').');
    else if (prim && km.length) deck.push('In ' + plural(itt.n, 'patient') + ', median ' + lc(prim.text.name) + ' was ' + medTxt(km[0].arm) + '.');
    else deck.push(plural(itt.n, 'patient') + ' in ' + plural(itt.arms.length, 'treatment group') + '.');
    if (rp && rs.length && arms2 && rsOf(focus) && rsOf(ref)) deck.push(rp.responded ? fmt.pct(rsOf(focus).ci.p) + ' of patients on ' + armName(focus) + ' and ' + fmt.pct(rsOf(ref).ci.p) + ' on ' + armName(ref) + ' ' + rp.responded + '.' :
      fmt.pct(rsOf(focus).ci.p) + ' of patients responded on ' + armName(focus) + ' and ' + fmt.pct(rsOf(ref).ci.p) + ' on ' + armName(ref) + '.');
    art.appendChild(h('p', { 'class': 'lsa-deck' }, deck.join(' ')));
    var src = m.source === 'files' ? 'ADaM datasets' + (m.data_dir ? ' (' + m.data_dir + ')' : '') : m.source === 'simulated' ? 'patients simulated in the browser' :
      m.source === 'parquet' ? 'ADaM datasets (parquet)' : m.source === 'bundled' || m.source === 'synthetic' ? 'synthetic ADaM datasets (random.cdisc.data)' : 'ADaM datasets';
    art.appendChild(h('p', { 'class': 'lsa-byline' }, [
      'Data: ' + src, 'Intent-to-treat population, n = ' + fmt.int(itt.n), D.ae ? 'Safety population, n = ' + fmt.int(saf.n) : null,
      hasFilters() ? 'Selection: ' + filterSummary().join('; ') : null, 'Generated ' + dateTxt + (m.version ? ' with lumen ' + m.version : '')].filter(Boolean).join('  \u00b7  ')));

    // key points + abstract
    var kp = h('aside', { 'class': 'lsa-keypoints' }, h('h3', null, 'Key points'));
    var question = prim ? (arms2 ? 'Did ' + armName(focus) + ' change ' + lc(prim.text.name) + ' compared with ' + armName(ref) + '?' : 'What was ' + lc(prim.text.name) + ' on ' + listText(itt.arms.map(armName)) + '?') :
      rp ? (arms2 ? 'Did more patients respond to ' + armName(focus) + ' than to ' + armName(ref) + '?' : 'How many patients responded to ' + listText(itt.arms.map(armName)) + '?') :
      'What happened to the patients of study ' + (m.study_id || '') + '?';
    var findings = [];
    findings.push('In this study of ' + plural(itt.n, 'patient') + (D.nCountries ? ' from ' + plural(D.nCountries, 'country', 'countries') : '') + ',');
    if (prim && cmp) findings.push(lc(prim.text.name) + ' showed ' + lc(vd.head) + ' (' + hrTxt(cmp.cox) + '); median ' + medTxt(focus) + ' vs ' + medTxt(ref) + '.');
    else if (prim && km.length) findings.push('median ' + lc(prim.text.name) + ' was ' + listText(km.map(function (q) { return medTxt(q.arm) + ' on ' + armName(q.arm); })) + '.');
    if (rp && rs.length) findings.push('Response (' + lc(rp.name) + '): ' + listText(rs.map(function (q) { return armName(q.arm) + ' ' + fmt.pct(q.ci.p); })) + '.');
    if (aeMain && aeRates.length) findings.push(aeMain.label + ' adverse events: ' + listText(aeRates.map(function (q) { return armName(q.arm) + ' ' + fmt.pct(q.ci.p); })) + '.');
    var meaning = vd ? (vd.tone === 'good' ? armName(focus) + ' was associated with a lower risk of ' + prim.text.event + ' than ' + armName(ref) + '; the confidence interval excludes no difference.' :
      vd.tone === 'bad' ? armName(focus) + ' was associated with a higher risk of ' + prim.text.event + ' than ' + armName(ref) + '.' :
      'The study could not show a difference in ' + lc(prim.text.name) + ' between ' + armName(focus) + ' and ' + armName(ref) + '; the confidence interval includes no difference.') :
      'A descriptive summary of the study data.';
    [['Question', question], ['Findings', findings.join(' ')], ['Meaning', meaning + ' These summaries are computed from the study data and do not replace the statistical analysis plan or the clinical study report.']]
      .forEach(function (x) { kp.appendChild(h('p', null, h('b', null, x[0] + ' '), x[1])); });
    var abs = h('section', { 'class': 'lsa-abstract' }, h('h3', null, 'Abstract'));
    var para = function (head, txt) { if (txt) abs.appendChild(h('p', null, h('b', null, head + ' '), txt)); };
    para('Design, setting, and participants', (D.profile && D.profile.design ? D.profile.design + '. ' : '') + plural(itt.n, 'patient') + ' were included' +
      (D.nCountries ? ' from ' + plural(D.nCountries, 'country', 'countries') : '') + (sm.n ? '; median age ' + fmt.num(sm.median, 0) + ' years (IQR ' + fmt.num(sm.q1, 0) + '\u2013' + fmt.num(sm.q3, 0) + ')' : '') +
      (fem >= 0 && nSel ? '; ' + fmt.pct(nf / nSel) + ' were women' : '') + '.');
    para('Interventions', D.plannedArms.length > 1 ? 'Patients were assigned to ' + listText(itt.arms.map(function (a) { return D.arms[a].label + ' (n = ' + fmt.int(itt.byArm[a].length) + ')'; })) + '.' :
      'All patients received ' + listText(itt.arms.map(function (a) { return D.arms[a].label; })) + '.');
    var outs = [];
    if (prim) outs.push('The primary outcome was ' + lc(prim.text.name) + (D.tte.length > 1 ? '; other time-to-event outcomes were ' + listText(D.tte.filter(function (p) { return p !== prim; }).map(function (p) { return lc(p.text.name); })) : '') + '.');
    if (rp) outs.push('Response: ' + lc(rp.name) + '.');
    if (D.ae) outs.push('Safety: adverse events' + (D.ae.grade ? ' by ' + (D.ae.severity ? 'severity' : 'grade') : '') + ', serious and treatment-related events.');
    if (D.meas.length) outs.push('Laboratory and vital-sign measurements over time.');
    para('Main outcomes and measures', outs.join(' '));
    var res = [];
    if (prim && km.length) res.push(prim.text.name + ': median ' + listText(km.map(function (q) { return medTxt(q.arm) + ' (' + armName(q.arm) + ')'; })) +
      (cmp ? '; ' + hrTxt(cmp.cox) + (cmp.lr ? ', log-rank ' + fmt.p(cmp.lr.p) : '') : '') + '.');
    if (rp && rs.length) res.push(rp.name + ': ' + listText(rs.map(function (q) { return fmt.pct(q.ci.p, 1) + ' (95% CI ' + artCI(q.ci.lo, q.ci.hi, 1, true) + ') on ' + armName(q.arm); })) + '.');
    if (D.ae) {
      var anyR = saf.arms.map(function (a) { return aeRate(saf, a, function () { return true; }); });
      res.push('Adverse events were reported by ' + listText(saf.arms.map(function (a, k) { return fmt.pct(anyR[k].p) + ' (' + armName(a) + ')'; })) + ' of patients' +
        (aeMain && aeMain.key !== 'any' ? '; ' + lc(aeMain.label) + ' events by ' + listText(aeRates.map(function (q) { return fmt.pct(q.ci.p) + ' (' + armName(q.arm) + ')'; })) : '') + '.');
    }
    para('Results', res.join(' '));
    para('Conclusions and relevance', meaning);
    art.appendChild(h('div', { 'class': 'lsa-front' }, kp, abs));

    // ---- body --------------------------------------------------------------------------------
    var secNo = 0;
    var sect = function (name) { var el = h('section', { 'class': 'lsa-sec' }, h('h2', { 'class': 'lsa-h' }, h('span', null, String(++secNo)), name)); art.appendChild(el); return el; };
    // running text in two columns, or one (narrower) when it is short
    var text = function (sec, paras) {
      paras = paras.filter(Boolean);
      var len = sum(paras.map(function (p) { return artPlain(p).length; }));
      sec.appendChild(h('div', { 'class': len < 900 ? 'lsa-cols lsa-cols-1' : 'lsa-cols' }, paras.map(function (p) { return h('p', { html: p }); })));
    };

    // 1. Participants
    var s1 = sect('Participants');
    var tBase = nTab(), fFlow = status ? nFig() : null;
    var flowTxt = '';
    if (status) {
      var disc = 0; itt.idx.forEach(function (i) { var v = status.values[i]; if (v != null && /DISCONT/i.test(status.levels[v])) disc++; });
      flowTxt = disc ? ' ' + fmt.pct(disc / Math.max(1, itt.n)) + ' of patients left the study early (Figure ' + fFlow + ').' : ' Figure ' + fFlow + ' shows where patients are now.';
    }
    text(s1, [
      'A total of ' + plural(itt.n, 'patient') + ' were included' + (D.nCountries ? ' from ' + plural(D.nCountries, 'country', 'countries') : '') +
        (sm.n ? '. Their median age was ' + fmt.num(sm.median, 0) + ' years (interquartile range ' + fmt.num(sm.q1, 0) + '\u2013' + fmt.num(sm.q3, 0) + '; range ' + fmt.num(sm.min, 0) + '\u2013' + fmt.num(sm.max, 0) + ')' : '') +
        (fem >= 0 && nSel ? ' and ' + fmt.pct(nf / nSel) + ' were women' : '') + '.' +
        (D.plannedArms.length > 1 ? ' Patients were assigned to ' + listText(itt.arms.map(function (a) { return armName(a) + ' (n = ' + fmt.int(itt.byArm[a].length) + ')'; })) + '.' : '') +
        ' Baseline characteristics are shown in Table ' + tBase + '.' + flowTxt
    ]);
    // Table 1
    var tvars = [], seen = {};
    var pushVar = function (code) { if (code && D.vars[code] && !seen[code]) { seen[code] = 1; tvars.push(D.vars[code]); } };
    ['age', 'sex', 'agegr', 'race'].forEach(function (r) { pushVar(D.roles[r]); });
    pushVar('ETHNIC');
    ['region', 'country'].forEach(function (r) { pushVar(D.roles[r]); });
    arr(D.meta.subgroups).concat(arr(D.meta.filters)).forEach(pushVar);
    var skip = [D.roles.status, D.roles.reason, D.roles.death];
    tvars = tvars.filter(function (v) { return skip.indexOf(v.code) < 0 && (v.type === 'num' || (v.levels && v.levels.length <= 40)); });
    var cols = itt.arms.map(function (a) { return itt.byArm[a]; }).concat(itt.arms.length > 1 ? [itt.idx] : []);
    var head = ['Characteristic'].concat(itt.arms.map(function (a) { return artHeadN(armName(a), itt.byArm[a].length); }), itt.arms.length > 1 ? [artHeadN('Total', itt.n)] : []);
    var rows = [];
    tvars.forEach(function (v) {
      if (v.type === 'num') {
        var whole = v.values.every(function (x) { return x == null || Math.round(x) === x; });
        var f1 = function (x) { return whole ? fmt.num(x, 0) : fmt.sig(x); };
        rows.push({ label: v.label + ', median (IQR)', cells: cols.map(function (ids) {
          var q = summary(ids.map(function (i) { return v.values[i]; })); return q.n ? f1(q.median) + ' (' + f1(q.q1) + '\u2013' + f1(q.q3) + ')' : '\u2013'; }) });
        return;
      }
      var counts = cols.map(function (ids) { var c = new Array(v.levels.length).fill(0), n = 0; ids.forEach(function (i) { var x = v.values[i]; if (x != null) { c[x]++; n++; } }); return { c: c, n: n }; });
      var order = v.levels.map(function (l, k) { return k; }).filter(function (k) { return counts[counts.length - 1].c[k] > 0; });
      if (v.code === D.roles.country && order.length > 10) order.sort(function (a, b2) { return counts[counts.length - 1].c[b2] - counts[counts.length - 1].c[a]; });
      rows.push({ group: v.label + ', No. (%)' });
      var shown = order.slice(0, v.code === D.roles.country ? 10 : 40);
      shown.forEach(function (k) { rows.push({ label: v.display[k], indent: true, cells: counts.map(function (q) { return artPct(q.c[k], q.n); }) }); });
      if (order.length > shown.length) rows.push({ label: 'Other (' + (order.length - shown.length) + ' countries)', indent: true, cells: counts.map(function (q) {
        var x = sum(order.slice(shown.length).map(function (k) { return q.c[k]; })); return artPct(x, q.n); }) });
    });
    s1.appendChild(artTable(tBase, 'Baseline characteristics of the patients (intent-to-treat population)', head, rows,
      ['Percentages are of patients with a known value. IQR: interquartile range.']));
    if (status) s1.appendChild(artFigure(fFlow, 'Patient flow.', 'Patients included, assigned and treated in each group, their status in the study and, for those who left early, the reasons.', artFlow(itt, status), { cls: 'lsa-fig-flow' }));

    // 2. The journey
    var s2 = sect('The patient journey');
    var fJ = nFig(), jr = artJourney(itt);
    text(s2, ['The story on screen follows the patients step by step: every dot is one patient, re-arranged by treatment group and coloured by what happened to them. Figure ' + fJ +
      ' shows the ' + jr.n + ' steps side by side' + (jr.unit > 1 ? ' (each dot stands for ' + jr.unit + ' patients)' : '') + '.']);
    s2.appendChild(artFigure(fJ, 'The patient journey.', jr.legend, jr.el, { cls: 'lsa-fig-journey lsa-fig-split' }));

    // 3. Efficacy
    if (D.tte.length || D.rsp.length) {
      var s3 = sect('Efficacy');
      var fKM = prim ? nFig() : null, tTTE = D.tte.length ? nTab() : null;
      var fFor = prim && arms2 ? nFig() : null, tRsp = rp ? nTab() : null;
      var ptxt = [];
      if (prim && km.length) {
        var evs = km.map(function (q) { return armName(q.arm) + ' ' + fmt.int(q.fit.events) + '/' + fmt.int(q.fit.n); });
        ptxt.push('For ' + lc(prim.text.name) + ', events (' + prim.text.event + ') occurred in ' + listText(evs) + ' patients. Median ' + lc(prim.text.short) + ' was ' +
          listText(km.map(function (q) { return medTxt(q.arm) + ' with ' + armName(q.arm); })) + (cmp ? '; the hazard ratio for ' + armName(focus) + ' versus ' + armName(ref) + ' was ' +
          (cmp.cox ? cmp.cox.hr.toFixed(2) + ' (95% CI ' + cmp.cox.lo.toFixed(2) + '\u2013' + cmp.cox.hi.toFixed(2) + ')' : 'not estimable') + (cmp.lr ? ', log-rank ' + fmt.p(cmp.lr.p) : '') : '') +
          ' (Figure ' + fKM + ', Table ' + tTTE + ').');
      }
      if (fFor) ptxt.push('Figure ' + fFor + ' shows the hazard ratio in subgroups of patients; subgroups are small, so their intervals are wide and consistency matters more than single results.');
      if (rp && rs.length) ptxt.push('Response (' + lc(rp.name) + ', Table ' + tRsp + '): ' + listText(rs.map(function (q) { return fmt.pct(q.ci.p) + ' of ' + armName(q.arm); })) +
        ' responded' + (arms2 && rsOf(focus) && rsOf(ref) && rsOf(focus).n && rsOf(ref).n ? (function () {
          var d = newcombe(rsOf(focus).x, rsOf(focus).n, rsOf(ref).x, rsOf(ref).n);
          return ', a difference of ' + fmt.pp(d.d) + ' percentage points (95% CI ' + fmt.pp(d.lo) + ' to ' + fmt.pp(d.hi) + ')';
        })() : '') + '.');
      text(s3, ptxt);
      if (prim) {
        var more = D.tte.filter(function (p) { return p !== prim; }).slice(0, 4);
        var kmBox = h('div', { 'class': 'lsa-km' }, more.length ? h('p', { 'class': 'lsa-panel-title' }, h('b', null, 'a'), ' ', prim.text.name) : null, artKM(km, { label: prim.text.name, yLabel: prim.text.alive + ', %',
          note: cmp && cmp.cox ? armName(focus) + ' vs ' + armName(ref) + ': ' + hrTxt(cmp.cox) + (cmp.lr ? '; log-rank ' + fmt.p(cmp.lr.p) : '') : null }));
        if (more.length) kmBox.appendChild(h('div', { 'class': 'lsa-km-more' }, more.map(function (p, k) {
          return h('div', null, h('p', { 'class': 'lsa-panel-title' }, h('b', null, 'bcde'[k]), ' ', p.text.name), artKM(tteByArm(p.code, itt), { small: true, width: 310, label: p.text.name, yLabel: artFit(p.text.alive, 26) + ', %' }));
        })));
        s3.appendChild(artFigure(fKM, (more.length ? 'a, ' : '') + prim.text.name + (more.length ? '; ' + more.map(function (p, k) { return 'bcde'[k] + ', ' + lc(p.text.name); }).join('; ') : '') + '.',
          'Kaplan\u2013Meier estimates, intent-to-treat population; tick marks are censored patients. Numbers at risk under each panel.', kmBox, { cls: 'lsa-fig-km' + (more.length ? ' lsa-fig-split' : '') }));
      }
      if (D.tte.length) {
        var trows = [], thead = ['Endpoint and group', 'Patients', 'Events', 'Median (95% CI), mo', arms2 ? 'HR vs ' + armName(ref) + ' (95% CI)' : '', arms2 ? 'P value' : ''].filter(function (x, j) { return j < 4 || arms2; });
        D.tte.forEach(function (p) {
          trows.push({ group: p.text.name });
          tteByArm(p.code, itt).forEach(function (q) {
            var c = arms2 && q.arm !== ref ? compareTTE(p.code, itt, q.arm, ref) : null;
            var cells = [fmt.int(q.fit.n), fmt.int(q.fit.events) + ' (' + fmt.pct(q.fit.events / Math.max(1, q.fit.n), 1).replace('%', '') + ')', artMed(q.fit)];
            if (arms2) cells.push(q.arm === ref ? '1 [reference]' : c && c.cox ? c.cox.hr.toFixed(2) + ' (' + c.cox.lo.toFixed(2) + '\u2013' + c.cox.hi.toFixed(2) + ')' : '\u2013',
              q.arm === ref ? '' : c && c.lr ? artP(c.lr.p) : '\u2013');
            trows.push({ label: armName(q.arm), indent: true, cells: cells });
          });
        });
        s3.appendChild(artTable(tTTE, 'Time-to-event outcomes (intent-to-treat population)', thead, trows,
          ['Events: No. (%). Medians from Kaplan\u2013Meier estimates (NR: not reached). Hazard ratios from an unstratified Cox model (Efron ties); P values from the log-rank test.']));
      }
      if (fFor) {
        var frows = [{ label: 'All patients', res: compareTTE(prim.code, itt, focus, ref), all: true }];
        arr(D.meta.subgroups).forEach(function (vc) {
          var v = D.vars[vc]; if (!v || v.type !== 'cat' || state.filters[vc]) return;
          var sub = [];
          v.levels.forEach(function (l, k) {
            var r2 = compareTTE(prim.code, itt, focus, ref, function (i) { return v.values[i] === k; });
            if (r2.n[0] + r2.n[1] >= 5 && r2.cox) sub.push({ label: v.display[k], res: r2 });
          });
          if (sub.length) frows = frows.concat([{ header: v.label }], sub);
        });
        s3.appendChild(artFigure(fFor, prim.text.name + ' in subgroups.', 'Hazard ratio of ' + armName(focus) + ' versus ' + armName(ref) +
          ' with 95% confidence interval (log scale); box size reflects the number of patients. Subgroups with fewer than 5 patients or too few events are not shown.',
          artForest(frows, focus, ref), { cls: 'lsa-fig-forest' }));
      }
      if (rp && rs.length) {
        var rhead = ['Group'].concat(['Evaluable'], rp.cats.map(function (c, k) { return rp.display[k]; }), ['Responded, % (95% CI)'], arms2 ? ['Difference vs ' + armName(ref) + ', points (95% CI)'] : []);
        var rrows = rs.map(function (q) {
          var cells = [fmt.int(q.n)].concat(rp.cats.map(function (c, k) { return artPct(q.counts[k], q.n); }), [q.n ? fmt.pct(q.ci.p, 1).replace('%', '') + ' (' + artCI(q.ci.lo, q.ci.hi, 1, true) + ')' : '\u2013']);
          if (arms2) {
            var rr = rsOf(ref);
            if (q.arm === ref || !rr || !q.n || !rr.n) cells.push(q.arm === ref ? '[reference]' : '\u2013');
            else { var d = newcombe(q.x, q.n, rr.x, rr.n); cells.push(fmt.pp(d.d) + ' (' + fmt.pp(d.lo) + ' to ' + fmt.pp(d.hi) + ')'); }
          }
          return { label: armName(q.arm), cells: cells };
        });
        s3.appendChild(artTable(tRsp, rp.name + ' (intent-to-treat population)', rhead, rrows,
          ['No. (%) of evaluable patients. Responders: ' + rp.cats.filter(function (c, k) { return rp.isResp[k]; }).map(function (c) { return rp.display[rp.cats.indexOf(c)]; }).join(' or ') +
            '. Wilson 95% confidence intervals; differences with Newcombe intervals.'], { cls: rp.cats.length > 5 ? 'lsa-tab-dense' : '' }));
      }
    }

    // 4. Safety
    if (D.ae || D.meas.length) {
      var s4 = sect('Safety');
      var tAE = D.ae ? nTab() : null, fAE = D.ae ? nFig() : null, fMeas = D.meas.length ? nFig() : null;
      var stxt = [];
      var ae = D.ae ? artAE(saf, focus, ref) : null;
      if (D.ae) {
        var anyR2 = saf.arms.map(function (a) { return aeRate(saf, a, function () { return true; }); });
        var top3 = ae.rows.slice(0, 3).map(function (r) { return lc(D.ae.terms[r.t]); });
        stxt.push('In the safety population (' + plural(saf.n, 'patient') + ', by the treatment actually received), adverse events were reported by ' +
          listText(saf.arms.map(function (a, k) { return fmt.pct(anyR2[k].p) + ' of patients on ' + armName(a); })) + ' (Table ' + tAE + '). The most common events were ' + listText(top3) + ' (Figure ' + fAE + ').');
      }
      if (fMeas) stxt.push('Laboratory values and vital signs over time are summarised in Figure ' + fMeas + '.');
      text(s4, stxt);
      if (D.ae) {
        var ahead = ['Patients with at least one event'].concat(saf.arms.map(function (a) { return artHeadN(armName(a), saf.byArm[a].length); }), arms2 && saf.arms.indexOf(focus) >= 0 && saf.arms.indexOf(ref) >= 0 ? ['Difference, points (95% CI)'] : []);
        var arows = cats.map(function (ct) {
          var rates = saf.arms.map(function (a) { return aeRate(saf, a, ct.pred); });
          var cells = rates.map(function (r) { return artPct(r.x, r.n); });
          if (ahead.length > saf.arms.length + 1) {
            var x = rates[saf.arms.indexOf(focus)], y = rates[saf.arms.indexOf(ref)], d = newcombe(x.x, x.n, y.x, y.n);
            cells.push(d ? fmt.pp(d.d) + ' (' + fmt.pp(d.lo) + ' to ' + fmt.pp(d.hi) + ')' : '\u2013');
          }
          return { label: ct.label, cells: cells };
        });
        s4.appendChild(artTable(tAE, 'Adverse events (safety population)', ahead, arows,
          ['No. (%) of patients with at least one event of each kind.' + (ahead.length > saf.arms.length + 1 ? ' Difference: ' + armName(focus) + ' minus ' + armName(ref) + ', Newcombe 95% confidence interval.' : '')]));
        s4.appendChild(artFigure(fAE, 'Most common adverse events.', 'Share of patients with each event in each group' +
          (ahead.length > saf.arms.length + 1 ? ', and the difference between ' + armName(focus) + ' and ' + armName(ref) + ' with its 95% confidence interval (red: more frequent on ' + armName(focus) + ', green: less frequent)' : '') + '. The 15 most frequent events overall.',
          h('div', null, ae.svg, artKeyRow(saf.arms.map(function (a) { return { color: armColor(a), label: armName(a) }; }))), { cls: 'lsa-fig-ae' }));
      }
      if (fMeas) {
        var ms = D.meas.slice(0, 9);
        s4.appendChild(artFigure(fMeas, 'Measurements over time.', 'Mean value at each visit with its 95% confidence interval, safety population' +
          (D.meas.length > ms.length ? '; the first ' + ms.length + ' of ' + D.meas.length + ' measurements' : '') + '.',
          h('div', null, h('div', { 'class': 'lsa-multi' }, ms.map(function (p) {
            return h('div', null, h('p', { 'class': 'lsa-panel-title' }, p.label), artMeas(p, saf, 'aval'));
          })), artKeyRow(saf.arms.map(function (a) { return { color: armColor(a), label: armName(a) }; }))), { cls: 'lsa-fig-meas lsa-fig-split' }));
      }
    }
    if (D.qs.length) {
      var s5 = sect('Quality of life');
      var fQ = nFig(), qsl = D.qs.slice(0, 6);
      text(s5, ['Questionnaire scores are shown as the average change since the start of treatment (Figure ' + fQ + ').']);
      s5.appendChild(artFigure(fQ, 'Questionnaire scores over time.', 'Mean change from baseline with its 95% confidence interval, intent-to-treat population.',
        h('div', null, h('div', { 'class': 'lsa-multi' }, qsl.map(function (p) { return h('div', null, h('p', { 'class': 'lsa-panel-title' }, p.label), artMeas(p, itt, 'chg')); })),
          artKeyRow(itt.arms.map(function (a) { return { color: armColor(a), label: armName(a) }; }))), { cls: 'lsa-fig-meas lsa-fig-split' }));
    }

    // notes of the study team, methods, article information
    var notes = Object.keys(D.notes || {}).filter(function (k) { return D.notes[k]; });
    if (notes.length) {
      var sN = sect('Comment from the study team');
      text(sN, notes.map(function (k) { return esc(D.notes[k]).replace(/\n\s*\n/g, '</p><p>'); }));
    }
    var sM = sect('Methods');
    text(sM, [
      '<b>Populations.</b> Efficacy: intent-to-treat population (ITTFL = Y), by the treatment assigned. Safety: safety population (SAFFL = Y), by the treatment actually received.',
      '<b>Statistics.</b> Survival was estimated with the Kaplan\u2013Meier method (Greenwood variance); hazard ratios come from a Cox proportional hazards model with Efron ties (unstratified), P values from the log-rank test. ' +
        'Proportions are given with Wilson 95% confidence intervals and differences with Newcombe intervals; means with 95% t-intervals. All numbers were computed from the study data by the Lumen study story, without adjustment for multiplicity.',
      '<b>Limitations.</b> A confidence interval that includes no difference means the result could be due to chance. Subgroups and selections are smaller, so their results are less certain. ' +
        'This document is for communicating results; it does not replace the statistical analysis plan, the validated outputs or the clinical study report.' +
        (m.is_synthetic ? ' <b>The data are synthetic</b>: they look like a clinical trial but describe no real patients or medicine.' : '') +
        (D.profile ? ' The study is fictitious: treatment effects were added to synthetic patients for demonstration.' : '')
    ]);
    var info = h('section', { 'class': 'lsa-info' }, h('h3', null, 'Article information'),
      h('p', null, h('b', null, 'Source. '), src + (m.data_created ? ' (data built ' + m.data_created + ')' : '') + '. Study story generated ' + (m.generated || '') + (m.version ? ' with lumen ' + m.version : '') + '; this document on ' + dateTxt + '.'),
      hasFilters() ? h('p', null, h('b', null, 'Selection. '), 'Only patients matching: ' + filterSummary().join('; ') + '.') : null,
      h('p', null, h('b', null, 'Comparison. '), arms2 ? armName(focus) + ' versus ' + armName(ref) + ' (reference).' : 'No comparison group.'),
      h('p', { 'class': 'lsa-link' }, h('b', null, 'Interactive version. '), 'Open the study story to explore these results: filter the patients, switch endpoints and follow every patient.'));
    art.appendChild(info);
    // typographic care: no line break inside "n = 210", "95% CI", "HR 0.86", "p = 0.34"
    var walker = document.createTreeWalker(art, NodeFilter.SHOW_TEXT), tn, nodes = [];
    while ((tn = walker.nextNode())) if (!(tn.parentNode instanceof SVGElement)) nodes.push(tn);
    nodes.forEach(function (t) {
      t.nodeValue = t.nodeValue.replace(/\b(n|p|P) = /g, '$1\u00a0=\u00a0').replace(/95% CI/g, '95%\u00a0CI').replace(/\bHR (\d)/g, 'HR\u00a0$1')
        .replace(/(\d) (months|years|patients|points)\b/g, '$1\u00a0$2');
    });
    return art;
  }

  // print-only page rules with the running footer (the title is data, so it is written here)
  function articlePageStyle(title) {
    var q = function (x) { return '"' + String(x).replace(/["\\]/g, '').replace(/[\r\n]+/g, ' ').slice(0, 90) + '"'; };
    return '@media print { @page { margin: 17mm 16mm 18mm; ' +
      '@bottom-left { content: ' + q(title + ' \u00b7 Lumen clinical study story') + '; font: 300 7pt "Helvetica Neue", Helvetica, Arial, sans-serif; color: #6b6860; } ' +
      '@bottom-right { content: counter(page) " / " counter(pages); font: 7pt "Helvetica Neue", Helvetica, Arial, sans-serif; color: #6b6860; } } ' +
      '@page :first { @bottom-left { content: none; } } }';
  }
  function openArticle(opts) {
    opts = opts || {};
    closeArticle();
    var art;
    try { art = buildArticle(); } catch (e) {
      if (window.console) console.error('[lumen story] article', e);
      toast('The PDF layout could not be built: ' + e.message);
      return null;
    }
    var bar = h('div', { 'class': 'lsa-bar' },
      h('div', null, h('b', null, 'PDF preview'), h('span', null, 'In the print dialog, choose \u201cSave as PDF\u201d. A4 or US Letter, portrait.')),
      h('div', null,
        h('button', { type: 'button', 'class': 'lsa-btn lsa-btn-main', onclick: function () { window.print(); } }, 'Save as PDF\u2026'),
        h('button', { type: 'button', 'class': 'lsa-btn', onclick: function () { closeArticle(); } }, 'Close')));
    ART.host = h('div', { 'class': 'ls-article-host' + (opts.print ? ' lsa-printing' : ''), role: 'dialog', 'aria-label': 'PDF preview' }, bar, art);
    ART.style = h('style', { 'class': 'ls-article-page' }, articlePageStyle(artTitle()));
    ART.title = document.title;
    document.title = artTitle() + ' \u00b7 Lumen study story';   // the PDF's title and file name
    document.head.appendChild(ART.style);
    document.body.appendChild(ART.host);
    document.documentElement.classList.add('ls-article-on');
    if (!opts.print) { ART.key = function (e) { if (e.key === 'Escape') closeArticle(); }; document.addEventListener('keydown', ART.key); ART.host.scrollTop = 0; }
    return ART.host;
  }
  function closeArticle() {
    if (ART.host) ART.host.remove();
    if (ART.style) ART.style.remove();
    if (ART.key) document.removeEventListener('keydown', ART.key);
    if (ART.title != null) document.title = ART.title;
    ART.host = ART.style = ART.key = ART.title = null;
    document.documentElement.classList.remove('ls-article-on');
  }
  // Cmd/Ctrl+P anywhere on the page prints the article too
  if (window.addEventListener) window.addEventListener('beforeprint', function () {
    if (!D || ART.host || LOCK.on) return;   // a locked story prints nothing of the study
    ART.auto = true;
    openArticle({ print: true });
  });
  if (window.addEventListener) window.addEventListener('afterprint', function () { if (ART.auto) { ART.auto = false; closeArticle(); } });

  // Save the current story as one self-contained HTML file ------------------------------
  function saveStandalone() {
    var css = document.getElementById('lumen-story-css'), js = document.getElementById('lumen-story-js');
    if (!css || !js) { toast('Saving is not available in this page.'); return; }
    // the data before the setup + the setup: the saved file rebuilds the same study and stays configurable
    var setup = currentSetup(), simulated = setup.source === 'simulated';
    var data = simulated ? { meta: Object.assign({}, BASE && BASE.meta || {}), arms: [], subjects: { id: [] }, tte: [], rsp: [], ae: null, meas: [], qs: [] } :
      JSON.parse(JSON.stringify(BASE));
    data.meta.mode = 'html'; data.meta.setup = setup; data.meta.initial_state = encodeState(true); delete data.meta.shiny;
    if (data.meta.lock && !data.meta.lock.hash) delete data.meta.lock; // a saved file keeps the password only as a hash
    // NOTE: no literal tags in this file (hosts such as pandoc re-parse inline scripts)
    var lt = '<', tag = function (t) { return lt + t + '>'; };
    var title = (D.meta.title || ('Study ' + (D.meta.study_id || ''))) + ' \u00b7 Lumen';
    var html = tag('!DOCTYPE html') + '\n' + tag('html lang="en"') + '\n' + tag('head') + '\n' + tag('meta charset="utf-8"') + '\n' +
      tag('meta name="viewport" content="width=device-width, initial-scale=1"') + '\n' + tag('meta name="color-scheme" content="light dark"') + '\n' +
      tag('title') + esc(title) + tag('/title') + '\n' + tag('/head') + '\n' + tag('body class="ls-host' + (root.getAttribute('data-theme') === 'dark' ? ' ls-host-dark' : '') + '"') + '\n' +
      tag('div class="lumen-story" id="lumen-story" data-mode="html" data-theme="' + root.getAttribute('data-theme') + '"') + tag('/div') + '\n' +
      tag('style id="lumen-story-css"') + '\n' + css.textContent + '\n' + tag('/style') + '\n' +
      tag('script type="application/json" id="lumen-story-profiles"') + safeJSON(PROFILES || {}) + tag('/script') + '\n' +
      tag('script type="application/json" id="lumen-story-data"') + safeJSON(data) + tag('/script') + '\n' +
      tag('script id="lumen-story-js"') + '\n' + js.textContent + '\n' + tag('/script') + '\n' + tag('/body') + '\n' + tag('/html') + '\n';
    var blob = new Blob([html], { type: 'text/html;charset=utf-8' }), a = h('a', { href: URL.createObjectURL(blob), download: 'lumen-story-' + String(D.meta.title || D.meta.study_id || 'study').replace(/[^A-Za-z0-9_-]+/g, '-') + '.html' });
    document.body.appendChild(a); a.click();
    setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 1000);
    toast('Saved: one HTML file with this study and view. It works offline and keeps the Study setup.');
  }
  function safeJSON(x) { return JSON.stringify(x).replace(/</g, '\\u003c'); }

  // Theme ----------------------------------------------------------------------------
  function hostTheme(t) {
    if (!document.body) return;
    document.body.classList.add('ls-host');
    document.body.classList.toggle('ls-host-dark', t === 'dark');
  }
  function setTheme(t) {
    root.setAttribute('data-theme', t); hostTheme(t);
    try { localStorage.setItem('lumen-story-theme', t); } catch (e) { /* private mode */ }
    emit();
  }
  function initialTheme() {
    var saved = null; try { saved = localStorage.getItem('lumen-story-theme'); } catch (e) { /* ignore */ }
    if (saved === 'light' || saved === 'dark') return saved;
    var t = D && D.meta.theme;
    if (t === 'light') return 'light';
    if (t === 'auto') return window.matchMedia && window.matchMedia('(prefers-color-scheme: light)').matches ? 'light' : 'dark';
    return 'dark';
  }

  // Password lock ----------------------------------------------------------------------
  // meta.lock = { salt, hash } (HTML file, Quarto document): the page checks
  // sha256(salt + ':' + password) itself. A courtesy lock: the data are in the file.
  // meta.lock = { server: true } (Shiny): the page holds a simulated stand-in; the
  // server checks the password and only then sends the study.
  var LOCK = { on: false, info: null, el: null, busy: false };
  var SHA_K = [], SHA_H = [];
  (function () {
    var isPrime = function (n) { for (var f = 2; f * f <= n; f++) if (n % f === 0) return false; return true; };
    for (var c = 2, k = 0; k < 64; c++) {
      if (!isPrime(c)) continue;
      if (k < 8) SHA_H[k] = (Math.pow(c, 1 / 2) * 4294967296) | 0;
      SHA_K[k++] = (Math.pow(c, 1 / 3) * 4294967296) | 0;
    }
  })();
  function sha256(text) {
    var str = unescape(encodeURIComponent(String(text))), bytes = [], i, t;
    for (i = 0; i < str.length; i++) bytes.push(str.charCodeAt(i));
    var bits = bytes.length * 8;
    bytes.push(0x80);
    while (bytes.length % 64 !== 56) bytes.push(0);
    var hi = Math.floor(bits / 4294967296), lo = bits >>> 0;
    bytes.push((hi >>> 24) & 255, (hi >>> 16) & 255, (hi >>> 8) & 255, hi & 255, (lo >>> 24) & 255, (lo >>> 16) & 255, (lo >>> 8) & 255, lo & 255);
    var H = SHA_H.slice(), W = new Array(64);
    var ror = function (x, n) { return (x >>> n) | (x << (32 - n)); };
    for (var off = 0; off < bytes.length; off += 64) {
      for (t = 0; t < 16; t++) W[t] = (bytes[off + 4 * t] << 24) | (bytes[off + 4 * t + 1] << 16) | (bytes[off + 4 * t + 2] << 8) | bytes[off + 4 * t + 3];
      for (t = 16; t < 64; t++) {
        var x = W[t - 15], y = W[t - 2];
        W[t] = (W[t - 16] + (ror(x, 7) ^ ror(x, 18) ^ (x >>> 3)) + W[t - 7] + (ror(y, 17) ^ ror(y, 19) ^ (y >>> 10))) | 0;
      }
      var a = H[0], b = H[1], c = H[2], d = H[3], e = H[4], f = H[5], g = H[6], hh = H[7];
      for (t = 0; t < 64; t++) {
        var t1 = (hh + (ror(e, 6) ^ ror(e, 11) ^ ror(e, 25)) + ((e & f) ^ (~e & g)) + SHA_K[t] + W[t]) | 0;
        var t2 = ((ror(a, 2) ^ ror(a, 13) ^ ror(a, 22)) + ((a & b) ^ (a & c) ^ (b & c))) | 0;
        hh = g; g = f; f = e; e = (d + t1) | 0; d = c; c = b; b = a; a = (t1 + t2) | 0;
      }
      H[0] = (H[0] + a) | 0; H[1] = (H[1] + b) | 0; H[2] = (H[2] + c) | 0; H[3] = (H[3] + d) | 0;
      H[4] = (H[4] + e) | 0; H[5] = (H[5] + f) | 0; H[6] = (H[6] + g) | 0; H[7] = (H[7] + hh) | 0;
    }
    return H.map(function (v) { return ('00000000' + (v >>> 0).toString(16)).slice(-8); }).join('');
  }
  function lockKey(info) { return 'lumen-story-open:' + (info.server ? 'server' : info.hash); }
  function remembered(info) { try { return sessionStorage.getItem(lockKey(info)); } catch (e) { return null; } }
  function remember(info, value) { try { if (value == null) sessionStorage.removeItem(lockKey(info)); else sessionStorage.setItem(lockKey(info), value); } catch (e) { /* private mode */ } }
  // at boot: lock when the page asks for it, unless opened earlier in this tab
  function initLock(base) {
    var info = base && base.meta && base.meta.lock;
    if (!info || !(info.server || info.hash)) return;
    LOCK.info = info;
    LOCK.on = info.server || remembered(info) !== '1';
  }
  function showLock() {
    if (!LOCK.on) return;
    if (!LOCK.el) LOCK.el = buildLock();
    root.classList.add('ls-locked');
    document.documentElement.classList.add('ls-noscroll');
    [].forEach.call(root.children, function (c) { if (c !== LOCK.el) { c.inert = true; c.setAttribute('aria-hidden', 'true'); } });
    root.appendChild(LOCK.el);
    var inp = LOCK.el.querySelector('input');
    if (!LOCK.busy) setTimeout(function () { try { inp.focus({ preventScroll: true }); } catch (e) { inp.focus(); } }, 60);
    if (LOCK.info.server && !LOCK.tried) { // reopen in the same tab without asking again
      LOCK.tried = true;
      var pw = remembered(LOCK.info);
      if (pw) { inp.value = pw; submitLock(true); }
    }
  }
  function buildLock() {
    var title = (LOCK.info && LOCK.info.title) || (!LOCK.info.server && D && (D.meta.title || D.meta.study_id)) || 'Study story';
    var input = h('input', { type: 'password', 'class': 'ls-lock-input', placeholder: 'Password', autocomplete: 'current-password',
      autocapitalize: 'off', spellcheck: 'false', 'aria-label': 'Password', id: 'ls-lock-input' });
    var eye = h('button', { type: 'button', 'class': 'ls-lock-eye', 'aria-label': 'Show password', onclick: function () {
      var show = input.type === 'password'; input.type = show ? 'text' : 'password';
      eye.textContent = show ? 'Hide' : 'Show'; eye.setAttribute('aria-label', show ? 'Hide password' : 'Show password'); input.focus();
    } }, 'Show');
    var go = h('button', { type: 'submit', 'class': 'ls-lock-go', 'aria-label': 'Open the study' }, h('span', { 'aria-hidden': 'true' }, '\u2192'));
    var form = h('form', { 'class': 'ls-lock-card', novalidate: 'novalidate', onsubmit: function (e) { e.preventDefault(); submitLock(); } },
      h('span', { 'class': 'ls-lock-logo', 'aria-hidden': 'true' }),
      h('p', { 'class': 'ls-lock-eyebrow' }, 'Private study story'),
      h('h2', { 'class': 'ls-lock-title', id: 'ls-lock-title' }, title),
      h('p', { 'class': 'ls-lock-sub' }, 'Enter the password to open it.'),
      h('div', { 'class': 'ls-lock-field' }, input, eye, go),
      h('p', { 'class': 'ls-lock-msg', role: 'status', 'aria-live': 'polite' }),
      h('p', { 'class': 'ls-lock-foot' }, 'Ask the study team for the password.'));
    input.addEventListener('input', function () { form.classList.remove('ls-lock-wrong'); form.querySelector('.ls-lock-msg').textContent = ''; });
    var bokeh = h('div', { 'class': 'ls-bokeh', 'aria-hidden': 'true' });
    for (var i = 0; i < 12; i++) bokeh.appendChild(h('i'));
    return h('div', { 'class': 'ls-lock', role: 'dialog', 'aria-modal': 'true', 'aria-labelledby': 'ls-lock-title' }, h('div', { 'class': 'ls-lock-veil' }), bokeh, form);
  }
  function lockMessage(msg, wrong) {
    if (!LOCK.el) return;
    var form = LOCK.el.querySelector('.ls-lock-card'), inp = LOCK.el.querySelector('input');
    form.querySelector('.ls-lock-msg').textContent = msg || '';
    form.classList.toggle('ls-lock-busy', !!LOCK.busy);
    if (wrong) {
      form.classList.remove('ls-lock-wrong'); void form.offsetWidth; form.classList.add('ls-lock-wrong');
      inp.select();
    }
  }
  function submitLock(auto) {
    if (!LOCK.on || LOCK.busy) return;
    var inp = LOCK.el.querySelector('input'), pw = inp.value;
    if (!pw) { lockMessage('Enter the password.', true); return; }
    if (!LOCK.info.server) {
      if (sha256(LOCK.info.salt + ':' + pw) === LOCK.info.hash) { remember(LOCK.info, '1'); unlock(); } else lockMessage('That is not the password. Try again.', true);
      return;
    }
    // Shiny: the server checks the password and answers with the study (onShinyAuth)
    LOCK.busy = true; LOCK.pw = pw; lockMessage(auto ? 'Opening\u2026' : 'Checking\u2026');
    var tries = 0;
    (function send() {
      var S = window.Shiny;
      if (S && S.setInputValue && S.shinyapp && S.shinyapp.isConnected && S.shinyapp.isConnected()) {
        S.setInputValue('lumen_story_auth', { password: pw, nonce: String(Date.now()) }, { priority: 'event' });
      } else if (++tries < 100) setTimeout(send, 150);
      else { LOCK.busy = false; lockMessage('The app is not connected. Reload the page.', true); }
    })();
  }
  function onShinyAuth(msg) {
    if (!LOCK.on) return;
    LOCK.busy = false;
    if (!msg || !msg.ok) { remember(LOCK.info, null); lockMessage(msg && msg.message || 'That is not the password. Try again.', true); return; }
    var base; try { base = JSON.parse(msg.json); } catch (e) { lockMessage('The study data could not be read.', true); return; }
    remember(LOCK.info, LOCK.pw || null); LOCK.pw = null;
    start(root, base, pageSetup(base), { keepScroll: 0 });
    unlock();
  }
  function unlock() {
    var el = LOCK.el;
    LOCK.on = false; LOCK.busy = false;
    [].forEach.call(root.children, function (c) { if (c !== el) { c.inert = false; c.removeAttribute('aria-hidden'); } });
    root.classList.remove('ls-locked');
    document.documentElement.classList.remove('ls-noscroll');
    if (!el) return;
    el.classList.add('off');
    setTimeout(function () { el.remove(); if (LOCK.el === el) LOCK.el = null; }, reducedMotion ? 0 : 900);
    // the opening again, now in focus: the hero rises and its numbers count up
    if (!reducedMotion && window.scrollY < window.innerHeight) {
      root.classList.add('ls-replay');
      [].forEach.call(root.querySelectorAll('.ls-hero .ls-stat'), function (st, i) {
        var num = st.querySelector('.ls-stat-num'); if (!num || !st.__go) return;
        num.__val = 0; num.textContent = '0';
        setTimeout(st.__go, 450 + i * 120);
      });
    }
  }

  // Boot -------------------------------------------------------------------------------
  function teardown() {
    cleanups.forEach(function (f) { try { f(); } catch (e) { /* ignore */ } });
    cleanups = []; views = []; pending = [];
    if (visibleObs) visibleObs.disconnect();
    if (revealObs) revealObs.disconnect();
  }
  // base: the study data (as embedded / loaded); setup: the Study setup to build from it
  function start(el, base, setup, opts) {
    BASE = base;
    var raw = PROFILES ? makeStudy(base, setup) : base;
    mount(el, raw, opts);
  }
  function mount(el, raw, opts) {
    opts = opts || {};
    teardown();
    root = el; D = prepare(raw); state = initialState(); maskCache = null; memoVersion = -1; morphMemo = {};
    aeView = { sev: 'all', sort: 'freq', soc: null, all: false };
    if (!opts.fresh) {
      var hash = /#lumen=([^&]+)/.exec(location.hash), saved = hash ? hash[1] : D.meta.initial_state;
      if (saved) Object.assign(state, decodeState(saved).state);
    }
    root.setAttribute('data-theme', initialTheme());
    hostTheme(root.getAttribute('data-theme'));
    clear(root);
    visibleObs = new IntersectionObserver(function (entries) {
      entries.forEach(function (en) {
        (en.target.__lumenViews || []).forEach(function (v) { v.visible = en.isIntersecting; if (v.visible && v.dirty) scheduleRender(v); });
      });
    }, { rootMargin: '120px 0px' });
    revealObs = reducedMotion ? null : new IntersectionObserver(function (entries) {
      entries.forEach(function (en) { if (en.isIntersecting) { en.target.classList.add('in'); revealObs.unobserve(en.target); } });
    }, { rootMargin: '0px 0px -6% 0px' });
    var main = h('main', { 'class': 'ls-main' });
    root.appendChild(main);
    [buildHero(), buildGlance(), buildJourney(), buildPopulation(), buildEfficacy(), buildSafety(), buildExplore(), buildMethods()].forEach(function (sct) { if (sct) main.appendChild(sct); });
    buildNav().forEach(function (n) { root.insertBefore(n, main); });
    tip = h('div', { 'class': 'ls-tip', role: 'tooltip' });
    root.appendChild(tip);
    root.appendChild(buildLens());
    root.appendChild(h('div', { 'class': 'ls-toast', role: 'status', 'aria-live': 'polite' }));
    var onResize = debounce(function () { quiet = true; views.forEach(refresh); setTimeout(function () { quiet = false; }, 400); }, 150);
    window.addEventListener('resize', onResize);
    cleanups.push(function () { window.removeEventListener('resize', onResize); });
    if (opts.keepScroll != null) window.scrollTo(0, opts.keepScroll);
    root.classList.add('ls-ready');
    showLock();
    syncHash();
    // headless printing (lumen::export_story_pdf): the page opens straight in the article layout
    if (/lumen-print/.test(location.hash) && !LOCK.on) {
      openArticle({ print: true });
      window.__lumenArticle = ART.host ? 'ready' : 'failed';
    }
  }
  // the setup to open with: the share link's, else the saved file's, else the page's
  function pageSetup(base) {
    var hash = /#lumen=([^&]+)/.exec(location.hash), fromHash = hash ? decodeState(hash[1]).setup : null;
    var saved = !hash && base.meta && base.meta.initial_state ? decodeState(base.meta.initial_state).setup : null;
    return fromHash || saved || (base.meta && base.meta.setup) || {};
  }
  function boot() {
    var el = document.getElementById('lumen-story'), data = document.getElementById('lumen-story-data'), prof = document.getElementById('lumen-story-profiles');
    if (!el || !data) return;
    try {
      if (prof && !PROFILES) PROFILES = JSON.parse(prof.textContent);
      if (PROFILES && !PROFILES.profiles) PROFILES = null;
      var base = JSON.parse(data.textContent);
      initLock(base);
      start(el, base, pageSetup(base));
    } catch (e) {
      if (window.console) console.error('[lumen story]', e);
      el.innerHTML = '<div class="ls-fatal"><h1>The story could not start</h1><p>' + esc(e.message) + '</p></div>';
    }
  }
  window.LumenStory = {
    mount: function (el, data, setup) { start(el, data, setup || (data.meta && data.meta.setup) || {}); },
    update: function (data) { start(root, data, (data.meta && data.meta.setup) || {}); },
    setProfiles: function (p) { PROFILES = p; },
    simulate: simulateBase,
    build: function (base, setup) { return makeStudy(base, setup); },
    onShinyMessage: onShinyMessage,
    onShinyAuth: onShinyAuth,
    sha256: sha256,
    openSetup: function () { openSetup(); },
    stats: { kaplanMeier: kaplanMeier, logRank: logRank, coxBinary: coxBinary, wilson: wilson, newcombe: newcombe, summary: summary }
  };
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot); else boot();
})();
