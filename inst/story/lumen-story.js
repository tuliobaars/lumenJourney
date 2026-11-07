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
    VNM: ['Vietnam', 'VN'], ZAF: ['South Africa', 'ZA']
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
  function encodeState() {
    var f = {};
    Object.keys(state.filters).forEach(function (k) {
      var x = state.filters[k];
      f[k] = x.type === 'cat' ? Object.keys(x.set).map(Number) : [x.min, x.max];
    });
    var o = { f: f, r: state.ref, c: state.focus, e: state.endpoint, p: state.rsp };
    try { return btoa(unescape(encodeURIComponent(JSON.stringify(o)))).replace(/=+$/, ''); } catch (e) { return ''; }
  }
  function decodeState(str) {
    try {
      var o = JSON.parse(decodeURIComponent(escape(atob(str)))), out = {};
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
      return out;
    } catch (e) { return {}; }
  }
  var syncHash = debounce(function () {
    if (!state || !history.replaceState) return;
    var base = location.href.replace(/#.*$/, '');
    var dflt = !hasFilters() && state.ref === D.ref && state.endpoint === D.primaryTTE && state.rsp === D.primaryRSP &&
      state.focus === initialState().focus;
    try { history.replaceState(null, '', dflt ? base : base + '#lumen=' + encodeState()); } catch (e) { /* sandboxed */ }
  }, 250);
  function shareLink() { return location.href.replace(/#.*$/, '') + '#lumen=' + encodeState(); }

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
  function hoverTip(el, fn) {
    el.addEventListener('mousemove', function (e) { var c = fn(e); if (c) showTip(c, e.clientX, e.clientY); else hideTip(); });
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
      hit.addEventListener('mousemove', function (e) {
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
    hit.addEventListener('mousemove', function (e) {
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
      p.addEventListener('mousemove', function (e) {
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
    var dataBtn = D.meta.mode === 'shiny' && window.Shiny && D.meta.shiny && arr(D.meta.shiny.allow).length ?
      h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: openDataPanel }, 'Study data') : null;
    var nav = h('nav', { 'class': 'ls-nav', 'aria-label': 'Story chapters' },
      h('div', { 'class': 'ls-nav-inner' },
        h('a', { 'class': 'ls-brand', href: '#ls-top', onclick: function (e) { e.preventDefault(); scrollToId('ls-top'); } },
          h('span', { 'class': 'ls-logo', 'aria-hidden': 'true' }), h('span', null, D.meta.study_id || 'Study')),
        h('div', { 'class': 'ls-nav-links' }, links),
        h('div', { 'class': 'ls-nav-actions' },
          D.profile ? h('span', { 'class': 'ls-badge', title: 'A fictitious study built on synthetic data, with treatment effects added for demonstration' }, 'Fictitious study') :
            D.meta.is_synthetic ? h('span', { 'class': 'ls-badge', title: 'Synthetic data: for demonstration only' }, 'Synthetic data') : null,
          dataBtn, saveBtn, themeBtn)));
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
        h('button', { type: 'button', 'class': 'ls-scroll-cue', onclick: function () { scrollToId('ls-glance'); } },
          h('span', null, 'Begin'), h('i', { 'aria-hidden': 'true' }))));
    setTimeout(function () { statEls.forEach(function (e, i) { setTimeout(e.__go, 250 + i * 120); }); }, 200);
    return hero;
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
      h('p', { 'class': 'ls-lead' }, 'Scroll to follow them through the study. Hover over a dot to meet someone; click to open their full record.'))));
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
          '. Behind every number on this page are people like them.');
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
      m.source === 'parquet' ? 'ADaM datasets read from parquet files' + (m.parquet_dir ? ' (' + m.parquet_dir + ')' : '') : 'ADaM datasets';
    if (D.profile) src = 'A fictitious ' + lc(D.profile.area) + ' study (' + (D.profile.title || m.study_id) + ') built on synthetic patients from the random.cdisc.data R package' +
      (m.synthetic ? ' (' + fmt.int(m.synthetic.N) + ' patients, seed ' + m.synthetic.seed + ')' : '') +
      '. The patients were re-randomised to the fictitious treatments (' + (D.profile.design || '') + '); age, sex, countries, race, endpoints, stratification factors and adverse event terms were adapted to the disease, and treatment effects were added for demonstration';
    var item = function (title, paras) { return reveal(h('div', { 'class': 'ls-method' }, h('h4', null, title), paras.map(function (p) { return h('p', { html: p }); }))); };
    var foot = h('footer', { 'class': 'ls-footer', id: 'ls-methods' }, h('div', { 'class': 'ls-wrap' },
      reveal(h('header', { 'class': 'ls-head' }, h('p', { 'class': 'ls-eyebrow' }, 'About this story'), h('h2', { 'class': 'ls-title ls-title-sm' }, 'How to read these numbers.'))),
      h('div', { 'class': 'ls-methods' + (D.profile ? ' ls-methods-5' : '') },
        item('The data', [esc(src) + '.', 'Prepared by the same Lumen pipeline and data contract as the teal analysis app' + (m.data_created ? ' (data built ' + esc(m.data_created) + ')' : '') + '. Story generated ' + esc(m.generated || '') + ' with lumen ' + esc(m.version || '') + '.',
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
        h('button', { type: 'button', 'class': 'ls-link', onclick: function () { window.print(); } }, 'Print / PDF'))));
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

  // Shiny: request a different study --------------------------------------------------------
  var pendingNonce = null;
  function openDataPanel() {
    var cfg = D.meta.shiny || {}, allow = arr(cfg.allow), maxN = cfg.max_n || 1500;
    var choice = allow.indexOf('synthetic') >= 0 ? 'synthetic' : allow[0];
    var curN = D.meta.synthetic ? D.meta.synthetic.N : 400;
    var nIn = h('input', { type: 'range', min: 20, max: maxN, step: 10, value: Math.min(maxN, curN) });
    var nOut = h('b', null, fmt.int(+nIn.value));
    nIn.addEventListener('input', function () { nOut.textContent = fmt.int(+nIn.value); });
    var seedIn = h('input', { type: 'number', 'class': 'ls-input', value: D.meta.synthetic ? D.meta.synthetic.seed : 2025, step: 1 });
    var synth = h('div', { 'class': 'ls-data-synth' },
      h('p', { 'class': 'ls-filter-title' }, 'Number of patients ', nOut), h('div', { 'class': 'ls-range ls-range-single' }, nIn),
      h('p', { 'class': 'ls-filter-title' }, 'Seed'),
      h('div', { 'class': 'ls-seed' }, seedIn, h('button', { type: 'button', 'class': 'ls-pill-btn', title: 'Random seed', onclick: function () { seedIn.value = Math.floor(Math.random() * 1e6); } }, '\uD83C\uDFB2 Surprise me')));
    var opts = [];
    if (allow.indexOf('bundled') >= 0) opts.push({ value: 'bundled', label: 'Example study' });
    if (allow.indexOf('synthetic') >= 0) opts.push({ value: 'synthetic', label: 'New synthetic study' });
    if (allow.indexOf('parquet') >= 0) opts.push({ value: 'parquet', label: 'Study files' });
    var desc = h('p', { 'class': 'ls-muted' });
    var setChoice = function (v) {
      choice = v; synth.style.display = v === 'synthetic' ? '' : 'none';
      desc.textContent = v === 'synthetic' ? 'Generate a brand-new synthetic trial with random.cdisc.data. Same seed, same study.' :
        v === 'bundled' ? 'The synthetic example study bundled with random.cdisc.data.' : 'The ADaM parquet files configured when the app was launched.';
    };
    var profiles = arr(cfg.profiles && cfg.profiles.profile ? cfg.profiles.profile.map(function (k, i) {
      return { profile: k, area: cfg.profiles.area[i], study: cfg.profiles.study[i], disease: cfg.profiles.disease[i] };
    }) : cfg.profiles);
    var current = D.profile ? D.profile.key : 'none';
    var areaSel = profiles.length ? select([{ value: 'none', label: 'No profile (original synthetic labels)' }].concat(profiles.map(function (p) {
      return { value: p.profile, label: p.area + ' \u2014 ' + p.study + ' (' + p.disease + ')' };
    })), current, function (v) { current = v; }, { 'aria-label': 'Therapeutic area' }) : null;
    var content = h('div', { 'class': 'ls-data-panel' },
      areaSel ? h('div', { 'class': 'ls-data-area' }, h('p', { 'class': 'ls-filter-title' }, 'Therapeutic area'), areaSel,
        h('p', { 'class': 'ls-muted' }, 'A fictitious study built on the synthetic patients: realistic names, countries and endpoints, with showcase treatment effects.')) : null,
      h('p', { 'class': 'ls-filter-title' }, 'Patients'), segmented(opts, choice, setChoice), desc, synth);
    setChoice(choice);
    var sh = sheet('Study data', 'Load a different study into the story.', content, function (close) {
      return [h('span', { 'class': 'ls-spacer' }), h('button', { type: 'button', 'class': 'ls-pill-btn', onclick: close }, 'Cancel'),
        h('button', { type: 'button', 'class': 'ls-pill-btn ls-accent', onclick: function () {
          pendingNonce = String(Date.now());
          window.Shiny.setInputValue('lumen_story_request', { source: choice, N: +nIn.value, seed: +seedIn.value, profile: areaSel ? current : '', nonce: pendingNonce }, { priority: 'event' });
          close(); busy(true, choice === 'synthetic' ? 'Generating a new study with ' + fmt.int(+nIn.value) + ' patients\u2026' : 'Loading the study\u2026');
        } }, 'Build the story')];
    });
    return sh;
  }
  function busy(on, msg) {
    var el = root.querySelector('.ls-busy');
    if (on && !el) { el = h('div', { 'class': 'ls-busy' }, h('div', { 'class': 'ls-busy-card' }, h('span', { 'class': 'ls-busy-ring' }), h('p', null, msg || 'Working\u2026'), h('p', { 'class': 'ls-muted' }, 'This can take a few seconds.'))); root.appendChild(el); requestAnimationFrame(function () { el.classList.add('on'); }); }
    if (!on && el) { el.classList.remove('on'); setTimeout(function () { el.remove(); }, 300); }
  }
  function onShinyMessage(msg) {
    if (pendingNonce && msg.nonce && msg.nonce !== pendingNonce) return;
    busy(false);
    if (!msg.ok) { toast('Could not load the study: ' + (msg.message || 'unknown error')); return; }
    var data; try { data = JSON.parse(msg.json); } catch (e) { toast('The study data could not be read.'); return; }
    var y = window.scrollY;
    mount(root, data, { keepScroll: y });
    toast('Loaded ' + (D.profile ? D.profile.title + ' (' + D.profile.area + '): ' : 'the study: ') + plural(D.N, 'patient') + (D.meta.synthetic ? ', seed ' + D.meta.synthetic.seed : '') + '.');
  }

  // Save the current story as one self-contained HTML file ------------------------------
  function saveStandalone() {
    var css = document.getElementById('lumen-story-css'), js = document.getElementById('lumen-story-js');
    if (!css || !js) { toast('Saving is not available in this page.'); return; }
    var data = JSON.parse(JSON.stringify(D.raw));
    data.meta.mode = 'html'; data.meta.initial_state = encodeState(); delete data.meta.shiny;
    // NOTE: no literal tags in this file (hosts such as pandoc re-parse inline scripts)
    var lt = '<', tag = function (t) { return lt + t + '>'; };
    var title = (D.meta.title || ('Study ' + (D.meta.study_id || ''))) + ' \u00b7 Lumen';
    var html = tag('!DOCTYPE html') + '\n' + tag('html lang="en"') + '\n' + tag('head') + '\n' + tag('meta charset="utf-8"') + '\n' +
      tag('meta name="viewport" content="width=device-width, initial-scale=1"') + '\n' + tag('meta name="color-scheme" content="light dark"') + '\n' +
      tag('title') + esc(title) + tag('/title') + '\n' + tag('/head') + '\n' + tag('body') + '\n' +
      tag('div class="lumen-story" id="lumen-story" data-mode="html"') + tag('/div') + '\n' +
      tag('style id="lumen-story-css"') + '\n' + css.textContent + '\n' + tag('/style') + '\n' +
      tag('script type="application/json" id="lumen-story-data"') + safeJSON(data) + tag('/script') + '\n' +
      tag('script id="lumen-story-js"') + '\n' + js.textContent + '\n' + tag('/script') + '\n' + tag('/body') + '\n' + tag('/html') + '\n';
    var blob = new Blob([html], { type: 'text/html;charset=utf-8' }), a = h('a', { href: URL.createObjectURL(blob), download: 'lumen-story-' + String(D.meta.study_id || 'study').replace(/[^A-Za-z0-9_-]+/g, '-') + '.html' });
    document.body.appendChild(a); a.click();
    setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 1000);
    toast('Saved: one HTML file with this view and all the data. It works offline.');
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

  // Boot -------------------------------------------------------------------------------
  function teardown() {
    cleanups.forEach(function (f) { try { f(); } catch (e) { /* ignore */ } });
    cleanups = []; views = []; pending = [];
    if (visibleObs) visibleObs.disconnect();
    if (revealObs) revealObs.disconnect();
  }
  function mount(el, raw, opts) {
    opts = opts || {};
    teardown();
    root = el; D = prepare(raw); state = initialState(); maskCache = null; memoVersion = -1; morphMemo = {};
    aeView = { sev: 'all', sort: 'freq', soc: null, all: false };
    var hash = /#lumen=([^&]+)/.exec(location.hash), saved = hash ? hash[1] : D.meta.initial_state;
    if (saved) Object.assign(state, decodeState(saved));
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
  }
  function boot() {
    var el = document.getElementById('lumen-story'), data = document.getElementById('lumen-story-data');
    if (!el || !data) return;
    try { mount(el, JSON.parse(data.textContent)); } catch (e) {
      if (window.console) console.error('[lumen story]', e);
      el.innerHTML = '<div class="ls-fatal"><h1>The story could not start</h1><p>' + esc(e.message) + '</p></div>';
    }
  }
  window.LumenStory = {
    mount: function (el, data) { mount(el, data); },
    update: function (data) { mount(root, data); },
    onShinyMessage: onShinyMessage,
    stats: { kaplanMeier: kaplanMeier, logRank: logRank, coxBinary: coxBinary, wilson: wilson, newcombe: newcombe, summary: summary }
  };
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot); else boot();
})();
