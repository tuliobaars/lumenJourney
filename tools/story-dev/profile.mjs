// JavaScript port of the story profiles (R/story_profiles.R), for the
// development harness: applies inst/story/profiles.json to a mock payload.
// Same steps and rules as the R implementation (keep the two in sync):
// trial size, re-randomisation, countries / race / ethnicity / IDs, age, sex,
// strata and biomarkers, trial duration, endpoint / response / adverse event /
// measurement labels and showcase effects.
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
export const specs = JSON.parse(readFileSync(join(here, "../../inst/story/profiles.json"), "utf8"));

function rng(seed) {
  let s = seed >>> 0;
  return () => { s = (s + 0x6D2B79F5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
}
const sig = (x) => (x == null || !isFinite(x) ? null : +Number(x).toPrecision(4));
const allocate = (w, n) => { // largest remainder
  const tot = w.reduce((a, b) => a + b, 0), raw = w.map((x) => (x / tot) * n), cnt = raw.map(Math.floor);
  const left = n - cnt.reduce((a, b) => a + b, 0);
  raw.map((x, i) => [x - cnt[i], i]).sort((a, b) => b[0] - a[0]).slice(0, left).forEach(([, i]) => cnt[i]++);
  return cnt;
};

function subset(d, keep) { // keep: sorted indices
  const code = new Array(d.subjects.id.length).fill(null); keep.forEach((i, j) => (code[i] = j));
  const pick = (a) => (Array.isArray(a) ? keep.map((i) => a[i]) : a);
  for (const f of ["id", "arm", "actarm", "saf", "itt"]) d.subjects[f] = pick(d.subjects[f]);
  for (const v of Object.values(d.subjects.vars)) v.values = pick(v.values);
  d.tte.forEach((p) => { p.time = pick(p.time); p.event = pick(p.event); });
  d.rsp.forEach((p) => { p.values = pick(p.values); });
  const records = (x, fields) => {
    const rows = x.subj.map((s, i) => (code[s] != null ? i : -1)).filter((i) => i >= 0);
    for (const f of fields) if (Array.isArray(x[f])) x[f] = rows.map((i) => x[f][i]);
    x.subj = rows.map((i) => code[x.subj[i]]);
  };
  if (d.ae) records(d.ae, ["term", "soc", "grade", "ser", "rel", "withdrawn", "day", "end"]);
  d.meas.concat(d.qs).forEach((p) => records(p, ["visit", "aval", "chg", "nr"]));
  d.meta.n = keep.length;
}

export function applyProfile(d, name, seed = 20250101) {
  if (!name || name === "none") return d;
  const prof = specs.profiles[name];
  if (!prof) throw new Error("unknown profile " + name);
  const runif = rng(seed), pickN = (ix, m) => shuffle(ix.slice()).slice(0, Math.max(0, Math.min(ix.length, Math.round(m)))), shuffle = (a) => { for (let i = a.length - 1; i > 0; i--) { const j = Math.floor(runif() * (i + 1)); [a[i], a[j]] = [a[j], a[i]]; } return a; };

  // trial size
  if (prof.patients && prof.patients < d.subjects.id.length) subset(d, shuffle([...d.subjects.id.keys()]).slice(0, prof.patients).sort((a, b) => a - b));
  const n = d.subjects.id.length;

  // re-randomisation, stratified by STRATA1, exact allocation per stratum
  const keys = prof.arms.map((a) => a.key), ratio = prof.arms.map((a) => a.ratio || 1);
  const strata = d.subjects.vars.STRATA1 ? d.subjects.vars.STRATA1.values.map((v) => (v == null ? -1 : v)) : new Array(n).fill(0);
  const arm = new Array(n).fill(0);
  for (const st of new Set(strata)) {
    const ix = shuffle(strata.map((v, i) => (v === st ? i : -1)).filter((i) => i >= 0));
    const perm = shuffle(keys.map((_, i) => i)), cnt = allocate(perm.map((i) => ratio[i]), ix.length);
    let k = 0; perm.forEach((a, j) => { for (let c = 0; c < cnt[j]; c++) arm[ix[k++]] = a; });
  }
  d.arms = prof.arms.map((a) => a.label); d.arm_short = prof.arms.map((a) => a.short);
  if (prof.arms.some((a) => a.color)) d.arm_colors = prof.arms.map((a) => a.color || null);
  d.subjects.arm = arm; d.subjects.actarm = arm.slice();
  const key = arm.map((a) => keys[a]);

  // countries, regions, race, ethnicity, IDs
  const codes = Object.keys(prof.countries), cnt = allocate(codes.map((c) => prof.countries[c]), n);
  const order = shuffle([...Array(n).keys()]), country = new Array(n); let k = 0;
  codes.forEach((c, i) => { for (let j = 0; j < cnt[i]; j++) country[order[k++]] = c; });
  const region = country.map((c) => specs.regions[c]), rlev = [...new Set(region)].sort();
  d.subjects.vars.COUNTRY = { label: "Country", type: "cat", levels: codes, values: country.map((c) => codes.indexOf(c)) };
  d.subjects.vars.REGION1 = { label: "Region", type: "cat", levels: rlev, values: region.map((r) => rlev.indexOf(r)) };
  const known = ["WHITE", "BLACK OR AFRICAN AMERICAN", "ASIAN", "AMERICAN INDIAN OR ALASKA NATIVE", "MULTIPLE", "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", "OTHER", "UNKNOWN"];
  const race = country.map((c, i) => {
    const w = specs.race.countries[c] || specs.race.regions[region[i]], names = Object.keys(w), tot = names.reduce((a, b) => a + w[b], 0);
    let u = runif() * tot; for (const nm of names) { u -= w[nm]; if (u <= 0) return nm; } return names[names.length - 1];
  });
  const rl = known.filter((r) => race.includes(r));
  d.subjects.vars.RACE = { label: (d.subjects.vars.RACE || {}).label || "Race", type: "cat", levels: rl, values: race.map((r) => rl.indexOf(r)) };
  if (d.subjects.vars.ETHNIC) {
    const el = ["HISPANIC OR LATINO", "NOT HISPANIC OR LATINO", "NOT REPORTED"];
    d.subjects.vars.ETHNIC = { label: d.subjects.vars.ETHNIC.label, type: "cat", levels: el,
      values: region.map((r) => { const p = specs.hispanic[r] ?? 0.02, u = runif(); return u < p ? 0 : u < p + 0.02 ? 2 : 1; }) };
  }
  d.subjects.id = country.map((c, i) => `${prof.id_prefix}-${c}-${String(i + 1).padStart(4, "0")}`);

  // population
  const pop = prof.population || {};
  if (pop.age && d.subjects.vars.AGE) {
    const a = d.subjects.vars.AGE.values, v = a.filter((x) => x != null), m = v.reduce((x, y) => x + y, 0) / v.length;
    const sd = Math.sqrt(v.reduce((x, y) => x + (y - m) ** 2, 0) / (v.length - 1)) || 1;
    d.subjects.vars.AGE.values = a.map((x) => (x == null ? null : Math.round(Math.min(pop.age.max, Math.max(pop.age.min, pop.age.mean + ((x - m) / sd) * pop.age.sd)))));
    if (pop.age_cut) d.subjects.vars.AGEGR1 = { label: "Age Group", type: "cat", levels: [`<${pop.age_cut}`, `>=${pop.age_cut}`],
      values: d.subjects.vars.AGE.values.map((x) => (x == null ? null : x >= pop.age_cut ? 1 : 0)) };
  }
  if (pop.female != null && d.subjects.vars.SEX) {
    const fem = new Set(shuffle([...Array(n).keys()]).slice(0, Math.round(pop.female * n)));
    d.subjects.vars.SEX.levels = ["F", "M"]; d.subjects.vars.SEX.values = [...Array(n).keys()].map((i) => (fem.has(i) ? 0 : 1));
  }

  for (const [v, spec] of Object.entries(prof.vars)) {
    const x = d.subjects.vars[v]; if (!x) continue;
    x.display_label = spec.label;
    if (x.type === "cat" && spec.levels && spec.levels.length === x.levels.length) { x.levels = spec.levels.slice(); x.display = spec.levels.slice(); }
    else if (x.type === "num" && spec.scale != null) x.values = x.values.map((y) => (y == null ? null : sig(y * spec.scale + (spec.shift || 0))));
  }
  delete d.subjects.vars.DTHFL; delete d.subjects.vars.DTHCAT;

  // trial duration
  const scale = prof.time_scale ?? 1;
  if (scale !== 1) {
    d.tte.forEach((p) => { p.time = p.time.map((t) => (t == null ? null : Math.round(t * scale * 100) / 100)); });
    if (d.ae) for (const f of ["day", "end"]) if (Array.isArray(d.ae[f])) d.ae[f] = d.ae[f].map((x) => (x == null ? null : Math.round(x * scale)));
  }

  // endpoints
  d.tte.forEach((p) => {
    const spec = prof.tte[p.code]; if (!spec) return;
    p.label = spec.label || p.label;
    p.text = { name: spec.name, short: spec.short, event: spec.event, headline: spec.headline || spec.event, alive: spec.alive, died: spec.died };
    const kk = key.map((kx) => (spec.effect && spec.effect[kx] != null ? spec.effect[kx] : 1));
    const followUp = (t, pool) => {
      let below = 0; while (below < pool.length && pool[below] < t) below++;
      const later = pool.length - below;
      return later > 0 ? pool[Math.min(pool.length - 1, below + Math.max(1, Math.ceil(runif() * later)) - 1)] : t;
    };
    const ok = p.time.map((t, i) => t != null && p.event[i] != null), arms = [...new Set(key)];
    if (spec.rate != null) { // realistic event rate: the same share of events in every arm becomes censored later
      const observed = p.event.filter((e, i) => ok[i] && e === 1).length / Math.max(1, ok.filter(Boolean).length);
      if (observed > spec.rate) {
        const pool0 = p.time.filter((t, i) => ok[i] && p.event[i] === 0).sort((a, b) => a - b);
        for (const a of arms) {
          const ev = p.event.map((e, i) => (ok[i] && key[i] === a && e === 1 ? i : -1)).filter((i) => i >= 0);
          pickN(ev, ev.length * (1 - spec.rate / observed)).forEach((i) => { p.time[i] = Math.round(followUp(p.time[i], pool0) * 100) / 100; p.event[i] = 0; });
        }
      }
    }
    const pool = p.time.filter((t, i) => t != null && p.event[i] === 0).sort((a, b) => a - b);
    for (const a of arms) {
      const rows = key.map((kx, i) => (kx === a && ok[i] ? i : -1)).filter((i) => i >= 0);
      const ka = rows.length ? kk[rows[0]] : 1; if (ka === 1) continue;
      const ev = rows.filter((i) => p.event[i] === 1);
      if (ka > 1 && pool.length) pickN(ev, ev.length * (1 - 1 / ka)).forEach((i) => { p.time[i] = Math.round(followUp(p.time[i], pool) * 100) / 100; p.event[i] = 0; });
      else if (ka < 1) pickN(rows.filter((i) => p.event[i] === 0), ev.length * (1 / ka - 1)).forEach((i) => { p.time[i] = Math.round(p.time[i] * (0.1 + 0.9 * runif()) * 100) / 100; p.event[i] = 1; });
    }
  });
  // disposition
  const dsp = prof.disposition, st = d.subjects.vars.EOSSTT;
  if (dsp && st) {
    const status = new Array(n).fill(null), reason = new Array(n).fill(null);
    const pickW = (w) => { const ks = Object.keys(w), tot = ks.reduce((a, b) => a + w[b], 0); let u = runif() * tot; for (const x of ks) { u -= w[x]; if (u <= 0) return x; } return ks[ks.length - 1]; };
    const drawReason = (i) => { const w = Object.assign({}, dsp.reasons); for (const [r, f] of Object.entries(dsp.arm_factor || {})) if (w[r] != null && f[key[i]] != null) w[r] *= f[key[i]]; return pickW(w); };
    const ep = d.tte.find((p) => p.code === dsp.endpoint);
    if (ep) ep.event.forEach((e, i) => { if (e === 1) { status[i] = "DISCONTINUED"; reason[i] = dsp.endpoint_reason || drawReason(i); } });
    for (let i = 0; i < n; i++) if (status[i] == null) status[i] = pickW(dsp.status);
    for (let i = 0; i < n; i++) if (status[i] === "DISCONTINUED" && reason[i] == null) reason[i] = drawReason(i);
    const ls = ["COMPLETED", "ONGOING", "DISCONTINUED"].filter((x) => status.includes(x));
    const lr = [dsp.endpoint_reason, ...Object.keys(dsp.reasons)].filter((x, j, a) => x && a.indexOf(x) === j && reason.includes(x));
    d.subjects.vars.EOSSTT = { label: st.label, type: "cat", levels: ls, values: status.map((x) => ls.indexOf(x)) };
    d.subjects.vars.DCSREAS = { label: (d.subjects.vars.DCSREAS || {}).label || "Reason for Discontinuation from Study", type: "cat", levels: lr,
      values: reason.map((x) => (x == null ? null : lr.indexOf(x))) };
  }
  // response
  d.rsp.forEach((p) => {
    const spec = prof.rsp[p.code]; if (!spec) return;
    for (const f of ["name", "kicker", "title", "sub", "responded", "journey"]) if (spec[f] != null) p[f] = spec[f];
    if (spec.rate != null && p.cats.includes("PR") && p.cats.includes("SD")) { // placebo-level response rate
      const isR = (v) => v != null && ["CR", "PR"].includes(p.cats[v]);
      const valid = p.values.filter((v) => v != null), observed = valid.filter(isR).length / Math.max(1, valid.length);
      for (const a of new Set(key)) {
        const rows = key.map((kx, i) => (kx === a && p.values[i] != null ? i : -1)).filter((i) => i >= 0);
        if (observed > spec.rate) { const r = rows.filter((i) => isR(p.values[i])); pickN(r, r.length * (1 - spec.rate / observed)).forEach((i) => { p.values[i] = p.cats.indexOf("SD"); }); }
        else if (observed < spec.rate && observed < 1) {
          const non = rows.filter((i) => ["SD", "PD"].includes(p.cats[p.values[i]]));
          pickN(non, rows.length * (spec.rate - observed) / (1 - observed)).forEach((i) => { p.values[i] = p.cats.indexOf("PR"); });
        }
      }
    }
    if (spec.effect && p.cats.includes("PR") && p.cats.includes("SD")) {
      const up = new Set(), promote = new Set(), down = new Set();
      for (const [a, e] of Object.entries(spec.effect)) {
        const rows = key.map((kx, i) => (kx === a && p.values[i] != null ? i : -1)).filter((i) => i >= 0);
        const chosen = pickN(rows, rows.length * Math.abs(e));
        if (e > 0) { chosen.forEach((i) => up.add(i)); pickN(chosen, chosen.length / 3).forEach((i) => promote.add(i)); } else chosen.forEach((i) => down.add(i));
      }
      p.values = p.values.map((v, i) => {
        const c = v == null ? null : p.cats[v]; let nc = c;
        if (c != null && up.has(i)) nc = c === "PD" || c === "SD" ? "PR" : c === "PR" && promote.has(i) ? "CR" : c;
        if (c != null && down.has(i)) nc = { CR: "PR", PR: "SD", SD: "PD" }[c] || c;
        return nc == null ? null : p.cats.indexOf(nc);
      });
    }
    if (spec.labels) p.labels = p.cats.map((c) => spec.labels[c] || c);
  });
  // adverse events
  const ae = d.ae, aspec = prof.ae;
  if (ae && aspec) {
    const keep = ae.subj.map(() => true);
    for (const e of aspec.effects) {
      const code = ae.terms.indexOf(e.term); if (code < 0) continue;
      const rows = ae.term.map((t, i) => (t === code ? i : -1)).filter((i) => i >= 0);
      const gone = new Set(), pats = [...new Set(rows.map((i) => ae.subj[i]))];
      for (const [a, q] of Object.entries(e.drop)) { const mine = pats.filter((sj) => key[sj] === a); pickN(mine, mine.length * q).forEach((sj) => gone.add(sj)); }
      rows.forEach((i) => { if (gone.has(ae.subj[i])) keep[i] = false; });
    }
    for (const f of ["subj", "term", "soc", "grade", "ser", "rel", "withdrawn", "day", "end"]) if (Array.isArray(ae[f])) ae[f] = ae[f].filter((_, i) => keep[i]);
    const newTerm = ae.terms.map((t) => (aspec.terms[t] ? aspec.terms[t][0] : t));
    const newSoc = ae.terms.map((t, i) => (aspec.terms[t] ? aspec.terms[t][1] : ae.socs[ae.term_soc[i]]));
    const terms = [...new Set(newTerm)].sort(), socs = [...new Set(newSoc)].sort(), rec = ae.term.map((t) => newTerm[t]);
    ae.terms = terms; ae.socs = socs;
    ae.term = rec.map((t) => terms.indexOf(t));
    ae.soc = rec.map((t) => socs.indexOf(newSoc[newTerm.indexOf(t)]));
    ae.term_soc = terms.map((t) => socs.indexOf(newSoc[newTerm.indexOf(t)]));
  }
  // measurements
  const ramp = (p, eff, type) => {
    if (!eff) return;
    const nv = p.visits.length, base = p.base == null ? -1 : p.base;
    p.subj.forEach((s, i) => {
      const f = eff[key[s]] || 0, wv = nv - 1 > base ? Math.max(0, (p.visit[i] - base) / (nv - 1 - base)) : 0, a = p.aval[i];
      if (!f || !wv || a == null) return;
      const nw = type === "mult" ? a * (1 + f * wv) : a + f * wv;
      if (p.chg && p.chg[i] != null) p.chg[i] = sig(p.chg[i] + nw - a);
      p.aval[i] = sig(nw);
      if (p.nr && p.lo != null && p.hi != null) p.nr[i] = nw < p.lo ? -1 : nw > p.hi ? 1 : 0;
    });
  };
  d.meas.forEach((p) => ramp(p, prof.meas[p.code] && prof.meas[p.code].effect, "mult"));
  if (d.qs.some((p) => prof.qs[p.code])) {
    d.qs = d.qs.filter((p) => prof.qs[p.code]);
    d.qs.forEach((p) => { p.label = prof.qs[p.code].label; ramp(p, prof.qs[p.code].effect, "add"); });
  }

  const label = (k) => prof.arms[keys.indexOf(k)].label;
  d.meta.study_id = prof.study_id;
  d.meta.profile = { key: name, area: prof.area, disease: prof.disease, phase: prof.phase, design: prof.design, allocation: prof.allocation,
    title: prof.title, subtitle: prof.subtitle, drug: prof.drug, reference_arm: label(prof.reference), focus_arm: label(prof.focus),
    n_countries: codes.length, primary_endpoint: prof.primary_endpoint, primary_response: prof.primary_response, showcase: prof.showcase };
  Object.assign(d.meta, { reference_arm: label(prof.reference), focus_arm: label(prof.focus), title: prof.title, subtitle: prof.subtitle,
    primary_endpoint: prof.primary_endpoint, primary_response: prof.primary_response });
  d.meta.roles = Object.assign({}, d.meta.roles, { country: "COUNTRY", region: "REGION1", agegr: "AGEGR1" });
  d.tte.sort((a, b) => (a.code === prof.primary_endpoint ? -1 : 0) - (b.code === prof.primary_endpoint ? -1 : 0));
  return d;
}
