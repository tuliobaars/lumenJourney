// Tests of the study engine (simulated patients + fictitious study designs),
// which runs in the browser (inst/story/lumen-story.js). Run:
//   node tools/story-dev/test-engine.mjs
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { mockPayload } from "./mock-data.mjs";

const here = dirname(fileURLToPath(import.meta.url));
globalThis.window = { matchMedia: () => ({ matches: false }) };
globalThis.document = { readyState: "complete", getElementById: () => null, addEventListener() {} };
(0, eval)(readFileSync(join(here, "../../inst/story/lumen-story.js"), "utf8"));
const L = window.LumenStory, S = L.stats;
const specs = JSON.parse(readFileSync(join(here, "../../inst/story/profiles.json"), "utf8"));
L.setProfiles(specs);

let failures = 0, checks = 0;
const ok = (cond, msg) => { checks++; if (!cond) { failures++; console.log("FAIL", msg); } };
const codesOk = (v, n) => v.every((x) => x == null || (Number.isInteger(x) && x >= 0 && x < n));
const hr = (d, code, arm, ref) => {
  const p = d.tte.find((q) => q.code === code), a = d.subjects.arm;
  const ix = [...a.keys()].filter((i) => (a[i] === arm || a[i] === ref) && p.time[i] != null);
  return S.coxBinary(ix.map((i) => p.time[i]), ix.map((i) => p.event[i]), ix.map((i) => (a[i] === arm ? 1 : 0)));
};
const idx = (d, label) => d.arms.indexOf(label);

// ---- structure, design and population, for every area, both sources, several seeds
for (const area of Object.keys(specs.profiles)) {
  const prof = specs.profiles[area];
  for (const seed of [1, 2, 3]) for (const source of ["simulated", "file"]) {
    const base = mockPayload(400, 100 + seed);
    const d = L.build(base, { area, source, seed });
    const tag = `${area}/${source}/${seed}`, n = d.subjects.id.length;
    ok(n === (source === "simulated" ? prof.patients : Math.min(prof.patients, 400)), `${tag}: patients ${n}`);
    ok(d.meta.n === n, `${tag}: meta.n`);
    // arms and allocation
    ok(d.arms.length === prof.default_arms, `${tag}: arms`);
    const alloc = d.arms.map((_, a) => d.subjects.arm.filter((x) => x === a).length);
    const ratio = prof.arms.filter((a) => a.rank <= prof.default_arms).map((a) => a.ratio || 1);
    alloc.forEach((c, a) => ok(Math.abs(c - (n * ratio[a]) / ratio.reduce((x, y) => x + y, 0)) <= 4, `${tag}: allocation ${alloc}`));
    ok(d.arms.includes(d.meta.reference_arm) && d.arms.includes(d.meta.focus_arm), `${tag}: reference / focus`);
    // countries: about one per 10 patients, everyone assigned, IDs and regions consistent
    const c = d.subjects.vars.COUNTRY, counts = c.levels.map((l, k) => c.values.filter((v) => v === k).length);
    ok(c.levels.length >= Math.min(Math.ceil(n / 10), 78) && c.levels.length <= Math.ceil(n / 10) + 2, `${tag}: ${c.levels.length} countries for ${n}`);
    ok(counts.every((x) => x >= 1) && counts.reduce((a, b) => a + b, 0) === n, `${tag}: country counts`);
    ok(Math.max(...counts) / n < 0.12, `${tag}: largest country ${Math.max(...counts)}`);
    ok(d.subjects.id.every((id, i) => id === `${prof.id_prefix}-${c.levels[c.values[i]]}-${String(i + 1).padStart(4, "0")}`), `${tag}: IDs`);
    const r = d.subjects.vars.REGION1;
    ok(r.values.every((v, i) => r.levels[v] === specs.regions[c.levels[c.values[i]]]), `${tag}: regions`);
    ok(codesOk(d.subjects.vars.RACE.values, d.subjects.vars.RACE.levels.length), `${tag}: race codes`);
    // population
    const age = d.subjects.vars.AGE.values, pop = prof.population;
    ok(age.every((x) => x >= pop.age.min && x <= pop.age.max), `${tag}: age range`);
    const med = age.slice().sort((a, b) => a - b)[n >> 1];
    ok(Math.abs(med - pop.age.mean) <= 4, `${tag}: median age ${med}`);
    ok(d.subjects.vars.AGEGR1.values.every((v, i) => v === (age[i] >= pop.age_cut ? 1 : 0)), `${tag}: age groups`);
    ok(d.subjects.vars.SEX.values.filter((v) => v === 0).length === Math.round(pop.female * n), `${tag}: women`);
    ok(!d.subjects.vars.DTHFL, `${tag}: no death flag`);
    // every part aligned with the patients
    for (const p of d.tte) ok(p.time.length === n && p.event.every((e) => e === 0 || e === 1 || e == null), `${tag}: ${p.code} aligned`);
    for (const p of d.rsp) ok(p.values.length === n && codesOk(p.values, p.cats.length), `${tag}: ${p.code}`);
    ok(d.ae.subj.every((sj) => sj >= 0 && sj < n) && codesOk(d.ae.term, d.ae.terms.length) && codesOk(d.ae.soc, d.ae.socs.length), `${tag}: AE codes`);
    ok(["grade", "ser", "rel", "day"].every((f) => d.ae[f].length === d.ae.subj.length), `${tag}: AE lengths`);
    for (const p of d.meas.concat(d.qs)) ok(p.subj.every((sj) => sj < n) && p.visit.length === p.subj.length, `${tag}: ${p.code} records`);
    ok(d.qs.every((p) => prof.qs[p.code]), `${tag}: questionnaires`);
    ok(d.tte[0].code === prof.primary_endpoint, `${tag}: primary endpoint first`);
    // disposition: deaths are the death-endpoint events
    const dsp = prof.disposition, rs = d.subjects.vars.DCSREAS;
    if (dsp.endpoint_reason === "DEATH") {
      const ev = d.tte.find((p) => p.code === dsp.endpoint).event;
      ok(rs.values.every((v, i) => (v != null && rs.levels[v] === "DEATH") === (ev[i] === 1)), `${tag}: deaths = discontinuations for death`);
    }
    // event rates near the target (before effects)
    for (const [code, t] of Object.entries(prof.tte)) if (t.rate) {
      const e = d.tte.find((p) => p.code === code).event, rate = e.filter((x) => x === 1).length / n;
      ok(rate < t.rate + 0.12, `${tag}: ${code} event rate ${rate.toFixed(2)} vs ${t.rate}`);
    }
    // determinism
    if (seed === 1) ok(JSON.stringify(L.build(mockPayload(400, 101), { area, source, seed }).subjects) === JSON.stringify(d.subjects), `${tag}: deterministic`);
  }
}

// ---- showcase effects: intended directions, robust across draws
const expect = [
  ["oncology", "OS", "Zenocitinib 200 mg + chemotherapy", "benefit"],
  ["cardiology", "PFS", "Cardiorenix 10 mg", "benefit"],
  ["neurology", "PFS", "Memantrix 10 mg/kg", "benefit"],
  ["neurology", "PFS", "Memantrix 10 mg/kg + taurenib 50 mg", "harm"],
  ["immunology", "PFS", "Immunaxib 15 mg", "benefit"],
  ["infectious_disease", "PFS", "Virabexin + nucleos(t)ide analogue", "benefit"],
  ["infectious_disease", "EFS", "Virabexin + pegatrion + nucleos(t)ide analogue", "harm"],
  ["metabolic", "EFS", "Glucadrin 15 mg", "benefit"],
];
for (const [area, code, arm, dir] of expect) {
  let hits = 0;
  for (const seed of [11, 12, 13, 14, 15, 16]) {
    const d = L.build(null, { area, source: "simulated", seed });
    const x = hr(d, code, idx(d, arm), idx(d, d.meta.reference_arm));
    if (dir === "benefit" ? x.hi < 1 : x.lo > 1) hits++;
  }
  ok(hits >= 5, `${area} ${code} ${arm}: ${dir} in ${hits}/6 draws`);
}
// no effect: headline differences mostly not clear; stronger: clearer than designed
{
  let clear = 0;
  for (const seed of [21, 22, 23, 24, 25, 26]) {
    const d = L.build(null, { area: "oncology", source: "simulated", seed, effect: "none" });
    const x = hr(d, "OS", idx(d, d.meta.focus_arm), idx(d, d.meta.reference_arm));
    if (x.hi < 1 || x.lo > 1) clear++;
  }
  ok(clear <= 2, `effect none: clear OS differences in ${clear}/6 draws`);
  const des = L.build(null, { area: "cardiology", source: "simulated", seed: 5 }), str = L.build(null, { area: "cardiology", source: "simulated", seed: 5, effect: "stronger" });
  ok(hr(str, "PFS", idx(str, str.meta.focus_arm), idx(str, str.meta.reference_arm)).hr < hr(des, "PFS", idx(des, des.meta.focus_arm), idx(des, des.meta.reference_arm)).hr, "stronger effect: smaller hazard ratio");
}
// ---- options: arms, allocation, countries, names, trial size
for (const arms of [2, 3, 4]) {
  const d = L.build(null, { area: "cardiology", source: "simulated", arms, allocation: "equal", seed: 3, patients: 803 });
  ok(d.arms.length === arms, `arms ${arms}`);
  ok(d.arms.includes("Placebo") && d.arms.includes(d.meta.focus_arm), `arms ${arms}: placebo and focus kept`);
  const alloc = d.arms.map((_, a) => d.subjects.arm.filter((x) => x === a).length);
  ok(Math.max(...alloc) - Math.min(...alloc) <= 4, `arms ${arms}: equal allocation ${alloc}`);
  ok(d.meta.profile.design.startsWith("Randomised " + Array(arms).fill(1).join(":")), `arms ${arms}: design ${d.meta.profile.design}`);
}
{
  const d = L.build(null, { area: "metabolic", source: "simulated", patients: 1345, countries: 17, allocation: "2:1", seed: 9 });
  ok(d.subjects.vars.COUNTRY.levels.length === 17 && d.meta.n === 1345, "custom countries and patients");
  const pbo = d.subjects.arm.filter((a) => a === idx(d, "Placebo")).length;
  ok(Math.abs(pbo - 1345 / 5) <= 5, `2:1 allocation, placebo ${pbo}`);
  const big = L.build(null, { area: "oncology", source: "simulated", patients: 3000, seed: 2 });
  ok(big.meta.n === 1500, `patients capped at 1500 (${big.meta.n})`);
  ok(big.subjects.vars.COUNTRY.levels.length === Object.keys(specs.regions).length, "country count capped at the pool");
  const tiny = L.build(null, { area: "oncology", source: "simulated", patients: 3, seed: 2 });
  ok(tiny.meta.n === 20, `patients at least 20 (${tiny.meta.n})`);
  const named = L.build(null, { area: "oncology", source: "simulated", drug: "Lumenib", study_name: "LUMEN-1", arms: 3, seed: 4 });
  ok(named.meta.title === "LUMEN-1" && named.arms.every((a) => !/Zeno/.test(a)) && named.arm_short.every((a) => !/Zeno/.test(a)), `drug renamed: ${named.arm_short}`);
  ok(/Lumenib/.test(named.meta.subtitle) && named.meta.profile.showcase.some((x) => /lumenib/.test(x)), "renamed in texts");
  const none = L.build(mockPayload(400, 3), { area: "none", source: "file", patients: 277 });
  ok(none.meta.n === 277 && none.arms[0] === "A: Drug X", "no area: original labels, subset");
  const real = mockPayload(300, 4); real.meta.is_synthetic = false;
  ok(L.build(real, { area: "oncology", source: "file" }).arms[0] === "A: Drug X", "real data are never relabelled");
  const more = L.build(mockPayload(400, 3), { area: "oncology", source: "file", patients: 1200, seed: 5 });
  ok(more.meta.n === 1200 && more.meta.setup.source === "simulated", `beyond the synthetic file: simulated (${more.meta.n}, ${more.meta.setup.source})`);
  const realMore = L.build(real, { source: "file", patients: 1200 });
  ok(realMore.meta.n === 300 && realMore.meta.setup.source === "file", `real data: never padded (${realMore.meta.n})`);
  const titled = mockPayload(400, 3); titled.meta.title = "My study"; titled.meta.keep_title = true;
  const tsub = L.build(titled, { area: "oncology", source: "file", patients: 120 });
  ok(tsub.meta.n === 120 && tsub.meta.title === "My study", `a title from R keeps the subset (${tsub.meta.n})`);
}
// ---- password lock: the page's SHA-256 equals Node's (and R's digest, see test-story.R)
{
  const { createHash, randomBytes } = await import("node:crypto");
  const texts = ["", "abc", "abc:health", "a".repeat(55), "a".repeat(56), "a".repeat(64), "x".repeat(1000), "p\u00e4ssw\u00f6rd \u2713"];
  for (let i = 0; i < 60; i++) texts.push(randomBytes(i * 3).toString("base64"));
  ok(texts.every((t) => L.sha256(t) === createHash("sha256").update(t, "utf8").digest("hex")), "sha256 matches node:crypto");
  ok(L.sha256("abc:health") === "1a5550bfbb85926cd1a12383b849f343ecf74e3029384e7aa1fcbfd04662e21c", "sha256 of the R test vector");
}
// ---- speed
{
  const t0 = performance.now(); L.build(null, { area: "cardiology", source: "simulated", patients: 1500, seed: 1 });
  const ms = performance.now() - t0;
  ok(ms < 2000, `1500 patients built in ${Math.round(ms)} ms`);
  console.log(`speed: 1500 patients in ${Math.round(ms)} ms`);
}
console.log(`${checks - failures}/${checks} checks passed`);
process.exit(failures ? 1 : 0);
