// Mock payload with the same layout as lumen::story_data() (see R/story_data.R),
// shaped like the random.cdisc.data study (arms, PARAMCDs, visits, AE terms).
// Lets the front end be developed and tested without R:
//   node tools/story-dev/mock-data.mjs [N] [seed] > payload.json
export function mockPayload(N = 400, seed = 2025) {
  let s = seed >>> 0 || 1;
  const rnd = () => { s = (s + 0x6D2B79F5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  const norm = () => { let u = 0, v = 0; while (!u) u = rnd(); while (!v) v = rnd(); return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v); };
  const pick = (items, w) => { const t = w.reduce((a, b) => a + b, 0); let r = rnd() * t; for (let i = 0; i < items.length; i++) { r -= w[i]; if (r <= 0) return i; } return items.length - 1; };
  const expo = (rate) => -Math.log(1 - rnd()) / rate;
  const pois = (lam) => { let L = Math.exp(-lam), k = 0, p = 1; do { k++; p *= rnd(); } while (p > L); return k - 1; };

  const arms = ["A: Drug X", "B: Placebo", "C: Combination"];
  const ids = [], arm = [], age = [], sex = [], race = [], country = [], region = [], strata1 = [], strata2 = [], b1 = [], b2 = [], eos = [], dcs = [], dth = [], agegr = [];
  const sexL = ["F", "M", "U", "UNDIFFERENTIATED"];
  const raceL = ["ASIAN", "BLACK OR AFRICAN AMERICAN", "WHITE", "AMERICAN INDIAN OR ALASKA NATIVE", "MULTIPLE", "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", "OTHER", "UNKNOWN"];
  const countryL = ["CHN", "USA", "BRA", "PAK", "NGA", "RUS", "JPN", "GBR", "CAN", "CHE"];
  const regOf = { CHN: "Asia", USA: "North America", BRA: "South America", PAK: "Asia", NGA: "Africa", RUS: "Eurasia", JPN: "Asia", GBR: "Europe", CAN: "North America", CHE: "Europe" };
  const regionL = ["Africa", "Asia", "Eurasia", "Europe", "North America", "South America"];
  const eosL = ["COMPLETED", "DISCONTINUED", "ONGOING"];
  const dcsL = ["ADVERSE EVENT", "DEATH", "LACK OF EFFICACY", "PHYSICIAN DECISION", "PROTOCOL VIOLATION", "WITHDRAWAL BY PARENT/GUARDIAN", "WITHDRAWAL BY SUBJECT"];
  for (let i = 0; i < N; i++) {
    const site = countryL[pick(countryL, [50, 12, 9, 7, 6, 5, 5, 2, 2, 2])];
    ids.push(`AB12345-${site}-${String(i + 1).padStart(4, "0")}`);
    arm.push(i % 3 === 0 ? 0 : i % 3 === 1 ? 1 : 2);
    const a = Math.max(20, Math.round(36 + 8 * norm())); age.push(a); agegr.push(a < 45 ? 0 : 1);
    sex.push(pick(sexL, [54, 44, 1, 1])); race.push(pick(raceL, [50, 20, 18, 8, 1, 1, 1, 1]));
    country.push(countryL.indexOf(site)); region.push(regionL.indexOf(regOf[site]));
    strata1.push(pick([0, 1, 2], [1, 1, 1])); strata2.push(pick([0, 1], [1, 1]));
    b1.push(Math.round((2 + Math.abs(6 * norm())) * 100) / 100); b2.push(pick([0, 1, 2], [1, 1, 1]));
  }
  // shuffle arm assignment
  for (let i = N - 1; i > 0; i--) { const j = Math.floor(rnd() * (i + 1)); [arm[i], arm[j]] = [arm[j], arm[i]]; }

  // time to event (days)
  const hr = [1, 1, 1]; // no treatment effect, like random.cdisc.data (profiles add showcase effects)
  const tte = [
    { code: "OS", label: "Overall Survival", base: 1 / 900 },
    { code: "PFS", label: "Progression Free Survival", base: 1 / 420 },
    { code: "EFS", label: "Event Free Survival", base: 1 / 380 },
    { code: "CRSD", label: "Duration of Confirmed Response by Investigator", base: 1 / 300 },
  ].map((p) => {
    const time = [], event = [];
    for (let i = 0; i < N; i++) {
      const frail = 1 + 0.15 * (b2[i] - 1) - 0.004 * (age[i] - 36);
      const t = expo(p.base * hr[arm[i]] * frail);
      const c = 200 + rnd() * 1600;
      time.push(Math.round(Math.min(t, c) * 100) / 100); event.push(t <= c ? 1 : 0);
    }
    return { code: p.code, label: p.label, unit: "DAYS", time, event };
  });
  const os = tte[0];
  for (let i = 0; i < N; i++) {
    const died = os.event[i] === 1;
    dth.push(died ? 1 : 0);
    if (died) { eos.push(1); dcs.push(1); }
    else { const e = pick([0, 1, 2], [62, 20, 18]); eos.push(e); dcs.push(e === 1 ? pick([0, 2, 3, 4, 5, 6], [6, 4, 2, 2, 1, 4]) : null); }
  }

  // response
  const cats = ["CR", "PR", "SD", "PD", "NE"];
  const pr = [[18, 32, 26, 18, 6], [18, 32, 26, 18, 6], [18, 32, 26, 18, 6]];
  const rsp = [
    { code: "BESRSPI", label: "Best Confirmed Overall Response by Investigator" },
    { code: "INVET", label: "Investigator End Of Induction Response" },
  ].map((p, k) => ({ ...p, cats, responders: ["CR", "PR"], values: arm.map((a) => pick(cats, pr[a].map((w, j) => (k && j > 2 ? w * 1.3 : w)))) }));

  // adverse events (decoded names, as in lumen::ae_dictionary())
  const terms = ["Cerebrovascular accident", "Diarrhoea", "Fatigue", "Headache", "Hypersensitivity", "Hypertension", "Hypotension", "Myocardial infarction", "Nausea", "Pneumonia"];
  const socs = ["Cardiac disorders", "Gastrointestinal disorders", "General disorders and administration site conditions", "Immune system disorders", "Infections and infestations", "Nervous system disorders", "Vascular disorders"];
  const termSoc = [5, 1, 2, 5, 3, 6, 6, 0, 1, 4];
  const tw = [[3, 9, 8, 9, 4, 6, 5, 2, 8, 5], [3, 9, 8, 9, 4, 6, 5, 2, 8, 5], [3, 9, 8, 9, 4, 6, 5, 2, 8, 5]];
  const ae = { subj: [], term: [], soc: [], terms, socs, term_soc: termSoc, grade: [], grade_scale: "toxicity", ser: [], rel: [], withdrawn: [], day: [], end: [] };
  for (let i = 0; i < N; i++) {
    const k = pois(2.6);
    for (let j = 0; j < k; j++) {
      const t = pick(terms, tw[arm[i]]); const g = 1 + pick([0, 1, 2, 3, 4], [40, 30, 18, 8, 2 + (t === 7 || t === 0 ? 6 : 0)]);
      const d = Math.round(1 + rnd() * Math.min(700, os.time[i]));
      ae.subj.push(i); ae.term.push(t); ae.soc.push(termSoc[t]); ae.grade.push(g);
      ae.ser.push(g >= 4 || rnd() < 0.08 ? 1 : 0); ae.rel.push(rnd() < 0.35 ? 1 : 0);
      ae.withdrawn.push(g >= 3 && rnd() < 0.3 ? 1 : 0); ae.day.push(d); ae.end.push(d + Math.round(2 + rnd() * 40));
    }
  }

  // measurements over time
  const visits = ["SCREENING", "BASELINE", "WEEK 1 DAY 8", "WEEK 2 DAY 15", "WEEK 3 DAY 22", "WEEK 4 DAY 29", "WEEK 5 DAY 36"];
  const mk = (code, label, unit, domain, mean, sd, lo, hi, drift, vis = visits, base = 1) => {
    const out = { code, label, unit, domain, visits: vis, base, subj: [], visit: [], aval: [], chg: [], nr: [], lo, hi };
    for (let i = 0; i < N; i++) {
      const indiv = mean + sd * norm(); let baseVal = null;
      vis.forEach((v, j) => {
        if (rnd() < 0.04) return;
        const w = Math.max(0, j - base);
        const val = +(Math.max(mean * 0.05, indiv + drift[arm[i]] * w * sd + 0.45 * sd * norm())).toPrecision(4);
        if (j === base) baseVal = val;
        out.subj.push(i); out.visit.push(j); out.aval.push(val);
        out.chg.push(j >= base && baseVal != null ? +(val - baseVal).toPrecision(4) : null);
        out.nr.push(lo != null ? (val < lo ? -1 : val > hi ? 1 : 0) : null);
      });
    }
    return out;
  };
  const meas = [
    mk("ALT", "Alanine Aminotransferase Measurement", "U/L", "Lab", 28, 9, 7, 40, [0.03, 0.03, 0.03]),
    mk("CRP", "C-Reactive Protein Measurement", "mg/L", "Lab", 6, 2.4, 0, 10, [0, 0, 0]),
    mk("IGA", "Immunoglobulin A Measurement", "g/L", "Lab", 2.6, 0.7, 0.8, 3.8, [0, 0, 0]),
    mk("DIABP", "Diastolic Blood Pressure", "mmHg", "Vital sign", 78, 9, 60, 90, [0, 0, 0]),
    mk("PULSE", "Pulse Rate", "beats/min", "Vital sign", 72, 10, 60, 100, [0, 0, 0]),
    mk("SYSBP", "Systolic Blood Pressure", "mmHg", "Vital sign", 122, 13, 90, 140, [0, 0, 0]),
    mk("TEMP", "Temperature", "C", "Vital sign", 36.8, 0.35, 36, 37.8, [0, 0, 0]),
    mk("WEIGHT", "Weight", "kg", "Vital sign", 68, 12, null, null, [0, 0, 0]),
    mk("HR", "Heart Rate", "beats/min", "ECG", 72, 10, 60, 100, [0, 0, 0]),
    mk("QT", "QT Duration", "msec", "ECG", 400, 22, 350, 450, [0, 0, 0]),
  ];
  const qv = ["WEEK 1 DAY 8", "WEEK 2 DAY 15", "WEEK 3 DAY 22"];
  const qs = [
    mk("FKSI-FWB", "FKSI-FWB Functional Well-Being", null, "Questionnaire", 18, 4, null, null, [0.05, 0.05, 0.05], qv, -1),
    mk("FKSI-TSE", "FKSI-TSE Treatment Side Effects", null, "Questionnaire", 9, 3, null, null, [0, 0, 0], qv, -1),
    mk("BFIALL", "BFI All Questions", null, "Questionnaire", 40, 9, null, null, [0, 0, 0], qv, -1),
  ].map((q) => { q.base = null; q.chg = q.aval.map((v, k) => +(v - 18 + 0 * k).toPrecision(3)); q.nr = null; return q; });
  // realistic change for questionnaires: value minus each subject's latent baseline
  qs.forEach((q, qi) => { const m = [18, 9, 40][qi]; q.chg = q.aval.map((v) => +(v - m).toPrecision(3)); });

  const cat = (levels, values, label) => ({ label, type: "cat", levels, values });
  return {
    meta: {
      schema: 1, title: null, subtitle: null, study_id: "AB12345", n: N, source: "bundled", is_synthetic: true, setup: { area: "auto" },
      synthetic: null, parquet_dir: null, data_created: "2025-05-01 09:30", generated: "2025-05-01 09:31", version: "0.2.0",
      reference_arm: "B: Placebo", primary_endpoint: "OS", primary_response: "BESRSPI",
      filters: ["SEX", "AGE", "AGEGR1", "RACE", "REGION1", "BMRKR2", "STRATA1", "STRATA2"],
      subgroups: ["SEX", "AGEGR1", "RACE", "REGION1", "BMRKR2", "STRATA1", "STRATA2"],
      roles: { age: "AGE", agegr: "AGEGR1", sex: "SEX", race: "RACE", country: "COUNTRY", region: "REGION1", status: "EOSSTT", reason: "DCSREAS", death: "DTHFL" },
      notes: {}, teal_url: null, mode: "html",
    },
    arms,
    subjects: {
      id: ids, arm, actarm: arm.slice(), saf: arm.map(() => 1), itt: arm.map(() => 1),
      vars: {
        AGE: { label: "Age", type: "num", values: age },
        AGEGR1: cat(["<45", ">=45"], agegr, "Age Group"),
        SEX: cat(sexL, sex, "Sex"),
        RACE: cat(raceL, race, "Race"),
        COUNTRY: cat(countryL, country, "Country"),
        REGION1: cat(regionL, region, "Geographic Region 1"),
        STRATA1: cat(["A", "B", "C"], strata1, "Stratification Factor 1"),
        STRATA2: cat(["S1", "S2"], strata2, "Stratification Factor 2"),
        BMRKR1: { label: "Continuous Level Biomarker 1", type: "num", values: b1 },
        BMRKR2: cat(["LOW", "MEDIUM", "HIGH"], b2, "Categorical Level Biomarker 2"),
        EOSSTT: cat(eosL, eos, "End of Study Status"),
        DCSREAS: cat(dcsL, dcs, "Reason for Discontinuation from Study"),
        DTHFL: cat(["N", "Y"], dth, "Subject Death Flag"),
      },
    },
    tte, rsp, ae, meas, qs,
  };
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const [N, seed] = process.argv.slice(2).map(Number);
  process.stdout.write(JSON.stringify(mockPayload(N || 400, seed || 2025)));
}
