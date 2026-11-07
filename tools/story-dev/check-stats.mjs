// Cross-check the story's in-browser statistics against independent
// reference implementations (Python: scipy + a brute-force Efron likelihood).
//   node tools/story-dev/check-stats.mjs        (needs python3 with numpy + scipy)
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { execFileSync } from "node:child_process";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { mockPayload } from "./mock-data.mjs";

const here = dirname(fileURLToPath(import.meta.url));
globalThis.window = { matchMedia: () => ({ matches: false }) };
globalThis.document = { readyState: "complete", getElementById: () => null, addEventListener() {} };
(0, eval)(readFileSync(join(here, "../../inst/story/lumen-story.js"), "utf8"));
const S = window.LumenStory.stats;

const d = mockPayload(400, 7), os = d.tte[0], arm = d.subjects.arm;
const sel = [...arm.keys()].filter((i) => arm[i] <= 1);
const t = sel.map((i) => os.time[i]), e = sel.map((i) => os.event[i]), x = sel.map((i) => (arm[i] === 0 ? 1 : 0));
for (let k = 0; k < t.length; k += 7) t[k] = Math.round(t[k] / 50) * 50; // force ties
const km = S.kaplanMeier(t.filter((_, k) => x[k]), e.filter((_, k) => x[k]));
const js = {
  km_median: km.median, km_s500: km.at(500).s,
  cox_beta: S.coxBinary(t, e, x).beta, cox_se: S.coxBinary(t, e, x).se,
  logrank_chi2: S.logRank(t, e, x.map((v) => 1 - v), 2).chi2,
  logrank3_chi2: S.logRank(os.time, os.event, arm, 3).chi2,
  wilson_lo: S.wilson(13, 40).lo, wilson_hi: S.wilson(13, 40).hi,
};
const dir = mkdtempSync(join(tmpdir(), "lumen-stats-"));
writeFileSync(join(dir, "d.json"), JSON.stringify({ t, e, x, T: os.time, E: os.event, G: arm }));
const py = `
import json, numpy as np
from scipy import stats, optimize
d = json.load(open(${JSON.stringify(join(dir, "d.json"))}))
t, e, x = (np.array(d[k]) for k in ("t", "e", "x"))
sf = stats.ecdf(stats.CensoredData(uncensored=t[(x==1)&(e==1)], right=t[(x==1)&(e==0)])).sf
def ll(b):
    out = 0
    for tt in np.unique(t[e==1]):
        D = (t==tt)&(e==1); R = t>=tt; w = np.exp(b*x); dd = D.sum()
        out += b*x[D].sum() - sum(np.log(w[R].sum() - l/dd*w[D].sum()) for l in range(dd))
    return out
bh = optimize.minimize_scalar(lambda b: -ll(b), bounds=(-3,3), method="bounded", options={"xatol":1e-10}).x
h = 1e-4; I = -(ll(bh+h) - 2*ll(bh) + ll(bh-h))/h**2
a = stats.CensoredData(uncensored=t[(x==1)&(e==1)], right=t[(x==1)&(e==0)])
c = stats.CensoredData(uncensored=t[(x==0)&(e==1)], right=t[(x==0)&(e==0)])
T, E, G = (np.array(d[k]) for k in ("T", "E", "G"))
O = np.zeros(3); Ex = np.zeros(3); V = np.zeros((3,3))
for tt in np.unique(T[E==1]):
    nr = np.array([(T[G==g]>=tt).sum() for g in range(3)]); dd = np.array([((T[G==g]==tt)&(E[G==g]==1)).sum() for g in range(3)])
    N = nr.sum(); Dn = dd.sum(); O += dd; Ex += Dn*nr/N
    if N > 1: V += Dn*(N-Dn)/(N-1)*(np.diag(nr/N) - np.outer(nr/N, nr/N))
U = (O-Ex)[:2]
w = stats.binomtest(13, 40).proportion_ci(method="wilson")
print(json.dumps({"km_median": float(sf.quantiles[np.argmax(sf.probabilities <= 0.5)]), "km_s500": float(sf.evaluate(500)),
  "cox_beta": float(bh), "cox_se": float(1/np.sqrt(I)), "logrank_chi2": float(stats.logrank(a, c).statistic**2),
  "logrank3_chi2": float(U @ np.linalg.solve(V[:2,:2], U)), "wilson_lo": w.low, "wilson_hi": w.high}))
`;
const ref = JSON.parse(execFileSync("python3", ["-c", py], { encoding: "utf8" }));
let ok = true;
for (const k of Object.keys(js)) {
  const diff = Math.abs(js[k] - ref[k]), pass = diff < 1e-5 * Math.max(1, Math.abs(ref[k]));
  ok = ok && pass;
  console.log(`${pass ? "ok  " : "FAIL"} ${k.padEnd(14)} js=${js[k].toPrecision(8)} ref=${ref[k].toPrecision(8)}`);
}
process.exit(ok ? 0 : 1);
