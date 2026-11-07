// Assemble a story page exactly like lumen::story_html() does: front end +
// profiles + data payload. The payload is the mock "file" data (shaped like the
// random.cdisc.data study, like the bundled data in R) or a payload file; the
// study setup is applied by the page itself, as in every output.
//   node tools/story-dev/build.mjs out.html [payload.json] [--area=cardiology] [--source=simulated]
//        [--patients=612] [--arms=4] [--allocation=equal] [--countries=25] [--effect=stronger]
//        [--seed=7] [--drug=Lumenib] [--study_name=LUMEN-1] [--theme=light] [--mode=shiny] [--n=400]
//        [--password=health]  (the default, like lumen.story_password; --password= for no lock)
//        [--lock=server]      (the page of a locked Shiny app; see smoke tests)
import { readFileSync, writeFileSync } from "node:fs";
import { createHash, randomBytes } from "node:crypto";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { mockPayload } from "./mock-data.mjs";

const here = dirname(fileURLToPath(import.meta.url));
const asset = (f) => readFileSync(join(here, "../../inst/story", f), "utf8");
const args = process.argv.slice(2);
const opt = (k, d) => { const a = args.find((x) => x.startsWith(`--${k}=`)); return a ? a.slice(k.length + 3) : d; };
const files = args.filter((a) => !a.startsWith("--"));
const out = files[0] || "story.html";
const mode = opt("mode", "html");
const data = files[1] ? JSON.parse(readFileSync(files[1], "utf8")) : mockPayload(+opt("n", 400));
data.meta.mode = mode;
data.meta.theme = opt("theme", "dark");
const setup = {};
for (const k of ["area", "source", "patients", "arms", "allocation", "countries", "effect", "seed", "drug", "study_name"]) if (opt(k) != null) setup[k] = opt(k);
if (!data.meta.setup || Object.keys(setup).length) data.meta.setup = Object.assign({ area: "auto" }, data.meta.setup || {}, setup);
// password lock, as story_data(password = ) writes it (Shiny mode: the lock of the saved files)
const password = opt("password", "health");
if (password) {
  const salt = randomBytes(8).toString("hex");
  data.meta.lock = { salt, hash: createHash("sha256").update(`${salt}:${password}`, "utf8").digest("hex") };
} else delete data.meta.lock;
// --lock=server: the page of a locked Shiny app (the server checks the password)
if (opt("lock") === "server") data.meta.lock = { server: true, title: null };
if (mode === "shiny") data.meta.shiny = { max_n: 1500, upload: true, folder: true, max_upload_mb: 500 };
const safe = (x) => JSON.stringify(x).replaceAll("<", "\\u003c");
const profiles = JSON.parse(asset("profiles.json"));
const theme = ["dark", "light"].includes(data.meta.theme) ? data.meta.theme : "";
const fragment =
  `<div class="lumen-story" id="lumen-story" data-mode="${mode}"${theme ? ` data-theme="${theme}"` : ""}><noscript><p style="padding:40px;font:16px system-ui">This study story needs JavaScript.</p></noscript></div>\n` +
  `<style id="lumen-story-css">\n${asset("lumen-story.css")}\n</style>\n` +
  `<script type="application/json" id="lumen-story-profiles">${safe(profiles)}</script>\n` +
  `<script type="application/json" id="lumen-story-data">${safe(data)}</script>\n` +
  `<script id="lumen-story-js">\n${asset("lumen-story.js")}\n</script>\n`;
const html = `<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n<meta name="viewport" content="width=device-width, initial-scale=1">\n<meta name="color-scheme" content="light dark">\n<title>Study story \u00b7 Lumen</title>\n</head>\n<body class="ls-host${theme === "dark" ? " ls-host-dark" : ""}">\n${fragment}</body>\n</html>\n`;
writeFileSync(out, html);
console.log(`wrote ${out} (${(html.length / 1024).toFixed(0)} KB; setup ${JSON.stringify(data.meta.setup)})`);
