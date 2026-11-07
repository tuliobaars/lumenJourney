// Assemble a standalone story page exactly like lumen::story_html() does, from a
// payload (JSON file) or the mock payload. Usage:
//   node tools/story-dev/build.mjs out.html [payload.json] [--mode=shiny]
import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { mockPayload } from "./mock-data.mjs";
import { applyProfile } from "./profile.mjs";

const here = dirname(fileURLToPath(import.meta.url));
const asset = (f) => readFileSync(join(here, "../../inst/story", f), "utf8");
const args = process.argv.slice(2);
const out = args.find((a) => !a.startsWith("--")) || "story.html";
const payloadFile = args.filter((a) => !a.startsWith("--"))[1];
const mode = (args.find((a) => a.startsWith("--mode=")) || "--mode=html").slice(7);
const n = +(args.find((a) => a.startsWith("--n=")) || "--n=400").slice(4);
const profile = (args.find((a) => a.startsWith("--profile=")) || "--profile=oncology").slice(10);
const data = payloadFile ? JSON.parse(readFileSync(payloadFile, "utf8")) : applyProfile(mockPayload(n), profile);
data.meta.theme = (args.find((a) => a.startsWith("--theme=")) || "--theme=dark").slice(8);
data.meta.mode = mode;
if (mode === "shiny") data.meta.shiny = { allow: ["bundled", "synthetic"], max_n: 1500,
  profiles: Object.entries(JSON.parse(readFileSync(join(here, "../../inst/story/profiles.json"), "utf8")).profiles).map(([k, p]) => ({ profile: k, area: p.area, study: p.title, disease: p.disease })) };
const json = JSON.stringify(data).replaceAll("<", "\\u003c");
const themeAttr = ["dark", "light"].includes(data.meta.theme) ? ` data-theme="${data.meta.theme}"` : "";
const fragment =
  `<div class="lumen-story" id="lumen-story" data-mode="${mode}"${themeAttr}><noscript><p style="padding:40px;font:16px system-ui">This study story needs JavaScript.</p></noscript></div>\n` +
  `<style id="lumen-story-css">\n${asset("lumen-story.css")}\n</style>\n` +
  `<script type="application/json" id="lumen-story-data">${json}</script>\n` +
  `<script id="lumen-story-js">\n${asset("lumen-story.js")}\n</script>\n`;
const html = `<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n<meta name="viewport" content="width=device-width, initial-scale=1">\n<meta name="color-scheme" content="light dark">\n<title>${(data.meta.title || "Study") + " \u00b7 Lumen"}</title>\n</head>\n<body class="ls-host${data.meta.theme === "dark" ? " ls-host-dark" : ""}">\n${fragment}</body>\n</html>\n`;
writeFileSync(out, html);
console.log(`wrote ${out} (${(html.length / 1024).toFixed(0)} KB, payload ${(json.length / 1024).toFixed(0)} KB)`);
