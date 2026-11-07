# Study story: front-end development

The study story front end lives in `inst/story/`:

| File | Purpose |
|---|---|
| `lumen-story.js` | The whole front end: data model, statistics, charts, story sections (no dependencies) |
| `lumen-story.css` | Styles, scoped to `.lumen-story` (light and dark themes, responsive, print) |
| `lumen-story-shiny.js` | Shiny bridge (uploads and folders from the Study setup panel) |
| `profiles.json` | The disease areas (designs, labels, rates, showcase effects) |

R assembles them with the data payload in `story_html()` (see `R/story.R`).
This folder lets you work on the front end without R.

```sh
node tools/story-dev/build.mjs story.html                      # mock "file" data + default setup (oncology)
node tools/story-dev/build.mjs story.html --area=cardiology --source=simulated --patients=1500 --arms=4
node tools/story-dev/build.mjs story.html payload.json         # a real payload (story_json())
node tools/story-dev/build.mjs story.html --mode=shiny         # Shiny mode (mock window.Shiny to test)
node tools/story-dev/test-engine.mjs                           # study engine tests (designs, countries, effects)
node tools/story-dev/check-stats.mjs                           # statistics vs scipy (needs python3 + scipy)
python3 tools/story-dev/smoke.py story.html                    # headless smoke test (needs playwright)
```

Setup flags: `--area`, `--source` (simulated / file), `--patients`, `--arms`,
`--allocation`, `--countries`, `--effect`, `--seed`, `--drug`, `--study_name`,
`--theme`.

A real payload comes from R:
`writeLines(story_json(story_data(load_lumen_data())), "payload.json")`.

The study engine (simulated patients, disease-area designs, showcase effects)
lives in the front end itself (`lumen-story.js`, section 3b), so every output
offers the same Study setup; `test-engine.mjs` tests it. The disease areas are
data: `inst/story/profiles.json` (described in its `note` field).
`previews/` has a ready-made page per disease area.

`mock-data.mjs` writes the same layout as `story_data()`, shaped like the
*random.cdisc.data* study (arms, parameter codes, visits, decoded adverse event
terms). Keep the two in sync when the payload changes.

Rules for the assets (checked by `tests/testthat/test-story.R`):

* ASCII only (write other characters as `\u` escapes);
* no literal markup that a host page could re-parse (`<script`, `</body>`,
  `<!--`, ...): hosts such as pandoc/Quarto re-parse inline scripts. Build
  such strings from pieces (see `saveStandalone()`).
