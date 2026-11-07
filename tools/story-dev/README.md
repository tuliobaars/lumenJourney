# Study story: front-end development

The study story front end lives in `inst/story/`:

| File | Purpose |
|---|---|
| `lumen-story.js` | The whole front end: data model, statistics, charts, story sections (no dependencies) |
| `lumen-story.css` | Styles, scoped to `.lumen-story` (light and dark themes, responsive, print) |
| `lumen-story-shiny.js` | Shiny bridge (data requests from the "Study data" panel) |

R assembles them with the data payload in `story_html()` (see `R/story.R`).
This folder lets you work on the front end without R.

```sh
node tools/story-dev/build.mjs story.html                 # page with the mock payload (400 patients)
node tools/story-dev/build.mjs story.html --n=4000        # bigger mock study
node tools/story-dev/build.mjs story.html payload.json    # page with a real payload
node tools/story-dev/build.mjs story.html --mode=shiny    # Shiny mode (mock window.Shiny to test)
node tools/story-dev/build.mjs story.html --profile=cardiology --theme=light   # profile (default oncology; none), theme
node tools/story-dev/check-stats.mjs                      # statistics vs scipy (needs python3 + scipy)
python3 tools/story-dev/smoke.py story.html               # headless smoke test (needs playwright)
```

A real payload comes from R:
`writeLines(story_json(story_data(load_lumen_data())), "payload.json")`.

`profile.mjs` is a JavaScript port of `R/story_profiles.R`: it applies
`inst/story/profiles.json` to the mock payload (same steps and rules; keep the
two in sync). The mock data have no treatment effect, like
*random.cdisc.data*, so every difference in a preview comes from the profile.
`previews/` has a ready-made page per profile.

`mock-data.mjs` writes the same layout as `story_data()`, shaped like the
*random.cdisc.data* study (arms, parameter codes, visits, decoded adverse event
terms). Keep the two in sync when the payload changes.

Rules for the assets (checked by `tests/testthat/test-story.R`):

* ASCII only (write other characters as `\u` escapes);
* no literal markup that a host page could re-parse (`<script`, `</body>`,
  `<!--`, ...): hosts such as pandoc/Quarto re-parse inline scripts. Build
  such strings from pieces (see `saveStandalone()`).
