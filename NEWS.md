# lumen 0.2.0

* New **study story**: the trial told as an animated, interactive one-page
  narrative for non-technical audiences (clinicians, study leadership,
  stakeholders). Chapters: at a glance (plain-language results), the patient
  journey (one dot per patient), who took part, did it work, was it safe, and
  a free explorer. Global filters, subgroup drill-down, patient records,
  share links, dark mode, print, mobile layout.
* Three outputs from one front end (`inst/story/`, no external dependencies):
  `export_story_html()` (single self-contained HTML file), `run_story()`
  (Shiny app that can also generate new synthetic studies live) and
  `story_quarto()` / `story_quarto_block()` (Quarto document).
* `story_data()` builds the story's compact payload from `load_lumen_data()`
  (same sources, contract, pre-processing, cache and populations as the teal
  app); `story_json()` and `story_html()` serialise and assemble it.
* New options for the story (`lumen.story_title`, `lumen.story_notes`,
  `lumen.story_reference_arm`, `lumen.story_params`, `lumen.teal_url`, ...);
  see `?lumen_options`.
* Six fictitious disease areas for synthetic data (`story_profiles()`): oncology (HORIZON-Lung), cardiology (CARDIA-HF),
  neurology (NEUROVISTA-AD), immunology (RESOLVE-RA), infectious disease
  (CURE-B) and metabolism (BALANCE-T2D). Realistic treatments, strata,
  biomarkers, endpoints, response criteria, questionnaires and adverse event
  terms; diverse countries (each >= 8% of patients); showcase treatment
  effects (benefits, no clear difference, harms), clearly disclosed in the
  story. Switchable live in the Shiny app. Story only: the teal app is
  unchanged. Parquet (real) data never get a profile by default.
* Each profile is a full study design: 2 to 4 arms with realistic allocation
  ratios (2:1, 1:1:1, 2:2:1, 1:1:1:1 dose-ranging; stratified
  re-randomisation), trial size (phase 2b: 240 patients), 7 to 12 countries,
  disease-specific age / sex, race and ethnicity by country, trial duration,
  realistic event rates, placebo response rates and patient disposition.
  Showcase effects are exact (not left to chance), so they are robust to the
  synthetic draw.
* **Study setup** in every output (Shiny app, Quarto document, HTML file):
  disease area, simulated or file patients, number of patients (20 to 1,500), seed, 2 to 4
  treatment groups, allocation (design / equal / 2:1), countries (automatic:
  at least one per 10 patients, from a pool of 78), treatment effect (none /
  weaker / as designed / stronger), study and drug names. Disease-area chips
  on the first screen. `story_setup()` gives the same options from R.
* The study engine (simulated patients and fictitious study designs) runs in
  the browser: a study is rebuilt in ~50 ms for 400 patients and ~0.2 s for
  1,500 (previously minutes with random.cdisc.data). Share links and saved
  files keep the setup and stay configurable.
* Your own data: `data_dir` (in `story_data()`, `export_story_html()`,
  `run_story()` and the Quarto template) reads a folder of ADaM files in
  parquet, SAS (`.sas7bdat`, `.xpt`) or csv; only ADSL is required. The Shiny
  app adds uploads and, on localhost or within `data_root`, loading a folder.
* Mobile: chapter menu, touch read-outs on the charts, phone layouts of the
  new panels.
* The story opens in dark mode (`theme = "light"` / `"auto"`, option
  `lumen.story_theme`).
* Password: every output opens with a password box over the story, out of
  focus (bokeh). Default `"health"`; `password =` in `story_data()` /
  `export_story_html()` / `run_story()`, the Quarto parameter `password`, or
  option `lumen.story_password` (`NULL` / `""` for none). Pages hold only a
  salted SHA-256 hash. `run_story()` checks it on the server and only then
  sends the study (the page shows a simulated stand-in until then).
* Study setup: up to 1,500 patients in every output. With the synthetic data
  of the file (e.g. the bundled 400 patients), more patients than the file
  holds are simulated; real data are never padded.
* Fix: a title set in R no longer stops the study setup from taking a subset
  of patients.
* Fix: the page title of a story without a title read "FALSE" (`$` partial
  matching of `meta$title_fixed`, now `meta$keep_title`).
* `vignette("story")`; front-end development harness and statistics check in
  `tools/story-dev/`.
* Housekeeping: removed the macOS leftovers (`__MACOSX/`, `._*`,
  `.DS_Store`), a rendered copy of the Quarto story inside `inst/quarto/`
  and the duplicate project file `lumen.Rproj` (the project is
  `lumenJourney.Rproj`); Quarto renders are now ignored by git and
  `R CMD build`. The root story launcher is `app_story.R` (a second
  `story.R` was easily confused with `R/story.R`). `renv/activate.R` and
  `renv/settings.json` are no longer git-ignored (`.Rprofile` needs them).
  `digest` joins Imports (the password hash; already installed with
  htmltools).

# lumen 0.1.0

* First release as an R package.
* Combines the exploratory, safety and efficacy teal.gallery templates in one
  app, with module-specific filters (safety population for safety modules,
  intent-to-treat for efficacy modules) and a dark mode toggle.
* Data pipeline `ingest_adam()` -> `validate_adam()` -> `preprocess_adam()`
  with session memory and disk caches (`load_lumen_data()`).
* Data sources: bundled *random.cdisc.data* datasets, freshly generated
  synthetic data (`N`, `seed`, per-dataset arguments) and ADaM parquet files
  (`export_adam_parquet()` writes them).
* Data contract (`adam_contract()`) and checks of the values the app
  pre-selects (`check_app_defaults()`).
* Readable, illustrative MedDRA-style adverse event names (`ae_dictionary()`).
* Reproducible "Show R code": calls `lumen::load_lumen_data()` with the
  resolved data-source settings.
* Fix: `ADLBPCA` now has join keys, so the ADSL filters (sex, age) also apply
  to the PCA module (the exploratory template silently lacked them).
