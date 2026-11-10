# Lumen import suite

A stress test for the part of Lumen that **imports study data** into the study story
(`story_data(data_dir = )`, `export_story_html()`, `story_quarto()`, `run_story()` with uploads and
folders), for `.sas7bdat` and `.parquet` deliveries. It lives outside `tests/` on purpose: it
generates data, needs a browser, and it **reports** instead of failing.

It is **passive**: it generates data, runs the three story outputs exactly as a user would, and records
every error, warning and attention point. It never changes lumen, and it never "fixes" the data to
make a check pass.

```
catalog (1,000 studies) ─► draw 30 ─► studies run in parallel, one per worker:
     generate every ADaM dataset of the study
     ├─ write .sas7bdat ─► HTML · Quarto · Shiny (page, upload, folder) ─► browser check ─► data checks
     ├─ write .parquet  ─► HTML · Quarto · Shiny (page, upload, folder) ─► browser check ─► data checks
     ├─ compare what the story shows for the SAS and the parquet files
     └─ delete the datasets ─► next study
  ─► PASS / FAIL per study and test (dashboard, report.html), report.md, findings.csv
```

## Quick start

Run the commands **from the project folder** (the one with `DESCRIPTION` and `import-suite/`; the
`renv` library is used as usual). From anywhere else R answers *cannot open file
'import-suite/run_suite.R'*:

```sh
cd ~/lumenJourney                                # your copy of the project
Rscript import-suite/run_suite.R --doctor        # first time on a computer: check everything (1 min)
Rscript import-suite/run_suite.R                 # 30 studies, about 2 minutes; a live page opens in the browser
Rscript import-suite/run_suite.R --gui           # dashboard: start runs, follow them, browse past runs
Rscript import-suite/run_suite.R --profile=full  # every heavy check on every study (slow)
Rscript import-suite/run_suite.R --selftest      # check the checks (about 20 s)
Rscript import-suite/run_suite.R --help          # every option
```

or from RStudio:

```r
source("import-suite/suite.R")
run_dashboard()                                     # the dashboard
run_import_suite()                                  # a run (with its live page)
run_import_suite(n = 5, seed = 42, outputs = "html")
```

### The live page

A run started from the console (`Rscript import-suite/run_suite.R ...` or `run_import_suite()`) opens
its own page in the browser. The page **updates by itself** every second, without reloading: the
progress bar and the time left, one tile per study, what each worker is doing, the activity log, and
the results below (PASS / FAIL per study and per test) as studies finish. What you unfold, the tab
and the filter you chose, and the scroll position stay as they are while it updates. When the run
ends the page shows the final results and says so (it then no longer updates; the same results are in
`report.html`). The console prints the address (`Live page: http://127.0.0.1:<port>/`) in case the
window does not open.

`--no-open` serves the page without opening a window, `--port=7788` fixes its port, `--no-live` turns
it off (console only). Like the dashboard it has **no login** and listens on 127.0.0.1 only.

![Live page of a console run](docs/live-page.png)

### The dashboard

`--gui` (or `run_dashboard()`) opens a local page (http://127.0.0.1, **no login**: it only listens on
this computer). **New run** sets the draw and the options; while it runs you see the progress bar and
the time left, one tile per study (blue running, green PASS, red FAIL), what each worker is doing
right now (study, file format, step and for how long) and the activity log. Below, the results fill in
as studies finish: every study with its **PASS / FAIL** badge; unfold it to see each test (per file
format) with its own badge, and unfold a test for what happened (*No issues were found!* or the
problems). Other tabs: **Tests** (each test across studies), **Findings** (what was found, where to
look in lumen), **Run details**. **Stop**, **Re-run this draw**, **Re-run failed** and downloads of
`report.html`, `report.md` and `findings.csv` are at the top. Runs started from the console show up
there too: while the newest run is on screen, a run that starts is followed automatically; a run you
picked in the list stays on screen.

![Dashboard: a finished run](docs/dashboard-finished.png)

![A study unfolded: each test per file format, with what happened](docs/dashboard-study.png)

A test **FAILs** when it has an error or a warning (`--fail-on=error` to fail on errors only,
`--fail-on=attention` to be strict); attention points are listed as notes. **N/A**: the test does not
apply (e.g. no ADTTE); **SKIP**: not run in this profile.

Results go to `import-suite/results/<run-id>/`:

| File | Content |
|---|---|
| `report.html` | the PASS / FAIL page (same as the dashboard), one self-contained file |
| `report.md` | the detailed report: summary, most frequent findings, every study, check reference |
| `findings.csv` | one row per finding (study, format, output, severity, code, message, detail) |
| `draw.csv` | the studies drawn, in order, with their main design features |
| `status.json`, `state.rds` | live progress (dashboard) and everything needed to resume or re-run |

## Speed: profiles and what runs where

Studies run **in parallel** on a pool of workers (one per CPU core, limited by the memory, at most 8). A worker is an R
session that loads lumen and a headless browser **once**, then runs whole studies: every output is
called inside it, so each costs only lumen's own work. The report keeps the draw order; the studies
run longest first so the run ends sooner.

| | `quick` (default) | `full` |
|---|---|---|
| participants per study | 150 | 2,000 |
| HTML output | every study | every study |
| Quarto output | template knitted with its parameters, every study; a real `quarto render` for one study per format | `quarto render`, every study |
| Shiny app | page (the app's own HTTP handler, or its UI function if shiny's handler gives no page) and upload (lumen's server function under `shiny::testServer()`), every study; folder load and the live app opened in a browser (upload and folder through the page) for one study per format | all, every study |
| browser check of each story page | scroll every chapter, use the controls; the same story (SAS and parquet give the same) is checked once | plus a second pass with a filter, animations on |
| 30 studies | about 2.5 min on 4 cores, about 1 min on 8 or more | tens of minutes |

Any part can be changed: `--workers=`, `--max-patients=`, `--quarto-cli=all|sample|none`,
`--shiny-live=all|sample|none`, `--probe-mode=full|quick|load|none`.

## Requirements

| | Needed for |
|---|---|
| `arrow`, `haven`, `jsonlite`, `callr`, `processx`, `knitr`, `rmarkdown`, `shiny` (and lumen's own dependencies) | always |
| Quarto CLI | the Quarto output. Found on the PATH, in `QUARTO_PATH`, or the copy bundled with RStudio; `--quarto-bin=` otherwise. Without it the template is rendered with `rmarkdown` + pandoc (noted in the report). |
| `chromote` + Google Chrome, **or** `python3` + `playwright` | browser checks (JavaScript errors, charts that cannot be drawn, uploads and folder loads through the page). With only Chrome installed, HTML pages are still probed (no uploads). Without any, the suite still runs and says so in the report. |

All the always-needed packages are already in the project's `renv.lock`. `chromote` is not: for the
full browser checks run `renv::install("chromote")` once (Google Chrome must be installed; no need to
snapshot). Without it the suite falls back to Playwright if available, then to a partial probe with
plain headless Chrome, and says so in the report.

By default the suite installs **this project's source** into a private library
(`results/.lib/<hash>`, rebuilt only when `R/`, `inst/`, `DESCRIPTION` or `NAMESPACE` change), so
you always test the code in front of you. `--lumen=installed` tests the installed package instead,
and `--project=PATH` another checkout of lumen (e.g. to compare two versions with the same draw).

## Choosing, refining and repeating draws

| Option | Effect |
|---|---|
| `--n=30` | number of studies |
| `--seed=123` | reproducible draw (without it the draw is new each time; the seed is printed and written in the report) |
| `--where="..."` | filter the catalog first, any R expression on its columns: `--where="therapeutic_area == 'Oncology' & n_arms >= 3"`, `--where="conv_aerel == 'five_point'"`, `--where="population_type %in% c('infant', 'pediatric')"` |
| `--stratify=therapeutic_area` | spread the draw over a column (proportional, at least one study per group) |
| `--studies=LMS-0001,LMS-0420` | exactly these studies |
| `--rerun=<run-id>` | the same draw again, in a new run folder (e.g. after fixing lumen) |
| `--rerun-failed=<run-id>` | only the studies that had errors or warnings in that run |
| `--resume=<run-id>` | continue an interrupted run |
| `--dry-run` | show and save the draw, run nothing |
| `--plan=split` | half of the studies in SAS only, half in parquet only (default `both`: every study SAS, then parquet) |
| `--formats=parquet` | one format only |
| `--outputs=html,shiny` | some outputs only |
| `--profile=full`, `--workers=8` | see above |
| `--max-patients=2000` | cap on generated participants per study (`Inf` = the catalog size, e.g. 40,000 for a vaccine trial) |
| `--fail-on=error` | what makes a test FAIL |
| `--keep-data` / `--keep-outputs=all` | keep the generated files / all story files (default: data deleted after each study, story files kept only for steps with errors) |
| `--browser=playwright --python=...` / `--chrome=...` | choose the browser driver |
| `--gui --port=7777 --no-open` | dashboard port; do not open a browser window |

Typical loop: run the 30-study draw, read the FAIL rows, fix lumen, then **Re-run this draw**
(`--rerun=<run-id>`) to see the same studies again, or **Re-run failed** (`--rerun-failed=<run-id>`).

## The study catalog

`catalog/lumen_study_catalog.parquet`: **1,000 synthetic studies, 125 columns**, described in
`catalog/catalog_dictionary.md`. Every study is built from one of **225 references**
(`R/catalog_references.R`): **206 real, publicly reported trials** across 19 areas (KEYNOTE-189,
DAPA-HF, SPRINT, CLARITY AD, RECOVERY, HPTN 084, RTS,S, MELODY, ...) and **19 study-type archetypes**
(first-in-human SAD/MAD, bioequivalence crossover, thorough QT, basket, umbrella, dose-ranging,
long-term extension, ...). Variant 0 of each reference keeps its design; later variants change size,
duration, arms, regions and demographics.

> The reference designs are approximations from the public literature, written down to make the
> synthetic studies realistic (see the `reference_values` column). They are not a curated registry
> extract: do not quote them as facts about the named trials.

Column groups:

- **Design**: phase, design (parallel, crossover, factorial, single-arm, dose-escalation, platform,
  basket, umbrella, adaptive, device, strategy), randomisation, blinding, control type, 1 to 9 arms,
  allocation ratio, size (12 to 80,000), countries (1 to 60+), sites, treatment and study duration, visits.
- **Population and diversity**: population type (adult, elderly, paediatric, infant, adolescent,
  women, men, pregnant, healthy volunteers), age distribution and age bands, sex, race (7 groups),
  Hispanic ethnicity, Gini-Simpson and Shannon indices, a 0-100 **diversity score** (suite-defined
  heuristic, documented in the dictionary) and under-representation flags.
- **Endpoints**: primary and secondary endpoints from a library of 140 (time-to-event, best overall
  response, responder, continuous, annualised rates, PK, safety) with their dataset and PARAMCD,
  questionnaires, expected effect.
- **Datasets**: which of ADSL, ADAE, ADTTE, ADRS, ADLB, ADVS, ADEG, ADQS, ADEFF, ADOE, ADCM, ADMH,
  ADEX, ADPC, ADPP, ADCE, ADDV each study delivers, and its lab parameters.
- **Data conventions** (`conv_*`, 28 columns): the sponsor habits that stress an importer, e.g.
  file names (`adsl.sas7bdat`, `ADSL.SAS7BDAT`, `adsl_adam.parquet`), other files in the folder
  (format catalogs, define.xml, SDTM, old versions), blanks vs NA, factors in parquet, labels,
  AETOXGR vs AESEV (numeric, text, mixed case), AEREL/AESER codings, pre-treatment AEs, responder
  codings, one vs many records per subject, BOR PARAMCD, visit names (WEEK, Week, VISIT, DAY, MONTH,
  CYCLE), baseline names, AVISITN present or not, LOCF rows, time units, character CNSR, ISO3 codes
  vs country names, ITTFL/FASFL/MITTFL, missing SAFFL, Unicode (µmol/L, ≥, accents), AGEGR1 bands,
  arm label styles, USUBJID formats, datetimes, long verbatim terms, item-level questionnaires.

Rebuild it with `--rebuild-catalog` (same `--catalog-seed` = same catalog), or change
`R/catalog_references.R` / `R/catalog.R` to add references, endpoints or conventions.

## What is checked

For every study and format, each output is run and inspected:

- **Run**: R errors and warnings of every output, Quarto exit status and warnings, Shiny log,
  time-outs, time and size. Every wait has a limit (page, password answer, upload and folder replies),
  so a page that never answers is reported as such instead of stalling the study. A worker that
  crashes or exceeds `study_timeout` (plus time for the study's live app and Quarto render) is
  restarted and the study reported, keeping the file formats it had finished.
- **Browser** (per output): the page is loaded in headless Chrome, scrolled through every chapter
  (charts only draw when visible) and used like a reader would: a filter, the endpoint switch, every
  explorer preset, a patient record, the Study setup panel, dark mode, and the PDF article (laid out,
  counted, closed: with lumen versions that have it). Any JavaScript error, chart that
  "could not be drawn", chapter missing although the data supports it, or page that never becomes
  ready is reported. In the live Shiny app the study files are also **uploaded through the page** and
  the folder **loaded through the page**, and the story that comes back is probed again.
- **Data** (the JSON payload embedded in the page, versus the generated data and the study's design):

| Code | Checks |
|---|---|
| `N-SUBJECTS`, `SUBJECT-IDS` | participants |
| `ARMS-SET`, `ARM-ASSIGNMENT`, `ARM-ORDER` | treatment groups, assignment, order vs the design |
| `REFERENCE-ARM`, `REFERENCE-ARM-NOCONTROL` | the comparator the story picks vs the study's control |
| `POP-SAFETY`, `POP-ITT`, `*-FLAG` | safety and efficacy populations (SAFFL, ITTFL, FASFL, MITTFL) |
| `VAR-VALUES`, `VAR-TYPE`, `VAR-DROPPED`, `LABELS-LOST` | participant characteristics (age, sex, race, country, strata, ...) value by value |
| `AGE-UNIT`, `AGEGR-DERIVED`, `COUNTRY-NAMES` | ages in months, derived age groups, country codes without a display name |
| `TTE-*`, `PRIMARY-ENDPOINT`, `HEADLINE-NOT-PRIMARY` | time-to-event endpoints: presence, events, times, units; headline vs primary endpoint |
| `RSP-*`, `PRIMARY-RESPONSE` | response endpoints: presence (with the reason when missing), responders |
| `AE-*` | adverse events: count, terms, grade/severity, serious, related, pre-treatment events |
| `MEAS-*`, `TEXT-UNIT` | labs, vital signs, ECG, questionnaires: endpoints shown, records, values, visit order, baseline, units |
| `ENDPOINT-NOT-READ` | endpoints held in datasets the story does not read (ADEFF, ADOE, ADPP) |
| `CROSS-OUTPUT` | the HTML, Quarto and every Shiny path show the same data |
| `CROSS-FORMAT-*` | the same study as SAS and as parquet files gives the same story |
| `LOCK-*` | the password lock (test **Password lock**, see below) |

The expectations come from the data and the study design recorded by the generator (e.g. which AEs
are drug-related whatever their coding, the chronological visit order, the control arm), not from
lumen's code, so the checks do not inherit its assumptions. `--selftest` proves the checks work:
it injects known defects into a real payload (26 of them, including a wrong lock password and a
locked Shiny page holding the study) and verifies each one is caught, and that clean data raises no
data errors.

### Password lock

Versions of lumen with `story_data(password = )` / `run_story(password = )` lock the story. The suite
finds the password the way a user's run gets it (the default of those arguments, e.g. `"health"`, or
the Quarto template's `password` parameter); `--password=TEXT` gives another one. The password itself
is never written to the reports. It then checks, as a reader would meet it:

| | |
|---|---|
| HTML and Quarto pages (lock in the file: salt + SHA-256) | locked with that password (`LOCK-PASSWORD`), a wrong password refused in the browser (`LOCK-WRONG-ACCEPTED`), the right one opens it (`LOCK-UNLOCK`); the checks then run on the opened page. The data are in the file by design (`LOCK-COURTESY`, information) |
| Shiny page (lock on the server) | the page holds no study data before the password (`LOCK-LEAK`, against the generated participant IDs); upload and folder load are refused before it (`LOCK-BYPASS`); a wrong password is refused, the right one sends the study, which is then checked like every output; upload and folder load follow |
| live app in the browser | the same through the page's password form |

With a lumen without the lock nothing changes (the test shows N/A).

Severities: **ERROR** (failure, or numbers that differ from the data), **WARNING** (R/JavaScript
warnings, study content silently missing), **ATTENTION** (presentation or meaning worth a look),
**INFO** (context). Harness limitations (no browser, no Quarto CLI, ...) are listed separately as
coverage notes, never mixed with lumen findings.

## Troubleshooting (macOS and Linux)

Start with the doctor: it checks everything the suite needs on this computer, one step at a time, and
prints a PASS / FAIL report with timings (also saved in `results/doctor-<time>.txt`):

```sh
Rscript import-suite/run_suite.R --doctor
```

- **"cannot open file 'import-suite/run_suite.R'"**: the command was run outside the project folder;
  `cd` into it first (see Quick start).
- **Every study fails on "Same story in every output" and "Shiny app: upload" with "Enter the password
  first."**: an older copy of the suite that does not know the password lock; use this one.
- **A study shows ERROR ("could not test")**: the suite itself failed on it; unfold it for what it was
  doing, the error and the R calls. Nothing is hidden: a failure never leaves a study silently waiting,
  and a check that cannot run is reported on its own (`HARNESS CHECK-ERROR`) without losing the rest
  of the study.
- **Workers do not start** (slow or busy computer): each worker gets 3 minutes and two retries
  (`--worker-start-timeout=`); if none starts, the run continues in the main R process, one study at a
  time, and says so. `--workers=0` forces that mode; `--workers=2` uses fewer workers.
- **Memory**: each worker holds R, lumen and a headless browser (about 1.2 GB). The default number of
  workers follows the cores and the memory (an 8 GB Mac gets 4, 16 GB gets 8).
- **"recording malloc (and VM allocation) stack logs to disk..."** printed by every command (even
  `sed`) in the macOS Terminal: your shell sets `MallocStackLogging` (a memory-debugging switch,
  usually left in `~/.zshrc` or `~/.zprofile`). It slows every program and writes logs to
  `/private/tmp`. Check with `env | grep -i malloc`, remove the line from those files and open a new
  Terminal (or run `unset MallocStackLogging MallocStackLoggingNoCompact` for the current one). The
  suite turns it off for its own processes and says so once.
- **"MallocStackLogging: can't turn off malloc stack logging..."** in RStudio on macOS: a harmless
  message macOS prints for processes started from RStudio; the suite clears the variables behind it
  before starting its workers.
- **shiny versions**: the Shiny tests only use shiny's public API (the app object, its HTTP handler,
  `testServer()`), with a fallback to the app's own UI function for the page, so they do not depend on
  shiny's internals (checked with shiny 1.10 and 1.13).
- **Browser**: `renv::install("chromote")` (with Google Chrome) or `pip install playwright` (then
  `python -m playwright install chromium`, or point to Chrome with `--chrome=`). On Linux servers and
  containers Chrome runs with `--no-sandbox`.
- **Quarto**: the CLI is found on the PATH, in `QUARTO_PATH` or inside RStudio; otherwise `--quarto-bin=`.
- A run stopped from the dashboard or interrupted can be continued with `--resume=<run-id>`.

Tested on Linux x86_64 (R 4.6). macOS arm64 follows the same code paths (no platform-specific code
besides the points above); run `--doctor` there first.

## Notes

- **SAS files** are written with `haven::write_sas()`, the only open-source sas7bdat writer. haven has
  deprecated it and SAS itself may not open its files; they exercise lumen's reader
  (`haven::read_sas()`) on real sas7bdat structure, not files produced by SAS software (compression,
  Windows-1252 encodings, format catalogs). Factors are written as text, as SAS would store them.
- Generated files are deleted after each study (`--keep-data` keeps them), and the copies lumen makes
  of uploads are removed from the worker's temporary folder.

## Layout

| File | Role |
|---|---|
| `run_suite.R` | command line |
| `suite.R` | loads the suite in an R session |
| `R/catalog_references.R`, `R/catalog.R` | reference trials, endpoint library, catalog builder and dictionary |
| `R/vocab.R`, `R/generate.R`, `R/writers.R` | data generator (AE terms, labs, ...) and the SAS / parquet writers |
| `R/runner.R`, `R/scheduler.R`, `R/worker.R` | configuration and draw, the worker pool, one study in a worker |
| `R/outputs.R`, `R/browser.R`, `browser/` | the story outputs, the browser drivers and the in-page probe |
| `R/oracle.R`, `R/tests.R` | the checks, and the PASS / FAIL tests built from them |
| `R/report.R`, `R/report_html.R`, `R/dashboard.R`, `R/live.R` | Markdown report, PASS / FAIL page, dashboard, live page of console runs |
| `R/selftest.R`, `R/doctor.R` | the self-test, the doctor |
| `catalog/` | the catalog (parquet) and its dictionary |
