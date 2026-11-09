# Lumen import suite

A stress test for the part of Lumen that **imports study data** into the study story
(`story_data(data_dir = )`, `export_story_html()`, `story_quarto()`, `run_story()` with uploads and
folders), for `.sas7bdat` and `.parquet` deliveries. It lives outside `tests/` on purpose: it is slow,
generates large files, needs a browser, and it **reports** instead of failing.

It is **passive**: it generates data, runs the three story outputs exactly as a user would, and writes
every error, warning and attention point to a Markdown report. It never changes lumen, and it never
"fixes" the data to make a check pass.

```
catalog (1,000 studies) ─► draw 30 ─► for each study:
     generate every ADaM dataset of the study
     ├─ write .sas7bdat ─► HTML ─► Quarto ─► Shiny (page, upload, folder, server) ─► checks ─► report
     ├─ write .parquet  ─► HTML ─► Quarto ─► Shiny (page, upload, folder, server) ─► checks ─► report
     ├─ compare what the story shows for the SAS and the parquet files
     └─ delete the datasets, free memory ─► next study
```

## Quick start

From the project folder (the `renv` library is used as usual):

```sh
Rscript import-suite/run_suite.R                 # 30 random studies, SAS then parquet, HTML + Quarto + Shiny
Rscript import-suite/run_suite.R --n=5 --seed=42 # a smaller, reproducible draw
Rscript import-suite/run_suite.R --selftest      # check the checks (about 30 s)
Rscript import-suite/run_suite.R --help          # every option
```

or from RStudio:

```r
source("import-suite/suite.R")
run_import_suite()                                  # same as the command line defaults
run_import_suite(n = 5, seed = 42, outputs = "html")
```

Results go to `import-suite/results/<run-id>/`:

| File | Content |
|---|---|
| `report.md` | the report: summary, status per study, most frequent findings, then every study in detail |
| `findings.csv` | one row per finding (study, format, output, severity, code, message, detail) |
| `draw.csv` | the studies drawn, in order, with their main design features |
| `state.rds` | everything needed to resume or re-run |
| `work/` | story files kept for steps with errors (`--keep-outputs`) |

The report and the state are rewritten after every study and format, so an interrupted run still
leaves a complete report up to that point (`--resume=<run-id>` continues it).

## Requirements

| | Needed for |
|---|---|
| `arrow`, `haven`, `jsonlite`, `callr` (and lumen's own dependencies) | always |
| Quarto CLI | the Quarto output. Found on the PATH, in `QUARTO_PATH`, or the copy bundled with RStudio; `--quarto-bin=` otherwise. Without it the template is rendered with `rmarkdown` + pandoc (noted in the report). |
| `chromote` + Google Chrome, **or** `python3` + `playwright` | browser checks (JavaScript errors, charts that cannot be drawn, uploads and folder loads through the page). With only Chrome installed, HTML pages are still probed (no uploads). Without any, the suite still runs and says so in the report. |

All the always-needed packages are already in the project's `renv.lock`. `chromote` is not: for the
full browser checks run `renv::install("chromote")` once (Google Chrome must be installed; no need to
snapshot). Without it the suite falls back to Playwright if available, then to a partial probe with
plain headless Chrome, and says so in the report.

By default the suite installs **this project's source** into a private library
(`results/.lib/<hash>`, rebuilt only when `R/`, `inst/`, `DESCRIPTION` or `NAMESPACE` change), so
you always test the code in front of you. `--lumen=installed` tests the installed package instead.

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
| `--max-patients=2000` | cap on generated participants per study (`Inf` = the catalog size, e.g. 40,000 for a vaccine trial) |
| `--keep-data` / `--keep-outputs=all` | keep the generated files / all story files (default: data deleted after each study, story files kept only for steps with errors) |
| `--browser=playwright --python=...` / `--chrome=...` | choose the browser driver |
| `--no-shiny-upload --no-shiny-folder --no-shiny-server` | skip parts of the Shiny checks |

Typical loop: run the 30-study draw, read `report.md`, fix lumen, then `--rerun=<run-id>` to see the
same studies again, or `--rerun-failed=<run-id>` for a quick confirmation.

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

- **Run**: R errors and warnings (each output runs in a fresh R process), Quarto exit status and
  warnings, Shiny log, time-outs, time and size.
- **Browser** (per output): the page is loaded in headless Chrome, scrolled through every chapter
  (charts only draw when visible) and used like a reader would: a filter, the endpoint switch, every
  explorer preset, a patient record, the Study setup panel, dark mode. Any JavaScript error, chart that
  "could not be drawn", chapter missing although the data supports it, or page that never becomes
  ready is reported. In the Shiny app the study files are also **uploaded through the page** and the
  folder **loaded through the page**, and the story that comes back is probed again.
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

The expectations come from the data and the study design recorded by the generator (e.g. which AEs
are drug-related whatever their coding, the chronological visit order, the control arm), not from
lumen's code, so the checks do not inherit its assumptions. `--selftest` proves the checks work:
it injects 21 known defects into a real payload and verifies each one is caught.

Severities: **ERROR** (failure, or numbers that differ from the data), **WARNING** (R/JavaScript
warnings, study content silently missing), **ATTENTION** (presentation or meaning worth a look),
**INFO** (context). Harness limitations (no browser, no Quarto CLI, ...) are listed separately as
coverage notes, never mixed with lumen findings.

## Notes

- **SAS files** are written with `haven::write_sas()`, the only open-source sas7bdat writer. haven has
  deprecated it and SAS itself may not open its files; they exercise lumen's reader
  (`haven::read_sas()`) on real sas7bdat structure, not files produced by SAS software (compression,
  Windows-1252 encodings, format catalogs). Factors are written as text, as SAS would store them.
- **Run time**: about 2-3 minutes per study and format with all outputs and browser checks at 2,000
  participants; a 30-study run takes roughly 2-3 hours. `--outputs=html` or `--no-shiny-upload` are
  much faster for quick iterations.
- Generated files are deleted after each study (`--keep-data` keeps them); every lumen call runs in
  its own R process, so memory is returned between steps.

## Layout

| File | Role |
|---|---|
| `run_suite.R` | command line |
| `suite.R` | loads the suite in an R session |
| `R/catalog_references.R`, `R/catalog.R` | reference trials, endpoint library, catalog builder and dictionary |
| `R/vocab.R`, `R/generate.R`, `R/writers.R` | data generator (AE terms, labs, ...) and the SAS / parquet writers |
| `R/outputs.R`, `R/browser.R`, `browser/` | the three outputs, browser drivers and the in-page probe |
| `R/oracle.R` | the checks |
| `R/report.R`, `R/runner.R`, `R/selftest.R` | report, orchestration, self-test |
| `catalog/` | the catalog (parquet) and its dictionary |
