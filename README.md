# lumenJourney

**Turn clinical trial data into a cinematic, scroll-driven story—without sacrificing statistical rigour.** **lumenJourney** (R package `lumen`) pairs a full [teal](https://insightsengineering.github.io/teal/) analyst workbench (*Exploratory, Safety, and Efficacy*) with **The Study Story**: an interactive, single-page narrative built for clinicians, study leadership, and stakeholders.

Every dot is a real patient. Every number recalculates live in the browser as readers filter. And the exact same validated CDISC ADaM pipeline ships four ways: **Shiny app, Quarto report, standalone offline HTML, and journal-style PDF**.

[![lumenJourney Hero](docs/features/01-hero.jpg)](docs/features/01-hero.jpg)

---

## Cinematic Scroll-Driven Storytelling for Clinical Trials

Most trial readouts trap insight inside dense PDF tables or analyst-only dashboards. **The Study Story** walks any audience from enrollment (*Who took part?*) through efficacy (*Did it work?*) to safety (*Was it safe?*) in plain language, backed by real biostatistics computed client-side (Kaplan-Meier, Cox proportional hazards, log-rank tests, and Wilson/Newcombe confidence intervals—verified against independent R references).

| | |
|---|---|
| [![Patient Journey](docs/features/03-journey.jpg)](docs/features/03-journey.jpg)<br>**Patient journey** — Scroll-linked dots regroup by arm and outcome; click any patient for their full record | [![Did It Work](docs/features/05-efficacy.png)](docs/features/05-efficacy.png)<br>**Live efficacy & safety** — Filter subgroups and watch curves, hazard ratios, and intervals update instantly |

---

## Interactive Study Setup & Editorial Light Mode

Every output—Shiny, Quarto, or offline HTML—includes the **Study Setup** drawer. Switch between **six disease areas** (*oncology, cardiology, neurology, immunology, infectious disease, metabolism*), tune 2–4 treatment arms, allocation, countries, and treatment effect—or drop in your own ADaM files (`parquet`, `sas7bdat`, `xpt`, `csv`)—and watch the entire study rebuild in ~0.2 seconds.

| | |
|---|---|
| [![Study Setup](docs/features/08-study-setup.png)](docs/features/08-study-setup.png)<br>**Study setup** — Reshape a 1,500-patient trial in the browser or load your own ADaM folder | [![Editorial Light Theme](docs/features/10-light-efficacy.jpg)](docs/features/10-light-efficacy.jpg)<br>**Dark & light themes** — Switch between Taiga Lumen cinema dark and print-ready paper light |

---

## Architecture

![How lumenJourney works](docs/images/architecture.svg)

Both **The Study Story** and the **teal Analyst Workbench** draw from one validated, cached CDISC ADaM pipeline (`ingest_adam()` → `validate_adam()` → `preprocess_adam()` → `load_lumen_data()`), guaranteeing identical starting populations (`SAFFL == "Y"` for safety, `ITTFL == "Y"` for efficacy), readable MedDRA-style adverse event labels, and reproducible "Show R code" output.

---

## One Trial, Four Delivery Formats

```r
library(lumen)

export_story_html("study-story.html")    # self-contained offline HTML (e-mail it, works anywhere)
run_story()                              # interactive Shiny story (also upload ADaM files)
story_quarto("reports")                  # Quarto document with your commentary around live blocks
export_story_pdf("study-story.pdf")      # journal-style PDF (requires chromote + Chrome)

# Customise synthetic scenario or point at your own ADaM folder (parquet, sas7bdat, xpt, csv)
export_story_html("cardio.html", setup = story_setup("cardiology", patients = 612, arms = 4))
export_story_html("my-study.html", data_dir = "path/to/adam")
```

### Analyst Workbench (`teal`)

```r
run_app()                                                           # bundled random.cdisc.data
run_app(source = "synthetic", synthetic = list(N = 200, seed = 7))  # fresh synthetic trial
run_app(source = "parquet", parquet_dir = "path/to/adam")           # your local ADaM parquets
```

> All analysis datasets (`ADSL`, `ADAE`, ...) remain inspectable via `load_lumen_data(cache_global = TRUE)`. See `?lumen_options` for configuration options.

---

## Installation & Development

```r
renv::restore()             # restore pinned dependencies
devtools::install()         # install lumen package
install.packages("arrow")   # optional: required for parquet ADaM inputs
```

```r
devtools::test()            # data invariants across bundled, synthetic & parquet round-trips
devtools::check()           # full R CMD check (quick run: Sys.setenv(LUMEN_TEST_SCENARIOS = "bundled"))
```

---

## Documentation & Gallery

- **[Design System & Full 10-Screenshot Gallery](docs/DESIGN.md)** — Taiga Lumen delivery matrix and all 10 story & light-mode screenshots (from [`../taiga-design-system/`](../taiga-design-system/README.md)).
- **Package vignettes:** `vignette("story")` (Study Story methods & customisation), `vignette("lumen")` (analyst app tour), `vignette("data-sources")` (data contract & caching), and `vignette("development")` (extending modules & deployment).

> *MIT © lumen authors. Built on [teal](https://insightsengineering.github.io/teal/) and the teal.gallery templates (`inst/templates/`).*
