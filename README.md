# lumen

<!-- badges: start -->
<!-- badges: end -->

**lumen** brings the exploratory, safety and efficacy analyses of a clinical
trial together in a single [teal](https://insightsengineering.github.io/teal/)
app. It combines the three
[teal.gallery](https://github.com/insightsengineering/teal.gallery) templates
(exploratory, safety, efficacy) on top of a cached, tested data pipeline for
CDISC ADaM data.

## The study story: the same trial, for everyone

The teal app is for analysts. The **study story** is for the people who need
the answers: clinicians, study leadership, stakeholders. It is a single
scrolling page that tells the study from start to finish (who took part, did
it work, was it safe) in plain language, with animated, interactive charts.
Every dot is a patient, every number updates as readers filter, and any
patient's record is one click away.

![The study story](man/figures/story-overview.png)

```r
export_story_html("study-story.html")  # one self-contained HTML file: e-mail it, works offline
run_story()                            # Shiny app: also upload your own ADaM files
story_quarto("reports")                # Quarto document: add your commentary, render to HTML
export_story_pdf("study-story.pdf")    # the story as a journal-style article (PDF; needs chromote + Chrome)

# your own study: a folder of ADaM files (parquet, sas7bdat, xpt or csv)
export_story_html("study.html", data_dir = "path/to/adam")
```

Every story has a **Study setup** panel, the same in the app, the Quarto
report and the HTML file: choose a disease area (oncology, cardiology,
neurology, immunology, infectious disease, metabolism) and reshape the
fictitious study (patients, 2 to 4 treatment groups, allocation, countries,
treatment effect, study and drug names), or load your own data. The study is
rebuilt in the browser in a moment (about 0.2 s for 1,500 patients). The same
options from R: `story_setup()`, e.g.
`export_story_html("study.html", setup = story_setup("cardiology", patients = 612, arms = 4))`.

Same data pipeline as the teal app, same starting populations, statistics
computed in the browser (Kaplan-Meier, Cox, log-rank, Wilson/Newcombe
intervals) and checked against independent references. See `vignette("story")`.

| | | |
|---|---|---|
| ![Journey (RESOLVE-RA, 4 arms)](man/figures/story-journey.png) | ![Efficacy (CARDIA-HF)](man/figures/story-efficacy.png) | ![Study setup](man/figures/story-setup.png) |

<!-- taiga:begin -->
## Feature tour

| | | |
|---|---|---|
| ![Hero](docs/features/01-hero.jpg)<br>**Hero** | ![Patient journey](docs/features/03-journey.jpg)<br>**Patient journey** | ![Did it work](docs/features/05-efficacy.png)<br>**Did it work** |
| ![At a glance](docs/features/02-glance.jpg)<br>**At a glance** | ![Study setup](docs/features/08-study-setup.png)<br>**Study setup** | ![Light theme](docs/features/10-light-efficacy.jpg)<br>**Light theme** |

*Screenshots from the shipped front end, made by a script.* Design system notes and screenshots: [docs/DESIGN.md](docs/DESIGN.md).

### Delivery formats

| Format | Status | Entry point |
|---|---|---|
| Shiny | ✓ | `run_story()`, `app_story.R` |
| Quarto | ✓ | `story_quarto()`, `story_quarto_block()` |
| HTML | ✓ | `export_story_html()` (+ `export_story_pdf()`) |

Design system: **Lumen** (cinematic, high-contrast, glass-driven), from the **taiga** R package in [`../taiga-design-system/`](../taiga-design-system/README.md): styleguide, requirements, tokens and the Shiny · Quarto · HTML delivery model (`taiga::taiga_guide()`, `taiga::taiga_export_html()`…). This project's page is [docs/DESIGN.md](docs/DESIGN.md).

<!-- taiga:end -->

## Features

- **One app, three sections**: Exploratory, Safety and Efficacy analysis tabs,
  plus shared data table, variable browser and app info.
- **Correct starting populations**: filters are module-specific; safety
  analyses start on the safety population (`SAFFL == "Y"`), efficacy analyses
  on the intent-to-treat population (`ITTFL == "Y"`).
- **Three data sources**: the synthetic data bundled with *random.cdisc.data*,
  freshly generated synthetic data (choose size and seed), or your own ADaM
  datasets as parquet files.
- **Data contract**: every source is validated before the app starts, with a
  complete list of any problems.
- **Fast start-up**: session memory and disk caches, invalidated automatically
  when the code or the data change.
- **Reproducible**: each module's "Show R code" reproduces its data in a fresh
  R session.
- **Readable adverse events**: placeholder AE codes are mapped to illustrative
  MedDRA-style names (e.g. *Headache*, *Diarrhoea*).
- **Dark mode** toggle.
- **Study story** for non-technical audiences, as a Shiny app, a Quarto
  document or a single HTML file (see above).

## Installation

```r
# from the project folder (dependencies pinned with renv)
renv::restore()
devtools::install()

# the parquet data source also needs arrow
install.packages("arrow")
```

## Quick start

```r
library(lumen)

run_app()                                                       # bundled synthetic data
run_app(source = "synthetic", synthetic = list(N = 200, seed = 7))  # fresh synthetic data
run_app(source = "parquet", parquet_dir = "path/to/adam")        # adsl.parquet, adae.parquet, ...
```

In RStudio you can also open `app.R` and press **Run App** (and
`shiny::runApp("app_story.R")` starts the study story).

After the app closes, the analysis datasets (`ADSL`, `ADAE`, ...) are available
in the Global Environment. Without the app:

```r
lumen <- load_lumen_data(cache_global = TRUE)
head(ADSL)
```

All settings are R options; see `?lumen_options`.

## Data pipeline

```
 source ──► ingest_adam() ──► validate_adam() ──► preprocess_adam() ──► cache ──► app
```

| Step | Function | Notes |
|---|---|---|
| Ingestion | `ingest_adam()` | `"bundled"`, `"synthetic"` or `"parquet"` |
| Contract | `validate_adam()`, `check_app_defaults()` | required datasets/columns; values the app pre-selects |
| Pre-processing | `preprocess_adam()` | derivations from the teal.gallery templates |
| Cache | `load_lumen_data()` | memory -> disk -> fresh build; `lumen_clear_cache()` |
| teal data | `build_lumen_teal_data()` | reproducible code + join keys |

## Documentation

- `vignette("lumen")` - getting started and a tour of the app
- `vignette("data-sources")` - data sources, the data contract, caching,
  switching to real data
- `vignette("story")` - the study story: outputs, customisation, methods
- `vignette("development")` - package layout, adding modules, tests, deployment

## Development

```r
devtools::load_all()
devtools::document()   # man/ and NAMESPACE from roxygen comments
devtools::test()       # test suite
devtools::check()
```

The data invariants run on several different datasets (bundled, two synthetic
draws, a parquet round trip) so they hold whatever the data are. Quick run:
`Sys.setenv(LUMEN_TEST_SCENARIOS = "bundled")`.

## License

MIT © lumen authors. Built on the open-source
[teal](https://insightsengineering.github.io/teal/) framework and the
teal.gallery templates (`inst/templates/`).
