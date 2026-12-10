# lumenJourney — Design System & Full Feature Gallery

**lumenJourney** (R package `lumen`) uses the **Lumen** design language from the `taiga` design system ([`../../taiga-design-system/`](../../taiga-design-system/README.md)): cinematic dark editorial framing, high-contrast glass surfaces, scroll-linked narrative chapters, and an editorial light theme toggle.

## Delivery Formats

| Format | Status | Entry point |
|---|---|---|
| **Shiny** | ✓ Shipped | `run_story()`, `app_story.R`, `run_app()` |
| **Quarto** | ✓ Shipped | `story_quarto()`, `story_quarto_block()` |
| **Standalone HTML** | ✓ Shipped | `export_story_html()` |
| **Journal PDF** | ✓ Shipped | `export_story_pdf()` (requires `chromote` + Chrome) |

## Feature Screenshots (`docs/features/`)

| | |
|---|---|
| [![Hero](features/01-hero.jpg)](features/01-hero.jpg)<br>**Hero** — Opening trial narrative, headline readout, and chapter navigation. | [![At a glance](features/02-glance.jpg)](features/02-glance.jpg)<br>**Study at a glance** — Key enrollment, primary endpoint, and safety tiles. |
| [![Patient journey](features/03-journey.jpg)](features/03-journey.jpg)<br>**Patient journey** — Every dot is a patient, flowing across arms and outcomes on scroll. | [![Did it work](features/05-efficacy.png)](features/05-efficacy.png)<br>**Did it work (Efficacy)** — Live Kaplan-Meier, Cox, log-rank, and Wilson/Newcombe intervals. |
| [![Study setup](features/08-study-setup.png)](features/08-study-setup.png)<br>**Study setup** — Reshape disease area, arms, sample size, and effect size in ~0.2 s. | [![Light theme](features/10-light-efficacy.jpg)](features/10-light-efficacy.jpg)<br>**Editorial light theme** — High-contrast paper palette for print and stakeholder reviews. |

## Additional Story Snapshots (`man/figures/`)

| | |
|---|---|
| [![Study overview](../man/figures/story-overview.png)](../man/figures/story-overview.png)<br>**Full study story overview** — Single-page narrative from enrollment through safety. | [![Journey RESOLVE-RA](../man/figures/story-journey.png)](../man/figures/story-journey.png)<br>**Patient journey (RESOLVE-RA, 4 arms)** — Multi-arm flow and subgroup filtering. |
| [![Efficacy CARDIA-HF](../man/figures/story-efficacy.png)](../man/figures/story-efficacy.png)<br>**Efficacy readout (CARDIA-HF)** — Cardiology scenario rebuilt via `story_setup()`. | [![Study setup drawer](../man/figures/story-setup.png)](../man/figures/story-setup.png)<br>**Study setup controls** — Configure fictitious trials or load your own ADaM folder. |
