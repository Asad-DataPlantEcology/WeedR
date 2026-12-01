# WeedR — Reproducible R Infrastructure for Advancing Weed Science

**An open-source R curriculum and toolkit for reproducible, decision-ready weed-science analysis.**

Weed trials generate proportion, count and dose-response data that are too often run through the wrong model. WeedR gives weed scientists a set of commented R scripts, real datasets and step-by-step guides that match the right statistical method to each kind of weed data — and make the whole analysis re-runnable, checkable and shareable.

- **Code licence:** MIT (see [`LICENSE`](LICENSE))
- **Content & data licence:** CC BY 4.0 (see [`LICENSE-CC-BY-4.0.txt`](LICENSE-CC-BY-4.0.txt))
- **Project home:** https://github.com/Asad-DataPlantEcology/WeedR
- **Supported by:** the R Consortium · maintained through R-MOB

---

## Author & maintainer

**Dr Md (Asad) Asaduzzaman**
Lecturer in Crop Science, School of Agricultural, Environmental and Veterinary Sciences
Gulbali Institute, Charles Sturt University, Wagga Wagga, NSW, Australia
Coordinator, R-MOB · masaduzzaman@csu.edu.au

If you use WeedR in teaching, research or reports, please cite it (see [`CITATION.cff`](CITATION.cff)).

---

## The five modules

| # | Module | What it covers | Core script | Advanced |
|---|--------|----------------|-------------|----------|
| 1 | Data summary & weed ecology | Summaries, diversity, weed community data | `modules/Module1_getting_started.R` | `advanced/scripts/Module1A_advanced_data_summary.R` |
| 2 | Dose-response & hormesis | Log-logistic curves, ED50, NOAEL & hormesis metrics | `modules/Module2_dose_response_hormesis.R` | `advanced/scripts/Module2A_advanced_dose_response.R` |
| 3 | Crop–weed competition & thresholds | Yield-loss, critical period, economic threshold | `modules/Module3_competition.R` | `advanced/scripts/Module3A_advanced_competition.R` |
| 4 | Herbicide-resistance simulation | Seedbank & resistance-evolution simulation | `modules/Module4_resistance_simulation.R` | `advanced/scripts/Module4A_advanced_resistance.R` |
| 5 | Resistance index | Measuring resistance (R/S ratio, ED50 comparison) | `worked_examples/example_5_resistance_index.R` | `advanced/scripts/Module5A_resistance_index.R` |

Start with the **core** module, then move to the **advanced** script when you want more depth.

---

## What's in this repository

```
WeedR/
├── modules/            Core teaching scripts (Modules 1–4) + README
├── scripts/            Helper functions (drc, competition, resistance sim)
├── datasets/           Real CSV datasets, each with a data dictionary
├── guides/             Module guides & example-graph PDFs + Quick Reference card
├── advanced/
│   ├── scripts/        Advanced scripts (Modules 1A–5A) + all-figures ggplot
│   ├── guides/         Advanced guides (PDF + editable Word), incl. Resistance Index
│   └── figures/        Advanced example figures
├── worked_examples/    Fully worked examples 1–5 (shared variable names) + figures
├── references/         Key references & supporting materials
├── presentations/      Workshop decks (Weed Management; WeedR Project & Training)
├── LICENSE                     MIT (code)
├── LICENSE-CC-BY-4.0.txt       CC BY 4.0 (content & data)
├── CONTRIBUTING.md
├── CITATION.cff
└── HOW_TO_UPLOAD_TO_GITHUB.md  Step-by-step upload guide
```

> **Note:** Speaker notes are **not** included in this repository — they are distributed separately.

---

## Getting started

1. Install **R** (https://cran.r-project.org) and **RStudio** (https://posit.co/download/rstudio-desktop/). Both are free.
2. Download or clone this repository.
3. Open RStudio and run, once, to install the packages:

   ```r
   install.packages(c("tidyverse", "drc", "lme4", "glmmTMB", "emmeans", "multcomp", "vegan"))
   ```
4. Open a module in `modules/` (or a worked example in `worked_examples/`) and run it top to bottom. Every line is commented.

Everything runs **offline** once the packages are installed, and on a modest laptop.

---

## The idea in three words

- **Re-runnable** — your analysis is a script: press run next season, same result.
- **Checkable** — a reviewer, co-author or student can see exactly what you did.
- **Shareable** — one folder carries the whole analysis to a colleague or a journal.

---

## Licence summary

- **Code** (`.R` scripts): MIT — use, modify and redistribute freely, keep the notice.
- **Content & data** (datasets, guides, figures, slides): CC BY 4.0 — use and adapt freely **with attribution** to the author above.

You keep ownership of any data you contribute; sharing is always your choice.
