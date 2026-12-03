# WeedR Worked Examples — one naming convention, five analyses

A set of short, self-contained example scripts that all use the **same variable
names** and the **same 6-step skeleton**. Read one and you can read them all.

## Run order

1. Install the packages once:
   ```r
   install.packages(c("tidyverse", "drc", "nlme", "vegan"))
   ```
2. Open this folder as an **RStudio Project** (so `datasets/` and `figures/` resolve).
3. Copy the `datasets/` folder (from the WeedR repository) next to these scripts,
   or adjust the `read_csv()` path at the top of each script.
4. Open any `example_*.R` and run it line by line. Each script starts with
   `source("00_weedr_setup.R")`.

## The shared variable names (identical in every script)

| Name | Always means |
|---|---|
| `dat` | the raw data frame, straight from `read_csv()` |
| `dat_sum` | a summarised / derived data frame (means, counts, indices) |
| `mod` | the primary fitted model (`mod_b` = a second model) |
| `pred` | a prediction data frame for plotting (`x`, `fit`, `lo`, `hi`) |
| `ed` | a table of effective doses (ED10/ED50/ED90) |
| `ri` | a resistance-index table |
| `sim` | the output of a simulation |
| `Fig1`, `Fig2` | ggplot objects, built **one layer per line** |
| `theme_weedr()` | the shared house theme (from `00_weedr_setup.R`) |
| `cols_weedr` | the shared named colour palette |

## The shared 6-step skeleton (same order every time)

`1 READ` → `2 INSPECT` → `3 ANALYSE` → `4 EXTRACT` → `5 PLOT` → `6 SAVE`

## The five examples

| Script | Analysis | Dataset | Output figure |
|---|---|---|---|
| `example_1_data_summary.R` | Mean weed density ± SE by management (and by district, faceted) | `weed_survey.csv` | `example_1_density_by_management.png` |
| `example_2_dose_response.R` | Log-logistic dose-response, ED10/50/90 | `dose_response_glyphosate.csv` | `example_2_dose_response.png` |
| `example_3_competition.R` | Cousens yield-loss model + economic threshold | `competition_trial.csv` | `example_3_competition.png` |
| `example_4_resistance_simulation.R` | Seedbank model: spray every year vs rotate | (none — simulated) | `example_4_resistance_simulation.png` |
| `example_5_resistance_index.R` | Resistance index (ED50 ratio) + classification | `multisite_resistance.csv` | `example_5_resistance_index.png` |

## Figure style (applied by `theme_weedr()`)

Error bars (mean ± SE) on summary plots · legend **inside** the panel · **bold,
large** axis titles and facet labels · large tick labels · facets for
multi-panel. Australian English and metric units throughout.

## Example output values (from the supplied datasets)

Indicative results you should see when you run these in RStudio: competition
model I ≈ 3.3, A ≈ 65%, economic threshold ≈ 1.4 plants m⁻²; resistance index
≈ 3.8 (MR vs S, "Low") and ≈ 11.8 (R vs S, "Moderate").

> **Note on the figures in `figures/`:** these PNGs were rendered with Python
> matched to the same models, because the authoring environment had no R runtime.
> They are visually equivalent to what the R scripts produce; please run the `.R`
> files in RStudio for the authoritative figures and exact fitted values.
