# Data Dictionary — weed_survey.csv

**Dataset:** Weed community survey
**Used in:** Module 1 (data wrangling and visualisation)
**Rows:** 360 (3 districts x 3 managements x 4 plots x 10 species)
**Licence:** CC BY 4.0

A weed-density survey across rice fields in three districts of Bangladesh under
three weed-management practices. The data are in long (tidy) format — one row per
species per plot — which is the natural format for `dplyr` and `ggplot2` work in
Module 1, and for community analysis.

| Column | Type | Units | Description |
|---|---|---|---|
| `quadrat_id` | integer | — | Unique identifier for each surveyed plot/quadrat |
| `district` | text | — | District where the plot was surveyed (Gazipur, Kurigram, Dinajpur) |
| `management` | text | — | Weed-management practice: `Farmer_practice`, `Herbicide_only`, or `Integrated_IWM` |
| `plot` | integer | — | Plot number (1–4) within each district × management combination |
| `weed_species` | text | — | Weed species recorded |
| `density_plants_m2` | integer | plants m⁻² | Number of weeds of that species per square metre |
| `crop` | text | — | Crop in which the survey was conducted (rice) |
| `season` | text | — | Growing season (Boro 2025) |

## The ten weed species
*Echinochloa crus-galli*, *Cyperus difformis*, *Cyperus rotundus*,
*Fimbristylis miliacea*, *Monochoria vaginalis*, *Ludwigia hyssopifolia*,
*Eclipta prostrata*, *Sphenoclea zeylanica*, *Leptochloa chinensis*,
*Marsilea quadrifolia*.

## Notes for analysis
- Use this dataset to practise filtering (`filter`), grouping and summarising
  (`group_by`, `summarise`), and plotting (`ggplot2`).
- `management` is a natural grouping variable: farmer practice has the highest
  weed densities; integrated management (IWM) the lowest.
- To get total weed density per plot, group by `quadrat_id` and sum
  `density_plants_m2`.

*This is a synthetic dataset created for teaching purposes, modelled on typical
Bangladeshi rice-field weed surveys.*
