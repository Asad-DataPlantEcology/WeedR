# Data Dictionary — competition_trial.csv

**Dataset:** Crop-weed competition trial (additive series)
**Used in:** Module 3 (crop-weed competition analysis)
**Rows:** 32 (8 weed densities x 4 replicates)
**Licence:** CC BY 4.0

An additive-series competition experiment measuring rice grain yield and yield
loss in response to increasing densities of barnyardgrass
(*Echinochloa crus-galli*). The yield-loss response follows the Cousens (1985)
rectangular-hyperbola model, making this dataset suitable for the competition
modelling demonstrated in Module 3.

| Column | Type | Units | Description |
|---|---|---|---|
| `plot_id` | integer | — | Unique identifier for each field plot |
| `crop` | text | — | Crop species (rice) |
| `crop_variety` | text | — | Rice variety used (BRRI dhan29) |
| `weed_species` | text | — | Competing weed species (*Echinochloa crus-galli*) |
| `weed_density_m2` | numeric | plants m⁻² | Density of weeds per square metre. 0 = weed-free control |
| `replicate` | integer | — | Replicate number (1–4) within each weed density |
| `yield_loss_pct` | numeric | % | Percentage grain-yield loss relative to the weed-free control |
| `grain_yield_t_ha` | numeric | t ha⁻¹ | Rice grain yield in tonnes per hectare |
| `site` | text | — | Research site where the trial was conducted |

## Notes for analysis
- For the rectangular-hyperbola yield-loss model, the response is
  `yield_loss_pct` and the predictor is `weed_density_m2`.
- The Cousens (1985) model is: `YL = (I * D) / (1 + (I * D) / A)`, where
  `YL` is percentage yield loss, `D` is weed density, `I` is the initial slope
  (percent loss per weed m⁻² at low density), and `A` is the maximum percent
  yield loss (upper asymptote).
- True parameters used to simulate the data: `I` ≈ 3.5, `A` ≈ 65.
- `grain_yield_t_ha` can be used to model absolute yield directly, with a
  weed-free yield of approximately 6.2 t ha⁻¹.

*This is a synthetic dataset created for teaching purposes, modelled on typical
Bangladeshi rice–weed competition trials.*
