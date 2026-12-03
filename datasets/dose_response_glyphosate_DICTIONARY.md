# Data Dictionary — dose_response_glyphosate.csv

**Dataset:** Herbicide dose-response bioassay
**Used in:** Module 1 (introduction), Module 2 (dose-response & hormesis with drc)
**Rows:** 40 (10 doses x 4 replicates)
**Licence:** CC BY 4.0

A glasshouse dose-response bioassay measuring the response of barnyardgrass
(*Echinochloa crus-galli*) — a major weed of rice in Bangladesh — to increasing
doses of glyphosate. The data include a low-dose stimulation (hormesis) signal,
making them suitable for demonstrating the Cedergreen-Ritz-Streibig (CRS) and
Brain-Cousens (BC.4) hormesis models in Module 2.

| Column | Type | Units | Description |
|---|---|---|---|
| `plant_id` | integer | — | Unique identifier for each experimental unit (pot) |
| `herbicide` | text | — | Herbicide active ingredient applied (glyphosate) |
| `weed_species` | text | — | Target weed species (*Echinochloa crus-galli*) |
| `dose_g_ai_ha` | numeric | g a.i. ha⁻¹ | Herbicide dose in grams of active ingredient per hectare. 0 = untreated control |
| `replicate` | integer | — | Replicate number (1–4) within each dose |
| `biomass_pct_control` | numeric | % | Above-ground dry biomass expressed as a percentage of the mean untreated control biomass. Values >100 at low doses reflect hormesis (low-dose stimulation) |
| `survivors_of_20` | integer | count | Number of surviving seedlings out of 20 sown per pot (for optional binomial analysis) |
| `site` | text | — | Research site where the bioassay was conducted |

## Notes for analysis
- The response variable for dose-response modelling is `biomass_pct_control`.
- The predictor is `dose_g_ai_ha`.
- Because the control dose is 0, models that use log(dose) internally (such as
  those in the `drc` package) handle the zero dose appropriately — see Module 2.
- True parameters used to simulate the data: upper asymptote ≈ 100,
  ED50 ≈ 180 g a.i. ha⁻¹, slope ≈ 1.8, with a hormetic stimulation of up to ~25%
  at low doses.

*This is a synthetic dataset created for teaching purposes. It is biologically
realistic and modelled on typical Bangladeshi NARS bioassay data, but does not
represent a specific real experiment.*
