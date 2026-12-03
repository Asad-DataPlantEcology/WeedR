# =============================================================================
# WeedR  |  Module 2 — Dose-Response Analysis and Hormesis with drc
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (this teaching script) | MIT (reusable functions in /scripts)
#
# WHAT THIS MODULE TEACHES
#   This is the technical core of WeedR. By the end you will be able to:
#     1. Fit standard log-logistic dose-response models with the drc package
#     2. Detect and fit HORMESIS (low-dose stimulation) using the
#        Cedergreen-Ritz-Streibig (CRS) and Brain-Cousens (BC.4) models
#     3. Compare models with AIC and choose the best one
#     4. Calculate ED50, ED10, ED90 with confidence intervals
#     5. Produce a publication-quality dose-response curve
#
#   To our knowledge this is the first openly licensed, worked R tutorial for
#   the CRS and BC.4 hormesis models applied to real herbicide bioassay data.
#
# HOW TO USE THIS SCRIPT
#   - Open this file in RStudio and run it line by line.
#   - It uses the glyphosate dose-response data in datasets/.
#
# WHAT YOU NEED
#   - The drc package (dose-response curves) and tidyverse (for plotting).
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Install and load packages
# -----------------------------------------------------------------------------
# install.packages("drc")        # run once
# install.packages("tidyverse")  # run once

library(drc)
library(tidyverse)

# Load the reusable WeedR dose-response helper functions:
source("scripts/drc_helpers.R")


# -----------------------------------------------------------------------------
# STEP 1  |  Load and inspect the bioassay data
# -----------------------------------------------------------------------------
dr <- read_csv("datasets/dose_response_glyphosate.csv")

glimpse(dr)

# Plot the raw data first -- ALWAYS look before you model.
# Note the response is biomass as a percentage of the untreated control.
ggplot(dr, aes(x = dose_g_ai_ha, y = biomass_pct_control)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_x_continuous(trans = "pseudo_log") +   # log-like axis, handles 0
  labs(title = "Raw glyphosate dose-response data",
       subtitle = "Note the points ABOVE 100% at low doses -- possible hormesis",
       x = expression(Glyphosate~dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)") +
  theme_bw()

# The points above 100% at low doses (10-20 g/ha) are the hormesis signal.
# A standard model cannot capture this -- we will need a hormesis model.


# -----------------------------------------------------------------------------
# STEP 2  |  Fit a standard 4-parameter log-logistic model (LL.4)
# -----------------------------------------------------------------------------
# LL.4 estimates: slope (b), lower limit (c), upper limit (d), ED50 (e).
model_LL4 <- drm(biomass_pct_control ~ dose_g_ai_ha,
                 data = dr,
                 fct = LL.4(names = c("slope", "lower", "upper", "ED50")))

summary(model_LL4)

# You can also use the WeedR helper (same result, less typing):
# model_LL4 <- fit_dose_response(dr, "biomass_pct_control", "dose_g_ai_ha", LL.4())


# -----------------------------------------------------------------------------
# STEP 3  |  Fit hormesis models: CRS and Brain-Cousens
# -----------------------------------------------------------------------------
# The Cedergreen-Ritz-Streibig (CRS) model adds a hormesis term that allows
# the curve to rise above the control at low doses before falling.
model_CRS <- drm(biomass_pct_control ~ dose_g_ai_ha,
                 data = dr,
                 fct = CRS.4c())

summary(model_CRS)

# The Brain-Cousens (BC.4) model is an alternative hormesis model.
model_BC4 <- drm(biomass_pct_control ~ dose_g_ai_ha,
                 data = dr,
                 fct = BC.4())

summary(model_BC4)


# -----------------------------------------------------------------------------
# STEP 4  |  Compare the models with AIC
# -----------------------------------------------------------------------------
# Lower AIC = better fit (after penalising for extra parameters).
# Use the WeedR helper to compare all three at once:
compare_models(LL4 = model_LL4, CRS = model_CRS, BC4 = model_BC4)

# If a hormesis model (CRS or BC4) has a clearly lower AIC than LL.4, that is
# statistical evidence that low-dose stimulation is real and worth modelling.

# A formal lack-of-fit comparison of nested models:
anova(model_LL4, model_CRS)


# -----------------------------------------------------------------------------
# STEP 5  |  Effective doses (ED50, ED10, ED90)
# -----------------------------------------------------------------------------
# ED50 is the dose that reduces biomass to 50% of the way between the upper and
# lower limits. ED10 and ED90 are the 10% and 90% effect doses.
# We use the best model (here, the CRS hormesis model).

ED(model_CRS, c(10, 50, 90), interval = "delta")

# Or via the WeedR helper, which returns a tidy data frame:
ed_table <- get_ED(model_CRS, levels = c(10, 50, 90))
ed_table


# -----------------------------------------------------------------------------
# STEP 6  |  A publication-quality dose-response curve
# -----------------------------------------------------------------------------
# Build a smooth prediction curve with a confidence band, then overlay the
# raw data. We use the WeedR helper predict_curve() and theme_weedr().

curve_df <- predict_curve(model_CRS, dose_name = "dose", n = 300)

ggplot() +
  geom_ribbon(data = curve_df,
              aes(x = dose, ymin = lower, ymax = upper),
              fill = "#2E6D8E", alpha = 0.15) +
  geom_line(data = curve_df,
            aes(x = dose, y = fit),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = dr,
             aes(x = dose_g_ai_ha, y = biomass_pct_control),
             size = 2, alpha = 0.7, colour = "#6B4300") +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
  scale_x_continuous(trans = "log10") +
  labs(title = "Glyphosate dose-response with hormesis (CRS model)",
       subtitle = "Dashed line = untreated control; note low-dose stimulation",
       x = expression(Glyphosate~dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)") +
  theme_weedr()

# Save the figure:
# dir.create("guides/figures", recursive = TRUE, showWarnings = FALSE)
ggsave("guides/figures/module2_dose_response_hormesis.png",
       width = 7, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# STEP 7  |  Quantifying the hormesis: f, M, Max Response, NOAEL
# -----------------------------------------------------------------------------
# A hormetic curve is not just "there or not" -- it can be described with four
# standard numbers that let you compare hormesis across herbicides or species:
#
#   f          The HORMESIS PARAMETER from the CRS model. It scales the size of
#              the low-dose stimulation term. Larger f = stronger hormesis;
#              f near 0 = essentially no hormesis.
#   M          The dose that produces the MAXIMUM hormetic response -- i.e. the
#              dose at the very top of the low-dose hump.
#   MaxResp    The MAXIMUM RESPONSE itself -- the height of the hump (here, the
#              peak biomass as a % of the untreated control).
#   NOAEL      The No-Observed-Adverse-Effect-Level: the highest tested dose at
#              which the response is NOT yet significantly below the control.
#              (The next dose up is the LOAEL, the lowest dose that IS adverse.)
#
# The WeedR helpers compute all of these from the fitted CRS model.

# The hormesis parameter f (with its standard error):
hormesis_f(model_CRS)

# The dose of maximum hormetic response (M) and the maximum response height:
hormesis_M(model_CRS)

# Just the peak height on its own:
hormesis_maxresponse(model_CRS)

# The NOAEL and LOAEL, from t-tests of each dose group against the control:
hormesis_NOAEL(dr, "biomass_pct_control", "dose_g_ai_ha")

# Everything in one tidy table -- ideal for a report:
horm_table <- hormesis_summary(model_CRS, dr,
                               "biomass_pct_control", "dose_g_ai_ha")
horm_table

# Save the table so you can paste it into a paper or report:
write.csv(horm_table, "datasets/hormesis_metrics.csv", row.names = FALSE)


# -----------------------------------------------------------------------------
# STEP 8  |  An annotated hormesis figure showing f, M, MaxResp and NOAEL
# -----------------------------------------------------------------------------
# This figure marks the key hormesis quantities directly on the curve so a
# reader can see at a glance where the stimulation peaks and where harm begins.

M_info  <- hormesis_M(model_CRS)
noael   <- hormesis_NOAEL(dr, "biomass_pct_control", "dose_g_ai_ha")
curve_df <- predict_curve(model_CRS, dose_name = "dose", n = 300)

ggplot() +
  geom_ribbon(data = curve_df, aes(x = dose, ymin = lower, ymax = upper),
              fill = "#2E6D8E", alpha = 0.15) +
  geom_line(data = curve_df, aes(x = dose, y = fit),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = dr, aes(x = dose_g_ai_ha, y = biomass_pct_control),
             size = 2, alpha = 0.7, colour = "#6B4300") +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
  # mark M and the maximum response (the peak of the hump):
  geom_vline(xintercept = M_info["M"], linetype = "dotted",
             colour = "#2D6A3E") +
  geom_point(aes(x = M_info["M"], y = M_info["MaxResponse"]),
             colour = "#2D6A3E", size = 3) +
  annotate("text", x = M_info["M"], y = M_info["MaxResponse"] + 6,
           label = paste0("M = ", round(M_info["M"], 0),
                          " g/ha\nMax = ", round(M_info["MaxResponse"], 0), "%"),
           colour = "#2D6A3E", size = 3, hjust = 0.4) +
  # mark the NOAEL:
  geom_vline(xintercept = noael["NOAEL"], linetype = "dotdash",
             colour = "#7B0000") +
  annotate("text", x = noael["NOAEL"], y = 20,
           label = paste0("NOAEL = ", round(noael["NOAEL"], 0), " g/ha"),
           colour = "#7B0000", size = 3, hjust = -0.05) +
  scale_x_continuous(trans = "log10") +
  labs(title = "Glyphosate hormesis with key metrics annotated",
       subtitle = "M = dose of max stimulation; NOAEL = highest non-adverse dose",
       x = expression(Glyphosate~dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)") +
  theme_weedr()

ggsave("guides/figures/module2_hormesis_metrics.png",
       width = 7, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Fit a Weibull model (fct = W1.4()) and add it to the AIC comparison.
# 2. Extract just the ED50 with its 95% confidence interval.
# 3. Re-make the curve plot WITHOUT the log axis. What happens, and why is the
#    log axis better for dose-response data?
# 4. The dataset also has a `survivors_of_20` column. Fit a binomial
#    dose-response model to survival using LL.2() with type = "binomial".
#
# Solutions are in guides/Module2_guide.pdf.
# =============================================================================
# END OF MODULE 2
# Next: Module 3 — Crop-Weed Competition Analysis
# =============================================================================
