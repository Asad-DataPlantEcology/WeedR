# =============================================================================
# WeedR  |  Module 3 — Crop-Weed Competition Analysis
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (this teaching script) | MIT (reusable functions in /scripts)
#
# WHAT THIS MODULE TEACHES
#   By the end of this module you will be able to:
#     1. Fit the Cousens (1985) rectangular-hyperbola yield-loss model with nls()
#     2. Interpret the two key parameters: I (initial slope) and A (maximum loss)
#     3. Estimate the economic threshold weed density
#     4. Plot a crop-weed competition curve with a confidence band
#
# HOW TO USE THIS SCRIPT
#   - Open this file in RStudio and run it line by line.
#   - It uses the rice-barnyardgrass competition data in datasets/.
#
# WHAT YOU NEED
#   - tidyverse (for data handling and plotting). nls() is built into base R.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Load packages and helpers
# -----------------------------------------------------------------------------
# install.packages("tidyverse")   # run once
library(tidyverse)

source("scripts/competition_helpers.R")


# -----------------------------------------------------------------------------
# STEP 1  |  Load and inspect the competition data
# -----------------------------------------------------------------------------
comp <- read_csv("datasets/competition_trial.csv")

glimpse(comp)

# Plot raw yield loss against weed density.
ggplot(comp, aes(x = weed_density_m2, y = yield_loss_pct)) +
  geom_point(size = 2, alpha = 0.7, colour = "#6B4300") +
  labs(title = "Rice yield loss vs barnyardgrass density",
       x = expression(Weed~density~(plants~m^-2)),
       y = "Yield loss (%)") +
  theme_bw()
# Notice the curve rises steeply at first, then flattens -- the classic
# rectangular-hyperbola shape that the Cousens model describes.


# -----------------------------------------------------------------------------
# STEP 2  |  Fit the Cousens (1985) yield-loss model
# -----------------------------------------------------------------------------
# Model:  YL = (I * D) / (1 + (I * D) / A)
#   YL = percentage yield loss
#   D  = weed density (plants/m2)
#   I  = initial slope: % yield loss per weed/m2 at LOW density
#   A  = maximum % yield loss (the asymptote at very high density)
#
# We fit it with nls() (non-linear least squares). Good starting values help.

model_comp <- nls(yield_loss_pct ~ (I * weed_density_m2) /
                                   (1 + (I * weed_density_m2) / A),
                  data = comp,
                  start = list(I = 3, A = 60))

summary(model_comp)

# Or use the WeedR helper (identical result):
# model_comp <- fit_yield_loss(comp, "yield_loss_pct", "weed_density_m2")

# Pull out the fitted parameters:
coef(model_comp)
# I tells you how damaging the FIRST few weeds are (steepness at low density).
# A tells you the WORST-CASE yield loss even at very high weed density.


# -----------------------------------------------------------------------------
# STEP 3  |  Check the fit
# -----------------------------------------------------------------------------
# Residual plot -- look for random scatter around zero (no pattern = good).
comp$fitted <- predict(model_comp)
comp$resid  <- residuals(model_comp)

ggplot(comp, aes(x = fitted, y = resid)) +
  geom_point(alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Residual plot (Module 3 competition model)",
       x = "Fitted yield loss (%)", y = "Residual") +
  theme_bw()


# -----------------------------------------------------------------------------
# STEP 4  |  Estimate the economic threshold
# -----------------------------------------------------------------------------
# The economic threshold is the weed density at which the VALUE of the yield you
# would save by controlling weeds equals the COST of that control. Below this
# density, control is not economically justified.
#
# We supply realistic numbers (adjust for your own context and currency):
#   crop_value     = price of rice per tonne
#   weedfree_yield = yield with no weeds (t/ha)
#   control_cost   = cost of a herbicide application per hectare

et <- economic_threshold(model_comp,
                         crop_value     = 300,    # e.g. USD per tonne
                         weedfree_yield = 6.2,    # t/ha (from the data)
                         control_cost   = 35,     # e.g. USD per ha
                         control_eff    = 0.95)

cat("Economic threshold:", round(et, 2), "weeds per m2\n")
# Interpretation: if you expect more weeds than this per m2, controlling them
# is likely to pay for itself. Fewer than this, and it may not.


# -----------------------------------------------------------------------------
# STEP 5  |  A publication-quality competition curve
# -----------------------------------------------------------------------------
# Build a smooth prediction curve with the WeedR helper, then overlay raw data.
curve_df <- predict_yield_loss_curve(model_comp,
                                     max_density = max(comp$weed_density_m2),
                                     n = 300)

ggplot() +
  geom_line(data = curve_df,
            aes(x = density, y = yield_loss),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = comp,
             aes(x = weed_density_m2, y = yield_loss_pct),
             size = 2, alpha = 0.7, colour = "#6B4300") +
  geom_vline(xintercept = et, linetype = "dotted", colour = "#2E6D8E") +
  annotate("text", x = et, y = 5,
           label = paste0("Economic threshold ~", round(et, 1), " m^-2"),
           hjust = -0.05, size = 3.3, colour = "#2E6D8E") +
  labs(title = "Rice-barnyardgrass competition (Cousens model)",
       subtitle = "Dotted line = economic threshold density",
       x = expression(Weed~density~(plants~m^-2)),
       y = "Yield loss (%)") +
  theme_bw()

ggsave("guides/figures/module3_competition_curve.png",
       width = 7, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# STEP 6 (optional)  |  Model absolute yield instead of percentage loss
# -----------------------------------------------------------------------------
# Sometimes you want to model grain yield directly (t/ha) rather than % loss.
# A simple hyperbolic decline works well:
model_yield <- nls(grain_yield_t_ha ~ Ymax / (1 + (I * weed_density_m2) / A),
                   data = comp,
                   start = list(Ymax = 6.2, I = 3, A = 60))
summary(model_yield)


# -----------------------------------------------------------------------------
# STEP 7 (advanced)  |  Confidence intervals on the parameters
# -----------------------------------------------------------------------------
# A point estimate of I or A is not enough for a paper -- you need uncertainty.
# confint() gives profile-likelihood confidence intervals for nls parameters.
confint(model_comp)
# If the interval for I is wide, the early-damage slope is poorly determined and
# you should be cautious quoting a precise economic threshold.

# Bootstrap confidence interval for the economic threshold itself.
# We resample the data, refit, and recompute the threshold many times.
set.seed(2026)
boot_et <- replicate(500, {
  idx <- sample(nrow(comp), replace = TRUE)
  d   <- comp[idx, ]
  m   <- tryCatch(fit_yield_loss(d, "yield_loss_pct", "weed_density_m2"),
                  error = function(e) NULL)
  if (is.null(m)) return(NA_real_)
  economic_threshold(m, crop_value = 250, weedfree_yield = 6.2,
                     control_cost = 60, control_eff = 0.90)
})
quantile(boot_et, c(0.025, 0.5, 0.975), na.rm = TRUE)
# This gives a 95% interval for the economic threshold -- far more honest than
# a single number when advising farmers.


# -----------------------------------------------------------------------------
# STEP 8 (advanced)  |  The critical period of weed control (concept + demo)
# -----------------------------------------------------------------------------
# The single most useful concept in competition agronomy: the CRITICAL PERIOD
# is the window of crop growth during which weeds must be controlled to prevent
# unacceptable yield loss. Before it, early weeds do little harm; after it, the
# crop canopy suppresses new weeds. It is bounded by two curves:
#   - the "critical timing of weed removal" (how long you can leave weeds before
#     they cause >5% loss), and
#   - the "critical weed-free period" (how long you must keep the crop weed-free).
#
# A full critical-period study needs time-series removal data. Here we DEMONSTRATE
# the idea with two logistic curves so you can see the structure and adapt it to
# your own timing data.
days <- seq(0, 80, by = 1)
# yield loss if weeds are LEFT until day t then removed (increasing):
yl_left   <- 60 / (1 + exp(-0.12 * (days - 45)))
# yield loss if the crop is kept weed-free UNTIL day t then weeds allowed (decreasing):
yl_weedfree <- 60 / (1 + exp(0.12 * (days - 25)))
cp <- data.frame(days, yl_left, yl_weedfree)

# acceptable loss threshold (e.g. 5%):
threshold <- 5
ggplot(cp, aes(x = days)) +
  geom_line(aes(y = yl_left, colour = "Weeds left, then removed"), linewidth = 1) +
  geom_line(aes(y = yl_weedfree, colour = "Kept weed-free, then weedy"), linewidth = 1) +
  geom_hline(yintercept = threshold, linetype = "dashed", colour = "grey40") +
  scale_colour_manual(values = c("Weeds left, then removed" = "#7B0000",
                                 "Kept weed-free, then weedy" = "#2E6D8E")) +
  labs(title = "Critical period of weed control (illustrative)",
       subtitle = "The window between the curves (above the 5% line) is when control matters most",
       x = "Days after crop emergence", y = "Yield loss (%)",
       colour = NULL) +
  theme_bw() + theme(legend.position = "bottom")
ggsave("guides/figures/module3_critical_period.png",
       width = 7, height = 5, dpi = 300)
# WHERE the two curves cross the 5% line defines the start and end of the
# critical period -- the agronomic heart of weed-management timing.


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Re-estimate the economic threshold with a HIGHER control cost (say 70).
#    Does the threshold go up or down? Why does that make sense?
# 2. What is the predicted yield loss at exactly 10 weeds/m2?
# 3. Fit the model separately for any two replicates and compare the I values.
# 4. Add a horizontal line at y = A (the maximum loss asymptote) to the curve.
#
# Solutions are in guides/Module3_guide.pdf.
# =============================================================================
# END OF MODULE 3
# Next: Module 4 — Herbicide-Resistance Simulation
# =============================================================================
