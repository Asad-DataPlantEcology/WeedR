# =============================================================================
# WeedR ADVANCED  |  Module 2A — Advanced Dose-Response Analysis
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (functions)
#
# WHY THIS SCRIPT EXISTS
#   Core Module 2 fitted a single curve. Real resistance research compares MANY
#   curves: susceptible vs resistant biotypes, multiple sites, multiple
#   herbicides. This advanced script teaches simultaneous multi-curve fitting,
#   resistance-ratio estimation with significance tests, relative potency, and
#   model selection -- the analytical core of a herbicide-resistance paper.
#
# WHAT YOU WILL BE ABLE TO DO
#   1. Fit multiple dose-response curves in ONE model with curveid
#   2. Estimate and TEST resistance ratios (ED50 R / ED50 S) with EDcomp()
#   3. Compute relative potency between biotypes
#   4. Compare pooled vs separate models to justify "these curves differ"
#   5. Produce a multi-curve publication figure
#
# WHAT YOU NEED
#   drc, tidyverse. Uses datasets/multisite_resistance.csv (3 biotypes).
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages and data
# -----------------------------------------------------------------------------
# install.packages(c("drc", "tidyverse"))   # run once
library(drc)
library(tidyverse)

# Multi-site dataset: three biotypes along a resistance gradient
#   S  = susceptible (Gazipur),  MR = moderately resistant (Dinajpur),
#   R  = resistant (Kurigram)
res <- read_csv("datasets/multisite_resistance.csv")
res$biotype <- factor(res$biotype, levels = c("S", "MR", "R"))

glimpse(res)

# Always look first: three curves, expected to shift right with resistance.
ggplot(res, aes(dose_g_ai_ha, biomass_pct_control, colour = biotype)) +
  geom_point(alpha = 0.6) +
  scale_x_continuous(trans = "pseudo_log") +
  labs(title = "Raw multi-biotype dose-response data",
       x = "Dose (g a.i./ha)", y = "Biomass (% control)") +
  theme_bw()


# -----------------------------------------------------------------------------
# STEP 1  |  Fit all three curves simultaneously (curveid)
# -----------------------------------------------------------------------------
# The curveid argument fits a SEPARATE curve for each biotype within ONE model.
# This is the correct way to compare curves -- it shares the error structure and
# lets you test differences formally.
model_multi <- drm(biomass_pct_control ~ dose_g_ai_ha,
                   curveid = biotype,
                   data = res,
                   fct = LL.4(names = c("slope", "lower", "upper", "ED50")))

summary(model_multi)
# You now have slope, lower, upper and ED50 for EACH biotype in one output.


# -----------------------------------------------------------------------------
# STEP 2  |  Extract ED50s for every biotype
# -----------------------------------------------------------------------------
ED(model_multi, c(50), interval = "delta")
# You should see ED50 increasing from S -> MR -> R. The size of that increase
# is the resistance story.


# -----------------------------------------------------------------------------
# STEP 3  |  Resistance ratios with significance (EDcomp)
# -----------------------------------------------------------------------------
# The RESISTANCE RATIO is ED50(resistant) / ED50(susceptible). EDcomp() computes
# it AND tests whether it differs significantly from 1 (i.e. real resistance).
EDcomp(model_multi, c(50, 50), interval = "delta")
# Read the output: a ratio with a confidence interval that EXCLUDES 1, and a
# small p-value, is statistical evidence of resistance. A ratio of, say, 2.0
# means the resistant biotype needs twice the dose for the same effect.


# -----------------------------------------------------------------------------
# STEP 4  |  Relative potency across the whole curve
# -----------------------------------------------------------------------------
# Resistance ratios can be computed at any response level, not just ED50.
# Comparing ED10, ED50 and ED90 ratios shows whether resistance is consistent
# across the dose range or changes with the level of control sought.
for (lvl in c(10, 50, 90)) {
  cat("\n--- Resistance ratio at ED", lvl, " ---\n", sep = "")
  print(EDcomp(model_multi, c(lvl, lvl), interval = "delta"))
}
# If the ratio is larger at ED90 than ED50, resistant plants are especially hard
# to kill at high control levels -- an important, practical distinction.


# -----------------------------------------------------------------------------
# STEP 5  |  Do the curves REALLY differ? Pooled vs separate models
# -----------------------------------------------------------------------------
# Justify multi-curve fitting statistically. Fit a single pooled curve (ignoring
# biotype) and compare it to the separate-curves model with an F-test.
model_pooled <- drm(biomass_pct_control ~ dose_g_ai_ha,
                    data = res,
                    fct = LL.4())

anova(model_pooled, model_multi)
# A small p-value means the separate-curves model fits significantly better --
# i.e. the biotypes genuinely differ. This is the formal justification reviewers
# expect before you report separate ED50s.


# -----------------------------------------------------------------------------
# STEP 6  |  A publication-quality multi-curve figure
# -----------------------------------------------------------------------------
# Build a smooth prediction for each biotype and overlay the data.
newdata <- expand.grid(
  dose_g_ai_ha = exp(seq(log(5), log(2560), length.out = 200)),
  biotype = levels(res$biotype))
newdata$pred <- predict(model_multi, newdata = newdata)

pal <- c(S = "#2D6A3E", MR = "#6B4300", R = "#7B0000")

ggplot() +
  geom_point(data = res,
             aes(dose_g_ai_ha, biomass_pct_control, colour = biotype),
             alpha = 0.55, size = 1.8) +
  geom_line(data = newdata,
            aes(dose_g_ai_ha, pred, colour = biotype),
            linewidth = 1) +
  scale_colour_manual(values = pal,
                      labels = c("Susceptible", "Moderately resistant", "Resistant")) +
  scale_x_continuous(trans = "log10") +
  labs(title = "Herbicide dose-response across three biotypes",
       subtitle = "Curves shift right with increasing resistance",
       x = expression(Dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)",
       colour = "Biotype") +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave("figures/module2A_multicurve.png", width = 7.5, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# STEP 7 (advanced)  |  Different model shapes per biotype
# -----------------------------------------------------------------------------
# Sometimes resistant biotypes need a different curve shape. You can compare,
# for each biotype, whether LL.4 or W1.4 (Weibull) fits better via AIC.
for (b in levels(res$biotype)) {
  sub <- subset(res, biotype == b)
  m_ll <- drm(biomass_pct_control ~ dose_g_ai_ha, data = sub, fct = LL.4())
  m_w  <- drm(biomass_pct_control ~ dose_g_ai_ha, data = sub, fct = W1.4())
  cat("Biotype", b, ": LL.4 AIC =", round(AIC(m_ll), 1),
      " | W1.4 AIC =", round(AIC(m_w), 1), "\n")
}


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Report the resistance ratio (R vs S) at ED50 with its 95% CI in one line.
# 2. Fit the multi-curve model with LL.3 instead of LL.4. Does the pooled-vs-
#    separate F-test still favour separate curves?
# 3. Which biotype has the steepest slope, and what does a steep slope mean
#    biologically?
# 4. Add a horizontal line at 50% biomass to the multi-curve figure to show the
#    ED50 crossings visually.
#
# Worked solutions are in the companion guide (PDF and Word).
# =============================================================================
# END OF ADVANCED MODULE 2A
# =============================================================================
