# =============================================================================
# WeedR EXAMPLE 2 — Dose-response: fit a curve & read the ED50
# Dataset: datasets/dose_response_glyphosate.csv
# Variable names follow the shared convention (see 00_weedr_setup.R).
# =============================================================================
source("00_weedr_setup.R")

# 1 READ ----------------------------------------------------------------------
dat <- read_csv("datasets/dose_response_glyphosate.csv")

# 2 INSPECT -------------------------------------------------------------------
glimpse(dat)          # columns incl. dose_g_ai_ha, biomass_pct_control
summary(dat)

# 3 ANALYSE -------------------------------------------------------------------
# Four-parameter log-logistic dose-response (the drc workhorse).
mod <- drm(biomass_pct_control ~ dose_g_ai_ha,
           data = dat,
           fct  = LL.4(names = c("slope", "lower", "upper", "ED50")))
summary(mod)

# 4 EXTRACT -------------------------------------------------------------------
ed <- ED(mod, c(10, 50, 90), interval = "delta")   # effective doses + 95% CI
ed

# Prediction data frame for a smooth curve (shared name: pred; cols x/fit/lo/hi)
pred <- data.frame(x = exp(seq(log(1), log(max(dat$dose_g_ai_ha)), length.out = 200)))
pc   <- predict(mod, newdata = data.frame(dose_g_ai_ha = pred$x), interval = "confidence")
pred$fit <- pc[, 1]; pred$lo <- pc[, 2]; pred$hi <- pc[, 3]

# 5 PLOT — one layer per line -------------------------------------------------
Fig1 <- ggplot()
Fig1 <- Fig1 + geom_ribbon(data = pred, aes(x = x, ymin = lo, ymax = hi),
                           fill = cols_weedr["mid"], alpha = 0.15)
Fig1 <- Fig1 + geom_line(data = pred, aes(x = x, y = fit),
                         colour = cols_weedr["dark"], linewidth = 1)
Fig1 <- Fig1 + geom_point(data = dat, aes(x = dose_g_ai_ha, y = biomass_pct_control),
                          colour = cols_weedr["amber"], size = 2, alpha = 0.75)
Fig1 <- Fig1 + scale_x_log10()
Fig1 <- Fig1 + labs(
  x = expression(bold("Glyphosate dose (g a.i. ha"^-1*", log scale)")),
  y = "Biomass (% of untreated control)",
  title = "Glyphosate dose-response (LL.4)")
Fig1 <- Fig1 + theme_weedr()
Fig1

# 6 SAVE ----------------------------------------------------------------------
ggsave("figures/example_2_dose_response.png", Fig1, width = 7, height = 5, dpi = 300)

# INTERPRET: the ED50 (the "ED50" parameter / ED(mod,50)) is the dose that
# halves biomass. Comparing ED50 between populations is how resistance is
# detected (see Example 5).
