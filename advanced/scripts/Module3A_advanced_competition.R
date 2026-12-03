# =============================================================================
# WeedR ADVANCED  |  Module 3A — Advanced Crop-Weed Competition
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (functions)
#
# WHY THIS SCRIPT EXISTS
#   Core Module 3 fitted one competition curve. Advanced competition work
#   compares competing model forms, quantifies uncertainty properly, and
#   accounts for multi-site or multi-year variation with mixed-effects models.
#   This script covers those, plus bootstrap intervals for the economic
#   threshold and a self-thinning / yield-density perspective.
#
# WHAT YOU WILL BE ABLE TO DO
#   1. Fit and compare competing yield-loss model forms by AIC
#   2. Bootstrap confidence intervals for derived quantities (economic threshold)
#   3. Fit a nonlinear mixed-effects competition model across sites (nlme)
#   4. Predict with proper uncertainty bands
#   5. Produce a publication figure with model and data
#
# WHAT YOU NEED
#   tidyverse, nlme. Uses datasets/competition_trial.csv.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages and data
# -----------------------------------------------------------------------------
# install.packages(c("tidyverse", "nlme"))   # run once
library(tidyverse)
library(nlme)

comp <- read_csv("datasets/competition_trial.csv")
glimpse(comp)


# -----------------------------------------------------------------------------
# STEP 1  |  Compare competing model forms
# -----------------------------------------------------------------------------
# The Cousens rectangular hyperbola is standard, but you should check it against
# alternatives. We fit three and compare by AIC.

# (a) Cousens (1985) rectangular hyperbola
m_cousens <- nls(yield_loss_pct ~ (I * weed_density_m2) /
                                  (1 + (I * weed_density_m2) / A),
                 data = comp, start = list(I = 3, A = 60))

# (b) Simple asymptotic (Michaelis-Menten style)
m_asymp <- nls(yield_loss_pct ~ A * weed_density_m2 / (K + weed_density_m2),
               data = comp, start = list(A = 65, K = 20))

# (c) Three-parameter logistic
m_logis <- nls(yield_loss_pct ~ A / (1 + exp(-b * (weed_density_m2 - c))),
               data = comp, start = list(A = 65, b = 0.1, c = 10))

AIC(m_cousens, m_asymp, m_logis)
# Lower AIC = better. The Cousens model usually wins for additive-series data,
# but checking makes your model choice defensible rather than assumed.


# -----------------------------------------------------------------------------
# STEP 2  |  Proper uncertainty: profiled CIs and residual diagnostics
# -----------------------------------------------------------------------------
summary(m_cousens)
confint(m_cousens)          # profile-likelihood CIs for I and A

# Diagnostic: residuals vs fitted should be patternless.
comp$fit <- predict(m_cousens)
comp$res <- residuals(m_cousens)
ggplot(comp, aes(fit, res)) +
  geom_point(alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Residual diagnostics (Cousens model)",
       x = "Fitted yield loss (%)", y = "Residual") +
  theme_bw()


# -----------------------------------------------------------------------------
# STEP 3  |  Bootstrap CI for the economic threshold
# -----------------------------------------------------------------------------
# A point estimate of the economic threshold hides its uncertainty. Bootstrap it:
# resample the data, refit, recompute the threshold, repeat, then take quantiles.
econ_threshold <- function(I, A, crop_value, weedfree_yield, cost, eff) {
  target <- (cost / (crop_value * weedfree_yield * eff)) * 100
  if (target >= A) return(NA_real_)
  target / (I * (1 - target / A))
}

set.seed(2026)
boot <- replicate(1000, {
  d <- comp[sample(nrow(comp), replace = TRUE), ]
  m <- tryCatch(nls(yield_loss_pct ~ (I * weed_density_m2) /
                                     (1 + (I * weed_density_m2) / A),
                    data = d, start = list(I = 3, A = 60)),
                error = function(e) NULL)
  if (is.null(m)) return(NA_real_)
  co <- coef(m)
  econ_threshold(co["I"], co["A"],
                 crop_value = 250, weedfree_yield = 6.2,
                 cost = 60, eff = 0.90)
})
quantile(boot, c(0.025, 0.5, 0.975), na.rm = TRUE)
# Report the median as the estimate and the 2.5-97.5% range as the 95% interval.
# This is the honest way to advise a threshold: "about X, but plausibly A to B".


# -----------------------------------------------------------------------------
# STEP 4  |  Nonlinear mixed-effects model across sites (nlme)
# -----------------------------------------------------------------------------
# When you have several sites or years, a mixed model fits ONE relationship while
# letting parameters vary by site (random effects). We simulate a site label here
# to demonstrate; in practice use your real site column.
set.seed(1)
comp$site <- factor(rep(c("S1", "S2", "S3", "S4"), length.out = nrow(comp)))

# nlme needs starting values and a grouping structure. We let A (maximum loss)
# vary randomly by site, keeping I fixed.
m_nlme <- nlme(yield_loss_pct ~ (I * weed_density_m2) /
                                (1 + (I * weed_density_m2) / A),
               data = comp,
               fixed = I + A ~ 1,
               random = A ~ 1 | site,
               start = c(I = 3, A = 60))
summary(m_nlme)
# The fixed effects are the overall I and A; the random effect tells you how much
# the maximum yield loss varies between sites -- crucial for regional advice.


# -----------------------------------------------------------------------------
# STEP 5  |  Publication figure with fitted curve and threshold
# -----------------------------------------------------------------------------
co <- coef(m_cousens); I_ <- co["I"]; A_ <- co["A"]
et <- econ_threshold(I_, A_, 250, 6.2, 60, 0.90)
grid <- tibble(weed_density_m2 = seq(0, max(comp$weed_density_m2), length.out = 300))
grid$pred <- (I_ * grid$weed_density_m2) / (1 + (I_ * grid$weed_density_m2) / A_)

ggplot() +
  geom_line(data = grid, aes(weed_density_m2, pred),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = comp, aes(weed_density_m2, yield_loss_pct),
             colour = "#6B4300", alpha = 0.7, size = 2) +
  geom_vline(xintercept = et, linetype = "dotted", colour = "#2D6A3E") +
  annotate("text", x = et, y = 30, hjust = -0.05, colour = "#2D6A3E",
           size = 3.3, fontface = "bold",
           label = paste0("Econ. threshold \u2248 ", round(et, 1), " m^-2")) +
  labs(title = "Rice-barnyardgrass competition (advanced)",
       subtitle = "Cousens model with bootstrap-validated economic threshold",
       x = expression(Weed~density~(plants~m^-2)),
       y = "Yield loss (%)") +
  theme_bw()

ggsave("figures/module3A_competition_advanced.png", width = 7.5, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Which of the three model forms had the lowest AIC in your run?
# 2. Re-run the bootstrap with a higher control cost (90). How does the threshold
#    interval shift?
# 3. In the nlme model, which site has the highest fitted maximum yield loss?
# 4. Add a 95% bootstrap band around the fitted curve in the final figure.
#
# Worked solutions are in the companion guide (PDF and Word).
# =============================================================================
# END OF ADVANCED MODULE 3A
# =============================================================================
