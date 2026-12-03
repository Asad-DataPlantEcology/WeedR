# =============================================================================
# WeedR EXAMPLE 3 — Crop-weed competition & the economic threshold
# Dataset: datasets/competition_trial.csv
# Variable names follow the shared convention (see 00_weedr_setup.R).
# =============================================================================
source("00_weedr_setup.R")

# 1 READ ----------------------------------------------------------------------
dat <- read_csv("datasets/competition_trial.csv")

# 2 INSPECT -------------------------------------------------------------------
glimpse(dat)          # columns incl. weed_density_m2, yield_loss_pct
summary(dat)

# 3 ANALYSE -------------------------------------------------------------------
# Cousens (1985) rectangular-hyperbola yield-loss model, fitted with nls().
#   I = initial slope (% loss per weed/m2 at low density)
#   A = maximum % yield loss (asymptote)
mod <- nls(yield_loss_pct ~ (I * weed_density_m2) / (1 + (I * weed_density_m2) / A),
           data = dat,
           start = list(I = 3, A = 60))
summary(mod)

# 4 EXTRACT -------------------------------------------------------------------
cf <- coef(mod)                       # cf["I"], cf["A"]
# Economic threshold: weed density at which control just pays for itself.
crop_value <- 250; weedfree_yield <- 6.2; control_cost <- 60; control_eff <- 0.90
target <- (control_cost / (crop_value * weedfree_yield * control_eff)) * 100   # % loss
et <- target / (cf["I"] * (1 - target / cf["A"]))
et                                     # economic threshold (plants m-2)

# Prediction data frame (shared name: pred)
pred <- data.frame(x = seq(0, max(dat$weed_density_m2), length.out = 200))
pred$fit <- (cf["I"] * pred$x) / (1 + (cf["I"] * pred$x) / cf["A"])

# 5 PLOT — one layer per line -------------------------------------------------
Fig1 <- ggplot()
Fig1 <- Fig1 + geom_line(data = pred, aes(x = x, y = fit),
                         colour = cols_weedr["dark"], linewidth = 1)
Fig1 <- Fig1 + geom_point(data = dat, aes(x = weed_density_m2, y = yield_loss_pct),
                          colour = cols_weedr["amber"], size = 2, alpha = 0.75)
Fig1 <- Fig1 + geom_vline(xintercept = et, linetype = "dotted", colour = cols_weedr["green"])
Fig1 <- Fig1 + annotate("text", x = et, y = 8, hjust = -0.05, colour = cols_weedr["green"],
                        fontface = "bold", size = 4,
                        label = paste0("Economic threshold ≈ ", round(et, 1), " m^-2"))
Fig1 <- Fig1 + labs(
  x = expression(bold("Weed density (plants m"^-2*")")),
  y = "Yield loss (%)",
  title = "Rice-barnyardgrass competition (Cousens model)")
Fig1 <- Fig1 + theme_weedr()
Fig1

# 6 SAVE ----------------------------------------------------------------------
ggsave("figures/example_3_competition.png", Fig1, width = 7, height = 5, dpi = 300)

# INTERPRET: above the economic threshold, controlling weeds pays for itself.
# Change crop_value / control_cost to your own context and et updates.
