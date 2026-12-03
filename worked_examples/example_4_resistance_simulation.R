# =============================================================================
# WeedR EXAMPLE 4 — Herbicide-resistance simulation (spray vs rotate)
# No dataset needed — a transparent seedbank model.
# Variable names follow the shared convention (see 00_weedr_setup.R).
# =============================================================================
source("00_weedr_setup.R")

# 3 ANALYSE -------------------------------------------------------------------
# A small, transparent one-locus seedbank model. Each year: germinate, (maybe)
# spray, let survivors set seed, carry the seedbank over. Returns a data frame.
simulate_resistance <- function(years = 25, init_freq = 0.001, seedbank = 10000,
                                germ = 0.4, seed_return = 80, seed_mort = 0.2,
                                surv_S = 0.05, surv_R = 0.95, spray = TRUE) {
  if (length(spray) == 1) spray <- rep(spray, years)
  R <- init_freq; sb <- seedbank; out <- numeric(years)
  for (yr in seq_len(years)) {
    em  <- sb * germ                      # seedlings emerge
    eR  <- em * R; eS <- em * (1 - R)     # resistant / susceptible seedlings
    sR  <- if (spray[yr]) eR * surv_R else eR
    sS  <- if (spray[yr]) eS * surv_S else eS
    surv   <- sR + sS
    newfrq <- if (surv > 0) sR / surv else R
    seeds  <- surv * seed_return
    carry  <- sb * (1 - germ) * (1 - seed_mort)
    sb     <- carry + seeds
    R      <- if (sb > 0) (carry * R + seeds * newfrq) / sb else R
    out[yr] <- R
  }
  tibble(year = seq_len(years), R_freq = out)
}

# 4 EXTRACT -------------------------------------------------------------------
# Build ONE tidy data frame (shared name: sim) holding both strategies.
sim <- bind_rows(
  simulate_resistance(spray = TRUE) |>
    mutate(strategy = "Spray every year"),
  simulate_resistance(spray = rep(c(TRUE, FALSE), length.out = 25)) |>
    mutate(strategy = "Rotate (alternate years)")
)
sim

# 5 PLOT — one layer per line -------------------------------------------------
Fig1 <- ggplot(sim, aes(x = year, y = R_freq, colour = strategy))
Fig1 <- Fig1 + geom_line(linewidth = 1.1)
Fig1 <- Fig1 + geom_point(size = 1.6)
Fig1 <- Fig1 + scale_y_continuous(labels = scales::percent)
Fig1 <- Fig1 + scale_colour_manual(values = unname(cols_weedr[c("red","mid")]))
Fig1 <- Fig1 + labs(
  x = "Year",
  y = "Resistance allele frequency",
  title = "Resistance over 25 years: spray vs rotate",
  colour = "Strategy")
Fig1 <- Fig1 + theme_weedr()
Fig1

# 6 SAVE ----------------------------------------------------------------------
ggsave("figures/example_4_resistance_simulation.png", Fig1, width = 7, height = 5, dpi = 300)

# INTERPRET: rotating the herbicide delays the rise of resistance. Diversity
# buys time; the survival values come from dose-response work (Examples 2 & 5).
