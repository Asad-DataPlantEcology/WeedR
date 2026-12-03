# =============================================================================
# WeedR ADVANCED  |  Module 4A — Advanced Herbicide-Resistance Modelling
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (functions)
#
# WHY THIS SCRIPT EXISTS
#   Core Module 4 ran a single deterministic simulation. Real resistance
#   forecasting must handle uncertainty (stochastic runs), explore the parameter
#   space (sensitivity analysis), model two herbicides (mixtures vs rotations),
#   and summarise many runs into decision-ready statistics. This script does all
#   of that with transparent, auditable R.
#
# WHAT YOU WILL BE ABLE TO DO
#   1. Run STOCHASTIC simulations and summarise the distribution of outcomes
#   2. Do a full SENSITIVITY analysis across parameter grids
#   3. Model TWO herbicides: rotation vs mixture vs sequence
#   4. Compute decision statistics (years-to-failure, probability of failure)
#   5. Visualise uncertainty with ribbons and multi-strategy comparisons
#
# WHAT YOU NEED
#   tidyverse. Simulation engine is defined inline (base R), fully transparent.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages
# -----------------------------------------------------------------------------
# install.packages("tidyverse")   # run once
library(tidyverse)


# -----------------------------------------------------------------------------
# STEP 1  |  A stochastic single-herbicide simulation
# -----------------------------------------------------------------------------
# The deterministic model gives one trajectory. Reality is variable: survival,
# seed set and germination fluctuate. We add randomness so each run differs, then
# run MANY runs to see the distribution of possible futures.
simulate_stochastic <- function(years = 25, init_freq = 0.001,
                                 init_seedbank = 10000, germination = 0.4,
                                 seed_return = 80, surv_S = 0.05, surv_R = 0.95,
                                 spray = TRUE, seed_mortality = 0.2,
                                 noise = 0.15) {
  if (length(spray) == 1) spray <- rep(spray, years)
  R <- init_freq; sb <- init_seedbank; out <- numeric(years)
  for (yr in seq_len(years)) {
    # stochastic germination and survival (lognormal multiplicative noise)
    g  <- germination * rlnorm(1, 0, noise)
    g  <- min(max(g, 0), 1)
    em <- sb * g
    eR <- em * R; eS <- em * (1 - R)
    sR <- if (spray[yr]) eR * surv_R * rlnorm(1, 0, noise) else eR
    sS <- if (spray[yr]) eS * surv_S * rlnorm(1, 0, noise) else eS
    surv <- sR + sS
    nf <- if (surv > 0) sR / surv else R
    new_seeds <- surv * seed_return
    carry <- sb * (1 - g) * (1 - seed_mortality)
    sb_next <- carry + new_seeds
    R <- if (sb_next > 0) (carry * R + new_seeds * nf) / sb_next else R
    sb <- sb_next
    out[yr] <- R
  }
  out
}

# Run 200 stochastic replicates of spray-every-year:
set.seed(2026)
n_runs <- 200
runs <- replicate(n_runs, simulate_stochastic(spray = TRUE))
# runs is a 25 x 200 matrix: rows = years, cols = replicate runs.

# Summarise the distribution across runs, per year:
stoch_summary <- tibble(
  year   = 1:25,
  median = apply(runs, 1, median),
  lower  = apply(runs, 1, quantile, 0.1),
  upper  = apply(runs, 1, quantile, 0.9)
)

ggplot(stoch_summary, aes(year)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#7B0000", alpha = 0.18) +
  geom_line(aes(y = median), colour = "#7B0000", linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Stochastic resistance forecast (200 runs)",
       subtitle = "Line = median; band = 10th-90th percentile of outcomes",
       x = "Year", y = "Resistance allele frequency") +
  theme_bw()
ggsave("figures/module4A_stochastic.png", width = 7.5, height = 5, dpi = 300)
# The band shows the RANGE of plausible futures -- far more honest than a single
# line, and the right basis for risk-based advice.


# -----------------------------------------------------------------------------
# STEP 2  |  Decision statistics from the runs
# -----------------------------------------------------------------------------
# Managers want numbers, not curves. From the 200 runs, compute:
#   - probability resistance exceeds 20% by year 10
#   - median year resistance first exceeds 20% (the "useful life")
year_exceed <- apply(runs, 2, function(traj) {
  hit <- which(traj >= 0.20)
  if (length(hit) == 0) NA_integer_ else min(hit)
})
cat("P(resistance > 20% by year 10):",
    round(mean(year_exceed <= 10, na.rm = TRUE), 2), "\n")
cat("Median useful life (years to 20%):",
    median(year_exceed, na.rm = TRUE), "\n")


# -----------------------------------------------------------------------------
# STEP 3  |  Sensitivity analysis across a parameter grid
# -----------------------------------------------------------------------------
# Which assumptions matter most? Sweep initial frequency and resistant survival,
# recording years-to-20% for each combination (deterministic core for speed).
simulate_det <- function(years = 30, init_freq = 0.001, germination = 0.4,
                         seed_return = 80, surv_S = 0.05, surv_R = 0.95,
                         spray = TRUE, seed_mortality = 0.2) {
  if (length(spray) == 1) spray <- rep(spray, years)
  R <- init_freq; sb <- 10000; out <- numeric(years)
  for (yr in seq_len(years)) {
    em <- sb * germination; eR <- em * R; eS <- em * (1 - R)
    sR <- if (spray[yr]) eR * surv_R else eR
    sS <- if (spray[yr]) eS * surv_S else eS
    surv <- sR + sS; nf <- if (surv > 0) sR / surv else R
    ns <- surv * seed_return; carry <- sb * (1 - germination) * (1 - seed_mortality)
    sbn <- carry + ns; R <- if (sbn > 0) (carry * R + ns * nf) / sbn else R
    sb <- sbn; out[yr] <- R
  }
  out
}

grid <- expand_grid(
  init_freq = c(0.0001, 0.001, 0.01),
  surv_R    = c(0.80, 0.90, 0.99)
) |>
  mutate(years_to_20 = map2_dbl(init_freq, surv_R, ~ {
    traj <- simulate_det(init_freq = .x, surv_R = .y, spray = TRUE)
    hit <- which(traj >= 0.20); if (length(hit) == 0) NA_real_ else min(hit)
  }))
grid

# Heatmap of the sensitivity surface:
ggplot(grid, aes(factor(init_freq), factor(surv_R), fill = years_to_20)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = years_to_20), colour = "white", fontface = "bold") +
  scale_fill_viridis_c(direction = -1) +
  labs(title = "Sensitivity: years until resistance reaches 20%",
       x = "Initial resistance frequency", y = "Resistant survival",
       fill = "Years") +
  theme_bw()
ggsave("figures/module4A_sensitivity.png", width = 7.5, height = 5, dpi = 300)
# Read it: the fastest failure (top-right) is high starting frequency + high
# resistant survival. This tells you which levers matter most for management.


# -----------------------------------------------------------------------------
# STEP 4  |  Two herbicides: rotation vs mixture vs sequence
# -----------------------------------------------------------------------------
# Model two independent resistance alleles (A and B). A plant survives a mixture
# only if resistant to BOTH -- the key to why mixtures are durable.
simulate_two <- function(years = 30, fA = 0.001, fB = 0.001,
                         strategy = c("mixture", "rotation", "A_only"),
                         surv_S = 0.05, surv_R = 0.95, germ = 0.4,
                         seed_return = 80, seed_mort = 0.2) {
  strategy <- match.arg(strategy)
  RA <- fA; RB <- fB; sb <- 10000; outA <- numeric(years); outB <- numeric(years)
  for (yr in seq_len(years)) {
    useA <- switch(strategy, mixture = TRUE, rotation = (yr %% 2 == 1), A_only = TRUE)
    useB <- switch(strategy, mixture = TRUE, rotation = (yr %% 2 == 0), A_only = FALSE)
    em <- sb * germ
    # survival to herbicide A depends on allele A; likewise B; mixture needs both
    survA <- if (useA) (RA * surv_R + (1 - RA) * surv_S) else 1
    survB <- if (useB) (RB * surv_R + (1 - RB) * surv_S) else 1
    overall_surv <- survA * survB
    survivors <- em * overall_surv
    # selection nudges each allele frequency upward when its herbicide is used
    if (useA) RA <- min(1, RA * surv_R / survA)
    if (useB) RB <- min(1, RB * surv_R / survB)
    ns <- survivors * seed_return
    carry <- sb * (1 - germ) * (1 - seed_mort)
    sb <- carry + ns
    outA[yr] <- RA; outB[yr] <- RB
  }
  tibble(year = 1:years, freqA = outA, freqB = outB, strategy = strategy)
}

two <- bind_rows(
  simulate_two(strategy = "A_only"),
  simulate_two(strategy = "rotation"),
  simulate_two(strategy = "mixture")
)

ggplot(two, aes(year, freqA, colour = strategy)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c(A_only = "#7B0000",
                                 rotation = "#6B4300",
                                 mixture = "#2D6A3E"),
                      labels = c("A only", "Rotation A/B", "Mixture A+B")) +
  labs(title = "Resistance to herbicide A under three strategies",
       subtitle = "Mixtures delay resistance most by requiring double resistance",
       x = "Year", y = "Resistance frequency (allele A)", colour = "Strategy") +
  theme_bw() + theme(legend.position = "bottom")
ggsave("figures/module4A_two_herbicides.png", width = 7.5, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. From the stochastic runs, what is the probability resistance exceeds 50% by
#    year 15?
# 2. In the sensitivity grid, which single factor changes years-to-20% most?
# 3. Extend simulate_two() with a "sequence" strategy (all A for 5 years, then
#    all B). How does it compare to rotation?
# 4. Add a fitness cost so resistant survival drops in years the matching
#    herbicide is NOT used, and see how it changes the mixture advantage.
#
# Worked solutions are in the companion guide (PDF and Word).
# =============================================================================
# END OF ADVANCED MODULE 4A
# =============================================================================
