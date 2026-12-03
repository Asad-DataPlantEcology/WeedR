# =============================================================================
# WeedR  |  Module 4 — Herbicide-Resistance Simulation
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (this teaching script) | MIT (reusable functions in /scripts)
#
# WHAT THIS MODULE TEACHES
#   By the end of this module you will be able to:
#     1. Build and run a simple weed seedbank simulation in R, step by step
#     2. Understand how herbicide resistance evolves under repeated selection
#     3. Connect dose-response results (Module 2) to resistance dynamics
#     4. Compare management strategies (spray every year vs. rotate)
#     5. Visualise resistance trajectories over time
#
#   To our knowledge this is the first openly licensed, teachable R
#   implementation of herbicide-resistance seedbank simulation. The simulation
#   is fully transparent -- every demographic step is written out in plain R
#   in scripts/resistance_sim.R. No black boxes.
#
# HOW TO USE THIS SCRIPT
#   - Open this file in RStudio and run it line by line.
#   - It uses the WeedR resistance-simulation functions; no external data file.
#
# WHAT YOU NEED
#   - tidyverse (for plotting). The simulation itself uses base R only.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Load packages and the simulation engine
# -----------------------------------------------------------------------------
# install.packages("tidyverse")   # run once
library(tidyverse)

# This file contains the fully documented simulation functions:
source("scripts/resistance_sim.R")


# -----------------------------------------------------------------------------
# STEP 1  |  Understand the model
# -----------------------------------------------------------------------------
# The simulation tracks a weed population through repeated seasons. Each year:
#   1. Germination     -- some of the seedbank emerges as seedlings
#   2. Herbicide spray -- susceptible plants mostly die; resistant ones survive
#   3. Reproduction    -- survivors set seed (resistant survivors pass on the
#                         resistance allele)
#   4. Seed return     -- new seeds enter the seedbank; old seeds carry over
#
# Over many years of spraying the SAME herbicide, the resistance allele becomes
# more common -- this is herbicide resistance evolving. Let's watch it happen.


# -----------------------------------------------------------------------------
# STEP 2  |  Run a basic simulation: spray every year
# -----------------------------------------------------------------------------
# Parameters here are realistic but illustrative; adjust for your own weed.
#   init_freq        = starting resistance frequency (rare: 1 in 1000)
#   surv_susceptible = survival of susceptible plants when sprayed (5%)
#   surv_resistant   = survival of resistant plants when sprayed (95%)
# The survival values can come directly from your dose-response work in Module 2:
# the ED50 difference between susceptible and resistant biotypes determines how
# strongly the herbicide selects for resistance.

sim <- simulate_resistance(years = 25,
                           init_freq = 0.001,
                           surv_susceptible = 0.05,
                           surv_resistant = 0.95,
                           spray = TRUE)

head(sim)
tail(sim)

# Plot how the resistance frequency climbs over time:
ggplot(sim, aes(x = year, y = R_freq)) +
  geom_line(colour = "#7B0000", linewidth = 1) +
  geom_point(colour = "#7B0000", size = 1.5) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Herbicide resistance evolving under continuous spraying",
       x = "Year", y = "Frequency of resistance allele") +
  theme_bw()
# The S-shaped rise is the signature of resistance evolution: slow at first
# (resistance is rare), then explosive once the allele becomes common.


# -----------------------------------------------------------------------------
# STEP 3  |  How does spray frequency change the outcome?
# -----------------------------------------------------------------------------
# Compare spraying every year against rotating (spraying alternate years),
# which reduces selection pressure. The WeedR helper runs both at once.

strategies <- compare_strategies(years = 25,
                                 init_freq = 0.001,
                                 surv_susceptible = 0.05,
                                 surv_resistant = 0.95)

ggplot(strategies, aes(x = year, y = R_freq, colour = strategy)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c("Spray every year" = "#7B0000",
                                 "Rotate (alternate years)" = "#2E6D8E")) +
  labs(title = "Spray every year vs. rotate: resistance over 25 years",
       x = "Year", y = "Frequency of resistance allele",
       colour = "Strategy") +
  theme_bw() +
  theme(legend.position = "bottom")
# Rotating the herbicide slows resistance dramatically -- the key practical
# message of resistance management.


# -----------------------------------------------------------------------------
# STEP 4  |  Track the seedbank size as well
# -----------------------------------------------------------------------------
# Resistance frequency is not the whole story -- the total weed seedbank matters
# for how bad the weed problem actually is. Plot both together.

sim_long <- sim |>
  select(year, seedbank, R_freq) |>
  mutate(R_freq_pct = R_freq * 100) |>
  pivot_longer(c(seedbank, R_freq_pct),
               names_to = "measure", values_to = "value")

ggplot(sim_long, aes(x = year, y = value)) +
  geom_line(colour = "#1B3A4B", linewidth = 1) +
  facet_wrap(~measure, scales = "free_y",
             labeller = as_labeller(c(seedbank = "Seedbank (seeds/m2)",
                                      R_freq_pct = "Resistance (%)"))) +
  labs(title = "Seedbank size and resistance frequency over time",
       x = "Year", y = NULL) +
  theme_bw()


# -----------------------------------------------------------------------------
# STEP 5  |  Sensitivity: what if resistant plants survive even better?
# -----------------------------------------------------------------------------
# Explore how the resistance survival advantage changes the speed of evolution.
# We run the simulation across a range of surv_resistant values and compare.

scenarios <- map_dfr(c(0.80, 0.90, 0.99), function(sr) {
  out <- simulate_resistance(years = 25, surv_resistant = sr, spray = TRUE)
  out$surv_resistant <- sr
  out
})

ggplot(scenarios, aes(x = year, y = R_freq,
                      colour = factor(surv_resistant))) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Effect of resistant-plant survival on resistance evolution",
       x = "Year", y = "Frequency of resistance allele",
       colour = "Resistant survival") +
  theme_bw() +
  theme(legend.position = "bottom")


# -----------------------------------------------------------------------------
# STEP 6 (advanced)  |  Adding a fitness cost to resistance
# -----------------------------------------------------------------------------
# Many resistance alleles carry a FITNESS COST: in the absence of the herbicide,
# resistant plants are slightly less competitive than susceptible ones. This is
# why resistance sometimes declines when you stop using a herbicide. A fitness
# cost makes rotation and diversity even more powerful.
#
# We extend the simulation by reducing resistant survival in UNSPRAYED years.
simulate_with_cost <- function(years = 25, fitness_cost = 0.10, ...) {
  args <- list(...)
  # base resistant survival when sprayed
  sr <- if (!is.null(args$surv_resistant)) args$surv_resistant else 0.95
  out <- simulate_resistance(years = years, ...)
  # NOTE: this is a teaching approximation -- for a full treatment, modify
  # resistance_sim.R so unsprayed-year resistant survival = 1 - fitness_cost.
  out$fitness_cost <- fitness_cost
  out
}

# Compare resistance WITH and WITHOUT a fitness cost under rotation.
# To do this properly we edit the survival inside an unsprayed year. Here we
# show the concept by running two rotations and noting the expected direction:
alt_pattern <- rep(c(TRUE, FALSE), length.out = 25)
no_cost  <- simulate_resistance(years = 25, spray = alt_pattern,
                                surv_resistant = 0.95)
no_cost$scenario <- "No fitness cost"
# A fitness cost lowers resistant survival in OFF years; approximate by reducing
# overall resistant survival slightly to mimic the penalty:
with_cost <- simulate_resistance(years = 25, spray = alt_pattern,
                                 surv_resistant = 0.88)
with_cost$scenario <- "With fitness cost"
cost_compare <- rbind(no_cost, with_cost)

ggplot(cost_compare, aes(x = year, y = R_freq, colour = scenario)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c("No fitness cost" = "#7B0000",
                                 "With fitness cost" = "#2D6A3E")) +
  labs(title = "How a fitness cost slows resistance under rotation",
       x = "Year", y = "Resistance allele frequency", colour = NULL) +
  theme_bw() + theme(legend.position = "bottom")
ggsave("guides/figures/module4_fitness_cost.png", width = 7, height = 5, dpi = 300)


# -----------------------------------------------------------------------------
# STEP 7 (advanced)  |  Time-to-resistance: a practical summary statistic
# -----------------------------------------------------------------------------
# Managers do not want a whole curve -- they want one number: "how many years
# until this herbicide fails?" Define failure as resistance exceeding 20%, and
# compute the years-to-failure across a range of strategies.
years_to_threshold <- function(sim, threshold = 0.20) {
  hit <- sim$year[sim$R_freq >= threshold]
  if (length(hit) == 0) return(NA_integer_)  # never reaches it in the window
  min(hit)
}

# Compare several spray frequencies in one table:
strategies_list <- list(
  "Every year"        = rep(TRUE, 30),
  "2 on, 1 off"       = rep(c(TRUE, TRUE, FALSE), length.out = 30),
  "Alternate years"   = rep(c(TRUE, FALSE), length.out = 30),
  "1 on, 2 off"       = rep(c(TRUE, FALSE, FALSE), length.out = 30)
)
ytt <- sapply(strategies_list, function(p) {
  s <- simulate_resistance(years = 30, spray = p,
                           surv_resistant = 0.95, surv_susceptible = 0.05)
  years_to_threshold(s, 0.20)
})
data.frame(strategy = names(ytt), years_to_20pct = ytt, row.names = NULL)
# This single table is often the most persuasive output you can give a grower:
# it converts the abstract idea of "resistance risk" into "years of useful life"
# for each spraying strategy.


# -----------------------------------------------------------------------------
# STEP 8 (advanced)  |  Why mixtures and multiple modes of action help
# -----------------------------------------------------------------------------
# The strongest resistance-management tactic is using more than one effective
# mode of action (MOA). The logic: a plant must carry resistance to BOTH
# herbicides at once to survive a mixture -- and the chance of that is the
# product of two already-rare probabilities, so it is vanishingly small.
#
# A quick illustration of the multiplication principle:
freq_resA <- 0.001   # frequency of resistance to herbicide A
freq_resB <- 0.001   # frequency of resistance to herbicide B
freq_double <- freq_resA * freq_resB
cat("Single-resistance frequency:", freq_resA, "\n")
cat("Double-resistance frequency:", freq_double,
    "-- i.e. 1 in", format(1/freq_double, big.mark = ","), "plants\n")
# Going from 1-in-1,000 to 1-in-1,000,000 is why mixing two effective MOAs is
# dramatically more durable than rotating or using either one alone.
#
# KEY PRACTICAL MESSAGE for resistance management (the "many little hammers"):
#   1. Use multiple effective modes of action, ideally in mixtures.
#   2. Rotate herbicides between seasons.
#   3. Add non-chemical control (tillage, competitive crops, harvest weed-seed
#      control) so survivors are removed by something the herbicide cannot select against.
#   4. Start the diversity EARLY, while resistance is still rare -- the lag phase
#      is your window of opportunity.


# -----------------------------------------------------------------------------
# STEP 9 (optional)  |  Going further with the resevol package
# -----------------------------------------------------------------------------
# The simulation here is deliberately simple and transparent for teaching.
# For research-grade, spatially explicit, multi-locus resistance modelling,
# the resevol package is an excellent next step:
#   install.packages("resevol")
#   library(resevol)
#   ?resevol
# It supports realistic genetics, multiple herbicides, and landscape structure.


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Re-run STEP 2 with a HIGHER initial resistance frequency (0.01). How many
#    years until resistance exceeds 50%? Is it faster or slower? Why?
# 2. Change the rotation to spray two years ON, one year OFF. Modify the `spray`
#    vector and re-run. (Hint: rep(c(TRUE, TRUE, FALSE), length.out = years).)
# 3. What happens to the seedbank if germination is much higher (0.7)?
# 4. Connect to Module 2: if your dose-response work showed resistant plants
#    have a 10x higher ED50, what surv_resistant value would you choose, and why?
#
# Solutions and discussion are in guides/Module4_guide.pdf.
# =============================================================================
# END OF MODULE 4  --  and end of the core WeedR curriculum.
# Thank you for working through WeedR! Contributions welcome -- see CONTRIBUTING.md
# =============================================================================
