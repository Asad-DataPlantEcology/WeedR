# =============================================================================
# WeedR  |  scripts/resistance_sim.R
# Reusable functions for herbicide-resistance seedbank simulation
# -----------------------------------------------------------------------------
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: MIT (see LICENSE-MIT.txt)
#
# A transparent, fully auditable weed seedbank simulation that models how
# herbicide resistance evolves under repeated selection. No black boxes:
# every demographic step is written out in plain R. Source with:
#     source("scripts/resistance_sim.R")
# Requires: base R only.
# =============================================================================

# -----------------------------------------------------------------------------
# simulate_resistance()
# Simulate the evolution of herbicide resistance in a weed population over a
# number of years of repeated herbicide use.
#
# The model tracks the frequency of a resistance allele in the seedbank and
# the total seedbank size. Each year: germination -> herbicide selection ->
# survival and reproduction -> seed return -> seedbank carryover.
#
# Arguments:
#   years            number of seasons to simulate (default 20)
#   init_freq        initial frequency of the resistance (R) allele (default 0.001)
#   init_seedbank    initial seedbank size, seeds/m2 (default 10000)
#   germination      proportion of seedbank that germinates each year (default 0.4)
#   seed_return      seeds produced per surviving plant (default 80)
#   surv_susceptible survival of susceptible plants under spray (default 0.05)
#   surv_resistant   survival of resistant plants under spray (default 0.95)
#   spray            logical vector length `years`, or single TRUE/FALSE;
#                    whether herbicide is applied each year (default TRUE)
#   seed_mortality   annual seedbank mortality of non-germinated seeds (default 0.2)
#
# Returns: a data frame with one row per year and columns:
#   year, seedbank, R_freq, plants_emerged, plants_survived
# -----------------------------------------------------------------------------
simulate_resistance <- function(years = 20,
                                init_freq = 0.001,
                                init_seedbank = 10000,
                                germination = 0.4,
                                seed_return = 80,
                                surv_susceptible = 0.05,
                                surv_resistant = 0.95,
                                spray = TRUE,
                                seed_mortality = 0.2) {

  # allow a single spray value to apply to all years
  if (length(spray) == 1) spray <- rep(spray, years)
  if (length(spray) != years) stop("`spray` must be length 1 or `years`.")

  # storage
  out <- data.frame(year = integer(years),
                    seedbank = numeric(years),
                    R_freq = numeric(years),
                    plants_emerged = numeric(years),
                    plants_survived = numeric(years))

  seedbank <- init_seedbank
  R_freq   <- init_freq

  for (yr in seq_len(years)) {
    # 1. Germination
    emerged <- seedbank * germination
    emerged_R <- emerged * R_freq
    emerged_S <- emerged * (1 - R_freq)

    # 2. Herbicide selection (or not, if no spray this year)
    if (spray[yr]) {
      surv_R <- emerged_R * surv_resistant
      surv_S <- emerged_S * surv_susceptible
    } else {
      surv_R <- emerged_R
      surv_S <- emerged_S
    }
    survived <- surv_R + surv_S

    # 3. Reproduction -> new seeds, with resistance frequency among survivors
    new_R_freq_in_survivors <- if (survived > 0) surv_R / survived else R_freq
    new_seeds <- survived * seed_return

    # 4. Seedbank carryover: non-germinated seeds minus mortality, plus new seeds
    carryover <- seedbank * (1 - germination) * (1 - seed_mortality)
    # blended resistance frequency in the new seedbank
    carry_R <- carryover * R_freq
    new_R   <- new_seeds * new_R_freq_in_survivors
    seedbank_next <- carryover + new_seeds
    R_freq_next <- if (seedbank_next > 0) (carry_R + new_R) / seedbank_next else R_freq

    # record
    out$year[yr]            <- yr
    out$seedbank[yr]        <- seedbank
    out$R_freq[yr]          <- R_freq
    out$plants_emerged[yr]  <- emerged
    out$plants_survived[yr] <- survived

    # advance
    seedbank <- seedbank_next
    R_freq   <- R_freq_next
  }

  out
}

# -----------------------------------------------------------------------------
# compare_strategies()
# Run two management scenarios side by side and return a combined data frame
# for easy plotting: e.g. spray-every-year vs. rotate (spray alternate years).
#
# Arguments:
#   years   number of seasons (default 20)
#   ...     passed through to simulate_resistance() for shared parameters
#
# Returns: a long data frame with a `strategy` column.
# -----------------------------------------------------------------------------
compare_strategies <- function(years = 20, ...) {
  every_year <- simulate_resistance(years = years, spray = TRUE, ...)
  every_year$strategy <- "Spray every year"

  alternate <- rep(c(TRUE, FALSE), length.out = years)
  rotated <- simulate_resistance(years = years, spray = alternate, ...)
  rotated$strategy <- "Rotate (alternate years)"

  rbind(every_year, rotated)
}
