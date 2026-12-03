# =============================================================================
# WeedR  |  scripts/competition_helpers.R
# Reusable helper functions for crop-weed competition analysis
# -----------------------------------------------------------------------------
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: MIT (see LICENSE-MIT.txt)
#
# Functions for fitting the Cousens (1985) rectangular-hyperbola yield-loss
# model and estimating economic thresholds. Source with:
#     source("scripts/competition_helpers.R")
# Requires: stats (base R). ggplot2 optional for plotting.
# =============================================================================

# -----------------------------------------------------------------------------
# fit_yield_loss()
# Fit the Cousens (1985) rectangular-hyperbola yield-loss model:
#
#       YL = (I * D) / (1 + (I * D) / A)
#
# where YL = percentage yield loss, D = weed density, I = initial slope
# (percent loss per weed per m2 at low density), A = maximum percent loss.
#
# Arguments:
#   data          a data frame
#   yield_loss    name of the yield-loss column (string), e.g. "yield_loss_pct"
#   density       name of the weed-density column (string), e.g. "weed_density_m2"
#   start_I       starting value for I (default 3)
#   start_A       starting value for A (default 60)
#
# Returns: a fitted nls model object.
# -----------------------------------------------------------------------------
fit_yield_loss <- function(data, yield_loss, density,
                           start_I = 3, start_A = 60) {
  yl <- data[[yield_loss]]
  d  <- data[[density]]
  df <- data.frame(yl = yl, d = d)
  stats::nls(yl ~ (I * d) / (1 + (I * d) / A),
             data = df,
             start = list(I = start_I, A = start_A))
}

# -----------------------------------------------------------------------------
# economic_threshold()
# Estimate the economic threshold weed density: the weed density at which the
# value of yield loss equals the cost of control.
#
# Arguments:
#   model         a fitted yield-loss nls model (from fit_yield_loss)
#   crop_value    crop price per tonne (currency per t)
#   weedfree_yield weed-free yield (t/ha)
#   control_cost  cost of weed control per hectare (same currency)
#   control_eff   proportional control efficacy (0-1, default 0.95)
#
# Returns: the economic threshold weed density (plants/m2).
# -----------------------------------------------------------------------------
economic_threshold <- function(model, crop_value, weedfree_yield,
                               control_cost, control_eff = 0.95) {
  co <- stats::coef(model)
  I <- co[["I"]]; A <- co[["A"]]
  # Yield loss value per unit density at low density approx = I (%/weed)
  # Solve density where value of saved yield == control cost.
  # value saved (per ha) = crop_value * weedfree_yield * (YL/100) * control_eff
  # Set equal to control_cost and solve for density via the YL function.
  target_YL <- (control_cost / (crop_value * weedfree_yield * control_eff)) * 100
  if (target_YL >= A) {
    warning("Control cost exceeds maximum recoverable yield loss; no threshold.")
    return(NA_real_)
  }
  # invert YL = (I*D)/(1 + (I*D)/A)  ->  D = target_YL / (I * (1 - target_YL/A))
  D <- target_YL / (I * (1 - target_YL / A))
  unname(D)
}

# -----------------------------------------------------------------------------
# predict_yield_loss_curve()
# Generate a smooth prediction data frame for plotting the competition curve.
#
# Arguments:
#   model       a fitted yield-loss nls model
#   max_density maximum weed density to predict to
#   n           number of points (default 200)
#
# Returns: a data frame with columns density and yield_loss.
# -----------------------------------------------------------------------------
predict_yield_loss_curve <- function(model, max_density, n = 200) {
  co <- stats::coef(model)
  I <- co[["I"]]; A <- co[["A"]]
  d <- seq(0, max_density, length.out = n)
  yl <- (I * d) / (1 + (I * d) / A)
  data.frame(density = d, yield_loss = yl)
}
