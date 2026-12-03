# =============================================================================
# WeedR  |  scripts/drc_helpers.R
# Reusable helper functions for herbicide dose-response analysis with drc
# -----------------------------------------------------------------------------
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: MIT (see LICENSE-MIT.txt)
#
# These functions wrap common dose-response workflows so they can be reused
# across projects without rewriting boilerplate. Source this file with:
#     source("scripts/drc_helpers.R")
# Requires: drc, ggplot2
# =============================================================================

# -----------------------------------------------------------------------------
# fit_dose_response()
# Fit a log-logistic dose-response model with drc.
#
# Arguments:
#   data      a data frame
#   response  name of the response column (string), e.g. "biomass_pct_control"
#   dose      name of the dose column (string), e.g. "dose_g_ai_ha"
#   fct       a drc model function; default LL.4() (4-parameter log-logistic)
#
# Returns: a fitted drc model object.
# -----------------------------------------------------------------------------
fit_dose_response <- function(data, response, dose, fct = drc::LL.4()) {
  formula <- stats::as.formula(paste(response, "~", dose))
  drc::drm(formula, data = data, fct = fct)
}

# -----------------------------------------------------------------------------
# fit_hormesis()
# Fit a Cedergreen-Ritz-Streibig (CRS) hormesis model. Use this when low doses
# appear to STIMULATE the response (values above the untreated control).
#
# Arguments:
#   data      a data frame
#   response  name of the response column (string)
#   dose      name of the dose column (string)
#
# Returns: a fitted drc model object using the CRS.4c() hormesis function.
# -----------------------------------------------------------------------------
fit_hormesis <- function(data, response, dose) {
  formula <- stats::as.formula(paste(response, "~", dose))
  drc::drm(formula, data = data, fct = drc::CRS.4c())
}

# -----------------------------------------------------------------------------
# get_ED()
# Extract effective doses (ED10, ED50, ED90, or any levels) with confidence
# intervals from a fitted drc model.
#
# Arguments:
#   model   a fitted drc model
#   levels  numeric vector of response levels, e.g. c(10, 50, 90)
#
# Returns: a data frame of estimated effective doses and 95% CIs.
# -----------------------------------------------------------------------------
get_ED <- function(model, levels = c(10, 50, 90)) {
  ed <- drc::ED(model, levels, interval = "delta", display = FALSE)
  out <- as.data.frame(ed)
  out$ED_level <- rownames(out)
  rownames(out) <- NULL
  out[, c("ED_level", setdiff(names(out), "ED_level"))]
}

# -----------------------------------------------------------------------------
# compare_models()
# Compare several candidate drc models by AIC. Lower AIC = better fit
# (penalised for number of parameters).
#
# Arguments:
#   ...   two or more fitted drc models, optionally named
#
# Returns: a data frame of model names and AIC values, sorted best-first.
# -----------------------------------------------------------------------------
compare_models <- function(...) {
  models <- list(...)
  nms <- names(models)
  if (is.null(nms) || any(nms == "")) {
    nms <- paste0("model_", seq_along(models))
  }
  aics <- sapply(models, stats::AIC)
  out <- data.frame(model = nms, AIC = round(aics, 2), stringsAsFactors = FALSE)
  out[order(out$AIC), ]
}

# -----------------------------------------------------------------------------
# predict_curve()
# Generate a smooth prediction data frame for plotting a fitted dose-response
# curve with ggplot2 (with confidence band).
#
# Arguments:
#   model     a fitted drc model
#   dose_name name of the dose variable (string), for the output column
#   n         number of points along the curve (default 200)
#
# Returns: a data frame with columns dose, fit, lower, upper.
# -----------------------------------------------------------------------------
predict_curve <- function(model, dose_name = "dose", n = 200) {
  doses <- model$data[[1]]
  # log-spaced sequence; handle the zero dose by starting just above zero
  min_d <- min(doses[doses > 0], na.rm = TRUE) / 10
  max_d <- max(doses, na.rm = TRUE)
  newdose <- exp(seq(log(min_d), log(max_d), length.out = n))
  pred <- stats::predict(model, newdata = data.frame(dose = newdose),
                         interval = "confidence")
  out <- data.frame(dose = newdose,
                    fit = pred[, 1],
                    lower = pred[, 2],
                    upper = pred[, 3])
  names(out)[1] <- dose_name
  out
}

# -----------------------------------------------------------------------------
# theme_weedr()
# A clean, publication-ready ggplot2 theme used across all WeedR figures.
# -----------------------------------------------------------------------------
theme_weedr <- function(base_size = 13) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey92"),
      plot.title       = ggplot2::element_text(face = "bold", size = base_size + 1),
      axis.title       = ggplot2::element_text(face = "bold"),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_text(face = "bold")
    )
}

# =============================================================================
# HORMESIS METRICS
# -----------------------------------------------------------------------------
# Functions to extract the key quantitative descriptors of a hormetic
# dose-response curve fitted with the Cedergreen-Ritz-Streibig (CRS) model:
#   - f         : the hormesis parameter (size of the low-dose stimulation term)
#   - M         : the dose producing the MAXIMUM hormetic response
#   - MaxResp   : the maximum response (height of the hormetic peak)
#   - NOAEL     : No-Observed-Adverse-Effect Level (highest dose not yet
#                 significantly below the control)
# All work on a CRS.4c() / CRS.4b() / CRS.5a()-type fitted drc model.
# =============================================================================

# -----------------------------------------------------------------------------
# hormesis_f()
# Extract the hormesis parameter 'f' from a fitted CRS model. This is the
# coefficient on the hormesis term: larger f means a stronger low-dose
# stimulation. f = 0 would mean no hormesis at all.
#
# Arguments:
#   model   a fitted CRS-type drc model
# Returns:  a named numeric: the f estimate and its standard error.
# -----------------------------------------------------------------------------
hormesis_f <- function(model) {
  co <- summary(model)$coefficients
  # the hormesis parameter is the row whose name contains "f"
  idx <- grep("^f", rownames(co))
  if (length(idx) == 0) {
    stop("No hormesis parameter 'f' found. Is this a CRS-type model?")
  }
  c(f = unname(co[idx, 1]), std_error = unname(co[idx, 2]))
}

# -----------------------------------------------------------------------------
# hormesis_M()
# Find M, the dose at which the hormetic response is greatest (the dose at the
# top of the low-dose hump). Found numerically by maximising the fitted curve
# over the low-dose region below the control-crossing point.
#
# Arguments:
#   model       a fitted CRS-type drc model
#   dose_range  optional c(min, max) dose window to search; defaults to the
#               data's positive dose range.
# Returns:  a named numeric: M (dose) and the predicted response at M.
# -----------------------------------------------------------------------------
hormesis_M <- function(model, dose_range = NULL) {
  doses <- model$data[[1]]
  pos <- doses[doses > 0]
  if (is.null(dose_range)) dose_range <- c(min(pos), max(pos))
  # search on a fine log-spaced grid
  grid <- exp(seq(log(dose_range[1] / 5), log(dose_range[2]),
                  length.out = 2000))
  pred <- predict(model, newdata = data.frame(dose = grid))
  i <- which.max(pred)
  c(M = unname(grid[i]), MaxResponse = unname(pred[i]))
}

# -----------------------------------------------------------------------------
# hormesis_maxresponse()
# Convenience wrapper returning just the maximum hormetic response (the height
# of the peak), expressed in the same units as the response (e.g. % of control).
# -----------------------------------------------------------------------------
hormesis_maxresponse <- function(model, dose_range = NULL) {
  unname(hormesis_M(model, dose_range)["MaxResponse"])
}

# -----------------------------------------------------------------------------
# hormesis_NOAEL()
# Estimate the No-Observed-Adverse-Effect-Level: the highest tested dose at
# which the mean response is NOT yet significantly below the untreated control.
# A simple, transparent, experiment-based definition using a one-sided t-test
# of each dose group against the control group.
#
# Arguments:
#   data      the data frame
#   response  response column name (string)
#   dose      dose column name (string)
#   alpha     significance level (default 0.05)
# Returns:  a named numeric: the NOAEL dose, and the next dose up (the LOAEL,
#           Lowest-Observed-Adverse-Effect-Level).
# -----------------------------------------------------------------------------
hormesis_NOAEL <- function(data, response, dose, alpha = 0.05) {
  y <- data[[response]]; d <- data[[dose]]
  control <- y[d == 0]
  if (length(control) < 2) {
    stop("Need at least 2 control replicates (dose == 0) to compute NOAEL.")
  }
  doses <- sort(unique(d[d > 0]))
  noael <- 0  # if even the lowest dose is adverse, NOAEL is the control
  loael <- NA_real_
  for (dd in doses) {
    grp <- y[d == dd]
    # one-sided test: is this dose group's mean BELOW the control mean?
    tt <- tryCatch(
      stats::t.test(grp, control, alternative = "less"),
      error = function(e) NULL)
    if (!is.null(tt) && tt$p.value < alpha) {
      loael <- dd          # first dose significantly below control
      break
    } else {
      noael <- dd          # not yet adverse -> update NOAEL
    }
  }
  c(NOAEL = noael, LOAEL = loael)
}

# -----------------------------------------------------------------------------
# hormesis_summary()
# One call that returns all four hormesis metrics in a tidy data frame:
# f, M, MaxResponse, NOAEL, LOAEL. Handy for reports.
# -----------------------------------------------------------------------------
hormesis_summary <- function(model, data, response, dose, alpha = 0.05) {
  f   <- hormesis_f(model)
  Mm  <- hormesis_M(model)
  noa <- hormesis_NOAEL(data, response, dose, alpha)
  data.frame(
    metric = c("f (hormesis parameter)",
               "M (dose of max hormetic response)",
               "Max response (peak height)",
               "NOAEL", "LOAEL"),
    value = c(round(f["f"], 3),
              round(Mm["M"], 1),
              round(Mm["MaxResponse"], 1),
              round(noa["NOAEL"], 1),
              round(noa["LOAEL"], 1)),
    row.names = NULL
  )
}
