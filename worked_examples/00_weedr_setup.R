# =============================================================================
# WeedR WORKED EXAMPLES — shared setup & naming conventions
# =============================================================================
# (c) 2026 Dr Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: MIT (code) | CC BY 4.0 (content & data)
#
# PURPOSE
#   Every WeedR example script uses the SAME variable names and the SAME
#   6-step skeleton, so once you have read one script you can read them all.
#   Source this file at the top of each example to load packages, the shared
#   ggplot theme (theme_weedr) and the shared colour palette (cols_weedr).
#
#   Run once per session:   source("00_weedr_setup.R")
#
# -----------------------------------------------------------------------------
# THE SHARED NAMING CONVENTION  (identical in every example script)
# -----------------------------------------------------------------------------
#   dat        the raw data frame, straight from read_csv()
#   dat_sum    a summarised / derived data frame (means, counts, indices)
#   mod        the primary fitted model          (mod_b = a second model)
#   pred       a prediction data frame for plotting (columns: x, fit, lo, hi)
#   ed         a table of effective doses (ED10/ED50/ED90)
#   ri         a resistance-index table
#   sim        the output of a simulation
#   Fig1,Fig2  ggplot objects, ALWAYS built one layer per line:
#                  Fig1 <- ggplot(...) + geom_*()
#                  Fig1 <- Fig1 + labs(...)
#                  Fig1 <- Fig1 + theme_weedr()
#              so you can add, remove or tweak any single layer on its own.
#
# THE SHARED 6-STEP SKELETON (same order in every script)
#   1 READ      dat <- read_csv("datasets/....csv")
#   2 INSPECT   glimpse(dat); summary(dat)
#   3 ANALYSE   mod <- ....
#   4 EXTRACT   ed / ri / dat_sum / coef(mod) ....
#   5 PLOT      Fig1 <- ggplot(...) ; Fig1 <- Fig1 + ....
#   6 SAVE      ggsave("figures/....png", Fig1, ...)
# =============================================================================

# ---- packages (install once: see README) ----
library(tidyverse)   # readr, dplyr, ggplot2 ...
library(drc)         # dose-response models (Examples 2 & 5)
# library(nlme)      # only needed for mixed models
# library(vegan)     # only needed for diversity indices

# ---- shared colour palette (named, reused everywhere) ----
cols_weedr <- c(
  dark  = "#1B3A4B",
  mid   = "#2E6D8E",
  teal  = "#2E8B8B",
  amber = "#B8860B",
  red   = "#7B2D26",
  green = "#2D6A3E"
)

# ---- shared house theme ----
# Figure style (consistent across all examples):
#   * error bars (mean +/- SE) on summary plots
#   * legend INSIDE the plot panel (top-right)
#   * bold, large axis titles and strip (facet) labels; large tick labels
#   * clean white background, no minor grid
theme_weedr <- function(base_size = 14) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor  = element_blank(),
      panel.grid.major  = element_line(colour = "grey92"),
      axis.title        = element_text(face = "bold", size = rel(1.15)),
      axis.text         = element_text(size = rel(1.0), colour = "black"),
      strip.text        = element_text(face = "bold", size = rel(1.05)),
      strip.background  = element_rect(fill = "grey90", colour = NA),
      plot.title        = element_text(face = "bold", colour = cols_weedr["dark"]),
      # legend inside the panel, top-right (classic c(x,y) form = widely compatible)
      legend.position      = c(0.99, 0.99),
      legend.justification = c(1, 1),
      legend.background    = element_rect(fill = scales::alpha("white", 0.7), colour = NA),
      legend.title         = element_text(face = "bold")
    )
}

# Australian English spelling and metric units are used throughout.
message("WeedR setup loaded: theme_weedr() and cols_weedr are ready.")
