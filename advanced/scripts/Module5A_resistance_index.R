# =============================================================================
# WeedR ADVANCED  |  Module 5A — Resistance Index: Math, Analysis & Graphs
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (functions)
#
# WHY THIS SCRIPT EXISTS
#   "Is this weed resistant, and how resistant?" is answered by a RESISTANCE
#   INDEX (RI), also called the resistance ratio or resistance factor. This
#   script defines the index mathematically, computes it several standard ways,
#   tests it for significance, classifies the level of resistance, and plots it
#   -- all as reusable, named ggplot objects (RIFig1, RIFig2, ...).
#
# WHAT YOU WILL BE ABLE TO DO
#   1. Define and compute the Resistance Index (RI = ED50_R / ED50_S)
#   2. Compute RI at ED10/ED50/ED90 and understand why the level matters
#   3. Test whether RI differs significantly from 1 (real resistance)
#   4. Classify resistance level with a standard scheme
#   5. Plot RI with confidence intervals, and a resistance "heat" summary
#
# WHAT YOU NEED
#   drc, tidyverse. Uses datasets/multisite_resistance.csv.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages, data, theme
# -----------------------------------------------------------------------------
# install.packages(c("drc", "tidyverse"))   # run once
library(drc)
library(tidyverse)

res <- read_csv("datasets/multisite_resistance.csv")
res$biotype <- factor(res$biotype, levels = c("S", "MR", "R"))

theme_weedr <- function(base_size = 13) {
  theme_bw(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92"),
          plot.title    = element_text(face = "bold", size = base_size + 2, colour = "#1B3A4B"),
          plot.subtitle = element_text(colour = "#2E6D8E", size = base_size - 2),
          axis.title    = element_text(face = "bold"),
          legend.position = "bottom",
          legend.title  = element_text(face = "bold"))
}


# -----------------------------------------------------------------------------
# STEP 1  |  THE MATHEMATICS OF THE RESISTANCE INDEX
# -----------------------------------------------------------------------------
# The Resistance Index (RI), also called Resistance Ratio or Resistance Factor,
# is the ratio of the effective dose for a RESISTANT biotype to that for a
# SUSCEPTIBLE biotype at the same response level:
#
#            ED_x (Resistant)
#     RI  =  ----------------
#            ED_x (Susceptible)
#
# where ED_x is the dose giving x% effect (commonly x = 50, i.e. ED50).
#
#   RI = 1   -> no difference; the biotype is as sensitive as the susceptible.
#   RI > 1   -> the resistant biotype needs MORE herbicide -> resistance.
#   RI = 10  -> it needs 10x the dose for the same effect -> strong resistance.
#
# The ED_x values themselves come from a dose-response model (Module 2A). So the
# RI is a DERIVED quantity: fit curves, extract ED50s, take the ratio. Its
# uncertainty must be propagated from the ED50 uncertainties -- which drc's
# EDcomp() does for us using the delta method.
#
# A useful log form: because ratios are multiplicative, resistance is often
# analysed on the log scale, where log(RI) = log(ED50_R) - log(ED50_S), and a
# symmetric confidence interval on log(RI) back-transforms to an asymmetric one
# on RI. This is why RI confidence intervals are not symmetric around the point
# estimate.


# -----------------------------------------------------------------------------
# STEP 2  |  Fit the curves and extract ED50s
# -----------------------------------------------------------------------------
mod <- drm(biomass_pct_control ~ dose_g_ai_ha, curveid = biotype,
           data = res, fct = LL.4(names = c("slope", "lower", "upper", "ED50")))

ed50 <- ED(mod, 50, interval = "delta", display = FALSE)
ed50
# Rows are biotypes; the Estimate column holds each ED50.


# -----------------------------------------------------------------------------
# STEP 3  |  Compute the Resistance Index (with significance) via EDcomp
# -----------------------------------------------------------------------------
# EDcomp() computes the ratio of ED50s AND its confidence interval and p-value.
# We compare each resistant biotype to the susceptible (S) reference.

# RI for MR vs S, and R vs S, at ED50:
ri_MR <- EDcomp(mod, c(50, 50), compMatch = c("MR", "S"), interval = "delta")
ri_R  <- EDcomp(mod, c(50, 50), compMatch = c("R",  "S"), interval = "delta")
ri_MR
ri_R
# The "Estimate" is the Resistance Index. If its confidence interval EXCLUDES 1,
# the resistance is statistically significant.


# -----------------------------------------------------------------------------
# STEP 4  |  A reusable function to build a tidy RI table
# -----------------------------------------------------------------------------
# This wraps the steps above into one call returning a clean data frame you can
# print, save, or plot.
resistance_index_table <- function(model, susceptible = "S",
                                    resistant = c("MR", "R"),
                                    level = 50) {
  out <- map_dfr(resistant, function(b) {
    cmp <- EDcomp(model, c(level, level),
                  compMatch = c(b, susceptible),
                  interval = "delta", display = FALSE)
    tibble(
      comparison = paste0(b, " vs ", susceptible),
      biotype    = b,
      RI         = cmp[1, "Estimate"],
      lower      = cmp[1, "Lower"],
      upper      = cmp[1, "Upper"]
    )
  })
  out |>
    mutate(
      significant = lower > 1 | upper < 1,          # CI excludes 1
      RI          = round(RI, 2),
      lower       = round(lower, 2),
      upper       = round(upper, 2)
    )
}

ri_table <- resistance_index_table(mod)
ri_table

# Save it for a report:
write_csv(ri_table, "datasets/resistance_index_table.csv")


# -----------------------------------------------------------------------------
# STEP 5  |  RI at different response levels (ED10, ED50, ED90)
# -----------------------------------------------------------------------------
# Resistance is not always uniform across the dose range. Computing RI at ED10,
# ED50 and ED90 shows whether the resistant biotype is proportionally harder to
# kill at low, medium or high control levels.
ri_levels <- map_dfr(c(10, 50, 90), function(lvl) {
  resistance_index_table(mod, level = lvl) |>
    mutate(level = paste0("ED", lvl))
})
ri_levels


# -----------------------------------------------------------------------------
# STEP 6  |  Classifying the level of resistance
# -----------------------------------------------------------------------------
# A widely used practical scheme (after common weed-science convention):
#   RI < 2        : susceptible / no meaningful resistance
#   2  <= RI < 6  : low resistance
#   6  <= RI < 12 : moderate resistance
#   RI >= 12      : high resistance
classify_resistance <- function(RI) {
  case_when(
    RI < 2            ~ "Susceptible",
    RI >= 2 & RI < 6  ~ "Low",
    RI >= 6 & RI < 12 ~ "Moderate",
    RI >= 12          ~ "High"
  )
}
ri_table <- ri_table |> mutate(class = classify_resistance(RI))
ri_table


# =============================================================================
# RIFig1  |  Resistance Index with confidence intervals (point-range plot)
# =============================================================================
RIFig1 <- ggplot(ri_table, aes(x = reorder(comparison, RI), y = RI)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(ymin = lower, ymax = upper, colour = significant),
                  linewidth = 1, size = 0.9) +
  geom_text(aes(label = paste0("RI = ", RI, " (", class, ")")),
            hjust = -0.15, size = 3.4, colour = "#1B3A4B") +
  scale_colour_manual(values = c("TRUE" = "#7B0000", "FALSE" = "#2E6D8E"),
                      labels = c("TRUE" = "Significant (CI excludes 1)",
                                 "FALSE" = "Not significant"),
                      name = NULL) +
  coord_flip(clip = "off") +
  expand_limits(y = max(ri_table$upper) * 1.35) +
  labs(title = "Resistance Index by biotype (at ED50)",
       subtitle = "Dashed line at RI = 1 marks 'no resistance'",
       x = NULL, y = "Resistance Index (ED50 ratio vs susceptible)") +
  theme_weedr()

RIFig1


# =============================================================================
# RIFig2  |  RI across response levels (ED10 / ED50 / ED90)
# =============================================================================
ri_levels$level <- factor(ri_levels$level, levels = c("ED10", "ED50", "ED90"))

RIFig2 <- ggplot(ri_levels, aes(level, RI, colour = biotype, group = biotype)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 1) +
  geom_pointrange(aes(ymin = lower, ymax = upper), size = 0.7) +
  scale_colour_manual(values = c(MR = "#6B4300", R = "#7B0000"),
                      labels = c(MR = "Mod. resistant", R = "Resistant")) +
  labs(title = "Resistance Index across response levels",
       subtitle = "Does resistance grow at higher control levels?",
       x = "Response level", y = "Resistance Index", colour = "Biotype") +
  theme_weedr()

RIFig2


# =============================================================================
# RIFig3  |  Resistance classification band chart
# =============================================================================
# A visual that places each biotype's RI within the classification bands.
bands <- tibble(
  ymin  = c(0, 2, 6, 12),
  ymax  = c(2, 6, 12, 20),
  class = factor(c("Susceptible", "Low", "Moderate", "High"),
                 levels = c("Susceptible", "Low", "Moderate", "High"))
)

RIFig3 <- ggplot() +
  geom_rect(data = bands,
            aes(xmin = 0.5, xmax = nrow(ri_table) + 0.5,
                ymin = ymin, ymax = ymax, fill = class), alpha = 0.18) +
  geom_point(data = ri_table,
             aes(x = comparison, y = RI), size = 4, colour = "#1B3A4B") +
  geom_errorbar(data = ri_table,
                aes(x = comparison, ymin = lower, ymax = upper),
                width = 0.15, colour = "#1B3A4B") +
  scale_fill_manual(values = c("Susceptible" = "#8FC0A9", "Low" = "#F2D680",
                               "Moderate" = "#E0A96D", "High" = "#C97B7B"),
                    name = "Resistance class") +
  labs(title = "Resistance Index against classification bands",
       subtitle = "Each biotype placed within standard resistance categories",
       x = NULL, y = "Resistance Index (ED50)") +
  theme_weedr()

RIFig3


# -----------------------------------------------------------------------------
# EXPORT
# -----------------------------------------------------------------------------
# ggsave("figures/RIFig1.png", RIFig1, width = 7.5, height = 4.5, dpi = 300)
# ggsave("figures/RIFig2.png", RIFig2, width = 7.5, height = 5,   dpi = 300)
# ggsave("figures/RIFig3.png", RIFig3, width = 7.5, height = 5,   dpi = 300)


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Compute the RI for R vs S at ED90. Is it larger or smaller than at ED50,
#    and what does that mean for high-rate field control?
# 2. Add a fourth, hypothetical biotype and re-run resistance_index_table().
# 3. Change the classification thresholds to a scheme from a paper you know and
#    re-classify. How sensitive is the conclusion to the chosen thresholds?
# 4. Restyle RIFig1 with theme_minimal() and move the legend to the top.
#
# Worked solutions are in the companion guide (PDF and Word).
# =============================================================================
# END OF MODULE 5A — RESISTANCE INDEX
# =============================================================================
