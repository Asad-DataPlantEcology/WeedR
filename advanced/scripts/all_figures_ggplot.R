# =============================================================================
# WeedR ADVANCED  |  All Figures in ggplot2 — Object-Based & Reusable
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (code)
#
# WHY THIS SCRIPT EXISTS
#   Every WeedR figure here is built as a NAMED ggplot OBJECT (Fig1, Fig2, ...).
#   You can then extend or restyle any figure in one line:
#
#       Fig1 <- Fig1 + theme_minimal()          # swap the whole theme
#       Fig1 <- Fig1 + labs(title = "My title") # change the title
#       Fig1 <- Fig1 + theme(legend.position = "top")
#       ggsave("Fig1.png", Fig1, width = 7, height = 5, dpi = 300)
#
#   This object-based workflow is how experienced R users handle figures:
#   build once, restyle anywhere, export anytime. No copy-pasting whole plots.
#
# HOW TO USE
#   Open the WeedR_Advanced folder as an RStudio Project and run top to bottom.
#   Each figure prints when you type its name, e.g.  Fig1
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages, data, and ONE shared theme
# -----------------------------------------------------------------------------
# install.packages(c("tidyverse", "drc"))   # run once
library(tidyverse)
library(drc)

weeds <- read_csv("datasets/weed_survey.csv")
dr    <- read_csv("datasets/dose_response_glyphosate.csv")
comp  <- read_csv("datasets/competition_trial.csv")
res   <- read_csv("datasets/multisite_resistance.csv")
res$biotype <- factor(res$biotype, levels = c("S", "MR", "R"))

# A single house theme, defined ONCE and reused on every figure. Change it here
# and every figure that uses it updates. This is the power of a named theme.
theme_weedr <- function(base_size = 13) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey92"),
      plot.title    = element_text(face = "bold", size = base_size + 2, colour = "#1B3A4B"),
      plot.subtitle = element_text(colour = "#2E6D8E", size = base_size - 2),
      axis.title    = element_text(face = "bold"),
      legend.position = "bottom",
      legend.title  = element_text(face = "bold")
    )
}

# A shared colour palette, also defined once:
weedr_cols <- c(S = "#2D6A3E", MR = "#6B4300", R = "#7B0000",
                dark = "#1B3A4B", mid = "#2E6D8E", amber = "#6B4300",
                red = "#7B0000", green = "#2D6A3E")


# =============================================================================
# Fig1  |  Weed density by management (bar chart with error bars)
# =============================================================================
mgmt_means <- weeds |>
  group_by(quadrat_id, management) |>
  summarise(total = sum(density_plants_m2), .groups = "drop") |>
  group_by(management) |>
  summarise(mean = mean(total), se = sd(total) / sqrt(n()), .groups = "drop") |>
  mutate(management = factor(management,
         levels = c("Farmer_practice", "Herbicide_only", "Integrated_IWM")))

Fig1 <- ggplot(mgmt_means, aes(management, mean, fill = management)) +
  geom_col(width = 0.62, colour = "#1B3A4B") +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2) +
  scale_fill_manual(values = c("#2E6D8E", "#5B9BB8", "#8FC0A9")) +
  labs(title = "Total weed density by management practice",
       x = "Management practice",
       y = expression(Mean~total~weed~density~(plants~m^-2))) +
  theme_weedr() +
  theme(legend.position = "none")

Fig1   # type the name to display it

# Restyle examples you can now use freely:
# Fig1 <- Fig1 + theme(axis.text.x = element_text(angle = 20, hjust = 1))
# Fig1 <- Fig1 + coord_flip()


# =============================================================================
# Fig2  |  Dose-response with hormesis (drc CRS model)
# =============================================================================
mod_crs <- drm(biomass_pct_control ~ dose_g_ai_ha, data = dr, fct = CRS.4c())

# smooth prediction data frame
newd <- data.frame(dose_g_ai_ha = exp(seq(log(4), log(2560), length.out = 300)))
pred <- predict(mod_crs, newdata = newd, interval = "confidence")
curve_df <- cbind(newd, fit = pred[, 1], lo = pred[, 2], hi = pred[, 3])

Fig2 <- ggplot() +
  geom_ribbon(data = curve_df, aes(dose_g_ai_ha, ymin = lo, ymax = hi),
              fill = "#2E6D8E", alpha = 0.15) +
  geom_line(data = curve_df, aes(dose_g_ai_ha, fit),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = dr, aes(dose_g_ai_ha, biomass_pct_control),
             colour = "#6B4300", size = 2, alpha = 0.75) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
  scale_x_log10() +
  labs(title = "Glyphosate dose-response with hormesis (CRS model)",
       subtitle = "Points above 100% at low doses show low-dose stimulation",
       x = expression(Dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)") +
  theme_weedr()

Fig2


# =============================================================================
# Fig3  |  Multi-biotype dose-response (three curves via curveid)
# =============================================================================
mod_multi <- drm(biomass_pct_control ~ dose_g_ai_ha, curveid = biotype,
                 data = res, fct = LL.4())

grid_multi <- expand.grid(
  dose_g_ai_ha = exp(seq(log(5), log(2560), length.out = 200)),
  biotype = levels(res$biotype))
grid_multi$fit <- predict(mod_multi, newdata = grid_multi)

Fig3 <- ggplot() +
  geom_point(data = res, aes(dose_g_ai_ha, biomass_pct_control, colour = biotype),
             alpha = 0.5, size = 1.8) +
  geom_line(data = grid_multi, aes(dose_g_ai_ha, fit, colour = biotype),
            linewidth = 1) +
  geom_hline(yintercept = 50, linetype = "dashed", colour = "grey60") +
  scale_colour_manual(values = weedr_cols[c("S", "MR", "R")],
                      labels = c("Susceptible", "Mod. resistant", "Resistant")) +
  scale_x_log10() +
  labs(title = "Dose-response across three biotypes",
       subtitle = "Curves shift right with resistance; dashed line = ED50 level",
       x = expression(Dose~(g~a.i.~ha^-1)),
       y = "Biomass (% of untreated control)", colour = "Biotype") +
  theme_weedr()

Fig3


# =============================================================================
# Fig4  |  Crop-weed competition (Cousens model)
# =============================================================================
mod_comp <- nls(yield_loss_pct ~ (I * weed_density_m2) /
                                 (1 + (I * weed_density_m2) / A),
                data = comp, start = list(I = 3, A = 60))
co <- coef(mod_comp)
grid_comp <- tibble(weed_density_m2 = seq(0, max(comp$weed_density_m2), length.out = 300))
grid_comp$fit <- (co["I"] * grid_comp$weed_density_m2) /
                 (1 + (co["I"] * grid_comp$weed_density_m2) / co["A"])

Fig4 <- ggplot() +
  geom_line(data = grid_comp, aes(weed_density_m2, fit),
            colour = "#1B3A4B", linewidth = 1) +
  geom_point(data = comp, aes(weed_density_m2, yield_loss_pct),
             colour = "#6B4300", size = 2, alpha = 0.75) +
  labs(title = "Rice-barnyardgrass competition (Cousens model)",
       x = expression(Weed~density~(plants~m^-2)),
       y = "Yield loss (%)") +
  theme_weedr()

Fig4


# =============================================================================
# Fig5  |  Resistance evolution: spray every year vs rotate
# =============================================================================
# minimal inline simulation so this script is self-contained
simulate <- function(years = 25, init = 0.001, germ = 0.4, sret = 80,
                     sS = 0.05, sR = 0.95, spray = TRUE, sm = 0.2) {
  if (length(spray) == 1) spray <- rep(spray, years)
  R <- init; sb <- 10000; out <- numeric(years)
  for (yr in seq_len(years)) {
    em <- sb * germ; eR <- em * R; eS <- em * (1 - R)
    sr <- if (spray[yr]) eR * sR else eR
    ss <- if (spray[yr]) eS * sS else eS
    surv <- sr + ss; nf <- if (surv > 0) sr / surv else R
    ns <- surv * sret; carry <- sb * (1 - germ) * (1 - sm)
    sbn <- carry + ns; R <- if (sbn > 0) (carry * R + ns * nf) / sbn else R
    sb <- sbn; out[yr] <- R
  }
  tibble(year = seq_len(years), R_freq = out)
}
sim_df <- bind_rows(
  simulate(spray = TRUE) |> mutate(strategy = "Spray every year"),
  simulate(spray = rep(c(TRUE, FALSE), length.out = 25)) |>
    mutate(strategy = "Rotate (alternate years)")
)

Fig5 <- ggplot(sim_df, aes(year, R_freq, colour = strategy)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c("Spray every year" = "#7B0000",
                                 "Rotate (alternate years)" = "#2E6D8E")) +
  labs(title = "Herbicide resistance over 25 years",
       subtitle = "Rotation slows the rise of resistance",
       x = "Year", y = "Resistance allele frequency", colour = NULL) +
  theme_weedr()

Fig5


# =============================================================================
# EXPORT — save any figure, or all at once
# =============================================================================
# Individually:
#   ggsave("figures/Fig1.png", Fig1, width = 7, height = 5, dpi = 300)
#
# Or loop over all of them:
all_figs <- list(Fig1 = Fig1, Fig2 = Fig2, Fig3 = Fig3, Fig4 = Fig4, Fig5 = Fig5)
# for (nm in names(all_figs)) {
#   ggsave(paste0("figures/", nm, ".png"), all_figs[[nm]],
#          width = 7.5, height = 5, dpi = 300)
# }

# -----------------------------------------------------------------------------
# TRY IT — restyling in one line (the whole point of named objects)
# -----------------------------------------------------------------------------
# Fig2 + theme_classic()
# Fig3 + theme(legend.position = "right")
# Fig5 + labs(title = "Resistance under two strategies") + theme_minimal()
# =============================================================================
# END
# =============================================================================
