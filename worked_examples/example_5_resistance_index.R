# =============================================================================
# WeedR EXAMPLE 5 — Resistance index (RI = ED50 resistant / ED50 susceptible)
# Dataset: datasets/multisite_resistance.csv  (biotypes S, MR, R)
# Variable names follow the shared convention (see 00_weedr_setup.R).
# =============================================================================
source("00_weedr_setup.R")

# 1 READ ----------------------------------------------------------------------
dat <- read_csv("datasets/multisite_resistance.csv")
dat$biotype <- factor(dat$biotype, levels = c("S", "MR", "R"))

# 2 INSPECT -------------------------------------------------------------------
glimpse(dat)          # columns: plant_id, site, biotype, dose_g_ai_ha,
summary(dat)          #          replicate, biomass_pct_control

# 3 ANALYSE -------------------------------------------------------------------
# Fit ALL biotypes together in one model with curveid (correct way to compare).
mod <- drm(biomass_pct_control ~ dose_g_ai_ha,
           curveid = biotype,
           data = dat,
           fct = LL.4(names = c("slope", "lower", "upper", "ED50")))
summary(mod)

# 4 EXTRACT -------------------------------------------------------------------
ed <- ED(mod, 50, interval = "delta")          # ED50 per biotype
ed

# Resistance index vs the susceptible reference, with significance (shared: ri)
classify <- function(RI) dplyr::case_when(
  RI < 2            ~ "Susceptible",
  RI >= 2 & RI < 6  ~ "Low",
  RI >= 6 & RI < 12 ~ "Moderate",
  RI >= 12          ~ "High")

ri <- purrr::map_dfr(c("MR", "R"), function(b) {
  cmp <- EDcomp(mod, c(50, 50), compMatch = c(b, "S"),
                interval = "delta", display = FALSE)
  tibble(comparison = paste0(b, " vs S"),
         RI = cmp[1, "Estimate"], lo = cmp[1, "Lower"], hi = cmp[1, "Upper"])
})
ri <- ri |> mutate(sig = lo > 1 | hi < 1, class = classify(RI))
ri

# 5 PLOT — one layer per line -------------------------------------------------
Fig1 <- ggplot(ri, aes(x = reorder(comparison, RI), y = RI, colour = sig))
Fig1 <- Fig1 + geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50")
Fig1 <- Fig1 + geom_pointrange(aes(ymin = lo, ymax = hi), linewidth = 1, size = 0.9)
Fig1 <- Fig1 + geom_text(aes(label = paste0("RI = ", round(RI, 1), " (", class, ")")),
                         hjust = -0.15, size = 4, colour = cols_weedr["dark"])
Fig1 <- Fig1 + scale_colour_manual(values = c(`TRUE` = unname(cols_weedr["red"]),
                                              `FALSE` = unname(cols_weedr["mid"])),
                                   labels = c(`TRUE` = "Significant", `FALSE` = "n.s."))
Fig1 <- Fig1 + coord_flip(clip = "off")
Fig1 <- Fig1 + expand_limits(y = max(ri$hi) * 1.35)
Fig1 <- Fig1 + labs(x = NULL, y = "Resistance index (ED50 ratio vs susceptible)",
                    title = "Resistance index by biotype (ED50)", colour = NULL)
Fig1 <- Fig1 + theme_weedr()
Fig1

# 6 SAVE ----------------------------------------------------------------------
ggsave("figures/example_5_resistance_index.png", Fig1, width = 8, height = 4.5, dpi = 300)

# INTERPRET: RI near 1 = no resistance; a CI that excludes 1 = real resistance.
# RI 2-6 low, 6-12 moderate, >=12 high (always state the scheme you use).
