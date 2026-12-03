# =============================================================================
# WeedR EXAMPLE 1 — Weed survey: summarise & plot (mean +/- SE)
# Dataset: datasets/weed_survey.csv
# Variable names follow the shared convention (see 00_weedr_setup.R).
# =============================================================================
source("00_weedr_setup.R")

# 1 READ ----------------------------------------------------------------------
dat <- read_csv("datasets/weed_survey.csv")

# 2 INSPECT -------------------------------------------------------------------
glimpse(dat)          # columns: quadrat_id, district, management, plot,
summary(dat)          #          weed_species, density_plants_m2, crop, season

# 3 ANALYSE / 4 EXTRACT -------------------------------------------------------
# Mean weed density (+/- standard error) per management practice.
dat_sum <- dat |>
  group_by(management) |>
  summarise(
    mean = mean(density_plants_m2),
    se   = sd(density_plants_m2) / sqrt(n()),
    .groups = "drop"
  )
dat_sum

# 5 PLOT — built one layer per line so any layer can be tweaked --------------
Fig1 <- ggplot(dat_sum, aes(x = management, y = mean, fill = management))
Fig1 <- Fig1 + geom_col(width = 0.65, colour = cols_weedr["dark"])
Fig1 <- Fig1 + geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.18)
Fig1 <- Fig1 + scale_fill_manual(values = unname(cols_weedr[c("mid","teal","green")]))
Fig1 <- Fig1 + labs(
  x = "Management practice",
  y = expression(bold("Weed density (plants m"^-2*")")),
  title = "Mean weed density by management (mean ± SE)")
Fig1 <- Fig1 + theme_weedr()
Fig1 <- Fig1 + theme(legend.position = "none")   # fill is self-explanatory here
Fig1

# A second figure: same data, split by district with facets (multi-panel) -----
dat_sum2 <- dat |>
  group_by(district, management) |>
  summarise(mean = mean(density_plants_m2),
            se   = sd(density_plants_m2) / sqrt(n()), .groups = "drop")

Fig2 <- ggplot(dat_sum2, aes(x = management, y = mean, fill = management))
Fig2 <- Fig2 + geom_col(width = 0.7, colour = cols_weedr["dark"])
Fig2 <- Fig2 + geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2)
Fig2 <- Fig2 + facet_wrap(~ district)
Fig2 <- Fig2 + scale_fill_manual(values = unname(cols_weedr[c("mid","teal","green")]))
Fig2 <- Fig2 + labs(x = NULL, y = expression(bold("Weed density (plants m"^-2*")")),
                    title = "Weed density by management and district", fill = "Management")
Fig2 <- Fig2 + theme_weedr()
Fig2 <- Fig2 + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
Fig2

# 6 SAVE ----------------------------------------------------------------------
ggsave("figures/example_1_density_by_management.png", Fig1, width = 7, height = 5, dpi = 300)
ggsave("figures/example_1_density_by_district.png",   Fig2, width = 8, height = 5, dpi = 300)

# INTERPRET: farmer practice carries the highest weed density; integrated
# management the lowest. The gap is the weed problem better management removes.
