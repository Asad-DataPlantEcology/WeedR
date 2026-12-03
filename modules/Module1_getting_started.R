# =============================================================================
# WeedR  |  Module 1 — Getting Started: R for Weed-Science Data
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (this teaching script) | MIT (reusable functions in /scripts)
#
# WHAT THIS MODULE TEACHES
#   By the end of this module you will be able to:
#     1. Load a weed-science dataset from a CSV file into R
#     2. Look at and summarise your data
#     3. Filter and group data with dplyr
#     4. Make your first plots with ggplot2
#     5. Save cleaned data and figures to files
#
# HOW TO USE THIS SCRIPT
#   - Open this file in RStudio.
#   - Run it line by line (Ctrl+Enter / Cmd+Enter) and read the comments.
#   - Every step uses REAL weed-survey data from the datasets/ folder.
#
# WHAT YOU NEED
#   - R (>= 4.0) and RStudio installed. See guides/Module1_guide.pdf for help.
#   - The tidyverse package (installs dplyr, ggplot2, readr and more).
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Install and load packages
# -----------------------------------------------------------------------------
# Run the install line ONCE (the first time only). After that, keep it commented.
# install.packages("tidyverse")

library(tidyverse)   # loads dplyr, ggplot2, readr, tidyr, and friends


# -----------------------------------------------------------------------------
# STEP 1  |  Load the data
# -----------------------------------------------------------------------------
# read_csv() reads a comma-separated file into a "tibble" (a tidy data frame).
# The path is relative to the WeedR project root, so open the project there.

weeds <- read_csv("datasets/weed_survey.csv")

# Look at the first few rows:
head(weeds)

# How big is the dataset? (rows, columns)
dim(weeds)

# What are the column names and types?
glimpse(weeds)


# -----------------------------------------------------------------------------
# STEP 2  |  Understand the data
# -----------------------------------------------------------------------------
# A quick numerical summary of every column:
summary(weeds)

# How many districts, and what are they?
unique(weeds$district)

# How many management practices?
unique(weeds$management)

# How many weed species are recorded?
n_distinct(weeds$weed_species)

# Count how many rows belong to each management practice:
count(weeds, management)


# -----------------------------------------------------------------------------
# STEP 2b  |  Building proper data summary tables
# -----------------------------------------------------------------------------
# summary() is a quick look, but for reports you want clean summary TABLES you
# can control. dplyr's group_by() + summarise() is the tool. A good summary
# table answers: how many? what is the average? how spread out? what is the range?

# A complete summary of weed density per management practice, in one table:
density_summary <- weeds |>
  group_by(management) |>
  summarise(
    n_records   = n(),                       # how many rows
    mean_density = mean(density_plants_m2),   # average
    sd_density   = sd(density_plants_m2),     # standard deviation (spread)
    se_density   = sd(density_plants_m2) / sqrt(n()),  # standard error
    median_density = median(density_plants_m2),  # the typical value
    min_density  = min(density_plants_m2),    # smallest
    max_density  = max(density_plants_m2)     # largest
  )
density_summary

# The mean and SD are the two numbers most papers report as "mean +/- SD".
# The standard error (SE) is what you use for error bars on a bar chart.
# The median is more robust than the mean when data are skewed by a few
# very weedy plots -- always worth comparing mean and median.

# A two-way summary: mean density for every species x management combination.
# This is a "grouped summary" -- the workhorse of exploratory data analysis.
species_mgmt_summary <- weeds |>
  group_by(weed_species, management) |>
  summarise(mean_density = mean(density_plants_m2), .groups = "drop") |>
  arrange(weed_species, management)
species_mgmt_summary

# Turn that long summary into a compact WIDE table (species in rows,
# management in columns) -- the format most readers expect in a paper:
species_mgmt_wide <- species_mgmt_summary |>
  tidyr::pivot_wider(names_from = management,
                     values_from = mean_density)
species_mgmt_wide

# Count how many plots had ZERO of a given species (absence is information too):
absence_summary <- weeds |>
  group_by(weed_species) |>
  summarise(
    n_plots          = n(),
    n_absent         = sum(density_plants_m2 == 0),
    pct_absent       = round(100 * mean(density_plants_m2 == 0), 1),
    pct_present      = round(100 * mean(density_plants_m2 > 0), 1)
  ) |>
  arrange(desc(pct_present))
absence_summary
# Frequency of occurrence (pct_present) is a key weed-ecology metric: a species
# can be low in density but present everywhere (a constant background weed), or
# high in density but only in a few plots (a patchy, localised problem).


# -----------------------------------------------------------------------------
# STEP 3  |  Filter and select with dplyr
# -----------------------------------------------------------------------------
# The pipe operator |>  (or %>% ) passes the data from one step to the next.
# Read it as the word "then".

# Keep only the rows for barnyardgrass (Echinochloa crus-galli):
barnyardgrass <- weeds |>
  filter(weed_species == "Echinochloa crus-galli")

head(barnyardgrass)

# Keep only a few useful columns:
barnyardgrass_small <- barnyardgrass |>
  select(district, management, plot, density_plants_m2)

head(barnyardgrass_small)


# -----------------------------------------------------------------------------
# STEP 4  |  Group and summarise
# -----------------------------------------------------------------------------
# What is the mean weed density of each species, highest first?
species_means <- weeds |>
  group_by(weed_species) |>
  summarise(mean_density = mean(density_plants_m2),
            sd_density   = sd(density_plants_m2),
            n            = n()) |>
  arrange(desc(mean_density))

species_means

# What is the mean TOTAL weed density under each management practice?
# First add up all species within each plot, then average across plots.
total_per_plot <- weeds |>
  group_by(quadrat_id, district, management) |>
  summarise(total_density = sum(density_plants_m2), .groups = "drop")

mgmt_means <- total_per_plot |>
  group_by(management) |>
  summarise(mean_total = mean(total_density),
            se_total   = sd(total_density) / sqrt(n()))

mgmt_means
# You should see farmer practice has the highest total weed density and
# integrated weed management (IWM) the lowest -- exactly what we expect.


# -----------------------------------------------------------------------------
# STEP 5  |  Your first plots with ggplot2
# -----------------------------------------------------------------------------
# ggplot2 builds plots in layers. You start with ggplot(), tell it which
# columns map to which part of the plot with aes(), then add geoms with "+".

# 5a. A bar chart of mean total weed density by management practice:
ggplot(mgmt_means, aes(x = management, y = mean_total, fill = management)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = mean_total - se_total,
                    ymax = mean_total + se_total), width = 0.2) +
  labs(title = "Total weed density by management practice",
       x = "Management practice",
       y = expression(Mean~total~weed~density~(plants~m^-2))) +
  theme_bw() +
  theme(legend.position = "none")

# 5b. A boxplot showing the spread of density for the five most common species:
top5 <- species_means |> slice_max(mean_density, n = 5) |> pull(weed_species)

weeds |>
  filter(weed_species %in% top5) |>
  ggplot(aes(x = reorder(weed_species, density_plants_m2, FUN = median),
             y = density_plants_m2)) +
  geom_boxplot(fill = "#2E6D8E", alpha = 0.7) +
  coord_flip() +
  labs(title = "Density distribution of the five most abundant weeds",
       x = NULL,
       y = expression(Density~(plants~m^-2))) +
  theme_bw()

# 5c. A grouped bar chart: barnyardgrass density by district and management:
barnyardgrass |>
  group_by(district, management) |>
  summarise(mean_density = mean(density_plants_m2), .groups = "drop") |>
  ggplot(aes(x = district, y = mean_density, fill = management)) +
  geom_col(position = "dodge") +
  labs(title = "Barnyardgrass density by district and management",
       x = "District",
       y = expression(Mean~density~(plants~m^-2)),
       fill = "Management") +
  theme_bw() +
  theme(legend.position = "bottom")


# -----------------------------------------------------------------------------
# STEP 6  |  Save your results
# -----------------------------------------------------------------------------
# Save a cleaned data summary to a new CSV in the datasets/ folder:
write_csv(species_means, "datasets/weed_survey_species_means.csv")

# Save the last figure to a file (PNG, 300 dpi, good for reports):
ggsave("guides/figures/module1_barnyardgrass_by_district.png",
       width = 7, height = 4.5, dpi = 300)
# (If the folder doesn't exist yet, create it first with:
#  dir.create("guides/figures", recursive = TRUE) )


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES  (try these on your own)
# -----------------------------------------------------------------------------
# 1. Filter the data to only the Kurigram district. How many rows are there?
# 2. Which weed species has the LOWEST mean density across all plots?
# 3. Make a boxplot of total weed density (per plot) grouped by district.
# 4. Save a CSV of mean density per species PER management practice.
#
# Solutions are in guides/Module1_guide.pdf.
# =============================================================================
# END OF MODULE 1
# Next: Module 2 — Dose-Response Analysis and Hormesis with drc
# =============================================================================
