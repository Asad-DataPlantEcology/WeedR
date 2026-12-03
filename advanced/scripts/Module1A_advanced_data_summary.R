# =============================================================================
# WeedR ADVANCED  |  Module 1A — Advanced Data Summary & Wrangling
# =============================================================================
# (c) 2026 Asad (Md) Asaduzzaman, Charles Sturt University
# Licence: CC BY 4.0 (teaching) | MIT (functions)
#
# WHY THIS SCRIPT EXISTS
#   The core Module 1 taught you to load, filter and summarise. This advanced
#   companion goes further: multi-level summaries, publication-ready summary
#   TABLES, diversity and frequency metrics used in weed ecology, reshaping,
#   joining, and automated group reporting. These are the data-summary skills
#   that turn a raw survey into the tables and numbers a paper actually needs.
#
# WHAT YOU WILL BE ABLE TO DO
#   1. Produce grouped, multi-statistic summary tables in one pass
#   2. Compute weed-ecology metrics: frequency, relative abundance,
#      importance value, and diversity indices (richness, Shannon, Simpson)
#   3. Reshape between long and wide, and join summary tables together
#   4. Build a compact "summary of summaries" for reporting
#   5. Flag data-quality issues automatically
#
# HOW TO USE
#   Open the WeedR_Advanced folder as an RStudio Project and run line by line.
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0  |  Packages
# -----------------------------------------------------------------------------
# install.packages(c("tidyverse", "vegan"))   # run once
library(tidyverse)
library(vegan)     # for diversity indices

weeds <- read_csv("datasets/weed_survey.csv")


# -----------------------------------------------------------------------------
# STEP 1  |  A complete multi-statistic summary in one pass
# -----------------------------------------------------------------------------
# across() lets you apply several summary functions to a column at once, giving
# a clean, reproducible summary table without repeating yourself.
overall <- weeds |>
  summarise(
    n            = n(),
    total_plants = sum(density_plants_m2),
    mean         = mean(density_plants_m2),
    sd           = sd(density_plants_m2),
    se           = sd(density_plants_m2) / sqrt(n()),
    median       = median(density_plants_m2),
    IQR          = IQR(density_plants_m2),
    min          = min(density_plants_m2),
    max          = max(density_plants_m2),
    pct_zero     = round(100 * mean(density_plants_m2 == 0), 1)
  )
overall

# The same battery of statistics, computed PER management practice, using
# across() with a named list of functions -- the professional idiom:
by_mgmt <- weeds |>
  group_by(management) |>
  summarise(across(density_plants_m2,
                   list(mean = mean, sd = sd,
                        median = median, max = max),
                   .names = "{.fn}")) |>
  arrange(desc(mean))
by_mgmt


# -----------------------------------------------------------------------------
# STEP 2  |  Weed-ecology summary metrics
# -----------------------------------------------------------------------------
# Weed scientists summarise communities with a few standard metrics. Here is how
# to compute each from raw density data.

# (a) FREQUENCY: in what % of plots does each species occur at all?
frequency <- weeds |>
  group_by(weed_species) |>
  summarise(
    plots_present = sum(density_plants_m2 > 0),
    plots_total   = n(),
    frequency_pct = round(100 * mean(density_plants_m2 > 0), 1),
    .groups = "drop"
  )

# (b) MEAN DENSITY and RELATIVE ABUNDANCE
abundance <- weeds |>
  group_by(weed_species) |>
  summarise(mean_density = mean(density_plants_m2), .groups = "drop") |>
  mutate(rel_abundance_pct = round(100 * mean_density / sum(mean_density), 1))

# (c) IMPORTANCE VALUE = relative frequency + relative abundance
#     A simple, widely used index of overall weed importance.
importance <- frequency |>
  left_join(abundance, by = "weed_species") |>
  mutate(
    rel_frequency = 100 * frequency_pct / sum(frequency_pct),
    importance_value = round(rel_frequency + rel_abundance_pct, 1)
  ) |>
  arrange(desc(importance_value)) |>
  select(weed_species, frequency_pct, mean_density,
         rel_abundance_pct, importance_value)
importance
# The species at the top combine high abundance with wide occurrence -- the
# weeds that matter most across the whole region, not just in a few hot spots.


# -----------------------------------------------------------------------------
# STEP 3  |  Diversity indices per plot (vegan)
# -----------------------------------------------------------------------------
# To use vegan we need a WIDE matrix: one row per plot, one column per species,
# cells = density. pivot_wider() reshapes the long data into that matrix.
wide <- weeds |>
  select(quadrat_id, district, management, weed_species, density_plants_m2) |>
  pivot_wider(names_from = weed_species,
              values_from = density_plants_m2,
              values_fill = 0)

# The species columns are everything except the first three ID columns:
species_matrix <- wide |> select(-quadrat_id, -district, -management)

# Compute richness, Shannon and Simpson diversity per plot:
diversity_summary <- wide |>
  select(quadrat_id, district, management) |>
  mutate(
    richness = rowSums(species_matrix > 0),          # number of species present
    shannon  = vegan::diversity(species_matrix, "shannon"),
    simpson  = vegan::diversity(species_matrix, "simpson"),
    evenness = shannon / log(richness)               # Pielou's evenness
  )
head(diversity_summary)

# Now summarise diversity BY management -- do integrated systems have more or
# fewer, more or less even, weed communities?
diversity_by_mgmt <- diversity_summary |>
  group_by(management) |>
  summarise(
    mean_richness = round(mean(richness), 2),
    mean_shannon  = round(mean(shannon), 3),
    mean_simpson  = round(mean(simpson), 3),
    mean_evenness = round(mean(evenness, na.rm = TRUE), 3),
    .groups = "drop"
  )
diversity_by_mgmt


# -----------------------------------------------------------------------------
# STEP 4  |  Reshaping and joining -- building a report table
# -----------------------------------------------------------------------------
# A wide species x management table of mean densities, the format papers use:
report_table <- weeds |>
  group_by(weed_species, management) |>
  summarise(mean_density = round(mean(density_plants_m2), 1), .groups = "drop") |>
  pivot_wider(names_from = management, values_from = mean_density) |>
  # join on the importance value so the table is ordered by what matters:
  left_join(importance |> select(weed_species, importance_value),
            by = "weed_species") |>
  arrange(desc(importance_value))
report_table

# Save the key summaries for your paper/report:
write_csv(importance, "datasets/summary_importance_values.csv")
write_csv(diversity_by_mgmt, "datasets/summary_diversity_by_management.csv")
write_csv(report_table, "datasets/summary_report_table.csv")


# -----------------------------------------------------------------------------
# STEP 5  |  Automated group reporting with group_modify()
# -----------------------------------------------------------------------------
# When you need the SAME summary for every district, group_modify() runs a
# function per group and stacks the results -- no copy-paste, fully reproducible.
district_reports <- weeds |>
  group_by(district) |>
  group_modify(~ {
    .x |>
      group_by(management) |>
      summarise(total_density = sum(density_plants_m2),
                mean_density  = round(mean(density_plants_m2), 1),
                n_species     = n_distinct(weed_species[density_plants_m2 > 0]),
                .groups = "drop")
  })
district_reports


# -----------------------------------------------------------------------------
# STEP 6  |  Automated data-quality checks
# -----------------------------------------------------------------------------
# Before trusting any summary, screen the data. These checks catch the errors
# that silently corrupt analyses.
quality_report <- list(
  n_rows            = nrow(weeds),
  n_missing         = sum(is.na(weeds$density_plants_m2)),
  n_negative        = sum(weeds$density_plants_m2 < 0, na.rm = TRUE),
  n_duplicated_rows = sum(duplicated(weeds)),
  density_range     = range(weeds$density_plants_m2, na.rm = TRUE),
  # outliers beyond 3 SD from the mean:
  n_extreme = sum(abs(scale(weeds$density_plants_m2)) > 3, na.rm = TRUE)
)
quality_report
# A clean dataset shows 0 missing, 0 negative, 0 duplicates, and few extremes.
# Any non-zero here is a prompt to investigate BEFORE analysing.


# -----------------------------------------------------------------------------
# SELF-CHECK EXERCISES
# -----------------------------------------------------------------------------
# 1. Compute the importance value using only the Kurigram district. Does the
#    ranking of the top three weeds change?
# 2. Add Pielou's evenness to diversity_by_mgmt and interpret it.
# 3. Build a wide table of FREQUENCY (not density) by district.
# 4. Write a group_modify() report that returns the single most abundant species
#    in each management practice.
#
# Worked solutions are in the companion guide (PDF and Word).
# =============================================================================
# END OF ADVANCED MODULE 1A
# =============================================================================
