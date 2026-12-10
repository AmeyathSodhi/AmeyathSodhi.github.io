# ---------------------------------------------------------------------------
# Script:   02_clean_wdi.R
# Location: pages/project/src/data/02_clean_wdi.R
# Purpose:  Separate countries from regional/income aggregates, drop empty
#           rows, reshape to long format for {ggplot2}, and report coverage.
# Input:    pages/project/data/wdi_raw.Rds
# Output:   pages/project/data/cleaned/countries_wide.Rds
#           pages/project/data/cleaned/countries_long.Rds
#           pages/project/data/cleaned/aggregates_long.Rds
# Notes:    Run 01_get_wdi.R first. File paths are managed with {here}.
# ---------------------------------------------------------------------------

library(here)
library(dplyr)
library(tidyr)

wdi_raw <- readRDS(here("pages", "project", "data", "wdi_raw.Rds"))
labels  <- readRDS(here("pages", "project", "data", "wdi_indicator_labels.Rds"))

value_vars <- labels$var

# ---- Split countries vs. aggregates -----------------------------------------
# {WDI} labels World, regions, and income groups with region == "Aggregates"
countries_wide <- wdi_raw |>
  filter(region != "Aggregates", !is.na(region)) |>
  select(iso2c, iso3c, country, year, region, income, all_of(value_vars)) |>
  filter(if_any(all_of(value_vars), ~ !is.na(.x))) |>   # drop all-NA rows
  arrange(country, year)

aggregates_wide <- wdi_raw |>
  filter(region == "Aggregates") |>
  select(iso2c, iso3c, country, year, all_of(value_vars)) |>
  arrange(country, year)

# ---- Long format ------------------------------------------------------------
to_long <- function(df) {
  df |>
    pivot_longer(all_of(value_vars), names_to = "var", values_to = "value") |>
    filter(!is.na(value)) |>
    left_join(labels, by = "var")
}

countries_long  <- to_long(countries_wide)
aggregates_long <- to_long(aggregates_wide)

# ---- Save -------------------------------------------------------------------
dir.create(here("pages", "project", "data", "cleaned"), recursive = TRUE, showWarnings = FALSE)

saveRDS(countries_wide,  here("pages", "project", "data", "cleaned", "countries_wide.Rds"))
saveRDS(countries_long,  here("pages", "project", "data", "cleaned", "countries_long.Rds"))
saveRDS(aggregates_long, here("pages", "project", "data", "cleaned", "aggregates_long.Rds"))

# ---- Coverage check: which years and how many countries per indicator -------
coverage <- countries_long |>
  group_by(var) |>
  summarise(
    first_year  = min(year),
    last_year   = max(year),
    n_countries = n_distinct(iso3c),
    .groups = "drop"
  ) |>
  arrange(last_year)

print(coverage, n = Inf)
