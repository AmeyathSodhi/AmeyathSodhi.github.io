# ---------------------------------------------------------------------------
# Script:   04_part1_regions.R
# Location: pages/project/src/04_part1_regions.R
# Purpose:  Part 1 of the project: where global greenhouse gas emissions come
#           from, by World Bank region. Builds three figures:
#             fig01  World emissions by region over time   (stacked area)
#             fig02  Regional shares, 1990 / 2005 / latest (100% stacked bar)
#             fig03  Change in regional share, 1990 vs latest (dumbbell)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig01_region_area.png
#           pages/project/figs/fig02_region_share_bar.png
#           pages/project/figs/fig03_region_share_dumbbell.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           Regional totals = sum of countries in each region (excludes land
#           use / LULUCF and international aviation and shipping).
#           Titles state each figure's main message rather than its topic
#           (course slides on titles; Borkin et al., 2016).
# ---------------------------------------------------------------------------

library(here)
library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)

# Shared theme, palette and save function
source(here("pages", "project", "src", "functions", "theme_climate.R"))

# No source caption on the figures; attribution goes in a note on the page.

# ---- Data --------------------------------------------------------------------
cw <- readRDS(here("pages", "project", "data", "cleaned", "countries_wide.Rds")) |>
  mutate(region = factor(short_region(region), levels = names(region_cols)))

base_year <- 1990
# Latest year = last year where at least 90% of countries report emissions
yr_cov <- cw |> filter(!is.na(ghg_total)) |> count(year)
latest <- max(yr_cov$year[yr_cov$n >= 0.9 * max(yr_cov$n)])
message("Using ", base_year, " to ", latest)

region_year <- cw |>
  filter(year >= base_year, year <= latest, !is.na(ghg_total)) |>
  group_by(year, region) |>
  summarise(ghg = sum(ghg_total), .groups = "drop")

# =============================================================================
# FIG 1. World emissions by region over time (stacked area)
#   - regions labelled directly at the right edge, so no legend to look up
#   - y-axis starts at zero: the stack is a part-to-whole total, and a
#     truncated axis would distort the size of each layer
# =============================================================================
world_start <- sum(region_year$ghg[region_year$year == base_year])
world_end   <- sum(region_year$ghg[region_year$year == latest])
eap_add     <- with(region_year,
                    ghg[year == latest   & region == "East Asia & Pacific"] -
                    ghg[year == base_year & region == "East Asia & Pacific"])
growth_pct  <- round(100 * (world_end / world_start - 1))
eap_pct     <- round(100 * eap_add / (world_end - world_start))

f1_labels <- region_year |>
  filter(year == latest) |>
  arrange(region) |>                            # bottom layer (East Asia) first
  mutate(top = cumsum(ghg), mid = (top - ghg / 2) / 1000,
         # highlighted regions take their fill colour; grey (context) regions
         # use one light grey so every label stays readable on the dark page
         lab_col = ifelse(region %in% c("East Asia & Pacific",
                                        "Europe & Central Asia", "North America"),
                          region_cols[as.character(region)], clim$subtext))

x_breaks <- sort(unique(c(seq(base_year, latest, by = 5), latest)))

fig01 <- ggplot(region_year, aes(year, ghg / 1000, fill = fct_rev(region))) +
  geom_area(colour = clim$bg, linewidth = 0.3) +
  geom_text(data = f1_labels,
            aes(x = latest + 0.6, y = mid, label = region, colour = lab_col),
            inherit.aes = FALSE, hjust = 0, size = 3.4, fontface = "bold") +
  scale_fill_manual(values = region_cols) +
  scale_colour_identity() +
  scale_y_continuous(labels = label_number(suffix = " Gt"),
                     expand = expansion(mult = c(0, 0.04))) +
  scale_x_continuous(breaks = x_breaks, expand = c(0, 0)) +
  coord_cartesian(xlim = c(base_year, latest), clip = "off") +
  labs(title = paste0("Global emissions rose ", growth_pct, "% after ", base_year,
                      ", and East Asia & Pacific supplied ", eap_pct,
                      "% of the increase"),
       subtitle = paste0("Annual greenhouse gas emissions by World Bank region, ",
                         "billion tonnes of CO₂-equivalent, ",
                         base_year, "–", latest),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        plot.margin = margin(14, 200, 12, 14))
save_fig(fig01, "fig01_region_area", width = 10.5, height = 5.8)

# =============================================================================
# FIG 2. Regional shares in three snapshot years (100% stacked bar)
#   - legend order matches the left-to-right order of the bar segments
#     (Huestegge & Philipp, 2011)
#   - every slice labelled, so the x-axis and gridlines are removed
# =============================================================================
snap_years <- unique(c(base_year, 2005, latest))

region_share <- region_year |>
  group_by(year) |>
  mutate(share = ghg / sum(ghg)) |>
  ungroup()

# Round shares to whole percents that add up to exactly 100 in each year
# (largest-remainder method).
round_to_100 <- function(x) {
  raw  <- x * 100
  out  <- floor(raw)
  left <- 100 - sum(out)
  if (left > 0) {
    idx <- order(raw - out, decreasing = TRUE)[seq_len(left)]
    out[idx] <- out[idx] + 1
  }
  out
}

fig02_data <- region_share |>
  filter(year %in% snap_years) |>
  group_by(year) |>
  mutate(pct = round_to_100(share)) |>
  ungroup() |>
  mutate(year_f  = factor(year, levels = rev(snap_years)),
         label   = ifelse(share >= 0.035, paste0(pct, "%"), ""),
         txt_col = text_on(region_cols[as.character(region)]))

fig02 <- ggplot(fig02_data, aes(share, year_f, fill = region)) +
  geom_col(width = 0.68, colour = clim$bg, linewidth = 0.6,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = label, colour = txt_col, group = region),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 3.4, fontface = "bold") +
  scale_fill_manual(values = region_cols) +
  scale_colour_identity() +
  scale_x_continuous(expand = expansion(mult = c(0, 0.01))) +
  labs(title = "East Asia & Pacific replaced Europe & Central Asia as the largest source of emissions",
       subtitle = "Each region's share of global greenhouse gas emissions in selected years",
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text.x      = element_blank(),
        axis.text.y      = element_text(colour = clim$text, face = "bold",
                                        size = rel(1.05))) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))
save_fig(fig02, "fig02_region_share_bar", width = 10.5, height = 4.8)

# =============================================================================
# FIG 3. Change in each region's share, 1990 vs latest (dumbbell)
#   - the difference is shown directly ("+20 pts") so readers do not have
#     to compute it (Boger et al., 2021)
#   - arrow colour repeats the page-wide meaning: amber = gained share,
#     green = lost share, grey = changed by under 1 point
#   - "1990" and "2024" labelled on the top row instead of a legend
# =============================================================================
dumb <- region_share |>
  filter(year %in% c(base_year, latest)) |>
  select(region, year, share) |>
  pivot_wider(names_from = year, values_from = share, names_prefix = "y") |>
  rename(start = !!paste0("y", base_year), end = !!paste0("y", latest)) |>
  mutate(region = as.character(region)) |>
  # Change uses the same rounded percentages shown in figure 2,
  # so the two figures never disagree (e.g. 22% -> 42% reads as +20 pts).
  left_join(fig02_data |> filter(year == base_year) |>
              transmute(region = as.character(region), pct_start = pct), by = "region") |>
  left_join(fig02_data |> filter(year == latest) |>
              transmute(region = as.character(region), pct_end = pct), by = "region") |>
  mutate(
    region    = fct_reorder(factor(region, levels = names(region_cols)), end),
    change    = pct_end - pct_start,
    direction = case_when(change >= 1  ~ "rose",
                          change <= -1 ~ "fell",
                          TRUE         ~ "flat"),
    chg_lab   = case_when(change == 1  ~ "+1 pt",
                          change == -1 ~ "−1 pt",
                          change > 0   ~ paste0("+", change, " pts"),
                          change < 0   ~ paste0("−", abs(change), " pts"),
                          TRUE         ~ "no change"),
    arrow_end = end - sign(end - start) * 0.007,
    lab_x     = pmax(start, end) + 0.018
  )

dir_cols <- c(rose = clim$rose, fell = clim$fell, flat = clim$context2)

top_row <- dumb |> filter(region == levels(dumb$region)[nlevels(dumb$region)])
eap_chg <- dumb$change[dumb$region == "East Asia & Pacific"]
eca_chg <- dumb$change[dumb$region == "Europe & Central Asia"]

fig03 <- ggplot(dumb, aes(y = region)) +
  geom_segment(data = filter(dumb, direction != "flat"),
               aes(x = start, xend = arrow_end, yend = region, colour = direction),
               linewidth = 1.1,
               arrow = arrow(length = unit(0.17, "cm"), type = "closed")) +
  geom_point(aes(x = start), shape = 21, size = 3.6, stroke = 1.1,
             colour = clim$context2, fill = clim$bg) +
  geom_point(aes(x = end, fill = direction), shape = 21, size = 3.9,
             stroke = 0.6, colour = clim$bg) +
  geom_text(aes(x = lab_x, label = chg_lab, colour = direction),
            hjust = 0, size = 3.5, fontface = "bold") +
  # year labels above the top row replace a legend
  geom_text(data = top_row, aes(x = start, label = base_year),
            nudge_y = 0.45, size = 3.2, colour = clim$subtext) +
  geom_text(data = top_row, aes(x = end, label = latest),
            nudge_y = 0.45, size = 3.2, colour = clim$text, fontface = "bold") +
  scale_colour_manual(values = dir_cols, guide = "none") +
  scale_fill_manual(values = dir_cols, guide = "none") +
  scale_y_discrete(limits = levels(dumb$region), expand = expansion(add = c(0.6, 0.9))) +
  scale_x_continuous(labels = percent, limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.14))) +
  labs(title = paste0("East Asia & Pacific gained ", eap_chg,
                      " points of world emissions as Europe & Central Asia lost ",
                      abs(eca_chg)),
       subtitle = paste0("Each region's share of global greenhouse gas emissions, ",
                         base_year, " (hollow) to ", latest,
                         " (filled); pts = percentage points"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig03, "fig03_region_share_dumbbell", width = 10, height = 5.2)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nWorld total (Gt CO2e):\n")
print(region_year |> group_by(year) |> summarise(world_gt = round(sum(ghg) / 1000, 1)) |>
        filter(year %in% snap_years))
cat("\nRegional shares:\n")
print(region_share |> filter(year %in% snap_years) |>
        mutate(share = percent(share, 0.1)) |> select(region, year, share) |>
        pivot_wider(names_from = year, values_from = share), n = Inf)
