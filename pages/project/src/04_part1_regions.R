# ---------------------------------------------------------------------------
# Script:   04_part1_regions.R
# Location: pages/project/src/04_part1_regions.R
# Purpose:  Part 1 of the project: where global greenhouse gas emissions come
#           from, by World Bank region. Each figure makes one point:
#             fig01  The world total grew, mostly because of East Asia
#                    (2-layer stacked area)
#             fig02  East Asia overtook Europe as the largest source
#                    (line chart of regional shares)
#             fig03  The gains and losses were concentrated in three regions
#                    (diverging bar chart of change in share)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig01_world_total_area.png
#           pages/project/figs/fig02_region_share_lines.png
#           pages/project/figs/fig03_region_share_change.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           Regional totals = sum of countries in each region (excludes land
#           use / LULUCF and international aviation and shipping).
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Lines for trends over time, bars for comparing categories
#     (Zacks & Tversky, 1999).
#   - Colour only the regions the message is about; the rest are grey
#     context, labelled directly instead of with a legend (Boger et al., 2021;
#     course slides on attention).
#   - Show differences directly rather than asking readers to compute them
#     (Boger et al., 2021); sort bars by value (Fygenson et al., 2023).
# ---------------------------------------------------------------------------

library(here)
library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)

# Shared theme, palette and save function
source(here("pages", "project", "src", "functions", "theme_climate.R"))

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

region_share <- region_year |>
  group_by(year) |>
  mutate(share = ghg / sum(ghg)) |>
  ungroup()

x_breaks <- sort(unique(c(seq(base_year, latest, by = 5), latest)))
focus    <- c("East Asia & Pacific", "Europe & Central Asia", "North America")

# =============================================================================
# FIG 1. The world total grew, mostly because of East Asia & Pacific
#   - only two layers: East Asia & Pacific and everyone else, so the one
#     comparison that matters is easy to see
#   - world totals printed at both ends; y-axis starts at zero
# =============================================================================
fig01_data <- region_year |>
  mutate(group = ifelse(region == "East Asia & Pacific",
                        "East Asia & Pacific", "Rest of the world")) |>
  group_by(year, group) |>
  summarise(gt = sum(ghg) / 1000, .groups = "drop") |>
  mutate(group = factor(group, levels = c("Rest of the world", "East Asia & Pacific")))

totals <- fig01_data |> group_by(year) |> summarise(gt = sum(gt), .groups = "drop")
tot_start  <- totals$gt[totals$year == base_year]
tot_end    <- totals$gt[totals$year == latest]
eap        <- fig01_data |> filter(group == "East Asia & Pacific")
eap_start  <- eap$gt[eap$year == base_year]
eap_end    <- eap$gt[eap$year == latest]
growth_pct <- round(100 * (tot_end / tot_start - 1))
eap_pct    <- round(100 * (eap_end - eap_start) / (tot_end - tot_start))

fig01 <- ggplot(fig01_data, aes(year, gt, fill = group)) +
  geom_area(colour = clim$bg, linewidth = 0.4) +
  # layer labels inside the layers
  annotate("text", x = 2016, y = eap_end * 0.45, label = "East Asia & Pacific",
           colour = clim$bg, fontface = "bold", size = 4.2) +
  annotate("text", x = 2016, y = eap_end + (tot_end - eap_end) * 0.45,
           label = "Rest of the world", colour = clim$bg, fontface = "bold", size = 4.2) +
  # world totals at each end
  annotate("text", x = base_year, y = tot_start, vjust = -0.8, hjust = 0,
           label = paste0(number(tot_start, 0.1), " Gt"),
           colour = clim$text, fontface = "bold", size = 3.8) +
  annotate("text", x = latest, y = tot_end, vjust = -0.8, hjust = 1,
           label = paste0(number(tot_end, 0.1), " Gt"),
           colour = clim$text, fontface = "bold", size = 3.8) +
  scale_fill_manual(values = c("East Asia & Pacific" = clim$rose,
                               "Rest of the world"   = clim$context4)) +
  scale_y_continuous(labels = label_number(suffix = " Gt"),
                     expand = expansion(mult = c(0, 0.12))) +
  scale_x_continuous(breaks = x_breaks, expand = c(0, 0)) +
  labs(title = paste0("World emissions grew ", growth_pct, "% after ", base_year,
                      ", and East Asia & Pacific accounts for ", eap_pct,
                      "% of that growth"),
       subtitle = paste0("Annual greenhouse gas emissions, billion tonnes of CO₂-equivalent (Gt), ",
                         base_year, "–", latest),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank())
save_fig(fig01, "fig01_world_total_area", width = 10, height = 5.6)

# =============================================================================
# FIG 2. East Asia & Pacific overtook Europe & Central Asia
#   - each region's share of the world over time (a trend, so lines)
#   - three regions in colour, the other four as thin grey context
#   - labels at the line ends replace the legend; the crossover year is marked
# =============================================================================
cross_year <- region_share |>
  filter(region %in% c("East Asia & Pacific", "Europe & Central Asia")) |>
  select(year, region, share) |>
  pivot_wider(names_from = region, values_from = share) |>
  filter(`East Asia & Pacific` > `Europe & Central Asia`) |>
  summarise(y = min(year)) |>
  pull(y)
cross_share <- region_share |>
  filter(year == cross_year, region == "East Asia & Pacific") |> pull(share)

line_cols <- c("East Asia & Pacific"   = clim$rose,
               "Europe & Central Asia" = clim$fell,
               "North America"         = clim$fell_lt)

fig02_data <- region_share |>
  mutate(region = as.character(region),
         is_focus = region %in% focus)

end_labels <- fig02_data |>
  filter(year == latest, is_focus) |>
  mutate(lab = paste0(region, "  ", percent(share, 1)))

fig02 <- ggplot(fig02_data, aes(year, share, group = region)) +
  geom_line(data = filter(fig02_data, !is_focus),
            colour = clim$context3, linewidth = 0.7) +
  geom_line(data = filter(fig02_data, is_focus),
            aes(colour = region), linewidth = 1.6) +
  geom_point(data = filter(fig02_data, is_focus, year %in% c(base_year, latest)),
             aes(colour = region), size = 2.6) +
  geom_text(data = end_labels, aes(label = lab, colour = region),
            hjust = 0, nudge_x = 0.7, size = 3.7, fontface = "bold") +
  annotate("text", x = latest + 0.7, y = 0.07, label = "Four other regions",
           hjust = 0, colour = clim$subtext, size = 3.4) +
  # crossover marker
  annotate("point", x = cross_year, y = cross_share, shape = 21, size = 5,
           stroke = 1.2, colour = clim$text, fill = NA) +
  annotate("text", x = cross_year + 1, y = cross_share + 0.045,
           label = paste0("Largest source from ", cross_year), hjust = 0.5,
           colour = clim$text, size = 3.5) +
  scale_colour_manual(values = line_cols, guide = "none") +
  scale_y_continuous(labels = percent, limits = c(0, 0.45),
                     breaks = seq(0, 0.4, 0.1),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_x_continuous(breaks = x_breaks, expand = expansion(add = c(0.5, 0))) +
  coord_cartesian(xlim = c(base_year, latest), clip = "off") +
  labs(title = paste0("East Asia & Pacific overtook Europe & Central Asia as the ",
                      "largest source of emissions in ", cross_year),
       subtitle = paste0("Each region's share of global greenhouse gas emissions, ",
                         base_year, "–", latest),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        plot.margin = margin(14, 210, 12, 14))
save_fig(fig02, "fig02_region_share_lines", width = 10.5, height = 5.6)

# =============================================================================
# FIG 3. The gains and losses were concentrated in three regions
#   - change in share, 1990 to latest, as bars sorted from largest gain to
#     largest loss; the number is printed on each bar
#   - amber = gained share, green = lost share
# =============================================================================
fig03_data <- region_share |>
  filter(year %in% c(base_year, latest)) |>
  select(region, year, share) |>
  pivot_wider(names_from = year, values_from = share, names_prefix = "y") |>
  rename(start = !!paste0("y", base_year), end = !!paste0("y", latest)) |>
  mutate(change = 100 * (end - start),                    # percentage points
         region = fct_reorder(as.character(region), change),
         dir    = ifelse(change >= 0, "gain", "loss"),
         lab    = paste0(ifelse(change >= 0, "+", "−"),
                         number(abs(change), 0.1), " pts"))

# largest move by any region other than the three in focus (for the title)
other_max <- fig03_data |> filter(!region %in% focus) |> pull(change) |> abs() |> max()
stopifnot(other_max < 5)

fig03 <- ggplot(fig03_data, aes(change, region, fill = dir)) +
  geom_col(width = 0.65) +
  geom_vline(xintercept = 0, colour = clim$subtext, linewidth = 0.5) +
  geom_text(aes(label = lab, colour = dir,
                hjust = ifelse(change >= 0, -0.15, 1.15)),
            size = 3.7, fontface = "bold") +
  scale_fill_manual(values = c(gain = clim$rose, loss = clim$fell), guide = "none") +
  scale_colour_manual(values = c(gain = clim$rose, loss = clim$fell), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x),
                     expand = expansion(mult = 0.18)) +
  labs(title = "Three regions account for almost all of the shift; no other region moved by more than 5 points",
       subtitle = paste0("Change in each region's share of global greenhouse gas emissions, ",
                         base_year, " to ", latest, " (percentage points)"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text, size = rel(1)))
save_fig(fig03, "fig03_region_share_change", width = 10, height = 5)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nWorld total (Gt):", number(tot_start, 0.1), "->", number(tot_end, 0.1),
    " | East Asia & Pacific:", number(eap_start, 0.1), "->", number(eap_end, 0.1), "\n")
cat("East Asia & Pacific became the largest source in", cross_year, "\n")
print(fig03_data |> arrange(desc(change)) |>
        transmute(region, start = percent(start, 0.1), end = percent(end, 0.1),
                  change_pts = round(change, 1)))
