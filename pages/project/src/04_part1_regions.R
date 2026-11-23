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
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first. Run from project root.
#           Regional totals = sum of countries in each region (excludes land
#           use / LULUCF and international aviation and shipping).
# ---------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)

# ---- Shared settings ---------------------------------------------------------
# No source caption on the figures; attribution goes in a note on the page.

theme_project <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title            = element_text(face = "bold", size = rel(1.15)),
      plot.subtitle         = element_text(colour = "grey30", margin = margin(b = 8)),
      plot.title.position   = "plot",
      panel.grid.minor      = element_blank(),
      legend.position       = "bottom",
      legend.title          = element_blank()
    )
}

# Shorter region names; same order and colours in every figure.
# Note: since 2024 the World Bank groups Afghanistan and Pakistan with the
# Middle East & North Africa (previously South Asia).
short_region <- function(x) {
  case_when(
    grepl("^Middle East", x)   ~ "Middle East, N. Africa, Afg. & Pak.",
    grepl("^Latin America", x) ~ "Latin America & Carib.",
    TRUE ~ x
  )
}

# Palette carries the story: warm = regions whose share grew,
# muted neutrals = roughly stable, cool blues = regions whose share fell.
# Order = stacking order from the bottom up (growers sit on the baseline).
region_cols <- c(
  "East Asia & Pacific"                 = "#C0583F",  # terracotta
  "South Asia"                          = "#E3A04F",  # saffron
  "Middle East, N. Africa, Afg. & Pak." = "#EDC79B",  # peach
  "Sub-Saharan Africa"                  = "#CFC6B6",  # sand
  "Latin America & Carib."              = "#A9B8A3",  # sage
  "Europe & Central Asia"               = "#2F5D8A",  # navy
  "North America"                       = "#86AACB"   # steel blue
)

save_fig <- function(plot, name, width = 9, height = 5.5) {
  dir.create("pages/project/figs", recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path("pages/project/figs", paste0(name, ".png")),
         plot, width = width, height = height, dpi = 300, bg = "white")
}

# ---- Data --------------------------------------------------------------------
cw <- readRDS("pages/project/data/cleaned/countries_wide.Rds") |>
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
# =============================================================================
# Label each layer at its vertical middle in the final year
f1_labels <- region_year |>
  filter(year == latest) |>
  arrange(region) |>                            # bottom layer (East Asia) first
  mutate(top = cumsum(ghg), mid = (top - ghg / 2) / 1000)

x_breaks <- sort(unique(c(seq(base_year, latest, by = 5), latest)))

fig01 <- ggplot(region_year, aes(year, ghg / 1000, fill = fct_rev(region))) +
  geom_area(colour = "white", linewidth = 0.25) +
  geom_text(data = f1_labels, aes(x = latest + 0.6, y = mid, label = region),
            inherit.aes = FALSE, hjust = 0, size = 3.3, colour = "grey20") +
  scale_fill_manual(values = region_cols) +
  scale_y_continuous(labels = label_number(suffix = " Gt"),
                     expand = expansion(mult = c(0, 0.04))) +   # starts at zero
  scale_x_continuous(breaks = x_breaks, expand = c(0, 0)) +
  coord_cartesian(xlim = c(base_year, latest), clip = "off") +   # gridlines stop at data
  labs(title = "Global greenhouse gas emissions by region",
       subtitle = paste0("Billion tonnes of CO2-equivalent per year, ", base_year, "-", latest),
       x = NULL, y = NULL) +
  theme_project() +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        plot.margin = margin(10, 175, 10, 10))
save_fig(fig01, "fig01_region_area", width = 10, height = 5.8)

# =============================================================================
# FIG 2. Regional shares in three snapshot years (100% stacked bar)
# =============================================================================
snap_years <- unique(c(base_year, 2005, latest))

region_share <- region_year |>
  group_by(year) |>
  mutate(share = ghg / sum(ghg)) |>
  ungroup()

# Dark text on light slices, white text on dark slices
dark_slices <- c("East Asia & Pacific", "Europe & Central Asia")

# Round shares to whole percents that add up to exactly 100 in each year
# (largest-remainder method: round down, then give the leftover points to
# the slices with the largest remainders).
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
         label   = ifelse(share >= 0.035, paste0(pct, "%"), ""),   # label all but tiny slices
         txt_col = ifelse(region %in% dark_slices, "white", "grey15"))

fig02 <- ggplot(fig02_data, aes(share, year_f, fill = region)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.4,
           position = position_stack(reverse = TRUE)) +           # first region on the left
  geom_text(aes(label = label, colour = txt_col, group = region),
            position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.3) +
  scale_fill_manual(values = region_cols) +
  scale_colour_identity() +
  scale_x_continuous(labels = percent, breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.02))) +     # room for "100%"
  labs(title = "Each region's share of world greenhouse gas emissions",
       subtitle = "Share of the global total in selected years",
       x = NULL, y = NULL) +
  theme_project() +
  theme(panel.grid.major  = element_blank(),        # every slice is labelled,
        axis.text.x       = element_blank(),        # so no x-axis or gridlines
        plot.margin = margin(10, 20, 10, 10)) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))             # legend reads in bar order
save_fig(fig02, "fig02_region_share_bar", width = 10, height = 4.8)

# =============================================================================
# FIG 3. Change in each region's share, 1990 vs latest (dumbbell)
# =============================================================================
dumb <- region_share |>
  filter(year %in% c(base_year, latest)) |>
  select(region, year, share) |>
  pivot_wider(names_from = year, values_from = share, names_prefix = "y") |>
  rename(start = !!paste0("y", base_year), end = !!paste0("y", latest)) |>
  mutate(region = as.character(region)) |>
  # Change in points uses the same rounded percentages shown in graph 2,
  # so the two graphs never disagree (e.g. 22% -> 42% reads as +20 pts).
  left_join(fig02_data |> filter(year == base_year) |>
              transmute(region = as.character(region), pct_start = pct), by = "region") |>
  left_join(fig02_data |> filter(year == latest) |>
              transmute(region = as.character(region), pct_end = pct), by = "region") |>
  mutate(
    region  = fct_reorder(factor(region, levels = names(region_cols)), end),
    change  = pct_end - pct_start,                         # percentage points
    chg_lab = case_when(change == 1  ~ "+1 pt",
                        change == -1 ~ "\u22121 pt",
                        change > 0   ~ paste0("+", change, " pts"),
                        change < 0   ~ paste0("\u2212", abs(change), " pts"),
                        TRUE         ~ "no change"),
    # stop the arrow just short of the 2024 dot so the head stays visible
    arrow_end = end - sign(end - start) * 0.006,
    lab_x     = pmax(start, end) + 0.015
  )

dumb_long <- dumb |>
  pivot_longer(c(start, end), names_to = "when", values_to = "share") |>
  mutate(when = factor(ifelse(when == "start", base_year, latest),
                       levels = c(base_year, latest)))

year_cols <- setNames(c("#BDBDBD", "#2B2B2B"), c(base_year, latest))  # neutral: light = then, dark = now

fig03 <- ggplot(dumb) +
  # arrow from 1990 to latest (skipped when the change is under 1 point)
  geom_segment(data = filter(dumb, abs(change) >= 1),
               aes(x = start, xend = arrow_end, y = region, yend = region),
               colour = "grey60", linewidth = 0.9,
               arrow = arrow(length = unit(0.16, "cm"), type = "closed")) +
  geom_point(data = dumb_long, aes(share, region, colour = when), size = 3.8) +
  geom_text(aes(x = lab_x, y = region, label = chg_lab),
            hjust = 0, size = 3.3, colour = "grey25") +
  scale_colour_manual(values = year_cols) +
  scale_y_discrete(limits = levels(dumb$region)) +                  # keep the sort order
  scale_x_continuous(labels = percent, limits = c(0, NA),          # starts at 0%
                     expand = expansion(mult = c(0, 0.12))) +       # room for labels
  labs(title = "Change in each region's share of world emissions",
       subtitle = paste0("Share of global greenhouse gas emissions, ", base_year, " vs. ", latest,
                         "; pts = percentage points"),
       x = NULL, y = NULL) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        legend.position = "top", legend.justification = "left")
save_fig(fig03, "fig03_region_share_dumbbell", width = 9.5, height = 5)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nWorld total (Gt CO2e):\n")
print(region_year |> group_by(year) |> summarise(world_gt = round(sum(ghg) / 1000, 1)) |>
        filter(year %in% snap_years))
cat("\nRegional shares:\n")
print(region_share |> filter(year %in% snap_years) |>
        mutate(share = percent(share, 0.1)) |> select(region, year, share) |>
        pivot_wider(names_from = year, values_from = share), n = Inf)
