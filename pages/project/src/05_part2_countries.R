# ---------------------------------------------------------------------------
# Script:   05_part2_countries.R
# Location: pages/project/src/05_part2_countries.R
# Purpose:  Part 2 of the project: which countries lead. Builds three figures:
#             fig04  Ranking of the largest emitters over time   (bump chart)
#             fig05  Top 15 emitters' share of the world by year (heatmap)
#             fig06  Share of emissions vs share of population   (scatter)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig04_rank_bump.png
#           pages/project/figs/fig05_country_share_heatmap.png
#           pages/project/figs/fig06_emissions_vs_population.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first. Run from project root.
#           World totals = sum over countries (excludes land use / LULUCF and
#           international aviation and shipping).
# ---------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)
library(ggrepel)    # non-overlapping labels; install once with install.packages("ggrepel")

# ---- Shared settings (same as Part 1) ---------------------------------------
theme_project <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title          = element_text(face = "bold", size = rel(1.15)),
      plot.subtitle       = element_text(colour = "grey30", margin = margin(b = 8)),
      plot.title.position = "plot",
      panel.grid.minor    = element_blank(),
      legend.position     = "bottom",
      legend.title        = element_blank()
    )
}

short_region <- function(x) {
  case_when(
    grepl("^Middle East", x)   ~ "Middle East, N. Africa, Afg. & Pak.",
    grepl("^Latin America", x) ~ "Latin America & Carib.",
    TRUE ~ x
  )
}

# Warm = regions whose share grew, neutrals = stable, blues = share fell
region_cols <- c(
  "East Asia & Pacific"                 = "#C0583F",
  "South Asia"                          = "#E3A04F",
  "Middle East, N. Africa, Afg. & Pak." = "#EDC79B",
  "Sub-Saharan Africa"                  = "#CFC6B6",
  "Latin America & Carib."              = "#A9B8A3",
  "Europe & Central Asia"               = "#2F5D8A",
  "North America"                       = "#86AACB"
)

# Shorter country names for labels
short_country <- function(x) {
  recode(x,
    "Russian Federation" = "Russia",
    "Iran, Islamic Rep." = "Iran",
    "Korea, Rep."        = "South Korea",
    "Egypt, Arab Rep."   = "Egypt",
    "Viet Nam"           = "Vietnam",
    "United Kingdom"     = "UK",
    "United States"      = "US",
    "Venezuela, RB"      = "Venezuela",
    "Congo, Dem. Rep."   = "DR Congo"
  )
}

save_fig <- function(plot, name, width = 9, height = 5.5) {
  dir.create("pages/project/figs", recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path("pages/project/figs", paste0(name, ".png")),
         plot, width = width, height = height, dpi = 300, bg = "white")
}

# ---- Data --------------------------------------------------------------------
cw <- readRDS("pages/project/data/cleaned/countries_wide.Rds") |>
  as_tibble() |>
  mutate(region  = factor(short_region(region), levels = names(region_cols)),
         country = short_country(country))

base_year <- 1990
yr_cov <- cw |> filter(!is.na(ghg_total)) |> count(year)
latest <- max(yr_cov$year[yr_cov$n >= 0.9 * max(yr_cov$n)])
message("Using ", base_year, " to ", latest)

ghg <- cw |> filter(year >= base_year, year <= latest, !is.na(ghg_total))

world <- ghg |> group_by(year) |> summarise(world = sum(ghg_total), .groups = "drop")

# =============================================================================
# FIG 4. Ranking of the largest emitters over time (bump chart)
#   - only the big movers are coloured (warm = rose, blue = fell), others grey
#   - chart is cut off at rank 26; countries that fall further get a note
# =============================================================================
bump_years <- sort(unique(c(seq(base_year, latest, by = 5), latest)))
rank_cut   <- 26

ranks <- ghg |>
  filter(year %in% bump_years) |>
  group_by(year) |>
  mutate(rank = min_rank(desc(ghg_total))) |>
  ungroup()

# countries that were top 10 at the start or at the end
top_ids <- ranks |>
  filter(year %in% c(base_year, latest), rank <= 10) |>
  distinct(iso3c) |>
  pull(iso3c)

# how far each moved; highlight moves of 5+ places, plus the new #1
moves <- ranks |>
  filter(iso3c %in% top_ids, year %in% c(base_year, latest)) |>
  select(iso3c, year, rank) |>
  pivot_wider(names_from = year, values_from = rank, names_prefix = "r") |>
  rename(r_start = !!paste0("r", base_year), r_end = !!paste0("r", latest)) |>
  mutate(group = case_when(
    r_start - r_end >= 5 | (r_end == 1 & r_start != 1) ~ "Rose",
    r_end - r_start >= 5                             ~ "Fell",
    TRUE                                             ~ "Stable"
  ))

bump <- ranks |>
  filter(iso3c %in% top_ids) |>
  left_join(select(moves, iso3c, group), by = "iso3c") |>
  mutate(group = factor(group, levels = c("Stable", "Rose", "Fell")))

bump_start <- bump |> filter(year == base_year)
bump_end   <- bump |> filter(year == latest)
end_in     <- bump_end |> filter(rank <= rank_cut)
end_out    <- bump_end |> filter(rank >  rank_cut)            # fell off the chart

move_cols <- c(Stable = "#C9C9C9", Rose = "#C0583F", Fell = "#2F5D8A")

fig04 <- ggplot(bump, aes(year, rank, group = country, colour = group)) +
  # grey lines first, highlighted lines on top
  geom_line(data = filter(bump, group == "Stable"), linewidth = 0.8) +
  geom_point(data = filter(bump, group == "Stable"), size = 2) +
  geom_line(data = filter(bump, group != "Stable"), linewidth = 1.5) +
  geom_point(data = filter(bump, group != "Stable"), size = 2.8) +
  geom_text(data = bump_start, aes(label = paste0(country, "  ", rank)),
            hjust = 1, nudge_x = -0.8, size = 3.3, colour = "grey20") +
  geom_text(data = end_in, aes(label = paste0(rank, "  ", country)),
            hjust = 0, nudge_x = 0.8, size = 3.3, colour = "grey20") +
  geom_text(data = end_out, aes(y = rank_cut, label = paste0(country, ": ", rank, " (below chart)")),
            hjust = 0, nudge_x = 0.8, size = 3.3, colour = "grey20") +
  scale_y_reverse(breaks = NULL) +
  scale_x_continuous(breaks = bump_years, expand = expansion(add = c(7, 9))) +
  scale_colour_manual(values = move_cols) +
  coord_cartesian(ylim = c(rank_cut + 0.3, 0.5)) +             # cut off at rank 26
  labs(title = "How the ranking of the largest emitters has changed",
       subtitle = paste0("Rank by total greenhouse gas emissions, countries in the top 10 in ",
                         base_year, " or ", latest, ".\nColoured: countries that rose (red) or fell (blue) ",
                         "5+ places, and the new #1"),
       x = NULL, y = NULL) +
  theme_project() +
  theme(legend.position = "none",
        panel.grid.major.x = element_line(colour = "grey92"),
        panel.grid.major.y = element_blank())
save_fig(fig04, "fig04_rank_bump", width = 10, height = 6.5)

# =============================================================================
# FIG 5. Top 15 emitters' share of world emissions, by year (heatmap)
#   - stepped colour bands so small countries' changes are visible
#   - 1990 and latest values printed in the cells
# =============================================================================
top15 <- ghg |>
  filter(year == latest) |>
  slice_max(ghg_total, n = 15) |>
  pull(iso3c)

band_labels <- c("Under 1%", "1-2%", "2-5%", "5-10%", "10-20%", "20% or more")
band_cols   <- c("#F2EEE4", "#D3DDD6", "#9DC1BD", "#5E9AA0", "#3A6F80", "#23394A")  # sand -> teal -> slate
names(band_cols) <- band_labels

heat <- ghg |>
  filter(iso3c %in% top15) |>
  left_join(world, by = "year") |>
  mutate(share = ghg_total / world,
         band  = cut(share, breaks = c(-Inf, 0.01, 0.02, 0.05, 0.10, 0.20, Inf),
                     labels = band_labels, right = FALSE),
         txt_col = ifelse(as.integer(band) >= 4, "white", "grey15"))

heat_order <- heat |> filter(year == latest) |> arrange(share) |> pull(country)
heat <- heat |> mutate(country = factor(country, levels = heat_order))

fig05 <- ggplot(heat, aes(year, country, fill = band)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  geom_text(data = filter(heat, year %in% c(base_year, latest)),
            aes(label = number(share * 100, accuracy = 0.1), colour = txt_col),
            size = 2.5) +
  scale_fill_manual(values = band_cols, drop = FALSE,
                    name = "Share of world emissions (%)") +
  scale_colour_identity() +
  scale_x_continuous(breaks = sort(unique(c(seq(base_year, latest, 5), latest))),
                     expand = c(0, 0)) +
  labs(title = "Share of world emissions held by today's 15 largest emitters",
       subtitle = paste0("Each country's share of global greenhouse gas emissions, ",
                         base_year, "-", latest, ". Numbers show the share (%) in ",
                         base_year, " and ", latest, "."),
       x = NULL, y = NULL) +
  theme_project() +
  theme(panel.grid = element_blank(),
        legend.title = element_text(size = 9.5, colour = "grey30")) +
  guides(fill = guide_legend(title.position = "top", nrow = 1,
                             label.position = "bottom", keywidth = unit(1.6, "cm"),
                             keyheight = unit(0.4, "cm")))
save_fig(fig05, "fig05_country_share_heatmap", width = 11, height = 6.5)

# =============================================================================
# FIG 6. Share of world emissions vs share of world population (scatter)
#   - countries with fewer than 1 million people left out
#   - dotted lines at 2x and 1/2 of a population-proportional share
# =============================================================================
pop_share <- ghg |>
  filter(year == latest, !is.na(pop), ghg_total > 0, pop > 0) |>
  mutate(ghg_share = ghg_total / sum(ghg_total),            # shares of the full world
         pop_share = pop / sum(pop),
         ratio     = ghg_share / pop_share) |>
  filter(pop >= 1e6)                                        # then drop micro-states

label_ids <- pop_share |>
  filter(rank(desc(ghg_share)) <= 10 | rank(desc(pop_share)) <= 8) |>
  pull(iso3c)

rng <- range(c(pop_share$pop_share, pop_share$ghg_share))

fig06 <- ggplot(pop_share, aes(pop_share, ghg_share)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey45") +
  geom_abline(slope = 1, intercept = log10(2),   linetype = "dotted", colour = "grey60") +
  geom_abline(slope = 1, intercept = log10(0.5), linetype = "dotted", colour = "grey60") +
  geom_point(aes(fill = region), shape = 21, colour = "grey30", stroke = 0.3,
             size = 2.6, alpha = 0.9) +
  geom_text_repel(data = filter(pop_share, iso3c %in% label_ids),
                  aes(label = country), size = 3.1, colour = "grey15",
                  min.segment.length = 0, segment.colour = "grey60",
                  box.padding = 0.4, max.overlaps = Inf, seed = 42) +
  annotate("text", x = rng[1], y = rng[2],
           label = "Above the line: larger share of\nemissions than of population",
           hjust = 0, vjust = 1, size = 3.1, colour = "grey40") +
  annotate("text", x = rng[2], y = rng[1],
           label = "Below the line: smaller share of\nemissions than of population",
           hjust = 1, vjust = 0, size = 3.1, colour = "grey40") +
  scale_x_log10(breaks = 10^(-5:0), labels = label_percent(drop0trailing = TRUE)) +
  scale_y_log10(breaks = 10^(-5:0), labels = label_percent(drop0trailing = TRUE)) +
  scale_fill_manual(values = region_cols) +
  coord_equal(xlim = rng, ylim = rng) +
  labs(title = "Share of world emissions vs. share of world population",
       subtitle = paste0("Each point is a country with at least 1 million people, ", latest,
                         " (log scales).\nDashed line: equal share. Dotted lines: twice and half ",
                         "a country's share of world population."),
       x = "Share of world population", y = "Share of world greenhouse gas emissions") +
  theme_project() +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE,
                             override.aes = list(size = 3.2, alpha = 1)))
save_fig(fig06, "fig06_emissions_vs_population", width = 9.5, height = 9.5)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 4 - Ranks, ", base_year, " vs ", latest, ":\n", sep = "")
print(bump |> filter(year %in% c(base_year, latest)) |>
        select(country, year, rank) |>
        pivot_wider(names_from = year, values_from = rank) |>
        arrange(.data[[as.character(latest)]]), n = Inf)

cat("\nFig 5 - Share of world emissions, top 15:\n")
print(heat |> filter(year %in% c(base_year, 2005, latest)) |>
        mutate(share = percent(share, 0.1)) |>
        select(country, year, share) |>
        pivot_wider(names_from = year, values_from = share) |>
        arrange(desc(country)), n = Inf)

cat("\nFig 6 - Emissions share / population share (labelled countries):\n")
print(pop_share |> filter(iso3c %in% label_ids) |>
        transmute(country, pop_share = percent(pop_share, 0.1),
                  ghg_share = percent(ghg_share, 0.1), ratio = round(ratio, 2)) |>
        arrange(desc(ratio)), n = Inf)
