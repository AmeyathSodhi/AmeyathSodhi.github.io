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

library(here)
library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)
library(ggrepel)    # non-overlapping labels; install once with install.packages("ggrepel")

# Shared theme, palette, region helpers and save function
source(here("pages", "project", "src", "functions", "theme_climate.R"))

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

# ---- Data --------------------------------------------------------------------
cw <- readRDS(here("pages", "project", "data", "cleaned", "countries_wide.Rds")) |>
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
#   - only the big movers are coloured (amber = rose, green = fell); the rest
#     are grey context, drawn underneath (colour for subject, grey for context)
#   - labels sit at the line ends, coloured to match, so no legend is needed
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

move_cols <- c(Stable = clim$context3, Rose = clim$rose, Fell = clim$fell)
lab_cols  <- c(Stable = clim$subtext,  Rose = clim$rose, Fell = clim$fell)

bump <- ranks |>
  filter(iso3c %in% top_ids) |>
  left_join(select(moves, iso3c, group), by = "iso3c") |>
  mutate(group   = factor(group, levels = c("Stable", "Rose", "Fell")),
         lab_col = lab_cols[as.character(group)])

bump_start <- bump |> filter(year == base_year)
bump_end   <- bump |> filter(year == latest)
end_in     <- bump_end |> filter(rank <= rank_cut)
end_out    <- bump_end |> filter(rank >  rank_cut)            # fell off the chart

# Top-10 countries in 1990 that are outside the top 20 by the latest year
# (UK and Ukraine with the current data); checked so the title stays true
fell_out <- moves |> filter(r_end > 20, r_start <= 10) |> pull(iso3c)
stopifnot(setequal(fell_out, c("GBR", "UKR")))

fig04 <- ggplot(bump, aes(year, rank, group = country, colour = group)) +
  geom_line(data = filter(bump, group == "Stable"), linewidth = 0.9) +
  geom_point(data = filter(bump, group == "Stable"), size = 2) +
  geom_line(data = filter(bump, group != "Stable"), linewidth = 1.6) +
  geom_point(data = filter(bump, group != "Stable"), size = 2.9) +
  geom_text(data = bump_start, aes(label = paste0(country, "  ", rank), colour = NULL),
            colour = bump_start$lab_col,
            hjust = 1, nudge_x = -0.8, size = 3.4) +
  geom_text(data = end_in, aes(label = paste0(rank, "  ", country), colour = NULL),
            colour = end_in$lab_col, fontface = ifelse(end_in$group == "Stable", "plain", "bold"),
            hjust = 0, nudge_x = 0.8, size = 3.4) +
  geom_text(data = end_out, aes(y = rank_cut, label = paste0(country, ": ", rank, " (below chart)"),
                                colour = NULL),
            colour = end_out$lab_col, fontface = "bold",
            hjust = 0, nudge_x = 0.8, size = 3.4) +
  scale_y_reverse(breaks = NULL) +
  scale_x_continuous(breaks = bump_years, expand = expansion(add = c(7, 9))) +
  scale_colour_manual(values = move_cols) +
  coord_cartesian(ylim = c(rank_cut + 0.3, 0.5)) +
  labs(title = "Indonesia, Iran and Saudi Arabia climbed the emissions ranking\nas the UK and Ukraine fell out of the top 20",
       subtitle = paste0("Rank by total greenhouse gas emissions for countries in the top 10 in ",
                         base_year, " or ", latest,
                         ".\nColoured: rose (amber) or fell (green) 5+ places, plus the new #1"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(legend.position = "none",
        panel.grid.major.x = element_line(colour = clim$grid, linewidth = 0.4),
        panel.grid.major.y = element_blank())
save_fig(fig04, "fig04_rank_bump", width = 10.5, height = 6.6)

# =============================================================================
# FIG 5. Top 15 emitters' share of world emissions, by year (heatmap)
#   - stepped bands so small countries' changes stay visible
#   - on the dark page, darker = smaller share and lighter = larger share
#     (Schloss et al., 2019); the ramp moves through hue and lightness
#     together, from deep green to pale yellow (Liu & Heer, 2018)
#   - rows sorted by latest share, largest at top (Fygenson et al., 2023)
#   - 1990 and latest values printed in the cells
# =============================================================================
top15 <- ghg |>
  filter(year == latest) |>
  slice_max(ghg_total, n = 15) |>
  pull(iso3c)

band_labels <- c("Under 1%", "1–2%", "2–5%", "5–10%", "10–20%", "20% or more")
band_cols   <- c("#1F3530", "#21594A", "#2C8264", "#5FAE7B", "#B4D78E", "#F4EFB8")
names(band_cols) <- band_labels

heat <- ghg |>
  filter(iso3c %in% top15) |>
  left_join(world, by = "year") |>
  mutate(share   = ghg_total / world,
         band    = cut(share, breaks = c(-Inf, 0.01, 0.02, 0.05, 0.10, 0.20, Inf),
                       labels = band_labels, right = FALSE),
         txt_col = text_on(band_cols[as.character(band)]))

heat_order <- heat |> filter(year == latest) |> arrange(share) |> pull(country)
heat <- heat |> mutate(country = factor(country, levels = heat_order))

# one decimal, so the title matches the numbers printed in the cells
pct_of <- function(cty, yr) number(100 * heat$share[heat$country == cty & heat$year == yr], accuracy = 0.1)

fig05 <- ggplot(heat, aes(year, country, fill = band)) +
  geom_tile(colour = clim$bg, linewidth = 0.35) +
  geom_text(data = filter(heat, year %in% c(base_year, latest)),
            aes(label = number(share * 100, accuracy = 0.1), colour = txt_col),
            size = 2.6, fontface = "bold") +
  scale_fill_manual(values = band_cols, drop = FALSE,
                    name = "Share of world emissions") +
  scale_colour_identity() +
  scale_x_continuous(breaks = sort(unique(c(seq(base_year, latest, 5), latest))),
                     expand = c(0, 0)) +
  labs(title = paste0("China's share of world emissions rose from ", pct_of("China", base_year),
                      "% to ", pct_of("China", latest), "% as the US share fell from ",
                      pct_of("US", base_year), "% to ", pct_of("US", latest), "%"),
       subtitle = paste0("Share of global greenhouse gas emissions held by today's 15 largest emitters, ",
                         base_year, "–", latest,
                         ". Cell values show the share (%) in ", base_year, " and ", latest, "."),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid = element_blank(),
        axis.text.y = element_text(colour = clim$text),
        legend.title = element_text(size = 9.5, colour = clim$subtext)) +
  guides(fill = guide_legend(title.position = "top", nrow = 1,
                             label.position = "bottom", keywidth = unit(1.6, "cm"),
                             keyheight = unit(0.4, "cm")))
save_fig(fig05, "fig05_country_share_heatmap", width = 11, height = 6.8)

# =============================================================================
# FIG 6. Share of world emissions vs share of world population (scatter)
#   - countries with fewer than 1 million people left out
#   - colour repeats the reference lines: amber = at least twice the
#     population share, green = half or less, grey = in between. Three
#     groups instead of seven regions keeps the colour task simple
#     (Fygenson et al., 2023)
#   - fully opaque points for contrast (Strain et al., 2023); 1:1 aspect
# =============================================================================
pop_share <- ghg |>
  filter(year == latest, !is.na(pop), ghg_total > 0, pop > 0) |>
  mutate(ghg_share = ghg_total / sum(ghg_total),            # shares of the full world
         pop_share = pop / sum(pop),
         ratio     = ghg_share / pop_share) |>
  filter(pop >= 1e6) |>                                     # then drop micro-states
  mutate(ratio_grp = factor(case_when(ratio >= 2   ~ "At least twice its population share",
                                      ratio <= 0.5 ~ "Half its population share or less",
                                      TRUE         ~ "In between"),
                            levels = c("At least twice its population share",
                                       "In between",
                                       "Half its population share or less")))

ratio_cols <- c("At least twice its population share" = clim$rose,
                "In between"                          = clim$context2,
                "Half its population share or less"   = clim$fell)

label_ids <- pop_share |>
  filter(rank(desc(ghg_share)) <= 10 | rank(desc(pop_share)) <= 8) |>
  pull(iso3c)

rng <- range(c(pop_share$pop_share, pop_share$ghg_share))

fig06 <- ggplot(pop_share, aes(pop_share, ghg_share)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = clim$subtext) +
  geom_abline(slope = 1, intercept = log10(2),   linetype = "dotted", colour = clim$rule) +
  geom_abline(slope = 1, intercept = log10(0.5), linetype = "dotted", colour = clim$rule) +
  geom_point(aes(fill = ratio_grp), shape = 21, colour = clim$bg, stroke = 0.4, size = 2.8) +
  geom_text_repel(data = filter(pop_share, iso3c %in% label_ids),
                  aes(label = country, colour = ratio_grp), size = 3.3, fontface = "bold",
                  min.segment.length = 0, segment.colour = clim$rule,
                  bg.colour = clim$bg, bg.r = 0.12,
                  box.padding = 0.45, max.overlaps = Inf, seed = 42, show.legend = FALSE) +
  annotate("text", x = rng[1], y = rng[2],
           label = "Above the dashed line: larger share of\nemissions than of population",
           hjust = 0, vjust = 1, size = 3.2, colour = clim$subtext) +
  annotate("text", x = rng[2], y = rng[1],
           label = "Below the dashed line: smaller share of\nemissions than of population",
           hjust = 1, vjust = 0, size = 3.2, colour = clim$subtext) +
  scale_x_log10(breaks = 10^(-5:0), labels = label_percent(drop0trailing = TRUE)) +
  scale_y_log10(breaks = 10^(-5:0), labels = label_percent(drop0trailing = TRUE)) +
  scale_fill_manual(values = ratio_cols) +
  scale_colour_manual(values = ratio_cols, guide = "none") +
  coord_equal(xlim = rng, ylim = rng) +
  labs(title = "The US, Russia, Canada and Saudi Arabia emit about three times\ntheir population share or more, while India emits less than half",
       subtitle = paste0("Each point is a country with at least 1 million people, ", latest,
                         " (log scales). Dashed line: equal shares.\nDotted lines: twice and half ",
                         "a country's share of world population."),
       x = "Share of world population", y = "Share of world greenhouse gas emissions") +
  theme_climate() +
  guides(fill = guide_legend(nrow = 1, override.aes = list(size = 3.6)))
save_fig(fig06, "fig06_emissions_vs_population", width = 9.5, height = 10)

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
