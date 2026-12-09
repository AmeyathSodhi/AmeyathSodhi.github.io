# ---------------------------------------------------------------------------
# Script:   05_part2_countries.R
# Location: pages/project/src/05_part2_countries.R
# Purpose:  Part 2 of the project: which countries drove the shift. Each
#           figure makes one point:
#             fig04  Which countries climbed and fell in the ranking
#                    (slope chart, 1990 vs latest)
#             fig05  How large the biggest emitters' shares are, and how
#                    they changed (heatmap, 10 countries x 8 years)
#             fig06  A large share of emissions is not the same as high
#                    emissions per person (scatter, 20 largest emitters)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig04_rank_slope.png
#           pages/project/figs/fig05_country_share_heatmap.png
#           pages/project/figs/fig06_emissions_vs_population.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           World totals = sum over countries (excludes land use / LULUCF and
#           international aviation and shipping).
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Colour only the countries the message is about; grey for context;
#     direct labels instead of legends (Boger et al., 2021; attention slides).
#   - Heatmap: on a dark page lighter reads as "more" (Schloss et al., 2019);
#     hue and lightness ramp together (Liu & Heer, 2018); values printed in
#     the cells, so no legend is needed.
#   - Scatter: few, fully opaque, labelled points (Strain et al., 2023);
#     1:1 aspect ratio.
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
    "Congo, Dem. Rep."   = "DR Congo",
    "Turkiye"            = "Turkey"
  )
}

# "A, B and C" for titles; the UK takes "the"
and_list <- function(x) {
  x <- ifelse(x %in% c("UK", "US"), paste("the", x), x)
  if (length(x) <= 1) return(x)
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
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
# FIG 4. Which countries climbed and fell (slope chart)
#   - only two moments, 1990 and the latest year, so each line is one
#     comparison rather than a path to follow through eight years
#   - countries that moved 5+ places in colour (amber = up, green = down),
#     the rest grey; a country that fell below the chart gets a note
# =============================================================================
rank_cut <- 26

ranks <- ghg |>
  filter(year %in% c(base_year, latest)) |>
  group_by(year) |>
  mutate(rank = min_rank(desc(ghg_total))) |>
  ungroup()

top_ids <- ranks |> filter(rank <= 10) |> distinct(iso3c) |> pull(iso3c)

slope <- ranks |>
  filter(iso3c %in% top_ids) |>
  select(iso3c, country, year, rank) |>
  mutate(when = ifelse(year == base_year, "start", "end")) |>
  select(-year) |>
  pivot_wider(names_from = when, values_from = rank) |>
  mutate(move  = start - end,                       # positive = climbed
         group = case_when(move >= 5  ~ "Climbed",
                           move <= -5 ~ "Fell",
                           TRUE       ~ "Stable"),
         end_plot = pmin(end, rank_cut))            # keep the line on the chart

move_cols <- c(Climbed = clim$rose, Fell = clim$fell, Stable = clim$context3)
lab_cols  <- c(Climbed = clim$rose, Fell = clim$fell, Stable = clim$subtext)

climbers <- slope |> filter(group == "Climbed") |> arrange(end) |> pull(country)
fallers  <- slope |> filter(group == "Fell") |> arrange(end) |> pull(country)

fig04 <- ggplot(slope) +
  geom_segment(data = filter(slope, group == "Stable"),
               aes(x = 0, xend = 1, y = start, yend = end_plot),
               colour = clim$context3, linewidth = 0.9) +
  geom_segment(data = filter(slope, group != "Stable"),
               aes(x = 0, xend = 1, y = start, yend = end_plot, colour = group),
               linewidth = 1.8) +
  geom_point(aes(x = 0, y = start, colour = group), size = 2.8) +
  geom_point(aes(x = 1, y = end_plot, colour = group), size = 2.8) +
  geom_text(aes(x = -0.03, y = start, label = paste0(country, "  ", start)),
            colour = lab_cols[slope$group], hjust = 1, size = 3.6,
            fontface = ifelse(slope$group == "Stable", "plain", "bold")) +
  geom_text(aes(x = 1.03, y = end_plot,
                label = ifelse(end > rank_cut,
                               paste0(end, "  ", country, " (off the scale)"),
                               paste0(end, "  ", country))),
            colour = lab_cols[slope$group], hjust = 0, size = 3.6,
            fontface = ifelse(slope$group == "Stable", "plain", "bold")) +
  annotate("text", x = 0, y = 0, label = base_year, colour = clim$subtext,
           fontface = "bold", size = 4) +
  annotate("text", x = 1, y = 0, label = latest, colour = clim$text,
           fontface = "bold", size = 4) +
  scale_colour_manual(values = move_cols, guide = "none") +
  scale_y_reverse() +
  scale_x_continuous(limits = c(-0.45, 1.5)) +
  coord_cartesian(ylim = c(rank_cut + 0.5, -0.5), clip = "off") +
  labs(title = paste0(and_list(climbers), " climbed the emissions ranking,\nwhile ",
                      and_list(fallers), " fell"),
       subtitle = paste0("Rank by total greenhouse gas emissions, ", base_year, " and ", latest,
                         ", for countries in the top 10 in either year.\n",
                         "Coloured: moved 5 or more places up (amber) or down (green)"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text  = element_blank())
save_fig(fig04, "fig04_rank_slope", width = 9, height = 7.5)

# =============================================================================
# FIG 5. How large the biggest emitters' shares are (heatmap)
#   - today's 10 largest emitters, sorted largest to smallest
#   - every 5 years plus the latest year, so each cell can carry its value
# =============================================================================
heat_years <- sort(unique(c(seq(base_year, latest, by = 5), latest)))

top10 <- ghg |>
  filter(year == latest) |>
  slice_max(ghg_total, n = 10) |>
  pull(iso3c)

heat <- ghg |>
  filter(iso3c %in% top10, year %in% heat_years) |>
  left_join(world, by = "year") |>
  mutate(share = 100 * ghg_total / world)

heat_order <- heat |> filter(year == latest) |> arrange(share) |> pull(country)
heat <- heat |>
  mutate(country = factor(country, levels = heat_order),
         year_f  = factor(year, levels = heat_years))

heat_ramp <- c("#1F3530", "#21594A", "#2C8264", "#5FAE7B", "#B4D78E", "#F4EFB8")

heat <- heat |>
  mutate(fill_col = gradient_n_pal(heat_ramp)(rescale(log10(share))),
         txt_col  = text_on(fill_col))

pct_of <- function(cty, yr) number(heat$share[heat$country == cty & heat$year == yr], 0.1)

fig05 <- ggplot(heat, aes(year_f, country)) +
  geom_tile(aes(fill = fill_col), colour = clim$bg, linewidth = 1.2) +
  geom_text(aes(label = number(share, 0.1), colour = txt_col),
            size = 3.6, fontface = "bold") +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_discrete(position = "top") +
  labs(title = paste0("China's share of world emissions rose from ", pct_of("China", base_year),
                      "% to ", pct_of("China", latest), "%,\nwhile the US share fell from ",
                      pct_of("US", base_year), "% to ", pct_of("US", latest), "%"),
       subtitle = paste0("Share of global greenhouse gas emissions (%) for today's 10 largest ",
                         "emitters; lighter cells = larger share"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.ticks  = element_blank(),
        axis.text.y = element_text(colour = clim$text, size = rel(1.05)),
        axis.text.x = element_text(colour = clim$subtext, face = "bold"))
save_fig(fig05, "fig05_country_share_heatmap", width = 10, height = 6)

# =============================================================================
# FIG 6. A large share of emissions is not the same as high emissions per
#        person (scatter)
#   - the 20 largest emitters only, every point labelled
#   - colour shows how far above or below its population share each
#     country is, matching the reference line
# =============================================================================
pop_share <- ghg |>
  filter(year == latest, !is.na(pop), ghg_total > 0, pop > 0) |>
  mutate(ghg_share = ghg_total / sum(ghg_total),
         pop_share = pop / sum(pop),
         ratio     = ghg_share / pop_share) |>
  slice_max(ghg_share, n = 20) |>
  mutate(ratio_grp = factor(case_when(ratio >= 2   ~ "At least twice its population share",
                                      ratio <= 0.5 ~ "Half its population share or less",
                                      TRUE         ~ "In between"),
                            levels = c("At least twice its population share",
                                       "In between",
                                       "Half its population share or less")))

big_ratio   <- pop_share |> filter(ratio >= 2.7) |> arrange(desc(ratio)) |> pull(country)
small_ratio <- pop_share |> filter(ratio < 0.5)  |> arrange(desc(pop_share)) |> pull(country)

ratio_cols <- c("At least twice its population share" = clim$rose,
                "In between"                          = clim$context4,
                "Half its population share or less"   = clim$fell)

lims <- c(0.003, 0.4)

fig06 <- ggplot(pop_share, aes(pop_share, ghg_share)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = clim$subtext) +
  annotate("text", x = 0.22, y = 0.22 * 0.86, label = "Equal shares",
           angle = 45, colour = clim$subtext, size = 3.4, vjust = 1) +
  geom_point(aes(fill = ratio_grp), shape = 21, colour = clim$bg,
             stroke = 0.5, size = 3.8) +
  geom_text_repel(aes(label = country, colour = ratio_grp),
                  size = 3.6, fontface = "bold",
                  min.segment.length = 0.3, segment.colour = clim$rule,
                  box.padding = 0.5, max.overlaps = Inf, seed = 42,
                  show.legend = FALSE) +
  annotate("text", x = lims[1] * 1.1, y = lims[2] * 0.95,
           label = "More emissions\nthan people", hjust = 0, vjust = 1,
           colour = clim$rose, size = 3.6, fontface = "bold") +
  annotate("text", x = lims[2] * 0.95, y = lims[1] * 1.1,
           label = "Fewer emissions\nthan people", hjust = 1, vjust = 0,
           colour = clim$fell, size = 3.6, fontface = "bold") +
  scale_x_log10(labels = label_percent(drop0trailing = TRUE),
                breaks = c(0.005, 0.01, 0.02, 0.05, 0.1, 0.2)) +
  scale_y_log10(labels = label_percent(drop0trailing = TRUE),
                breaks = c(0.005, 0.01, 0.02, 0.05, 0.1, 0.2)) +
  scale_fill_manual(values = ratio_cols) +
  scale_colour_manual(values = ratio_cols, guide = "none") +
  coord_equal(xlim = lims, ylim = lims) +
  labs(title = paste0(and_list(big_ratio), " emit roughly three times\ntheir population share or more, while ",
                      and_list(small_ratio), " emit less than half"),
       subtitle = paste0("Share of world emissions vs. share of world population, ",
                         "20 largest emitters, ", latest, " (log scales)"),
       x = "Share of world population", y = "Share of world emissions") +
  theme_climate() +
  guides(fill = guide_legend(nrow = 1, override.aes = list(size = 4)))
save_fig(fig06, "fig06_emissions_vs_population", width = 9.5, height = 10)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 4 - Ranks, ", base_year, " vs ", latest, ":\n", sep = "")
print(slope |> arrange(end) |> select(country, start, end, move, group), n = Inf)

cat("\nFig 5 - Share of world emissions (%):\n")
print(heat |> select(country, year, share) |> mutate(share = round(share, 1)) |>
        pivot_wider(names_from = year, values_from = share) |>
        arrange(desc(country)), n = Inf)

cat("\nFig 6 - Emissions share / population share:\n")
print(pop_share |> transmute(country, pop_share = percent(pop_share, 0.1),
                             ghg_share = percent(ghg_share, 0.1),
                             ratio = round(ratio, 2)) |>
        arrange(desc(ratio)), n = Inf)
