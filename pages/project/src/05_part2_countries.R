# ---------------------------------------------------------------------------
# Script:   05_part2_countries.R
# Location: pages/project/src/05_part2_countries.R
# Purpose:  Part 2 of the project: which countries drove the shift, and how
#           emissions compare per person. Each figure makes one point:
#             fig04a  Which countries in Europe & Central Asia and North
#                     America lost the most share (bar chart)
#             fig04b  Which countries elsewhere gained the most share
#                     (bar chart, same scale as 3a)
#             fig06   Who joined and left the top 10 (slope chart)
#             fig07   How large the biggest emitters' shares are (heatmap)
#             fig07   Emissions per person for the 20 largest emitters
#                     (dot chart against the world average)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig04a_share_losers.png
#           pages/project/figs/fig04b_share_gainers.png
#           pages/project/figs/fig05_rank_slope.png
#           pages/project/figs/fig06_country_share_heatmap.png
#           pages/project/figs/fig07_emissions_per_person.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           World totals = sum over countries (excludes land use / LULUCF and
#           international aviation and shipping).
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - 4a and 4b share the same axis range and size so they can be compared
#     directly (Matlen et al., 2020); bars sorted by size (Fygenson et al.,
#     2023); values printed on the bars (Boger et al., 2021).
#   - Colour only what the message is about; grey for context; direct
#     labels instead of legends (Boger et al., 2021; attention slides).
#   - Heatmap: darker = larger, stated in the legend (Schloss et al., 2019);
#     hue and lightness ramp together (Liu & Heer, 2018).
#   - Dot chart: position on a common scale is read most accurately
#     (Cleveland & McGill, 1984; Heer & Bostock, 2010).
# ---------------------------------------------------------------------------

library(here)
library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(ggplot2)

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

# "A, B and C" for titles; the UK and US take "the"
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
# FIG 4a / 4b. Which countries lost and gained share
#   - change in each country's share of world emissions, 1990 to latest
#   - 4a: countries in Europe & Central Asia and North America (the two
#     regions that lost share); 3b: countries everywhere else
#   - the top 8 in each are shown; the rest of each group is one grey bar,
#     so the bars add up to the group's total change
#   - both charts use the same axis (0 to the largest move), in points
# =============================================================================
losing_regions <- c("Europe & Central Asia", "North America")

share_change <- ghg |>
  filter(year %in% c(base_year, latest)) |>
  left_join(world, by = "year") |>
  mutate(share = 100 * ghg_total / world,
         when  = ifelse(year == base_year, "start", "end")) |>
  select(iso3c, country, region, when, share) |>
  pivot_wider(names_from = when, values_from = share, values_fill = 0) |>
  mutate(change = end - start,
         group  = ifelse(region %in% losing_regions, "losing", "gaining"))

top_n_bars <- 8

make_bars <- function(df, sign = -1) {
  df <- df |> mutate(size = sign * change)
  top <- df |> slice_max(size, n = top_n_bars)
  rest <- df |> filter(!iso3c %in% top$iso3c)
  bind_rows(
    top |> transmute(label = country, size, is_rest = FALSE),
    tibble(label = "All other countries",
           size = sum(rest$size), is_rest = TRUE, n_rest = nrow(rest))
  ) |>
    mutate(label = fct_reorder(label, ifelse(is_rest, -Inf, size)))
}

losers  <- make_bars(filter(share_change, group == "losing"),  sign = -1)
gainers <- make_bars(filter(share_change, group == "gaining"), sign = +1)

grp_loss <- -sum(share_change$change[share_change$group == "losing"])
grp_gain <-  sum(share_change$change[share_change$group == "gaining"])
x_max    <- max(c(losers$size, gainers$size)) * 1.2     # shared scale

bar_chart <- function(d, fill_col, title, subtitle, sign_chr) {
  ggplot(d, aes(size, label)) +
    geom_col(aes(fill = is_rest), width = 0.68) +
    geom_text(aes(label = paste0(sign_chr, number(abs(size), 0.1), " pts"),
                  colour = is_rest),
              hjust = ifelse(d$size >= 0, -0.12, 1.12), size = 3.6, fontface = "bold") +
    scale_fill_manual(values = c(`FALSE` = fill_col, `TRUE` = clim$context3), guide = "none") +
    scale_colour_manual(values = c(`FALSE` = fill_col, `TRUE` = clim$subtext), guide = "none") +
    scale_x_continuous(limits = c(min(0, min(d$size)) * 1.2, x_max),
                       breaks = seq(0, 20, 5),
                       expand = expansion(mult = c(0, 0))) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    labs(caption = cap_ghg) +
    theme_climate() +
    theme(panel.grid.major.y = element_blank(),
          axis.text.y = element_text(colour = clim$text, size = rel(1)))
}

fig04a <- bar_chart(
  losers, clim$fell,
  title = paste0("The US lost ", number(losers$size[losers$label == "US"], 0.1),
                 " points of world emissions, more than any other country\nin Europe or North America"),
  subtitle = paste0("Percentage points of world emissions lost, ", base_year, " to ", latest,
                    ", countries in Europe & Central Asia and North America.\n",
                    "Together these regions lost ", number(grp_loss, 0.1), " points; ",
                    "\"All other countries\" groups the remaining ", max(losers$n_rest, na.rm = TRUE)),
  sign_chr = "−")
save_fig(fig04a, "fig04a_share_losers", width = 10, height = 5)

fig04b <- bar_chart(
  gainers, clim$rose,
  title = paste0("China alone gained ", number(gainers$size[gainers$label == "China"], 0.1),
                 " of the ", number(grp_gain, 0.1), " points picked up\nby the rest of the world"),
  subtitle = paste0("Percentage points of world emissions gained, ", base_year, " to ", latest,
                    ", countries outside Europe & Central Asia and North America.\n",
                    "\"All other countries\" groups the remaining ", max(gainers$n_rest, na.rm = TRUE),
                    " (some gained, some lost)"),
  sign_chr = "+")
save_fig(fig04b, "fig04b_share_gainers", width = 10, height = 5)

# =============================================================================
# FIG 5. Who joined and left the top 10 (slope chart)
#   - two moments only, 1990 and the latest year
#   - countries that moved 5+ places in colour (amber = up, mint = down)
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
  mutate(move  = start - end,
         group = case_when(move >= 5  ~ "Climbed",
                           move <= -5 ~ "Fell",
                           TRUE       ~ "Stable"),
         end_plot = pmin(end, rank_cut))

joined  <- slope |> filter(start > 10, end <= 10) |> nrow()
dropped <- slope |> filter(start <= 10, end > 10) |> nrow()
num_word <- function(n) c("No", "One", "Two", "Three", "Four", "Five", "Six")[n + 1]

move_cols <- c(Climbed = clim$rose, Fell = clim$fell, Stable = clim$context3)
lab_cols  <- c(Climbed = clim$rose, Fell = clim$fell, Stable = clim$subtext)

fig05 <- ggplot(slope) +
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
  annotate("segment", x = -0.45, xend = 1.5, y = 10.5, yend = 10.5,
           colour = clim$rule, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = -0.43, y = 10.5, label = "Top 10 above this line", vjust = 1.6,
           hjust = 0, colour = clim$subtext, size = 3.1) +
  annotate("text", x = 0, y = 0, label = base_year, colour = clim$subtext,
           fontface = "bold", size = 4) +
  annotate("text", x = 1, y = 0, label = latest, colour = clim$text,
           fontface = "bold", size = 4) +
  scale_colour_manual(values = move_cols, guide = "none") +
  scale_y_reverse() +
  scale_x_continuous(limits = c(-0.45, 1.5)) +
  coord_cartesian(ylim = c(rank_cut + 0.5, -0.5), clip = "off") +
  labs(title = paste0(num_word(joined), " countries joined the top 10 emitters, and ",
                      tolower(num_word(dropped)), " dropped out"),
       subtitle = paste0("Rank by total greenhouse gas emissions, ", base_year, " and ", latest,
                         ". Coloured: moved 5 or more places up (amber) or down (mint)"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text  = element_blank())
save_fig(fig05, "fig05_rank_slope", width = 9, height = 7.5)

# =============================================================================
# FIG 6. How large the biggest emitters' shares are (heatmap)
#   - today's 10 largest emitters, sorted largest to smallest
#   - every 5 years plus the latest year; value printed in each cell
#   - colour bar legend marked at 1, 2, 5, 10, 20 and 30%; darker = larger,
#     the direction most readers assume (Schloss et al., 2019), stated in
#     the legend; cells run from cream to dark brown so even the darkest
#     cells stand apart from the green page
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

heat_ramp   <- c("#F6EBD3", "#E3CFA6", "#C9A877", "#A9825A", "#7A5634", "#4E321C")  # cream -> sand -> brown -> dark chocolate
heat_limits <- c(0.6, 32)
heat_pal    <- function(x) gradient_n_pal(heat_ramp)(rescale(log10(x), from = log10(heat_limits)))

heat <- heat |>
  mutate(country = factor(country, levels = heat_order),
         year_f  = factor(year, levels = heat_years),
         txt_col = text_on(heat_pal(share)))

pct_of <- function(cty, yr) number(heat$share[heat$country == cty & heat$year == yr], 0.1)

fig06 <- ggplot(heat, aes(year_f, country)) +
  geom_tile(aes(fill = share), colour = clim$bg, linewidth = 1.2) +
  geom_text(aes(label = number(share, 0.1), colour = txt_col),
            size = 3.6, fontface = "bold") +
  scale_fill_gradientn(colours = heat_ramp, trans = "log10", limits = heat_limits,
                       breaks = c(1, 2, 5, 10, 20, 30),
                       labels = c("1%", "2%", "5%", "10%", "20%", "30%"),
                       name = "Share of world emissions  (darker = larger)") +
  scale_colour_identity() +
  scale_x_discrete(position = "top") +
  labs(title = paste0("China's share of world emissions rose from ", pct_of("China", base_year),
                      "% to ", pct_of("China", latest), "%,\nwhile the US share fell from ",
                      pct_of("US", base_year), "% to ", pct_of("US", latest), "%"),
       subtitle = "Share of global greenhouse gas emissions (%) for today's 10 largest emitters",
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.ticks  = element_blank(),
        axis.text.y = element_text(colour = clim$text, size = rel(1.05)),
        axis.text.x = element_text(colour = clim$subtext, face = "bold"),
        legend.position = "bottom",
        legend.justification = "left",
        legend.title = element_text(colour = clim$subtext, size = rel(0.9))) +
  guides(fill = guide_colourbar(title.position = "top",
                                barwidth = unit(9, "cm"), barheight = unit(0.35, "cm"),
                                ticks.colour = clim$bg))
save_fig(fig06, "fig06_country_share_heatmap", width = 10, height = 6.6)

# =============================================================================
# FIG 7. Emissions per person for the 20 largest emitters (dot chart)
#   - tonnes of CO2-equivalent per person, sorted
#   - one accent colour: amber = above the world average, grey = below
#   - world average shown as a labelled line; a thin stem joins each dot
#     to the average so the gap is visible
# =============================================================================
per_person <- ghg |>
  filter(year == latest, !is.na(pop), pop > 0) |>
  mutate(t_pp = ghg_total * 1e6 / pop)                     # Mt -> t per person

world_avg <- sum(per_person$ghg_total) * 1e6 / sum(per_person$pop)

pp20 <- per_person |>
  slice_max(ghg_total, n = 20) |>
  mutate(above   = t_pp > world_avg,
         country = fct_reorder(country, t_pp))

times_of <- function(cty) number(pp20$t_pp[pp20$country == cty] / world_avg, 0.1)
top_pp   <- pp20 |> slice_max(t_pp, n = 1)

fig07 <- ggplot(pp20, aes(t_pp, country)) +
  geom_vline(xintercept = world_avg, colour = clim$subtext, linetype = "dashed") +
  annotate("text", x = world_avg, y = 20.9,
           label = paste0("World average: ", number(world_avg, 0.1), " t"),
           hjust = -0.05, colour = clim$text, size = 3.5, fontface = "bold") +
  geom_segment(aes(x = world_avg, xend = t_pp, yend = country, colour = above),
               linewidth = 0.8) +
  geom_point(aes(colour = above), size = 3.6) +
  geom_text(aes(label = number(t_pp, 0.1), colour = above),
            hjust = ifelse(pp20$above, -0.5, 1.5), size = 3.3, fontface = "bold") +
  scale_colour_manual(values = c(`TRUE` = clim$rose, `FALSE` = clim$context4), guide = "none") +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1)),
                     labels = label_number(suffix = " t")) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.4))) +
  labs(title = paste0("The average person in ", top_pp$country, " emits ",
                      times_of(top_pp$country), " times the world average;\nthe average person in India emits ",
                      ifelse(pp20$t_pp[pp20$country == "India"] / world_avg < 0.5,
                             "less than half", "about half")),
       subtitle = paste0("Greenhouse gas emissions per person, tonnes of CO₂-equivalent, ",
                         latest, ", for the 20 largest emitters.\n",
                         "Amber = above the world average"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig07, "fig07_emissions_per_person", width = 9.5, height = 7.5)


# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 4a - share lost (pts):\n"); print(losers |> arrange(desc(size)))
cat("\nFig 4b - share gained (pts):\n"); print(gainers |> arrange(desc(size)))
cat("\nFig 5 - Ranks:\n"); print(slope |> arrange(end) |> select(country, start, end, move), n = Inf)
cat("\nFig 7 - tonnes per person (world average ", number(world_avg, 0.1), "):\n", sep = "")
print(pp20 |> arrange(desc(t_pp)) |> transmute(country, t_pp = round(t_pp, 1),
                                               x_world = round(t_pp / world_avg, 1)), n = Inf)
