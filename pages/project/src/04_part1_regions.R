# ---------------------------------------------------------------------------
# Script:   04_part1_regions.R
# Location: pages/project/src/04_part1_regions.R
# Purpose:  Part 1 of the project: where the growth in global greenhouse gas
#           emissions came from, by World Bank region. Each figure makes one
#           point:
#             fig01  Where the extra emissions since 1990 came from
#                    (waterfall chart)
#             fig02  How each region's share of the world changed over time
#                    (line chart)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig01_growth_waterfall.png
#           pages/project/figs/fig02_region_share_lines.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           Regional totals = sum of countries in each region (excludes land
#           use / LULUCF and international aviation and shipping).
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Waterfall: each region's contribution is its own bar, so readers see
#     the difference directly instead of judging layer thickness in a
#     stacked area (Boger et al., 2021; Heer & Bostock, 2010).
#   - Lines for trends over time (Zacks & Tversky, 1999); colour only the
#     regions the message is about, grey for the rest, labels at the line
#     ends instead of a legend (Boger et al., 2021).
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

# =============================================================================
# FIG 1. Where the extra emissions came from (waterfall)
#   - first bar: world total in 1990; one step per region (amber = added,
#     mint = removed), sorted from largest addition to largest cut;
#     last bar: world total in the latest year
#   - every step labelled with its size, so nothing has to be estimated
# =============================================================================
reg_change <- region_year |>
  filter(year %in% c(base_year, latest)) |>
  mutate(when = ifelse(year == base_year, "start", "end")) |>
  select(region, when, ghg) |>
  pivot_wider(names_from = when, values_from = ghg) |>
  mutate(change = (end - start) / 1000) |>               # Gt
  arrange(desc(change))

tot_start <- sum(reg_change$start) / 1000
tot_end   <- sum(reg_change$end) / 1000
added     <- tot_end - tot_start
eap_add   <- reg_change$change[reg_change$region == "East Asia & Pacific"]

# Short labels so the bars stay readable on the x-axis
wf_label <- function(x) {
  recode(x,
    "East Asia & Pacific"                 = "East Asia\n& Pacific",
    "South Asia"                          = "South\nAsia",
    "Middle East, N. Africa, Afg. & Pak." = "Middle East,\nN. Africa,\nAfg. & Pak.",
    "Sub-Saharan Africa"                  = "Sub-Saharan\nAfrica",
    "Latin America & Carib."              = "Latin America\n& Carib.",
    "Europe & Central Asia"               = "Europe &\nCentral Asia",
    "North America"                       = "North\nAmerica")
}

wf <- bind_rows(
  tibble(step = paste0(base_year, "\ntotal"), ymin = 0, ymax = tot_start,
         type = "total", lab = paste0(number(tot_start, 0.1), " Gt")),
  reg_change |>
    mutate(step = wf_label(as.character(region)),
           ymax_cum = tot_start + cumsum(change),
           ymin_cum = ymax_cum - change) |>
    transmute(step,
              ymin = pmin(ymin_cum, ymax_cum),
              ymax = pmax(ymin_cum, ymax_cum),
              type = ifelse(change >= 0, "add", "cut"),
              lab  = paste0(ifelse(change >= 0, "+", "−"), number(abs(change), 0.1))),
  tibble(step = paste0(latest, "\ntotal"), ymin = 0, ymax = tot_end,
         type = "total", lab = paste0(number(tot_end, 0.1), " Gt"))
) |>
  mutate(step = factor(step, levels = step),
         x    = as.integer(step))

# connector lines between the tops of consecutive steps
wf_conn <- wf |>
  mutate(level = case_when(type == "total" ~ ymax,
                           type == "add"   ~ ymax,
                           TRUE            ~ ymin)) |>
  transmute(x = x + 0.36, xend = x + 1 - 0.36, y = level) |>
  slice(-n())

wf_cols <- c(total = clim$context4, add = clim$rose, cut = clim$fell)

fig01 <- ggplot(wf) +
  geom_segment(data = wf_conn, aes(x = x, xend = xend, y = y, yend = y),
               colour = clim$rule, linewidth = 0.4, linetype = "dotted") +
  geom_rect(aes(xmin = x - 0.36, xmax = x + 0.36, ymin = ymin, ymax = ymax, fill = type)) +
  geom_text(aes(x = x, y = ymax, label = lab, colour = type),
            vjust = -0.6, size = 3.7, fontface = "bold") +
  scale_fill_manual(values = wf_cols, guide = "none") +
  scale_colour_manual(values = c(total = clim$text, add = clim$rose, cut = clim$fell),
                      guide = "none") +
  scale_x_continuous(breaks = wf$x, labels = levels(wf$step),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(labels = label_number(suffix = " Gt"),
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title = paste0("East Asia & Pacific added ", number(eap_add, 0.1),
                      " Gt of the ", number(added, 0.1),
                      " Gt rise in world emissions since ", base_year),
       subtitle = paste0("Change in annual greenhouse gas emissions by region, ", base_year,
                         " to ", latest, ", billion tonnes of CO₂-equivalent (Gt).\n",
                         "Amber = region added emissions, mint = region cut emissions"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(colour = clim$text, size = rel(0.85), lineheight = 0.95))
save_fig(fig01, "fig01_growth_waterfall", width = 10.5, height = 6)

# =============================================================================
# FIG 2. How each region's share changed (line chart)
#   - three regions in colour, the other four as thin grey context
#   - labels at the line ends give the change since 1990 in percentage points
#   - the year East Asia & Pacific became the largest region is marked
# =============================================================================
focus <- c("East Asia & Pacific", "Europe & Central Asia", "North America")

# first year East Asia & Pacific has the largest share of any region
lead_year <- region_share |>
  group_by(year) |>
  slice_max(share, n = 1) |>
  ungroup() |>
  filter(region == "East Asia & Pacific") |>
  summarise(y = min(year)) |>
  pull(y)
lead_share <- region_share |>
  filter(year == lead_year, region == "East Asia & Pacific") |> pull(share)

line_cols <- c("East Asia & Pacific"   = clim$rose,
               "Europe & Central Asia" = clim$fell,
               "North America"         = clim$fell_lt)

fig02_data <- region_share |>
  mutate(region = as.character(region), is_focus = region %in% focus)

pts_change <- fig02_data |>
  filter(year %in% c(base_year, latest)) |>
  select(region, year, share, is_focus) |>
  pivot_wider(names_from = year, values_from = share, names_prefix = "y") |>
  mutate(change = round(100 * (.data[[paste0("y", latest)]] - .data[[paste0("y", base_year)]])))

end_labels <- fig02_data |>
  filter(year == latest, is_focus) |>
  left_join(select(pts_change, region, change), by = "region") |>
  mutate(lab = paste0(region, "  ", ifelse(change > 0, "+", "−"), abs(change), " pts"))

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
  # marker for the year East Asia & Pacific became the largest region
  annotate("point", x = lead_year, y = lead_share, shape = 21, size = 5,
           stroke = 1.2, colour = clim$text, fill = NA) +
  annotate("segment", x = lead_year, xend = lead_year,
           y = lead_share + 0.012, yend = lead_share + 0.075,
           colour = clim$subtext, linewidth = 0.4) +
  annotate("text", x = lead_year, y = lead_share + 0.085,
           label = paste0(lead_year, ": East Asia & Pacific becomes\nthe largest-emitting region"),
           hjust = 0.1, vjust = 0, colour = clim$text, size = 3.5, lineheight = 1) +
  scale_colour_manual(values = line_cols, guide = "none") +
  scale_y_continuous(labels = percent, limits = c(0, 0.45),
                     breaks = seq(0, 0.4, 0.1),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_x_continuous(breaks = x_breaks, expand = expansion(add = c(0.5, 0))) +
  coord_cartesian(xlim = c(base_year, latest), clip = "off") +
  labs(title = paste0("East Asia & Pacific's share of world emissions nearly doubled,\n",
                      "while Europe's and North America's shrank"),
       subtitle = paste0("Each region's share of global greenhouse gas emissions, ",
                         base_year, "–", latest,
                         ". Labels show the change since ", base_year, " in percentage points"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        plot.margin = margin(14, 230, 12, 14))
save_fig(fig02, "fig02_region_share_lines", width = 10.5, height = 5.8)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nWorld total (Gt):", number(tot_start, 0.1), "->", number(tot_end, 0.1),
    " (added", number(added, 0.1), "Gt)\n")
cat("East Asia & Pacific became the largest region in", lead_year, "\n")
print(reg_change |> transmute(region, start_gt = round(start / 1000, 1),
                              end_gt = round(end / 1000, 1), change_gt = round(change, 1)))
print(pts_change |> select(region, change))
