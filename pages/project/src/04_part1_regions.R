# ---------------------------------------------------------------------------
# Script:   04_part1_regions.R
# Location: pages/project/src/04_part1_regions.R
# Purpose:  Part 1 of the project: how much world emissions grew and where
#           the growth came from, by World Bank region. Each figure makes
#           one point:
#             fig01  World emissions rose from 1990 to today (line chart)
#             fig02  How much each region added or cut (bar chart, every
#                    bar starting from zero, net world change on the right)
#             fig03  How each region's share of the world changed over time
#                    (line chart)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig01_world_total_line.png
#           pages/project/figs/fig02_region_change_bars.png
#           pages/project/figs/fig03_region_share_lines.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           Regional totals = sum of countries in each region (excludes land
#           use / LULUCF and international aviation and shipping).
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Fig 1 is a single line, the simplest view of a trend (Zacks &
#     Tversky, 1999); the y-axis starts at zero so the size of the growth
#     is not exaggerated (Witt, 2019).
#   - Fig 2: every bar starts at zero, so each region's change is read as a
#     length on a common scale (Cleveland & McGill, 1984; Heer & Bostock,
#     2010); bars sorted by size (Fygenson et al., 2023); the value is
#     printed on each bar (Boger et al., 2021).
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
# FIG 1. World emissions rose from 1990 to today (line chart)
#   - one line: the world total each year; start and end values labelled
# =============================================================================
world_year <- region_year |>
  group_by(year) |>
  summarise(gt = sum(ghg) / 1000, .groups = "drop")

tot_start  <- world_year$gt[world_year$year == base_year]
tot_end    <- world_year$gt[world_year$year == latest]
growth_pct <- round(100 * (tot_end / tot_start - 1))

fig01 <- ggplot(world_year, aes(year, gt)) +
  geom_line(colour = clim$beige, linewidth = 1.6) +
  geom_point(data = filter(world_year, year %in% c(base_year, latest)),
             colour = clim$beige, size = 3.2) +
  annotate("text", x = base_year, y = tot_start, vjust = -1, hjust = 0.1,
           label = paste0(base_year, ": ", number(tot_start, 0.1), " Gt"),
           colour = clim$text, fontface = "bold", size = 3.9) +
  annotate("text", x = latest, y = tot_end, vjust = -1, hjust = 0.9,
           label = paste0(latest, ": ", number(tot_end, 0.1), " Gt"),
           colour = clim$text, fontface = "bold", size = 3.9) +
  scale_y_continuous(labels = label_number(suffix = " Gt"), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.12))) +
  scale_x_continuous(breaks = x_breaks, expand = expansion(add = 0.8)) +
  labs(title = paste0("World greenhouse gas emissions rose ", growth_pct, "% between ",
                      base_year, " and ", latest),
       subtitle = paste0("Annual global greenhouse gas emissions, billion tonnes of ",
                         "CO\u2082-equivalent (Gt)"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank())
save_fig(fig01, "fig01_world_total_line", width = 10, height = 5.4)

# =============================================================================
# FIG 2. How much each region added or cut (bar chart)
#   - change in each region's annual emissions, 1990 to latest, in Gt
#   - every bar starts at zero; amber = added, mint = cut
#   - the net world change sits on the right in beige, set apart by a line
# =============================================================================
reg_change <- region_year |>
  filter(year %in% c(base_year, latest)) |>
  mutate(when = ifelse(year == base_year, "start", "end")) |>
  select(region, when, ghg) |>
  pivot_wider(names_from = when, values_from = ghg) |>
  mutate(change = (end - start) / 1000) |>               # Gt
  arrange(desc(change))

added   <- tot_end - tot_start
eap_add <- reg_change$change[reg_change$region == "East Asia & Pacific"]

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

bars <- bind_rows(
  reg_change |> transmute(step = wf_label(as.character(region)), change,
                          type = ifelse(change >= 0, "add", "cut")),
  tibble(step = "World\nnet change", change = added, type = "total")
) |>
  mutate(step = factor(step, levels = step),
         lab  = paste0(ifelse(change >= 0, "+", "\u2212"), number(abs(change), 0.1), " Gt"))

n_reg <- nrow(reg_change)

fig02 <- ggplot(bars, aes(step, change, fill = type)) +
  geom_col(width = 0.66) +
  geom_hline(yintercept = 0, colour = clim$subtext, linewidth = 0.5) +
  geom_vline(xintercept = n_reg + 0.5, colour = clim$rule, linetype = "dashed", linewidth = 0.4) +
  geom_text(aes(label = lab, colour = type, vjust = ifelse(change >= 0, -0.6, 1.6)),
            size = 3.7, fontface = "bold") +
  scale_fill_manual(values = c(add = clim$rose, cut = clim$fell, total = clim$beige),
                    guide = "none") +
  scale_colour_manual(values = c(add = clim$rose, cut = clim$fell, total = clim$beige),
                      guide = "none") +
  scale_y_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ifelse(x < 0, "\u2212", "")), abs(x), " Gt"),
                     expand = expansion(mult = c(0.12, 0.1))) +
  labs(title = paste0("East Asia & Pacific added ", number(eap_add, 0.1),
                      " Gt of the world's ", number(added, 0.1), " Gt increase"),
       subtitle = paste0("Change in each region's annual greenhouse gas emissions, ", base_year,
                         " to ", latest, ", billion tonnes of CO\u2082-equivalent (Gt).\n",
                         "Amber = region added emissions, mint = region cut emissions; ",
                         "the beige bar is the net change for the whole world"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(colour = clim$text, size = rel(0.85), lineheight = 0.95))
save_fig(fig02, "fig02_region_change_bars", width = 10.5, height = 6)

# =============================================================================
# FIG 3. How each region's share changed (line chart)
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

fig03 <- ggplot(fig02_data, aes(year, share, group = region)) +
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
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        plot.margin = margin(14, 230, 12, 14))
save_fig(fig03, "fig03_region_share_lines", width = 10.5, height = 5.8)

# =============================================================================
# FIG 4. How fast each region's emissions grew (dot and interval chart)
#   - dot = average yearly growth rate, 1990 to latest year, from a
#     straight-line fit to the log of each region's emissions
#   - line = 95% confidence interval for that rate (the range we can be
#     95% confident the true trend falls in); this is the page's
#     uncertainty chart
#   - amber = emissions rose, mint = emissions fell (same meaning as the
#     other figures); regions sorted from fastest to slowest
# =============================================================================
reg_rate <- region_year |>
  group_by(region) |>
  group_modify(~ {
    m  <- lm(log(ghg) ~ year, data = .x)
    ci <- confint(m, "year", level = 0.95)
    tibble(rate = 100 * (exp(coef(m)[["year"]]) - 1),
           lo   = 100 * (exp(ci[1]) - 1),
           hi   = 100 * (exp(ci[2]) - 1))
  }) |>
  ungroup() |>
  mutate(region = short_region(region),
         dir    = ifelse(rate > 0, "Rose", "Fell"),
         region = fct_reorder(region, rate))

signed <- function(x) paste0(ifelse(x > 0, "+", ""), number(x, 0.1), "%")
fastest <- reg_rate |> slice_max(rate, n = 1)

fig04 <- ggplot(reg_rate, aes(y = region)) +
  geom_vline(xintercept = 0, colour = clim$subtext, linewidth = 0.5) +
  geom_errorbarh(aes(xmin = lo, xmax = hi, colour = dir), height = 0.3, linewidth = 1) +
  geom_point(aes(x = rate, colour = dir), size = 3.8) +
  geom_text(aes(x = pmax(hi, 0) + 0.15,
                label = paste0(signed(rate), " a year  (", signed(lo), " to ", signed(hi), ")")),
            hjust = 0, colour = clim$text, size = 3.5) +
  scale_colour_manual(values = c(Rose = clim$rose, Fell = clim$fell), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%"),
                     expand = expansion(mult = c(0.05, 0.45))) +
  labs(title = paste0(fastest$region, "'s emissions grew fastest, about ",
                      number(fastest$rate, 0.1), "% a year"),
       subtitle = paste0("Average yearly change in greenhouse gas emissions by region, ", base_year, "\u2013",
                         latest, ".\nDot = best estimate; line = range we can be 95% confident the true trend falls in"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig04, "fig04_region_growth_range", width = 10, height = 5.4)


# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nWorld total (Gt):", number(tot_start, 0.1), "->", number(tot_end, 0.1),
    " (added", number(added, 0.1), "Gt,", growth_pct, "%)\n")
cat("East Asia & Pacific became the largest region in", lead_year, "\n")
print(reg_change |> transmute(region, start_gt = round(start / 1000, 1),
                              end_gt = round(end / 1000, 1), change_gt = round(change, 1)))
print(pts_change |> select(region, change))
