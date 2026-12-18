# ---------------------------------------------------------------------------
# Script:   06_part3_co2.R
# Location: pages/project/src/06_part3_co2.R
# Purpose:  Part 3 of the project: carbon dioxide. Each figure makes one
#           point:
#             fig08  CO2 is about three-quarters of all greenhouse gas
#                    emissions, so the rest of the page focuses on it
#                    (100% stacked bar of gases)
#             fig09  The world economy grew much faster than its CO2
#                    (line chart)
#             fig10  Which sectors drove the growth in CO2 (dumbbell)
#             fig11  Which countries grew richer while cutting CO2 per
#                    person (scatter)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig08_gas_mix.png
#           pages/project/figs/fig09_economy_vs_co2.png
#           pages/project/figs/fig10_sector_growth.png
#           pages/project/figs/fig11_growth_vs_co2.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           CO2 = carbon dioxide excluding land use (EDGAR via WDI).
#           GDP per person is in constant 2015 US$.
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Fig 8: two years compared part-to-whole; every slice labelled.
#   - Fig 9: two lines on one common scale (% change since 1990), labelled
#     at their ends, so the gap between them is the message (Zacks &
#     Tversky, 1999; Boger et al., 2021).
#   - Fig 10: dumbbell shows both the level and the change, sorted by size
#     (Fygenson et al., 2023); the change is printed (Boger et al., 2021).
#   - Fig 11: one colour for the quadrant the message is about, warm taupe
#     for the rest; quadrant labels written on the plot; only the largest
#     emitters labelled (Strain et al., 2023).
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

# ---- Data --------------------------------------------------------------------
cw <- readRDS(here("pages", "project", "data", "cleaned", "countries_wide.Rds")) |>
  as_tibble() |>
  mutate(region  = short_region(region),
         country = short_country(country))

base_year <- 1990
yr_cov <- cw |> filter(!is.na(ghg_total)) |> count(year)
latest <- max(yr_cov$year[yr_cov$n >= 0.9 * max(yr_cov$n)])
message("Using ", base_year, " to ", latest)

ghg <- cw |> filter(year >= base_year, year <= latest, !is.na(ghg_total))

x_breaks <- sort(unique(c(seq(base_year, latest, by = 5), latest)))

# =============================================================================
# FIG 8. CO2 is about three-quarters of all emissions (100% stacked bar)
#   - share of total emissions by gas, 1990 vs latest; every slice labelled
#   - CO2 in amber (the subject), the other gases in sage greys
# =============================================================================
gas_labels <- c(co2_total  = "Carbon dioxide (CO₂)",
                ch4_total  = "Methane",
                n2o_total  = "Nitrous oxide",
                fgas_total = "F-gases")

gas <- ghg |>
  filter(year %in% c(base_year, latest)) |>
  group_by(year) |>
  summarise(across(all_of(names(gas_labels)), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
  pivot_longer(-year, names_to = "gas", values_to = "mt") |>
  group_by(year) |>
  mutate(share = mt / sum(mt)) |>
  ungroup() |>
  mutate(gas    = factor(gas_labels[gas], levels = gas_labels),
         year_f = factor(year, levels = c(latest, base_year)))

gas_cols <- setNames(c(clim$rose, clim$beige, clim$brown, clim$fell), gas_labels)

share_of <- function(g, y) gas$share[gas$gas == gas_labels[g] & gas$year == y]
fgas_x   <- share_of("fgas_total", latest) / share_of("fgas_total", base_year)

fig08 <- ggplot(gas, aes(share, year_f, fill = gas)) +
  geom_col(width = 0.6, colour = clim$bg, linewidth = 0.8,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(share >= 0.04, percent(share, 0.1), ""),
                colour = text_on(gas_cols[as.character(gas)])),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 3.8, fontface = "bold") +
  # F-gas slice is too thin for an inside label: label it above the bar
  geom_text(data = filter(gas, gas == gas_labels["fgas_total"]),
            aes(x = 1.008, label = paste0("F-gases\n", percent(share, 0.1))),
            hjust = 0, size = 3.4, colour = clim$fell, fontface = "bold", lineheight = 0.95) +
  scale_fill_manual(values = gas_cols) +
  scale_colour_identity() +
  scale_x_continuous(expand = expansion(mult = c(0, 0.09))) +
  coord_cartesian(clip = "off") +
  labs(title = paste0("Carbon dioxide makes up ", percent(share_of("co2_total", latest), 1),
                      " of greenhouse gas emissions, up from ",
                      percent(share_of("co2_total", base_year), 1), " in ", base_year),
       subtitle = paste0("Share of global greenhouse gas emissions by gas, ", base_year, " and ", latest,
                         ". The rest of this page focuses on carbon dioxide (CO\u2082)"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(colour = clim$text, face = "bold", size = rel(1.1))) +
  guides(fill = guide_legend(nrow = 1))
save_fig(fig08, "fig08_gas_mix", width = 10.5, height = 4.4)

# =============================================================================
# FIG 9. The world economy grew much faster than its CO2 (connected scatter)
#   - each dot is one year: x = % change since 1990 in world GDP,
#     y = % change since 1990 in world CO2
#   - same set of countries every year (those with GDP and CO2 data in
#     every year), so the comparison is like for like
#   - dashed line = where the dots would sit if CO2 had grown exactly as
#     fast as the economy; the further the path falls below it, the less
#     CO2 per dollar of output
#   - a few years are labelled in amber so the direction of time is clear
# =============================================================================
n_years  <- latest - base_year + 1
full_ids <- ghg |>
  filter(!is.na(co2_total), !is.na(gdp_pc), !is.na(pop)) |>
  count(iso3c) |> filter(n == n_years) |> pull(iso3c)

econ <- ghg |>
  filter(iso3c %in% full_ids) |>
  group_by(year) |>
  summarise(gdp = sum(gdp_pc * pop), co2 = sum(co2_total), .groups = "drop") |>
  mutate(gdp_pct = 100 * (gdp / gdp[year == base_year] - 1),
         co2_pct = 100 * (co2 / co2[year == base_year] - 1)) |>
  select(year, gdp_pct, co2_pct) |>
  pivot_longer(-year, names_to = "series", values_to = "pct") |>
  mutate(series = ifelse(series == "gdp_pct", "World economy (GDP)", "CO\u2082 emissions"))

gdp_end <- econ$pct[econ$year == latest & econ$series == "World economy (GDP)"]
co2_end <- econ$pct[econ$year == latest & econ$series == "CO\u2082 emissions"]

econ_cols <- setNames(c(clim$beige, clim$rose), c("World economy (GDP)", "CO\u2082 emissions"))
econ_end  <- econ |> filter(year == latest) |>
  mutate(lab = paste0(series, "  +", round(pct), "%"))

econ_path <- econ |>
  mutate(series = ifelse(series == "World economy (GDP)", "gdp", "co2")) |>
  pivot_wider(names_from = series, values_from = pct)
path_years <- c(base_year, 2000, 2009, 2020, latest)
econ_lab   <- econ_path |> filter(year %in% path_years)

fig09 <- ggplot(econ_path, aes(gdp, co2)) +
  geom_abline(slope = 1, intercept = 0, colour = clim$rule, linetype = "dashed") +
  annotate("text", x = 64, y = 74, hjust = 1, lineheight = 0.95, size = 3.6,
           colour = clim$subtext, label = "If CO\u2082 had grown as\nfast as the economy") +
  geom_path(colour = clim$context, linewidth = 1) +
  geom_point(colour = clim$context2, size = 1.8) +
  geom_point(data = econ_lab, colour = clim$rose, size = 3.4) +
  geom_text_repel(data = econ_lab, aes(label = year), colour = clim$text, size = 3.8,
                  nudge_y = -8, segment.colour = NA, seed = 2) +
  scale_x_continuous(labels = function(x) paste0("+", x, "%"),
                     limits = c(-8, max(econ_path$gdp) * 1.05)) +
  scale_y_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%"),
                     limits = c(-12, 100)) +
  labs(title = paste0("Since ", base_year, ", the world economy has grown ", round(gdp_end),
                      "%, while its CO\u2082 emissions grew ", round(co2_end), "%"),
       subtitle = paste0("Each dot is one year: change since ", base_year, " in world GDP (constant 2015 US$) ",
                         "and world CO\u2082 emissions,\n", length(full_ids),
                         " countries with data for every year"),
       x = "World economy (GDP), change since 1990",
       y = "CO\u2082 emissions, change since 1990") +
  labs(caption = cap_gdp) +
  theme_climate()
save_fig(fig09, "fig09_economy_vs_co2", width = 9.5, height = 6)

# =============================================================================
# FIG 10. Which sectors drove the growth in CO2 (dumbbell)
#   - world CO2 by sector, 1990 (hollow) to latest (filled), Gt
#   - sorted by the size of the increase; the increase is printed
# =============================================================================
sector_labels <- c(co2_power       = "Power generation",
                   co2_transport   = "Transport",
                   co2_ind_comb    = "Industry (fuel burned)",
                   co2_ind_proc    = "Industry (processes, e.g. cement)",
                   co2_fugitive    = "Fuel production (flaring & leaks)",
                   co2_buildings   = "Buildings",
                   co2_agriculture = "Agriculture & waste",
                   co2_waste       = "Agriculture & waste")

sector <- ghg |>
  filter(year %in% c(base_year, latest)) |>
  select(year, all_of(names(sector_labels))) |>
  pivot_longer(-year, names_to = "var", values_to = "mt") |>
  mutate(sector = sector_labels[var]) |>
  group_by(year, sector) |>
  summarise(gt = sum(mt, na.rm = TRUE) / 1000, .groups = "drop") |>
  mutate(when = ifelse(year == base_year, "start", "end")) |>
  select(-year) |>
  pivot_wider(names_from = when, values_from = gt) |>
  mutate(change = end - start,
         sector = fct_reorder(sector, change),
         dir    = ifelse(change >= 0, "rose", "fell"))

co2_added   <- sum(sector$change)
power       <- sector |> filter(sector == "Power generation")
power_share <- power$change / co2_added

fig10 <- ggplot(sector, aes(y = sector)) +
  geom_segment(aes(x = start, xend = end, yend = sector, colour = dir), linewidth = 1.4) +
  geom_point(aes(x = start), shape = 21, size = 3.6, stroke = 1.1,
             colour = clim$beige, fill = clim$bg) +
  geom_point(aes(x = end, colour = dir), size = 3.9) +
  geom_text(aes(x = pmax(start, end) + 0.4,
                label = paste0(ifelse(change >= 0, "+", "−"), number(abs(change), 0.1), " Gt")),
            colour = ifelse(sector$dir == "rose", clim$rose, clim$fell),
            hjust = 0, size = 3.6, fontface = "bold") +
  scale_colour_manual(values = c(rose = clim$rose, fell = clim$fell), guide = "none") +
  scale_x_continuous(labels = label_number(suffix = " Gt"), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title = paste0("Power generation doubled its CO₂ and accounts for ",
                      percent(power_share, 1), " of the increase since ", base_year),
       subtitle = paste0("World CO₂ emissions by sector, ", base_year, " (hollow) to ", latest,
                         " (filled), billion tonnes (Gt). CO₂ only; other gases not included"),
       x = NULL, y = NULL) +
  labs(caption = cap_ghg) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig10, "fig10_sector_growth", width = 10, height = 5.2)

# =============================================================================
# FIG 11. Which countries grew richer while cutting CO2 per person (scatter)
#   - x: GDP per person in the latest year relative to 1990 (x2 = doubled)
#   - y: CO2 per person in the latest year relative to 1990
#   - mint = grew richer and cut CO2 per person (the subject);
#     warm taupe = everyone else; the 12 largest emitters are labelled
#   - dots are jittered slightly (see below) and drawn with an outline and a
#     little transparency so overlapping countries stay visible
# =============================================================================
growth <- ghg |>
  filter(year %in% c(base_year, latest), !is.na(pop), pop > 0, !is.na(gdp_pc),
         !is.na(co2_total), co2_total > 0) |>
  mutate(t_pp = co2_total * 1e6 / pop) |>
  select(iso3c, country, year, gdp_pc, t_pp, pop, co2_total) |>
  pivot_wider(id_cols = c(iso3c, country), names_from = year,
              values_from = c(gdp_pc, t_pp, pop, co2_total)) |>
  rename_with(~ sub(paste0("_", base_year, "$"), "_start", .x)) |>
  rename_with(~ sub(paste0("_", latest, "$"), "_end", .x)) |>
  filter(!is.na(gdp_pc_start), !is.na(gdp_pc_end), !is.na(t_pp_start), !is.na(t_pp_end),
         pop_end >= 1e6) |>
  mutate(gdp_x  = gdp_pc_end / gdp_pc_start,
         ghg_x  = t_pp_end / t_pp_start,
         decoup = gdp_x > 1 & ghg_x < 1)

n_dec <- sum(growth$decoup)
n_all <- nrow(growth)
label_ids <- growth |> slice_max(co2_total_end, n = 12) |> pull(iso3c)

# Many countries sit close together near the middle of the chart. Each dot
# is nudged by a small random amount (at most about 10% in either
# direction, the same every render) so overlapping dots can be told apart.
# A dot is never nudged across the x1 lines, so every country stays in its
# true quadrant. Labels use the nudged positions so they point to the
# right dot.
set.seed(11)
jit <- function(v, amount = 0.04) {
  lv <- log10(v)
  lj <- lv + runif(length(v), -amount, amount)
  lj <- ifelse(sign(lj) != sign(lv), lv, lj)            # keep the same side of x1
  10^lj
}
growth <- growth |> mutate(gdp_j = jit(gdp_x), co2_j = jit(ghg_x))

fig11 <- ggplot(growth, aes(gdp_j, co2_j)) +
  # shade the quadrant the title is about
  annotate("rect", xmin = 1, xmax = Inf, ymin = 0, ymax = 1,
           fill = clim$fell, alpha = 0.08) +
  geom_hline(yintercept = 1, colour = clim$rule, linewidth = 0.5) +
  geom_vline(xintercept = 1, colour = clim$rule, linewidth = 0.5) +
  annotate("text", x = 14, y = 0.3, label = "Richer, and lower\nCO\u2082 per person",
           hjust = 1, vjust = 0, colour = clim$fell, size = 3.6, fontface = "bold") +
  annotate("text", x = 1.08, y = 26, label = "Richer, and higher\nCO\u2082 per person",
           hjust = 0, vjust = 1, colour = clim$subtext, size = 3.4) +
  geom_point(data = filter(growth, !decoup), shape = 21, fill = clim$context2,
             colour = clim$bg, stroke = 0.5, size = 2.6, alpha = 0.8) +
  geom_point(data = filter(growth, decoup), shape = 21, fill = clim$fell,
             colour = clim$bg, stroke = 0.5, size = 2.8, alpha = 0.85) +
  geom_text_repel(data = filter(growth, iso3c %in% label_ids),
                  aes(label = country),
                  colour = clim$text, bg.colour = clim$bg, bg.r = 0.15,
                  size = 3.4, fontface = "bold", min.segment.length = 0,
                  segment.colour = clim$text, segment.size = 0.3,
                  box.padding = 0.7, point.padding = 0.3,
                  force = 3, max.overlaps = Inf, seed = 7) +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8, 16),
                labels = c("×0.5", "×1", "×2", "×4", "×8", "×16")) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8, 16),
                labels = c("×0.25", "×0.5", "×1", "×2", "×4", "×8", "×16")) +
  labs(title = paste0(n_dec, " of ", n_all, " countries grew richer while cutting ",
                      "their CO\u2082 per person"),
       subtitle = paste0("Change from ", base_year, " to ", latest,
                         " in GDP per person (across) and CO\u2082 emissions per person (up),\n",
                         "countries with at least 1 million people (log scales; ×2 = doubled). ",
                         "Dots are spread slightly so overlapping countries stay visible"),
       x = "GDP per person, latest year vs. 1990",
       y = "CO\u2082 per person, latest year vs. 1990") +
  labs(caption = cap_gdp) +
  theme_climate()
save_fig(fig11, "fig11_growth_vs_co2", width = 9.5, height = 8)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 8 - gas shares:\n")
print(gas |> transmute(year, gas, share = percent(share, 0.1)) |>
        pivot_wider(names_from = year, values_from = share))
cat("\nFig 9 - % change since base year: GDP", round(gdp_end), "| CO2", round(co2_end), "\n")
cat("\nFig 10 - CO2 by sector (Gt):\n")
print(sector |> arrange(desc(change)) |> mutate(across(c(start, end, change), ~ round(.x, 2))))
cat("\nFig 11 -", n_dec, "of", n_all, "countries grew richer and cut CO2 per person\n")
print(growth |> filter(iso3c %in% label_ids) |>
        transmute(country, gdp_x = round(gdp_x, 2), co2_x = round(ghg_x, 2)) |>
        arrange(desc(gdp_x)), n = Inf)
