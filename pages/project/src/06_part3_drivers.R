# ---------------------------------------------------------------------------
# Script:   06_part3_drivers.R
# Location: pages/project/src/06_part3_drivers.R
# Purpose:  Part 3 of the project: what lies beneath the totals. Each
#           figure makes one point:
#             fig07  Regional averages hide wide differences between
#                    countries (violin plot of emissions per person)
#             fig08  How the mix of gases has changed (100% stacked bar)
#             fig09  Which sectors drove the growth in CO2 (dumbbell)
#             fig10  Which countries grew richer while cutting emissions
#                    per person (scatter)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig07_per_person_spread.png
#           pages/project/figs/fig08_gas_mix.png
#           pages/project/figs/fig09_sector_growth.png
#           pages/project/figs/fig10_growth_vs_emissions.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           Sector data cover CO2 only (not methane, nitrous oxide or
#           F-gases). GDP per person is in constant 2015 US$.
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Fig 7 shows the full spread of countries rather than a bar of the
#     average with error bars, which readers misread (Correll & Gleicher,
#     2014; Newman & Scholl, 2012). Individual countries are drawn as dots
#     so small regions are not hidden inside a shape.
#   - Fig 8: two groups compared part-to-whole; every slice labelled.
#   - Fig 9: dumbbell shows both the level and the change, sorted by size
#     (Fygenson et al., 2023); the change is printed (Boger et al., 2021).
#   - Fig 10: one colour for the quadrant the message is about, grey for
#     the rest; quadrant labels written on the plot; only the largest
#     emitters labelled to keep clutter low (Strain et al., 2023).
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

# =============================================================================
# FIG 7. Regional averages hide wide differences (violin plot)
#   - emissions per person for every country with at least 1 million people
#   - violins only for regions with 5+ countries; every country is a dot
#   - white tick = regional median; dashed amber line = world average
#   - log scale, because values run from under 1 t to over 50 t
# =============================================================================
pp <- ghg |>
  filter(year == latest, !is.na(pop), pop >= 1e6) |>
  mutate(t_pp = ghg_total * 1e6 / pop)

world_avg <- ghg |> filter(year == latest, !is.na(pop)) |>
  summarise(w = sum(ghg_total) * 1e6 / sum(pop)) |> pull(w)

reg_stats <- pp |>
  group_by(region) |>
  summarise(n = n(), med = median(t_pp),
            hi = max(t_pp), lo = min(t_pp),
            top = country[which.max(t_pp)], bot = country[which.min(t_pp)],
            .groups = "drop") |>
  mutate(ratio = hi / lo)

widest <- reg_stats |> slice_max(ratio, n = 1)

pp <- pp |>
  left_join(select(reg_stats, region, n, med), by = "region") |>
  mutate(region_lab = paste0(region, " (", n, ")"),
         region_lab = fct_reorder(region_lab, med))

# label the highest and lowest country in each region
extremes <- pp |>
  group_by(region) |>
  filter(t_pp == max(t_pp) | t_pp == min(t_pp)) |>
  ungroup()

fig07 <- ggplot(pp, aes(t_pp, region_lab)) +
  geom_violin(data = filter(pp, n >= 5), fill = clim$context3, colour = NA,
              alpha = 0.9, scale = "width", width = 0.8) +
  geom_point(colour = clim$context4, size = 1.6,
             position = position_jitter(height = 0.12, width = 0, seed = 1)) +
  geom_point(data = distinct(pp, region_lab, med), aes(x = med),
             shape = 124, size = 6.5, colour = clim$text) +
  geom_vline(xintercept = world_avg, colour = clim$rose, linetype = "dashed") +
  annotate("text", x = world_avg, y = 7.65,
           label = paste0("World average ", number(world_avg, 0.1), " t"),
           hjust = -0.05, colour = clim$rose, size = 3.4, fontface = "bold") +
  geom_text_repel(data = extremes, aes(label = country),
                  size = 3, colour = clim$subtext, direction = "y",
                  nudge_y = 0.36, segment.colour = NA, seed = 3) +
  scale_x_log10(breaks = c(0.5, 1, 2, 5, 10, 20, 50),
                labels = label_number(suffix = " t", drop0trailing = TRUE)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
  labs(title = paste0("Within regions, emissions per person can differ ",
                      round(widest$ratio), "-fold: from ", number(widest$lo, 0.1),
                      " t in ", widest$bot, "\nto ", number(widest$hi, 0.1), " t in ", widest$top),
       subtitle = paste0("Greenhouse gas emissions per person by country, tonnes of CO₂-equivalent, ",
                         latest, " (log scale). Each dot is a country\nwith at least 1 million people; ",
                         "white tick = regional median; shapes show the spread where a region has 5+ countries"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig07, "fig07_per_person_spread", width = 10.5, height = 6.6)

# =============================================================================
# FIG 8. How the mix of gases has changed (100% stacked bar)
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

gas_cols <- setNames(c(clim$rose, clim$context4, clim$context2, clim$fell), gas_labels)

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
  labs(title = paste0("Carbon dioxide's share of emissions rose to ",
                      percent(share_of("co2_total", latest), 1), ", while methane's fell to ",
                      percent(share_of("ch4_total", latest), 1)),
       subtitle = paste0("Share of global greenhouse gas emissions by gas, ", base_year, " and ", latest,
                         ". F-gases are small but their share grew ", number(fgas_x, 0.1), "-fold"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(colour = clim$text, face = "bold", size = rel(1.1))) +
  guides(fill = guide_legend(nrow = 1))
save_fig(fig08, "fig08_gas_mix", width = 10.5, height = 4.4)

# =============================================================================
# FIG 9. Which sectors drove the growth in CO2 (dumbbell)
#   - world CO2 by sector, 1990 (hollow) to latest (filled), Gt
#   - sorted by the size of the increase; the increase is printed
# =============================================================================
sector_labels <- c(co2_power       = "Power generation",
                   co2_transport   = "Transport",
                   co2_ind_comb    = "Industry (fuel burned)",
                   co2_ind_proc    = "Industry (processes, e.g. cement)",
                   co2_fugitive    = "Fuel extraction leaks",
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

fig09 <- ggplot(sector, aes(y = sector)) +
  geom_segment(aes(x = start, xend = end, yend = sector, colour = dir), linewidth = 1.4) +
  geom_point(aes(x = start), shape = 21, size = 3.6, stroke = 1.1,
             colour = clim$context4, fill = clim$bg) +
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
  theme_climate() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = clim$text))
save_fig(fig09, "fig09_sector_growth", width = 10, height = 5.2)

# =============================================================================
# FIG 10. Which countries grew richer while cutting emissions per person
#         (scatter)
#   - x: GDP per person in the latest year relative to 1990 (x2 = doubled)
#   - y: emissions per person in the latest year relative to 1990
#   - mint = grew richer and cut emissions per person (the subject);
#     grey = everyone else; the 12 largest emitters are labelled
# =============================================================================
growth <- ghg |>
  filter(year %in% c(base_year, latest), !is.na(pop), pop > 0, !is.na(gdp_pc)) |>
  mutate(t_pp = ghg_total * 1e6 / pop) |>
  select(iso3c, country, year, gdp_pc, t_pp, pop, ghg_total) |>
  pivot_wider(id_cols = c(iso3c, country), names_from = year,
              values_from = c(gdp_pc, t_pp, pop, ghg_total)) |>
  rename_with(~ sub(paste0("_", base_year, "$"), "_start", .x)) |>
  rename_with(~ sub(paste0("_", latest, "$"), "_end", .x)) |>
  filter(!is.na(gdp_pc_start), !is.na(gdp_pc_end), pop_end >= 1e6) |>
  mutate(gdp_x  = gdp_pc_end / gdp_pc_start,
         ghg_x  = t_pp_end / t_pp_start,
         decoup = gdp_x > 1 & ghg_x < 1)

n_dec <- sum(growth$decoup)
n_all <- nrow(growth)
label_ids <- growth |> slice_max(ghg_total_end, n = 12) |> pull(iso3c)

fig10 <- ggplot(growth, aes(gdp_x, ghg_x)) +
  geom_hline(yintercept = 1, colour = clim$rule, linewidth = 0.5) +
  geom_vline(xintercept = 1, colour = clim$rule, linewidth = 0.5) +
  annotate("text", x = 14, y = 0.3, label = "Richer, and lower\nemissions per person",
           hjust = 1, vjust = 0, colour = clim$fell, size = 3.6, fontface = "bold") +
  annotate("text", x = 1.08, y = 9, label = "Richer, and higher\nemissions per person",
           hjust = 0, vjust = 1, colour = clim$subtext, size = 3.4) +
  geom_point(data = filter(growth, !decoup), colour = clim$context2, size = 2.4) +
  geom_point(data = filter(growth, decoup), colour = clim$fell, size = 2.8) +
  geom_text_repel(data = filter(growth, iso3c %in% label_ids),
                  aes(label = country),
                  colour = clim$text, bg.colour = clim$bg, bg.r = 0.15,
                  size = 3.4, fontface = "bold", min.segment.length = 0,
                  segment.colour = clim$text, segment.size = 0.3,
                  box.padding = 0.7, point.padding = 0.3,
                  force = 3, max.overlaps = Inf, seed = 7) +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8, 16),
                labels = c("×0.5", "×1", "×2", "×4", "×8", "×16")) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8),
                labels = c("×0.25", "×0.5", "×1", "×2", "×4", "×8")) +
  labs(title = paste0(n_dec, " of ", n_all, " countries grew richer while cutting ",
                      "their emissions per person"),
       subtitle = paste0("Change from ", base_year, " to ", latest,
                         " in GDP per person (across) and greenhouse gas emissions per person (up),\n",
                         "countries with at least 1 million people (log scales; ×2 = doubled)"),
       x = "GDP per person, latest year vs. 1990",
       y = "Emissions per person, latest year vs. 1990") +
  theme_climate()
save_fig(fig10, "fig10_growth_vs_emissions", width = 9.5, height = 8)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 7 - emissions per person by region (t):\n")
print(reg_stats |> mutate(across(c(med, hi, lo, ratio), ~ round(.x, 1))) |> arrange(desc(med)))
cat("\nFig 8 - gas shares:\n")
print(gas |> transmute(year, gas, share = percent(share, 0.1)) |>
        pivot_wider(names_from = year, values_from = share))
cat("\nFig 9 - CO2 by sector (Gt):\n")
print(sector |> arrange(desc(change)) |> mutate(across(c(start, end, change), ~ round(.x, 2))))
cat("\nFig 10 -", n_dec, "of", n_all, "countries grew richer and cut emissions per person\n")
print(growth |> filter(iso3c %in% label_ids) |>
        transmute(country, gdp_x = round(gdp_x, 2), ghg_x = round(ghg_x, 2)) |>
        arrange(desc(gdp_x)), n = Inf)
