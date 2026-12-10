# ---------------------------------------------------------------------------
# Script:   06_part3_co2.R
# Location: pages/project/src/06_part3_co2.R
# Purpose:  Part 3 of the project: carbon dioxide. Each figure makes one
#           point:
#             fig08  CO2 is about three-quarters of all greenhouse gas
#                    emissions, so the rest of the page focuses on it
#                    (100% stacked bar of gases)
#             fig09  Each dollar of world GDP produces less CO2 than in 1990,
#                    with a wide spread between countries (line + ribbon)
#             fig10  Which sectors drove the growth in CO2 (dumbbell)
#             fig11  Which countries grew richer while cutting CO2 per
#                    person (scatter)
# Input:    pages/project/data/cleaned/countries_wide.Rds
# Output:   pages/project/figs/fig08_gas_mix.png
#           pages/project/figs/fig09_co2_per_dollar.png
#           pages/project/figs/fig10_sector_growth.png
#           pages/project/figs/fig11_growth_vs_co2.png
# Notes:    Run 01_get_wdi.R and 02_clean_wdi.R first.
#           CO2 = carbon dioxide excluding land use (EDGAR via WDI).
#           GDP per person is in constant 2015 US$.
# Design (course readings):
#   - One message per figure, stated in the title (class slides on titles;
#     Borkin et al., 2016).
#   - Fig 8: two years compared part-to-whole; every slice labelled.
#   - Fig 9 shows spread as a band rather than error bars, which readers
#     misread (Correll & Gleicher, 2014; Newman & Scholl, 2012), and says in
#     words what the band means (Padilla et al., 2015).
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
  theme_climate() +
  theme(panel.grid.major = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(colour = clim$text, face = "bold", size = rel(1.1))) +
  guides(fill = guide_legend(nrow = 1))
save_fig(fig08, "fig08_gas_mix", width = 10.5, height = 4.4)

# =============================================================================
# FIG 9. Each dollar of world GDP produces less CO2 than in 1990 (line + band)
#   - line: world CO2 per dollar of GDP (total CO2 / total GDP), kg per US$
#   - band: the middle half of countries (25th to 75th percentile), so the
#     spread between countries is visible, not just the world figure
#   - same set of countries every year (those with data in all years)
# =============================================================================
intens <- ghg |>
  filter(!is.na(co2_total), !is.na(gdp_pc), !is.na(pop), pop > 0, gdp_pc > 0) |>
  mutate(gdp = gdp_pc * pop,
         kg_per_usd = co2_total * 1e9 / gdp)                # Mt -> kg

n_years   <- latest - base_year + 1
full_ids  <- intens |> count(iso3c) |> filter(n == n_years) |> pull(iso3c)

intens_year <- intens |>
  filter(iso3c %in% full_ids) |>
  group_by(year) |>
  summarise(world = sum(co2_total) * 1e9 / sum(gdp),
            q25   = quantile(kg_per_usd, 0.25),
            q75   = quantile(kg_per_usd, 0.75),
            .groups = "drop")

w_start  <- intens_year$world[intens_year$year == base_year]
w_end    <- intens_year$world[intens_year$year == latest]
fall_pct <- round(100 * (1 - w_end / w_start))
band_end <- intens_year |> filter(year == latest)

fig09 <- ggplot(intens_year, aes(year)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), fill = clim$brown, alpha = 0.45) +
  geom_line(aes(y = world), colour = clim$beige, linewidth = 1.6) +
  geom_point(data = filter(intens_year, year %in% c(base_year, latest)),
             aes(y = world), colour = clim$beige, size = 3) +
  annotate("text", x = base_year, y = w_start, vjust = -1, hjust = 0.1,
           label = paste0(number(w_start, 0.01), " kg"),
           colour = clim$text, fontface = "bold", size = 3.8) +
  annotate("text", x = latest, y = w_end, vjust = -1.2, hjust = 0.9,
           label = paste0(number(w_end, 0.01), " kg"),
           colour = clim$text, fontface = "bold", size = 3.8) +
  annotate("text", x = latest + 0.6, y = w_end, label = "World",
           hjust = 0, colour = clim$beige, fontface = "bold", size = 3.7) +
  annotate("text", x = latest + 0.6, y = band_end$q25 + 0.04,
           label = "Middle half\nof countries", hjust = 0, vjust = 0, lineheight = 0.95,
           colour = clim$brown, fontface = "bold", size = 3.5) +
  scale_y_continuous(labels = label_number(suffix = " kg", accuracy = 0.1),
                     limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = x_breaks, expand = expansion(add = c(0.8, 0))) +
  coord_cartesian(xlim = c(base_year, latest), clip = "off") +
  labs(title = paste0("Each dollar of world GDP now produces ", fall_pct,
                      "% less CO\u2082 than in ", base_year),
       subtitle = paste0("Kilograms of CO\u2082 per US dollar of GDP (constant 2015 US$), ",
                         base_year, "\u2013", latest, ". The line is the world as a whole;\n",
                         "the brown band spans the middle half of ", length(full_ids),
                         " countries, showing how widely countries differ"),
       x = NULL, y = NULL) +
  theme_climate() +
  theme(panel.grid.major.x = element_blank(),
        plot.margin = margin(14, 120, 12, 14))
save_fig(fig09, "fig09_co2_per_dollar", width = 10.5, height = 5.6)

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

fig11 <- ggplot(growth, aes(gdp_x, ghg_x)) +
  geom_hline(yintercept = 1, colour = clim$rule, linewidth = 0.5) +
  geom_vline(xintercept = 1, colour = clim$rule, linewidth = 0.5) +
  annotate("text", x = 14, y = 0.3, label = "Richer, and lower\nCO\u2082 per person",
           hjust = 1, vjust = 0, colour = clim$fell, size = 3.6, fontface = "bold") +
  annotate("text", x = 1.08, y = 26, label = "Richer, and higher\nCO\u2082 per person",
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
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8, 16),
                labels = c("×0.25", "×0.5", "×1", "×2", "×4", "×8", "×16")) +
  labs(title = paste0(n_dec, " of ", n_all, " countries grew richer while cutting ",
                      "their CO\u2082 per person"),
       subtitle = paste0("Change from ", base_year, " to ", latest,
                         " in GDP per person (across) and CO\u2082 emissions per person (up),\n",
                         "countries with at least 1 million people (log scales; ×2 = doubled)"),
       x = "GDP per person, latest year vs. 1990",
       y = "CO\u2082 per person, latest year vs. 1990") +
  theme_climate()
save_fig(fig11, "fig11_growth_vs_co2", width = 9.5, height = 8)

# ---- Numbers behind the figures (for your own writing) ----------------------
cat("\nFig 8 - gas shares:\n")
print(gas |> transmute(year, gas, share = percent(share, 0.1)) |>
        pivot_wider(names_from = year, values_from = share))
cat("\nFig 9 - kg CO2 per US$ of GDP (world, middle half of countries):\n")
print(intens_year |> filter(year %in% c(base_year, 2000, 2010, 2020, latest)) |>
        mutate(across(-year, ~ round(.x, 3))))
cat("World figure fell", fall_pct, "%\n")
cat("\nFig 10 - CO2 by sector (Gt):\n")
print(sector |> arrange(desc(change)) |> mutate(across(c(start, end, change), ~ round(.x, 2))))
cat("\nFig 11 -", n_dec, "of", n_all, "countries grew richer and cut CO2 per person\n")
print(growth |> filter(iso3c %in% label_ids) |>
        transmute(country, gdp_x = round(gdp_x, 2), co2_x = round(ghg_x, 2)) |>
        arrange(desc(gdp_x)), n = Inf)
