# ---------------------------------------------------------------------------
# Script:   theme_climate.R
# Location: pages/project/src/functions/theme_climate.R
# Purpose:  Shared look for every project figure: a dark ggplot2 theme,
#           the colour palette, region name helpers, and a save function.
#           Sourced by 04_part1_regions.R and 05_part2_countries.R so all
#           figures stay consistent.
# Design notes (course readings):
#   - Colour highlights the subject; grey is context (project requirements).
#   - One meaning per colour across the whole page: amber = rose / above,
#     mint = fell / below, beige/taupe = totals, little change or context. Green for a
#     falling share also matches its everyday "good news" meaning
#     (Schloss et al., 2019, colour-meaning associations).
#   - Amber vs. teal-green differ in both hue and lightness, so they stay
#     distinct under red-green colour blindness.
#   - On a dark background, lighter reads as "more" (Schloss et al., 2019),
#     so sequential scales run from dark (low) to light (high) and ramp
#     hue and lightness together (Liu & Heer, 2018).
#   - Light, low-contrast gridlines and no minor gridlines (Heer & Bostock,
#     2010); text kept high-contrast for legibility.
# ---------------------------------------------------------------------------

library(ggplot2)
library(dplyr)

# ---- Core colours ------------------------------------------------------------
# "Forest & sand" palette: muted forest-green background, off-white text,
# warm beige and taupe-brown for neutral/context marks, amber for "rising"
# and soft mint for "falling".
clim <- list(
  bg       = "#1E2F28",   # page and plot background (muted forest green)
  text     = "#F3EFE6",   # main text (warm off-white)
  subtext  = "#C9BDA8",   # subtitles, axis text (light sand)
  grid     = "#2E433A",   # gridlines (low contrast)
  rule     = "#7A6F5E",   # reference lines (taupe)
  rose     = "#F0B44C",   # amber: rose / above average
  rose_lt  = "#F6D597",   # light amber
  fell     = "#8ED3B9",   # mint: fell / below
  fell_lt  = "#C3E8DA",   # light mint
  beige    = "#E3D3B4",   # beige: totals and neutral highlights
  brown    = "#A9825A",   # warm brown: secondary neutral
  context  = "#8E8170",   # warm taupes: context
  context2 = "#A8998A",
  context3 = "#6B5F52",
  context4 = "#C4B6A2"
)

# ---- Regions -----------------------------------------------------------------
# Shorter region names; same order and colours in every figure.
# Since 2024 the World Bank groups Afghanistan and Pakistan with the
# Middle East & North Africa (previously South Asia).
short_region <- function(x) {
  case_when(
    grepl("^Middle East", x)   ~ "Middle East, N. Africa, Afg. & Pak.",
    grepl("^Latin America", x) ~ "Latin America & Carib.",
    TRUE ~ x
  )
}

# Order = stacking order from the bottom up.
# Amber: the region that gained most share. Green: the two that lost most.
# Greys: regions whose share moved by a few points or less (context).
region_cols <- c(
  "East Asia & Pacific"                 = clim$rose,
  "South Asia"                          = clim$context4,
  "Middle East, N. Africa, Afg. & Pak." = clim$context2,
  "Sub-Saharan Africa"                  = clim$context,
  "Latin America & Carib."              = clim$context3,
  "Europe & Central Asia"               = clim$fell,
  "North America"                       = clim$fell_lt
)

# ---- Text colour that stays readable on any fill -----------------------------
text_on <- function(fill) {
  rgb <- grDevices::col2rgb(fill) / 255
  lum <- 0.2126 * rgb[1, ] + 0.7152 * rgb[2, ] + 0.0722 * rgb[3, ]
  ifelse(lum > 0.45, clim$bg, clim$text)
}

# ---- Source captions ---------------------------------------------------------
# Added to each figure with labs(caption = ...) so the data source stays with
# the plot even if the image is shared on its own.
cap_ghg <- "Source: World Bank, World Development Indicators (emissions data from EDGAR, JRC/IEA). Chart: Ameyath Sodhi"
cap_gdp <- "Source: World Bank, World Development Indicators (GDP: World Bank; emissions: EDGAR, JRC/IEA). Chart: Ameyath Sodhi"

# ---- Theme -------------------------------------------------------------------
theme_climate <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.background     = element_rect(fill = clim$bg, colour = NA),
      panel.background    = element_rect(fill = clim$bg, colour = NA),
      text                = element_text(colour = clim$text),
      plot.title          = element_text(face = "bold", size = rel(1.2),
                                         colour = clim$text,
                                         margin = margin(b = 4)),
      plot.subtitle       = element_text(colour = clim$subtext, size = rel(0.92),
                                         lineheight = 1.15,
                                         margin = margin(b = 12)),
      plot.title.position = "plot",
      plot.caption        = element_text(colour = clim$subtext, size = rel(0.72),
                                         hjust = 0, margin = margin(t = 10)),
      plot.caption.position = "plot",
      axis.text           = element_text(colour = clim$subtext),
      axis.title          = element_text(colour = clim$subtext, size = rel(0.9)),
      panel.grid.major    = element_line(colour = clim$grid, linewidth = 0.4),
      panel.grid.minor    = element_blank(),
      legend.position     = "top",
      legend.justification = "left",
      legend.title        = element_blank(),
      legend.text         = element_text(colour = clim$text, size = rel(0.9)),
      legend.key          = element_rect(fill = clim$bg, colour = NA),
      plot.margin         = margin(14, 18, 12, 14)
    )
}

# ---- Save --------------------------------------------------------------------
# Paths managed with {here}; background matches the page so figures blend in.
save_fig <- function(plot, name, width = 9, height = 5.5) {
  out_dir <- here::here("pages", "project", "figs")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(out_dir, paste0(name, ".png")),
         plot, width = width, height = height, dpi = 300, bg = clim$bg)
}
