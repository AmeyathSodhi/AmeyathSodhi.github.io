# ---------------------------------------------------------------------------
# Script:   07_interactive.R
# Location: pages/project/src/07_interactive.R
# Purpose:  Interactive (hover) versions of five figures for the web page,
#           built with {plotly}. Readers can hover to see the exact value
#           behind any point, and click legend entries to hide or show a
#           series.
#             int01  World emissions over time             (= fig01)
#             int03  Each region's share over time          (= fig03)
#             int07  Emissions per person, top 20 emitters  (= fig07)
#             int09  World economy vs. CO2 since 1990       (= fig09)
#             int11  Richer vs. CO2 per person, by country  (= fig11)
# Input:    data frames created by 04_part1_regions.R, 05_part2_countries.R
#           and 06_part3_co2.R (world_year, region_share, pp20, world_avg,
#           econ, growth, label_ids). Run those three scripts first; the
#           project page (pages/project/index.qmd) sources them in order.
# Output:   plotly objects shown on the page. The static .png versions are
#           still saved by scripts 04-06 to pages/project/figs/.
# Design:   same palette, titles and data as the static figures
#           (theme_climate.R), so the two versions always agree. Hover
#           labels give exact values, so fewer numbers need to be printed
#           on the chart itself (Boger et al., 2021: charts are explored,
#           not just seen).
# Packages: install once with install.packages(c("plotly", "htmltools"))
# ---------------------------------------------------------------------------

library(plotly)
library(htmltools)

needed <- c("world_year", "region_share", "pp20", "world_avg", "econ", "growth", "label_ids")
missing_objs <- needed[!vapply(needed, exists, logical(1))]
if (length(missing_objs) > 0) {
  stop("Run 04_part1_regions.R, 05_part2_countries.R and 06_part3_co2.R first. Missing: ",
       paste(missing_objs, collapse = ", "))
}

# ---- Shared look -------------------------------------------------------------
font_family <- "Inter, system-ui, -apple-system, sans-serif"

axis_style <- function(...) {
  modifyList(list(gridcolor = clim$grid, zeroline = FALSE, showline = FALSE,
                  tickfont = list(color = clim$subtext, size = 12),
                  titlefont = list(color = clim$subtext, size = 12),
                  fixedrange = TRUE),            # no accidental zooming while scrolling
             list(...))
}

style_plot <- function(p, xaxis = list(), yaxis = list(), legend = FALSE,
                       margin = list(t = 20, r = 25, b = 45, l = 60)) {
  p |>
    layout(paper_bgcolor = clim$bg, plot_bgcolor = clim$bg,
           font = list(family = font_family, color = clim$text, size = 13),
           xaxis = do.call(axis_style, xaxis),
           yaxis = do.call(axis_style, yaxis),
           margin = margin,
           showlegend = legend,
           legend = list(orientation = "h", x = 0, y = -0.12, xanchor = "left", yanchor = "top",
                         font = list(color = clim$text, size = 12),
                         bgcolor = "rgba(0,0,0,0)"),
           hoverlabel = list(bgcolor = "#2A251D", bordercolor = clim$brown,
                             font = list(family = font_family, color = clim$text, size = 13)),
           hovermode = "closest") |>
    config(displayModeBar = FALSE, responsive = TRUE)
}

# Wraps a chart in a titled card. The title and subtitle are HTML (not part
# of the chart), so they wrap neatly on narrow screens. alt = text for
# screen readers.
chart_card <- function(p, title, subtitle, alt, hint = "Hover over the chart to see exact values.",
                       source = cap_ghg) {
  div(class = "chart-card", role = "figure", `aria-label` = alt,
      div(class = "chart-title", title),
      div(class = "chart-subtitle", subtitle),
      p,
      div(class = "chart-hint", hint),
      div(class = "chart-source", source))   # data source stays with the chart
}

fmt1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")

# =============================================================================
# INT01. World emissions over time
# =============================================================================
int01_plot <- plot_ly(world_year, x = ~year, y = ~gt, type = "scatter", mode = "lines+markers",
                      line = list(color = clim$beige, width = 3.5),
                      marker = list(color = clim$beige, size = 6),
                      text = ~paste0("<b>", year, "</b><br>", fmt1(gt), " billion tonnes"),
                      hoverinfo = "text") |>
  style_plot(xaxis = list(title = "", dtick = 5, showgrid = FALSE),
             yaxis = list(title = "", ticksuffix = " Gt", rangemode = "tozero"))

int01 <- chart_card(
  int01_plot,
  title = paste0("World greenhouse gas emissions rose ", growth_pct, "% between ",
                 base_year, " and ", latest),
  subtitle = "Annual global greenhouse gas emissions, billion tonnes of CO\u2082-equivalent (Gt)",
  alt = paste0("Interactive line chart of world greenhouse gas emissions from ", base_year,
               " to ", latest, ", rising from ", fmt1(tot_start), " to ", fmt1(tot_end),
               " billion tonnes."))

# =============================================================================
# INT03. Each region's share over time (click legend entries to hide/show)
# =============================================================================
share_df <- region_share |>
  mutate(region = as.character(region),
         pct    = 100 * share,
         focus  = region %in% c("East Asia & Pacific", "Europe & Central Asia", "North America"))

region_line_col <- c("East Asia & Pacific"   = clim$rose,
                     "Europe & Central Asia" = clim$fell,
                     "North America"         = clim$fell_lt)

int03_plot <- plot_ly()
for (reg in names(region_cols)) {
  d <- share_df |> filter(region == reg)
  is_focus <- reg %in% names(region_line_col)
  int03_plot <- int03_plot |>
    add_trace(data = d, x = ~year, y = ~pct, type = "scatter", mode = "lines",
              name = reg,
              line = list(color = if (is_focus) region_line_col[[reg]] else clim$context,
                          width = if (is_focus) 3.5 else 1.6),
              text = ~paste0("<b>", region, "</b><br>", year, ": ", fmt1(pct), "% of world emissions"),
              hoverinfo = "text")
}
int03_plot <- int03_plot |>
  style_plot(xaxis = list(title = "", dtick = 5, showgrid = FALSE),
             yaxis = list(title = "", ticksuffix = "%", range = c(0, 45)),
             legend = TRUE,
             margin = list(t = 15, r = 25, b = 45, l = 55))

int03 <- chart_card(
  int03_plot,
  title = "East Asia & Pacific's share of world emissions nearly doubled, while Europe's and North America's shrank",
  subtitle = paste0("Each region's share of global greenhouse gas emissions, ", base_year, "\u2013", latest,
                    ". Coloured lines are the three regions that changed most"),
  alt = paste0("Interactive line chart of each region's share of world emissions from ", base_year,
               " to ", latest, ". East Asia and Pacific rises to about 42 percent; Europe and ",
               "Central Asia and North America fall."),
  hint = "Hover for exact shares. Click a region in the legend to hide or show it.")

# =============================================================================
# INT04. Yearly growth by region with its 95% range (hover shows the range)
# =============================================================================
reg_rate_i <- reg_rate |> arrange(rate) |>
  mutate(col = ifelse(dir == "Rose", clim$rose, clim$fell),
         region_chr = sub("N. Africa, ", "N. Africa,<br>", as.character(region)),   # wrap the longest name
         tip = paste0("<b>", region_chr, "</b><br>",
                      "Best estimate: ", signed(rate), " a year<br>",
                      "95% range: ", signed(lo), " to ", signed(hi)))

int04_plot <- plot_ly(reg_rate_i, y = ~region_chr, x = ~rate, type = "scatter", mode = "markers",
                      marker = list(color = ~col, size = 13),
                      error_x = list(type = "data", symmetric = FALSE,
                                     array = ~hi - rate, arrayminus = ~rate - lo,
                                     color = clim$subtext, thickness = 2.5, width = 7),
                      text = ~tip, hoverinfo = "text", showlegend = FALSE) |>
  style_plot(xaxis = list(title = "", ticksuffix = "%", zeroline = TRUE,
                          zerolinecolor = clim$subtext, zerolinewidth = 1.5),
             yaxis = list(title = "", showgrid = FALSE, automargin = TRUE,
                          categoryorder = "array", categoryarray = reg_rate_i$region_chr),
             margin = list(t = 10, r = 20, b = 40, l = 10))

int04 <- chart_card(
  int04_plot,
  title = paste0(fastest$region, "'s emissions grew fastest, about ",
                 number(fastest$rate, 0.1), "% a year"),
  subtitle = paste0("Average yearly change in greenhouse gas emissions by region, ", base_year, "\u2013",
                    latest, ". Dot = best estimate; line = range we can be 95% confident the true trend falls in"),
  alt = paste0("Interactive dot chart with interval lines of average yearly growth in greenhouse gas ",
               "emissions by region, ", base_year, " to ", latest, ". ",
               paste0(as.character(reg_rate_i$region)[order(-reg_rate_i$rate)], " ",
                      signed(reg_rate_i$rate[order(-reg_rate_i$rate)]), " a year",
                      collapse = "; "), "."),
  hint = "Hover over a dot or line to see the exact range.")

# =============================================================================
# INT07. Emissions per person for the 20 largest emitters
# =============================================================================
pp_df <- pp20 |>
  mutate(country = as.character(country),
         times   = t_pp / world_avg,
         col     = ifelse(above, clim$rose, clim$context4)) |>
  arrange(t_pp)
pp_levels <- pp_df$country

int07_plot <- plot_ly(pp_df) |>
  # thin stems from the world average to each dot (amber above, grey below)
  add_segments(data = filter(pp_df, above), x = world_avg, xend = ~t_pp,
               y = ~country, yend = ~country, line = list(color = clim$rose, width = 2),
               hoverinfo = "none", showlegend = FALSE) |>
  add_segments(data = filter(pp_df, !above), x = world_avg, xend = ~t_pp,
               y = ~country, yend = ~country, line = list(color = clim$context4, width = 2),
               hoverinfo = "none", showlegend = FALSE) |>
  add_markers(data = pp_df, x = ~t_pp, y = ~country,
              marker = list(color = ~col, size = 11, line = list(color = clim$bg, width = 1)),
              text = ~paste0("<b>", country, "</b><br>", fmt1(t_pp), " tonnes per person<br>",
                             fmt1(times), "\u00d7 the world average"),
              hoverinfo = "text", showlegend = FALSE) |>
  style_plot(xaxis = list(title = "", ticksuffix = " t", rangemode = "tozero"),
             yaxis = list(title = "", categoryorder = "array", categoryarray = pp_levels,
                          showgrid = FALSE, tickfont = list(color = clim$text, size = 12)),
             margin = list(t = 30, r = 25, b = 45, l = 110)) |>
  layout(shapes = list(list(type = "line", x0 = world_avg, x1 = world_avg, y0 = 0, y1 = 1,
                            yref = "paper", line = list(color = clim$subtext, dash = "dash", width = 1.5))),
         annotations = list(list(x = world_avg, y = 1.04, yref = "paper", xanchor = "left",
                                 text = paste0("  World average: ", fmt1(world_avg), " t"),
                                 showarrow = FALSE, font = list(color = clim$text, size = 12))))

top_pp <- pp_df |> slice_max(t_pp, n = 1)
int07 <- chart_card(
  int07_plot,
  title = paste0("The average person in ", top_pp$country, " emits ", fmt1(top_pp$times),
                 " times the world average; the average person in India emits less than half"),
  subtitle = paste0("Greenhouse gas emissions per person, tonnes of CO\u2082-equivalent, ", latest,
                    ", for the 20 largest emitters. Amber = above the world average"),
  alt = paste0("Interactive dot chart of emissions per person for the 20 largest emitters against ",
               "a world average of ", fmt1(world_avg), " tonnes."))

# =============================================================================
# INT09. World economy vs. CO2 since 1990 (connected scatter, one dot per year)
# =============================================================================
diag_max <- max(econ_path$gdp) * 1.05
int09_plot <- plot_ly() |>
  add_trace(data = econ_path, x = ~gdp, y = ~co2, type = "scatter", mode = "lines+markers",
            line = list(color = clim$context, width = 2.5),
            marker = list(color = clim$context2, size = 7),
            text = ~paste0("<b>", year, "</b><br>World economy: +", round(gdp), "%<br>",
                           "CO\u2082 emissions: ", ifelse(co2 >= 0, "+", ""), round(co2), "%"),
            hoverinfo = "text", showlegend = FALSE) |>
  add_trace(data = econ_lab, x = ~gdp, y = ~co2, type = "scatter", mode = "markers+text",
            marker = list(color = clim$rose, size = 12),
            text = ~year, textposition = "bottom center",
            textfont = list(color = clim$text, size = 13),
            hoverinfo = "skip", showlegend = FALSE) |>
  style_plot(xaxis = list(title = "World economy (GDP), change since 1990", ticksuffix = "%",
                          tickprefix = "+", range = c(-8, diag_max), zeroline = FALSE),
             yaxis = list(title = "CO\u2082 emissions, change since 1990", ticksuffix = "%",
                          range = c(-12, 100), zeroline = FALSE),
             margin = list(t = 15, r = 20, b = 60, l = 70)) |>
  layout(shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 100, y1 = 100,
                            line = list(color = clim$rule, dash = "dash", width = 1.5))),
         annotations = list(list(x = 64, y = 80, xanchor = "right", showarrow = FALSE,
                                 text = "If CO\u2082 had grown as<br>fast as the economy",
                                 font = list(color = clim$subtext, size = 12))))

int09 <- chart_card(
  int09_plot,
  title = paste0("Since ", base_year, ", the world economy has grown ", round(gdp_end),
                 "%, while its CO\u2082 emissions grew ", round(co2_end), "%"),
  subtitle = paste0("Each dot is one year: change since ", base_year, " in world GDP (constant 2015 US$) ",
                    "and world CO\u2082 emissions, ", length(full_ids), " countries with data for every year"),
  alt = paste0("Interactive connected scatter plot. Each dot is one year from ", base_year, " to ", latest,
               ", showing the change since ", base_year, " in world GDP against world CO2 emissions. ",
               "The path stays below the dashed line where both would grow equally, ending at GDP up ",
               round(gdp_end), " percent and CO2 up ", round(co2_end), " percent."),
  hint = "Hover over a dot to see that year's numbers.",
  source = cap_gdp)

# =============================================================================
# INT11. Richer vs. CO2 per person (hover any country)
#   - true (un-nudged) positions: hovering replaces the small spread used
#     in the static version to separate overlapping dots
#   - taller chart, smaller see-through dots with outlines, so dots that
#     overlap stay visible
#   - the 12 largest emitters are ringed and labelled
#   - two buttons: "All countries" and "Zoom in"
#     (most countries sit between x1 and x3.5); the zoomed view labels
#     every country. Readers can also drag a box to zoom; double-click resets
# =============================================================================
gr <- growth |>
  mutate(grp = ifelse(decoup, "Richer, and lower CO\u2082 per person", "Everyone else"),
         hover = paste0("<b>", country, "</b><br>",
                        "GDP per person: $", formatC(gdp_pc_start, format = "d", big.mark = ","),
                        " \u2192 $", formatC(gdp_pc_end, format = "d", big.mark = ","),
                        " (", fmt1(gdp_x), "\u00d7)<br>",
                        "CO\u2082 per person: ", fmt1(t_pp_start), " t \u2192 ", fmt1(t_pp_end),
                        " t (", fmt1(ghg_x), "\u00d7)"))

# The 12 largest emitters are highlighted with a ring and labelled. Five of
# them sit almost on top of each other, so their labels are moved out with a
# short pointer line (offsets in pixels). Annotations on log axes take log10
# positions.
lab_big <- gr |> filter(iso3c %in% label_ids)

pointer <- list(Canada  = c(-55, -38), Russia = c(45, -40), Japan = c(-70, 12),
                US      = c(55, 8),    Germany = c(-60, 30))

big_annotations <- lapply(seq_len(nrow(lab_big)), function(i) {
  r <- lab_big[i, ]
  base <- list(x = log10(r$gdp_x), y = log10(r$ghg_x), xref = "x", yref = "y",
               text = paste0("<b>", r$country, "</b>"),
               font = list(color = "#FFF8EC", size = 12.5))
  if (r$country %in% names(pointer)) {
    off <- pointer[[r$country]]
    c(base, list(showarrow = TRUE, ax = off[1], ay = off[2], arrowhead = 0,
                 arrowwidth = 1, arrowcolor = "rgba(255,248,236,0.6)", standoff = 9))
  } else if (r$country == "Saudi Arabia") {
    c(base, list(showarrow = FALSE, xanchor = "right", xshift = -12))
  } else {
    c(base, list(showarrow = FALSE, yanchor = "bottom", yshift = 9))
  }
})

# Axis ranges (log10 units) for the two views
full_x <- log10(range(gr$gdp_x) * c(0.85, 1.2))
full_y <- log10(range(gr$ghg_x) * c(0.85, 1.25))
zoom_x <- log10(c(0.9, 3.6))
zoom_y <- log10(c(0.33, 4.8))

# Zoomed view: every country inside the zoom window gets a small label
lab_all <- gr |>
  filter(gdp_x >= 0.9, gdp_x <= 3.6, ghg_x >= 0.33, ghg_x <= 4.2)

dot_line <- list(color = "rgba(243,239,230,0.55)", width = 0.8)

quad_label <- list(x = log10(max(gr$gdp_x)), y = log10(0.3), xref = "x", yref = "y",
                   text = "<b>Richer, and lower CO\u2082 per person</b>", showarrow = FALSE,
                   xanchor = "right", font = list(color = clim$fell, size = 12))

int11_plot <- plot_ly(height = 680) |>
  add_markers(data = filter(gr, !decoup), x = ~gdp_x, y = ~ghg_x, name = "Everyone else",
              marker = list(color = clim$context2, size = 8, opacity = 0.7, line = dot_line),
              text = ~hover, hoverinfo = "text") |>
  add_markers(data = filter(gr, decoup), x = ~gdp_x, y = ~ghg_x,
              name = "Richer, and lower CO\u2082 per person",
              marker = list(color = clim$fell, size = 8, opacity = 0.8, line = dot_line),
              text = ~hover, hoverinfo = "text") |>
  # trace 3: rings around the 12 largest emitters (shown in both views)
  add_markers(data = lab_big, x = ~gdp_x, y = ~ghg_x, name = "12 largest emitters",
              marker = list(symbol = "circle-open", size = 17, color = "#FFF8EC",
                            line = list(color = "#FFF8EC", width = 2)),
              text = ~hover, hoverinfo = "text") |>
  # trace 4: labels for every country in the zoomed view (hidden at first)
  add_text(data = lab_all, x = ~gdp_x, y = ~ghg_x, text = ~country, textposition = "top center",
           textfont = list(color = "rgba(243,239,230,0.85)", size = 9.5), hoverinfo = "none",
           showlegend = FALSE, visible = FALSE) |>
  style_plot(xaxis = list(title = list(text = "GDP per person, latest year vs. 1990", standoff = 8),
                          type = "log", range = full_x, fixedrange = FALSE,
                          tickvals = c(0.5, 1, 1.5, 2, 3, 4, 8, 16),
                          ticktext = c("\u00d70.5", "\u00d71", "\u00d71.5", "\u00d72", "\u00d73",
                                       "\u00d74", "\u00d78", "\u00d716")),
             yaxis = list(title = "CO\u2082 per person, latest year vs. 1990",
                          type = "log", range = full_y, fixedrange = FALSE,
                          tickvals = c(0.25, 0.5, 1, 2, 4, 8, 16, 32),
                          ticktext = c("\u00d70.25", "\u00d70.5", "\u00d71", "\u00d72", "\u00d74",
                                       "\u00d78", "\u00d716", "\u00d732")),
             legend = TRUE,
             margin = list(t = 55, r = 25, b = 60, l = 70)) |>
  layout(
    dragmode = "zoom",
    shapes = list(
      # shaded quadrant: richer (x > 1) and lower CO2 per person (y < 1);
      # positions are in data units even though the axes are log
      list(type = "rect", xref = "x", yref = "y",
           x0 = 1, x1 = max(gr$gdp_x) * 3, y0 = min(gr$ghg_x) / 3, y1 = 1,
           fillcolor = clim$fell, opacity = 0.08, line = list(width = 0), layer = "below"),
      list(type = "line", xref = "x", yref = "paper", x0 = 1, x1 = 1, y0 = 0, y1 = 1,
           line = list(color = clim$rule, width = 1)),
      list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = 1, y1 = 1,
           line = list(color = clim$rule, width = 1))),
    annotations = c(list(quad_label), big_annotations),
    updatemenus = list(list(
      type = "buttons", direction = "right", x = 0, y = 1.09, xanchor = "left", yanchor = "bottom",
      showactive = TRUE, bgcolor = clim$beige, bordercolor = clim$brown,
      font = list(color = clim$bg, size = 12), pad = list(r = 6, t = 2, b = 2, l = 6),
      buttons = list(
        list(label = "All countries", method = "update",
             args = list(list(visible = list(TRUE, TRUE, TRUE, FALSE)),
                         list(xaxis.range = full_x, yaxis.range = full_y,
                              annotations = c(list(quad_label), big_annotations)))),
        list(label = "Zoom in", method = "update",
             args = list(list(visible = list(TRUE, TRUE, TRUE, TRUE)),
                         list(xaxis.range = zoom_x, yaxis.range = zoom_y,
                              annotations = list(quad_label))))))))

int11 <- chart_card(
  int11_plot,
  title = paste0(n_dec, " of ", n_all, " countries grew richer while cutting their CO\u2082 per person"),
  subtitle = paste0("Change from ", base_year, " to ", latest, " in GDP per person (across) and CO\u2082 ",
                    "emissions per person (up), countries with at least 1 million people ",
                    "(log scales; \u00d72 = doubled)"),
  alt = paste0("Interactive scatter plot of the change in GDP per person against the change in CO2 per ",
               "person from ", base_year, " to ", latest, " for ", n_all, " countries. ", n_dec,
               " grew richer while cutting CO2 per person."),
  hint = "Hover over a dot for details. Click \"Zoom in\" to see every country. Double-click to reset.",
  source = cap_gdp)
