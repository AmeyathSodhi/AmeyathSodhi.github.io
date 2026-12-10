# ---------------------------------------------------------------------------
# Script:   01_get_wdi.R
# Location: pages/project/src/data/01_get_wdi.R
# Purpose:  Download raw World Development Indicators (economy, emissions,
#           energy) for all countries and aggregates, and save an
#           uncompromised raw copy as .Rds for reproducibility.
# Input:    World Bank API via {WDI}
# Output:   pages/project/data/wdi_raw.Rds
#           pages/project/data/wdi_indicator_labels.Rds
# Source:   World Bank, World Development Indicators (CC BY 4.0).
#           GHG series (EN.GHG.*) originate from EDGAR (JRC/IEA).
# Notes:    File paths are managed with {here}.
# ---------------------------------------------------------------------------

library(here)
library(WDI)

# ---- Indicators -------------------------------------------------------------
indicators <- c(
  # Economy and population
  gdp_pc          = "NY.GDP.PCAP.KD",          # GDP per capita, constant 2015 US$
  pop             = "SP.POP.TOTL",             # Population, total

  # Emissions: totals and per capita (excl. LULUCF)
  ghg_total       = "EN.GHG.ALL.MT.CE.AR5",    # Total GHG, Mt CO2e
  ghg_pc          = "EN.GHG.ALL.PC.CE.AR5",    # Total GHG, t CO2e per capita
  co2_total       = "EN.GHG.CO2.MT.CE.AR5",    # CO2, Mt CO2e
  co2_pc          = "EN.GHG.CO2.PC.CE.AR5",    # CO2, t CO2e per capita

  # Emissions by gas
  ch4_total       = "EN.GHG.CH4.MT.CE.AR5",    # Methane, Mt CO2e
  n2o_total       = "EN.GHG.N2O.MT.CE.AR5",    # Nitrous oxide, Mt CO2e
  fgas_total      = "EN.GHG.FGAS.IP.MT.CE.AR5",# F-gases, Mt CO2e

  # CO2 by sector (Mt CO2e)
  co2_power       = "EN.GHG.CO2.PI.MT.CE.AR5", # Power industry
  co2_transport   = "EN.GHG.CO2.TR.MT.CE.AR5", # Transport
  co2_ind_comb    = "EN.GHG.CO2.IC.MT.CE.AR5", # Industrial combustion
  co2_buildings   = "EN.GHG.CO2.BU.MT.CE.AR5", # Buildings
  co2_ind_proc    = "EN.GHG.CO2.IP.MT.CE.AR5", # Industrial processes
  co2_fugitive    = "EN.GHG.CO2.FE.MT.CE.AR5", # Fugitive emissions
  co2_agriculture = "EN.GHG.CO2.AG.MT.CE.AR5", # Agriculture
  co2_waste       = "EN.GHG.CO2.WA.MT.CE.AR5", # Waste

  # Energy
  renew_share     = "EG.FEC.RNEW.ZS",          # Renewables, % of final energy
  renew_elec      = "EG.ELC.RNEW.ZS",          # Renewables, % of electricity output
  energy_int      = "EG.EGY.PRIM.PP.KD"        # Energy intensity, MJ per 2021 PPP $
)

# ---- Download ---------------------------------------------------------------
wdi_raw <- WDI(
  country   = "all",       # all countries + regional/income aggregates
  indicator = indicators,
  start     = 1970,
  end       = 2025,
  extra     = TRUE         # adds region, income, iso3c, lat/long
)

# ---- Save raw data ----------------------------------------------------------
dir.create(here("pages", "project", "data"), recursive = TRUE, showWarnings = FALSE)

saveRDS(wdi_raw, here("pages", "project", "data", "wdi_raw.Rds"), compress = "xz")

# Indicator code -> full World Bank name, for axis labels and documentation.
# Labels come from the downloaded data's "label" attribute; if a label is
# missing there, fall back to the package's built-in series list.
lab_attr <- attr(wdi_raw, "label")
series   <- as.data.frame(WDI_data$series)

get_name <- function(var, code) {
  x <- if (!is.null(lab_attr)) lab_attr[[var]] else NULL
  if (is.null(x) || length(x) == 0 || is.na(x[1])) {
    x <- series$name[match(code, series$indicator)]
  }
  as.character(x[1])
}

labels <- data.frame(
  var  = names(indicators),
  code = unname(indicators),
  name = mapply(get_name, names(indicators), unname(indicators),
                USE.NAMES = FALSE)
)
saveRDS(labels, here("pages", "project", "data", "wdi_indicator_labels.Rds"))

message("Saved ", nrow(wdi_raw), " rows x ", ncol(wdi_raw), " columns.")
