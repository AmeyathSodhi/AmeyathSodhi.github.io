# AmeyathSodhi.github.io

Personal site and data visualization project (PSYC 167, Claremont McKenna College):
**Shifting Sources: how the composition of global greenhouse gas emissions changed, 1990-2024.**
Live site: https://ameyathsodhi.github.io

## Rebuilding the site

1. Install the R packages used:
   `install.packages(c("here", "dplyr", "tidyr", "forcats", "scales", "ggplot2", "ggrepel", "ragg", "plotly", "htmltools", "WDI"))`
2. Open the R project and run `quarto render` from the terminal.

Rendering `pages/project/index.qmd` runs `pages/project/src/data/02_clean_wdi.R`
(raw `.Rds` -> `pages/project/data/cleaned/`) and then the figure scripts
`04`-`07` in `pages/project/src/`, which write every figure to `pages/project/figs/`.
It does not call the World Bank API.

`pages/project/src/data/01_get_wdi.R` downloads the raw data with {WDI} and saves it as
`pages/project/data/wdi_raw.Rds`. It only needs to be run again to refresh the data.

## Data

World Bank, World Development Indicators (CC BY 4.0), accessed with the {WDI} R package.
Greenhouse gas series (EN.GHG.*) originate from EDGAR (JRC/IEA).
