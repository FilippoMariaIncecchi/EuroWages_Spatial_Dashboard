# EuroWages — European Wages & Quality of Life Spatial Dashboard

An interactive R Shiny dashboard exploring wages, taxation, inequality and quality of
life across 27 European countries at the NUTS-2 regional level, with spatial
autocorrelation analysis (Global & Local Moran's I / LISA).

**Live app:** https://filippomariaincecchi.shinyapps.io/EuroWages_Spatial_Dashboard/

![R](https://img.shields.io/badge/R-Shiny-2563EB)
![License](https://img.shields.io/badge/License-MIT-10B981)

---

## Overview

The dashboard combines an economic panel (wages 2010–2023) with regional metadata
(taxation, Gini, quality of life, purchasing power, employment) and Eurostat NUTS-2
boundaries to study how labour-market outcomes are distributed across European space —
and whether neighbouring regions resemble one another more than chance would predict.

It covers 24 EU member states plus Switzerland, Norway and the United Kingdom.

## Features

The app is organised into nine tabs:

- **Home** — orientation and key spatial concepts.
- **Overview** — choropleth map of median wages by NUTS-2 region, with a country ranking.
- **Wage Explorer** — multi-country wage trends, cumulative growth 2010–2023, and regional distributions.
- **Tax & Transfers** — interactive scatter of tax, Gini, transfers vs. wages.
- **Quality of Life** — QoL choropleth, purchasing power and employment views.
- **Country Profile** — per-country history, radar comparison vs. the European average, and within-region positioning.
- **Spatial Analysis** — Global Moran's I, Moran scatter plot, and a LISA cluster map (hot spots / cold spots).
- **Data Table** — the full underlying dataset, searchable and exportable.
- **About** — sources and methodology.

## Tech stack

R / Shiny with `shinydashboard` + `shinydashboardPlus`, `sf` and `spdep` for spatial
operations, `plotly`/`ggplot2` for visuals, and `DT` for tables. Built on the
`global.R` / `server.R` / `ui.R` structure.

## Data sources

| Layer | Source |
|---|---|
| NUTS-2 boundaries (1:20M, 2024, EPSG:4326) | Eurostat GISCO — © EuroGeographics for the administrative boundaries |
| UK national polygon | Natural Earth (public domain) via `rnaturalearth` |
| Wages 2010–2023 | Compiled from OECD *Average Wages*, Eurostat SES, and ONS ASHE (rounded, teaching values) |
| Gini, tax rate, QoL, purchasing power, transfers, employment | Eurostat EU-SILC / LFS, OECD *Taxing Wages*, Numbeo (2021–2023) |

> **Note on data accuracy.** The wage figures and the NUTS-2 regional disaggregation are
> rounded approximations and a documented *synthetic* scheme built **for teaching
> purposes** (see comments in `global.R`). They are not a verbatim extract of any single
> official series and should not be cited as authoritative statistics. An optional live
> Eurostat fetch can be enabled via `TRY_EUROSTAT <- TRUE` in `global.R`.

## Methodology notes

Spatial weights use a k-nearest-neighbour graph (k = 4) rather than contiguity, so that
island regions (Ireland, the UK, the Greek islands, Corse, Sardegna, Åland…) always have
neighbours. Centroids are computed in the projected ETRS89-LAEA CRS (EPSG:3035). Outermost
territories (French overseas departments, Canarias, Açores, Madeira, Svalbard) are excluded
to avoid distorting the neighbour graph.

## Project structure

```
.
├── global.R     # data loading, NUTS shapefile, spatial weights, theme
├── server.R     # reactive logic, plots, Moran's I / LISA computation
├── ui.R         # dashboard layout and tabs
├── data/        # NUTS_RG_20M_2024_4326_LEVL_2.* shapefile
└── rsconnect/   # shinyapps.io deployment record
```

## Run locally

Requires R (≥ 4.2). Install the dependencies, then launch from the project root:

```r
install.packages(c(
  "shiny", "shinydashboard", "shinydashboardPlus", "shinyWidgets",
  "shinycssloaders", "dplyr", "tidyr", "ggplot2", "plotly", "sf",
  "RColorBrewer", "scales", "DT", "fresh", "spdep",
  "rnaturalearth", "rnaturalearthdata"
))

shiny::runApp()
```

## Deploy to shinyapps.io

```r
install.packages("rsconnect")

rsconnect::setAccountInfo(
  name   = "YOUR_ACCOUNT",
  token  = "YOUR_TOKEN",     # from shinyapps.io → Account → Tokens
  secret = "YOUR_SECRET"
)

rsconnect::deployApp(appName = "EuroWages_Spatial_Dashboard")
```

The `rsconnect/` folder records the deployment target and is safe to commit — it contains
**no** tokens or secrets (those live in your local `rsconnect` config, never in the repo).

## License

Code is released under the [MIT License](LICENSE). The Eurostat GISCO boundary data in
`data/` is © EuroGeographics and remains subject to its own
[copyright terms](https://ec.europa.eu/eurostat/web/gisco/geodata/statistical-units)
(free to use with attribution).

## Author

Filippo Incecchi — MSc Data Science. Built for the *Spatial Data Analysis* lab.
