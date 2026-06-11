# =============================================================================
# GLOBAL.R — European Wages & Quality of Life Dashboard
# =============================================================================

# ── Libraries ─────────────────────────────────────────────────────────────────
library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(shinyWidgets)
library(shinycssloaders)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(sf)
library(RColorBrewer)
library(scales)
library(DT)
library(fresh)
library(spdep)

# ── Custom theme (fresh) ──────────────────────────────────────────────────────
euro_theme <- create_theme(
  adminlte_color(
    light_blue = "#2563EB",
    green      = "#10B981",
    yellow     = "#F59E0B",
    red        = "#EF4444",
    teal       = "#0EA5E9",
    purple     = "#8B5CF6",
    fuchsia    = "#EC4899",
    navy       = "#0F172A"
  ),
  adminlte_sidebar(
    width            = "240px",
    dark_bg          = "#0F172A",
    dark_hover_bg    = "#1E293B",
    dark_color       = "#94A3B8",
    dark_hover_color = "#F1F5F9"
  ),
  adminlte_global(
    content_bg  = "#F8FAFC",
    box_bg      = "#FFFFFF",
    info_box_bg = "#FFFFFF"
  )
)

# ── Country lookup ─────────────────────────────────────────────────────────────
# 27 countries: 24 EU member states (EU-27 excl. Bulgaria, Cyprus, Malta)
#               + Switzerland + Norway + United Kingdom
COUNTRIES <- c(
  AT="Austria",        BE="Belgium",        CH="Switzerland",  CZ="Czechia",
  DE="Germany",        DK="Denmark",        EE="Estonia",      ES="Spain",
  FI="Finland",        FR="France",         GB="United Kingdom", GR="Greece",
  HR="Croatia",        HU="Hungary",        IE="Ireland",      IT="Italy",
  LT="Lithuania",      LU="Luxembourg",     LV="Latvia",       NL="Netherlands",
  NO="Norway",         PL="Poland",         PT="Portugal",     RO="Romania",
  SE="Sweden",         SI="Slovenia",       SK="Slovakia"
)

# To extend the time span, change YEARS and add the matching values in
# wages_fallback_data below (or enable TRY_EUROSTAT for live data).
# Everything else — sliders, titles, growth calculations — adapts automatically.
YEARS    <- 2010:2023
YEAR_MIN <- min(YEARS)
YEAR_MAX <- max(YEARS)

# ISO 3166-1 alpha-3 codes (required by plotly choropleth geo scope="europe")
ISO3 <- c(
  AT="AUT", BE="BEL", CH="CHE", CZ="CZE", DE="DEU", DK="DNK",
  EE="EST", ES="ESP", FI="FIN", FR="FRA", GB="GBR", GR="GRC",
  HR="HRV", HU="HUN", IE="IRL", IT="ITA", LT="LTU", LU="LUX",
  LV="LVA", NL="NLD", NO="NOR", PL="POL", PT="PRT", RO="ROU",
  SE="SWE", SI="SVN", SK="SVK"
)

# ── Wage data — OECD / Eurostat / ONS hardcoded values ───────────────────────
# Sources:
#   EU countries  : OECD Average Wages (AV_AN_WAGE), USD PPP → EUR via ECB rates,
#                   divided by 12 → mean monthly gross wages in EUR.
#   Switzerland   : OECD data converted at market EUR/CHF rates.
#   United Kingdom: ONS Annual Survey of Hours & Earnings (ASHE), median weekly
#                   earnings × 52 / 12, converted GBP → EUR via ECB annual averages.
#                   Note: GBP depreciation after the 2016 Brexit referendum
#                   causes a visible dip in EUR-denominated values (2016–2018).
# Median estimated at 88% of mean (Eurostat SES ratio approximation).
# NOTE: values below are rounded approximations compiled from the sources above
# for teaching purposes — not a verbatim extract of any single official series.

wages_fallback_data <- list(
  AT = c(`2010`=2810,`2011`=2880,`2012`=2950,`2013`=3010,`2014`=3060,`2015`=3110,
         `2016`=3170,`2017`=3240,`2018`=3340,`2019`=3430,`2020`=3380,`2021`=3510,`2022`=3650,`2023`=3820),
  BE = c(`2010`=3210,`2011`=3290,`2012`=3360,`2013`=3400,`2014`=3440,`2015`=3470,
         `2016`=3510,`2017`=3560,`2018`=3640,`2019`=3730,`2020`=3760,`2021`=3850,`2022`=3990,`2023`=4150),
  CH = c(`2010`=5380,`2011`=5540,`2012`=5680,`2013`=5790,`2014`=5900,`2015`=5970,
         `2016`=6020,`2017`=6080,`2018`=6180,`2019`=6300,`2020`=6350,`2021`=6430,`2022`=6560,`2023`=6720),
  CZ = c(`2010`=820,`2011`=860,`2012`=880,`2013`=870,`2014`=890,`2015`=930,
         `2016`=980,`2017`=1060,`2018`=1170,`2019`=1290,`2020`=1340,`2021`=1430,`2022`=1560,`2023`=1680),
  DE = c(`2010`=2990,`2011`=3090,`2012`=3180,`2013`=3260,`2014`=3350,`2015`=3440,
         `2016`=3530,`2017`=3630,`2018`=3760,`2019`=3880,`2020`=3870,`2021`=3990,`2022`=4130,`2023`=4310),
  DK = c(`2010`=4320,`2011`=4390,`2012`=4440,`2013`=4480,`2014`=4530,`2015`=4590,
         `2016`=4650,`2017`=4730,`2018`=4840,`2019`=4960,`2020`=5020,`2021`=5140,`2022`=5340,`2023`=5560),
  EE = c(`2010`=790,`2011`=840,`2012`=900,`2013`=960,`2014`=1020,`2015`=1080,
         `2016`=1140,`2017`=1220,`2018`=1330,`2019`=1430,`2020`=1490,`2021`=1590,`2022`=1780,`2023`=1950),
  ES = c(`2010`=1990,`2011`=1980,`2012`=1940,`2013`=1910,`2014`=1900,`2015`=1920,
         `2016`=1950,`2017`=1990,`2018`=2060,`2019`=2140,`2020`=2130,`2021`=2200,`2022`=2290,`2023`=2400),
  FI = c(`2010`=3060,`2011`=3160,`2012`=3240,`2013`=3290,`2014`=3320,`2015`=3340,
         `2016`=3360,`2017`=3390,`2018`=3450,`2019`=3540,`2020`=3560,`2021`=3630,`2022`=3760,`2023`=3910),
  FR = c(`2010`=2810,`2011`=2880,`2012`=2940,`2013`=2970,`2014`=2990,`2015`=3010,
         `2016`=3040,`2017`=3080,`2018`=3140,`2019`=3210,`2020`=3220,`2021`=3300,`2022`=3430,`2023`=3580),
  # ONS ASHE median weekly earnings × 52/12 → GBP monthly, × ECB GBP/EUR annual avg.
  # The dip in 2016-2018 reflects GBP depreciation post-Brexit referendum.
  GB = c(`2010`=2810,`2011`=2820,`2012`=2800,`2013`=2790,`2014`=2870,`2015`=2950,
         `2016`=2830,`2017`=2730,`2018`=2760,`2019`=2920,`2020`=2840,`2021`=2960,`2022`=3000,`2023`=3150),
  GR = c(`2010`=1560,`2011`=1470,`2012`=1330,`2013`=1230,`2014`=1200,`2015`=1190,
         `2016`=1200,`2017`=1210,`2018`=1230,`2019`=1260,`2020`=1250,`2021`=1290,`2022`=1360,`2023`=1450),
  HR = c(`2010`=930,`2011`=940,`2012`=940,`2013`=930,`2014`=930,`2015`=950,
         `2016`=980,`2017`=1020,`2018`=1080,`2019`=1150,`2020`=1150,`2021`=1230,`2022`=1380,`2023`=1560),
  HU = c(`2010`=690,`2011`=700,`2012`=700,`2013`=720,`2014`=750,`2015`=760,
         `2016`=800,`2017`=870,`2018`=970,`2019`=1060,`2020`=1080,`2021`=1170,`2022`=1310,`2023`=1480),
  IE = c(`2010`=3200,`2011`=3130,`2012`=3100,`2013`=3100,`2014`=3140,`2015`=3230,
         `2016`=3360,`2017`=3490,`2018`=3650,`2019`=3820,`2020`=3920,`2021`=4100,`2022`=4340,`2023`=4590),
  IT = c(`2010`=2230,`2011`=2250,`2012`=2230,`2013`=2200,`2014`=2190,`2015`=2200,
         `2016`=2220,`2017`=2240,`2018`=2270,`2019`=2300,`2020`=2280,`2021`=2330,`2022`=2400,`2023`=2490),
  LT = c(`2010`=590,`2011`=600,`2012`=630,`2013`=670,`2014`=720,`2015`=760,
         `2016`=810,`2017`=880,`2018`=990,`2019`=1110,`2020`=1180,`2021`=1310,`2022`=1530,`2023`=1750),
  LU = c(`2010`=4380,`2011`=4490,`2012`=4570,`2013`=4620,`2014`=4680,`2015`=4750,
         `2016`=4840,`2017`=4960,`2018`=5120,`2019`=5300,`2020`=5400,`2021`=5560,`2022`=5790,`2023`=6050),
  LV = c(`2010`=590,`2011`=610,`2012`=650,`2013`=700,`2014`=760,`2015`=810,
         `2016`=860,`2017`=930,`2018`=1020,`2019`=1110,`2020`=1150,`2021`=1240,`2022`=1410,`2023`=1600),
  NL = c(`2010`=3210,`2011`=3280,`2012`=3310,`2013`=3310,`2014`=3320,`2015`=3350,
         `2016`=3400,`2017`=3490,`2018`=3610,`2019`=3740,`2020`=3800,`2021`=3920,`2022`=4100,`2023`=4320),
  NO = c(`2010`=4580,`2011`=4730,`2012`=4880,`2013`=4980,`2014`=5020,`2015`=4890,
         `2016`=4820,`2017`=4870,`2018`=4990,`2019`=5120,`2020`=5130,`2021`=5270,`2022`=5520,`2023`=5810),
  PL = c(`2010`=760,`2011`=810,`2012`=850,`2013`=870,`2014`=890,`2015`=920,
         `2016`=970,`2017`=1040,`2018`=1150,`2019`=1280,`2020`=1340,`2021`=1460,`2022`=1640,`2023`=1850),
  PT = c(`2010`=1110,`2011`=1090,`2012`=1040,`2013`=1010,`2014`=1010,`2015`=1030,
         `2016`=1060,`2017`=1100,`2018`=1160,`2019`=1230,`2020`=1240,`2021`=1300,`2022`=1390,`2023`=1510),
  RO = c(`2010`=410,`2011`=420,`2012`=430,`2013`=450,`2014`=480,`2015`=530,
         `2016`=620,`2017`=760,`2018`=890,`2019`=1020,`2020`=1060,`2021`=1130,`2022`=1270,`2023`=1430),
  SE = c(`2010`=3560,`2011`=3650,`2012`=3700,`2013`=3740,`2014`=3790,`2015`=3720,
         `2016`=3780,`2017`=3860,`2018`=3980,`2019`=4090,`2020`=4130,`2021`=4240,`2022`=4390,`2023`=4560),
  SI = c(`2010`=1430,`2011`=1460,`2012`=1470,`2013`=1470,`2014`=1490,`2015`=1520,
         `2016`=1570,`2017`=1640,`2018`=1730,`2019`=1840,`2020`=1900,`2021`=1990,`2022`=2130,`2023`=2310),
  SK = c(`2010`=740,`2011`=770,`2012`=800,`2013`=820,`2014`=840,`2015`=870,
         `2016`=910,`2017`=970,`2018`=1040,`2019`=1110,`2020`=1130,`2021`=1200,`2022`=1320,`2023`=1450)
)

wages_fallback <- do.call(rbind, lapply(names(wages_fallback_data), function(iso) {
  vals <- wages_fallback_data[[iso]]
  data.frame(
    country         = iso,
    country_name    = COUNTRIES[iso],
    year            = as.integer(names(vals)),
    mean_wage_eur   = as.integer(vals),
    median_wage_eur = as.integer(round(vals * 0.88)),
    min_wage_eur    = NA_real_,
    stringsAsFactors = FALSE
  )
}))

wages_long <- wages_fallback

TRY_EUROSTAT <- FALSE

if (isTRUE(TRY_EUROSTAT)) {
  tryCatch({
    library(eurostat)
    raw_ses <- get_eurostat("earn_ses_pub1a", time_format = "num", cache = TRUE)
    message("earn_ses_pub1a columns: ", paste(names(raw_ses), collapse = ", "))
    wages_ses <- raw_ses %>%
      rename_with(tolower) %>%
      filter(
        sex      == "T",
        worktime == "TOTAL",
        nace_r2  == "B-S",
        unit     == "EUR",
        geo      %in% names(COUNTRIES),
        time_period %in% YEARS
      ) %>%
      select(country = geo, year = time_period, mean_wage_eur = values) %>%
      mutate(
        mean_wage_eur   = round(mean_wage_eur),
        median_wage_eur = round(mean_wage_eur * 0.88),
        min_wage_eur    = NA_real_,
        country_name    = COUNTRIES[country]
      ) %>%
      filter(!is.na(mean_wage_eur))

    if (nrow(wages_ses) > 50) {
      wages_long <<- wages_ses %>%
        select(country, country_name, year, median_wage_eur, mean_wage_eur, min_wage_eur)
      message("Wage data: overridden with live Eurostat data (", nrow(wages_long), " rows)")
    } else {
      message("Eurostat returned too few rows — keeping hardcoded data.")
    }
  }, error = function(e) {
    message("Eurostat live fetch failed: ", conditionMessage(e), " — keeping hardcoded data.")
  })
}

# ── Country metadata ──────────────────────────────────────────────────────────
# Sources:
#   gini                 : Eurostat EU-SILC 2022; GB from ONS 2022/23
#   tax_rate_pct         : OECD Taxing Wages 2022 — single worker at avg wage
#   qol_index            : Numbeo Quality of Life Index 2023
#   purchasing_power     : Numbeo Purchasing Power Index 2023 (NYC = 100)
#   social_transfers_pct : Eurostat social protection expenditure % GDP 2021;
#                          GB from ONS/HM Treasury 2021
#   employment_rate      : Eurostat LFS 2022 age 20-64; GB from ONS LFS 2022

country_meta <- data.frame(
  country      = names(COUNTRIES),
  country_name = unname(COUNTRIES),
  gini = c(
  # AT    BE    CH    CZ    DE    DK    EE    ES    FI    FR    GB    GR
  27.4, 25.0, 33.1, 26.0, 31.7, 28.3, 31.8, 33.0, 27.7, 32.4, 35.7, 34.3,
  # HR    HU    IE    IT    LT    LU    LV    NL    NO    PL    PT    RO
  28.9, 28.3, 29.1, 34.8, 36.7, 32.3, 35.5, 26.4, 26.5, 30.8, 33.5, 34.0,
  # SE    SI    SK
  27.6, 24.4, 23.2),
  tax_rate_pct = c(
  # AT    BE    CH    CZ    DE    DK    EE    ES    FI    FR    GB    GR
  47.2, 52.7, 22.1, 43.0, 47.8, 35.5, 40.2, 39.3, 43.0, 47.0, 31.5, 40.7,
  # HR    HU    IE    IT    LT    LU    LV    NL    NO    PL    PT    RO
  36.4, 43.7, 32.4, 45.1, 41.5, 37.5, 43.5, 37.8, 36.2, 36.2, 41.8, 44.3,
  # SE    SI    SK
  42.7, 42.6, 41.2),
  qol_index = c(
  # AT   BE   CH   CZ   DE   DK   EE   ES   FI   FR   GB   GR
   176, 163, 187, 162, 171, 185, 149, 158, 183, 155, 163, 128,
  # HR   HU   IE   IT   LT   LU   LV   NL   NO   PL   PT   RO
   143, 141, 173, 152, 146, 191, 135, 178, 190, 149, 158, 121,
  # SE   SI   SK
   186, 168, 155),
  purchasing_power = c(
  # AT   BE   CH   CZ   DE   DK   EE   ES   FI   FR   GB   GR
    90,  85, 115,  68,  95,  98,  58,  67,  88,  79,  87,  47,
  # HR   HU   IE   IT   LT   LU   LV   NL   NO   PL   PT   RO
    50,  49, 100,  63,  51, 125,  45,  96, 110,  55,  59,  40,
  # SE   SI   SK
    99,  64,  57),
  social_transfers_pct = c(
  # AT    BE    CH    CZ    DE    DK    EE    ES    FI    FR    GB    GR
  29.7, 29.9, 19.8, 19.5, 29.4, 32.2, 15.5, 24.7, 31.2, 32.2, 21.5, 22.0,
  # HR    HU    IE    IT    LT    LU    LV    NL    NO    PL    PT    RO
  18.7, 19.1, 13.1, 29.6, 16.7, 22.3, 16.4, 28.4, 25.8, 17.6, 24.6, 13.8,
  # SE    SI    SK
  29.6, 23.5, 19.2),
  employment_rate = c(
  # AT    BE    CH    CZ    DE    DK    EE    ES    FI    FR    GB    GR
  76.9, 71.9, 82.7, 80.0, 79.9, 80.3, 81.0, 69.5, 78.6, 73.3, 75.6, 62.6,
  # HR    HU    IE    IT    LT    LU    LV    NL    NO    PL    PT    RO
  66.5, 75.5, 77.6, 64.0, 78.5, 73.2, 78.6, 83.5, 79.6, 73.5, 76.4, 66.3,
  # SE    SI    SK
  82.2, 76.4, 74.4),
  region = c(
  # AT         BE         CH         CZ         DE         DK
  "Western", "Western", "Western", "Eastern", "Western", "Northern",
  # EE           ES           FI           FR         GB           GR
  "Northern","Southern","Northern", "Western", "Northern","Southern",
  # HR         HU         IE         IT           LT           LU
  "Eastern", "Eastern", "Western", "Southern", "Northern", "Western",
  # LV           NL         NO           PL         PT           RO
  "Northern", "Western", "Northern", "Eastern", "Southern", "Eastern",
  # SE           SI         SK
  "Northern", "Eastern", "Eastern"),
  stringsAsFactors = FALSE
)

# ── Load NUTS-2 shapefile ─────────────────────────────────────────────────────
# Eurostat GISCO NUTS 2024 boundaries, 1:20m, level 2, EPSG:4326.
# The UK was removed from the NUTS classification after NUTS 2021, so it is
# not in this file; it is re-added below as a single national "region" from
# Natural Earth so the analysis can keep Switzerland, the UK and Norway.
library(rnaturalearth)
library(rnaturalearthdata)

nuts_raw <- st_read("data/NUTS_RG_20M_2024_4326_LEVL_2.shp", quiet = TRUE)

# Outermost / remote territories excluded from the spatial analysis: their
# centroids lie thousands of km from mainland Europe and would distort the
# k-nearest-neighbour graph.
EXCLUDED_NUTS <- c(
  "FRY1","FRY2","FRY3","FRY4","FRY5",  # French overseas departments
  "ES70","ES63","ES64",                # Canarias, Ceuta, Melilla
  "PT20","PT30",                       # Açores, Madeira
  "NO0B"                               # Svalbard og Jan Mayen
)

mapNUTS_base <- nuts_raw %>%
  # Eurostat uses "EL" for Greece — remap to the project's "GR"
  mutate(country = ifelse(CNTR_CODE == "EL", "GR", CNTR_CODE)) %>%
  filter(country %in% names(COUNTRIES), !NUTS_ID %in% EXCLUDED_NUTS) %>%
  select(nuts_id = NUTS_ID, country, region_name = NAME_LATN) %>%
  st_cast("MULTIPOLYGON")

# ── UK fallback polygon (single national region) ─────────────────────────────
world <- ne_countries(scale = "medium", returnclass = "sf")

uk_sf <- world %>%
  filter(name_long == "United Kingdom") %>%
  st_geometry() %>%
  st_transform(st_crs(mapNUTS_base)) %>%
  {
    st_sf(
      nuts_id     = "UKX0",
      country     = "GB",
      region_name = "United Kingdom",
      geometry    = .
    )
  } %>%
  st_cast("MULTIPOLYGON")

mapNUTS_geom <- rbind(mapNUTS_base, uk_sf)

# ── Synthetic regional disaggregation ─────────────────────────────────────────
# No free, harmonised NUTS-2 wage series covers CH, NO and the UK, so regional
# values are derived from the national figures with a documented synthetic
# scheme (teaching purposes only):
#   • each region of a country gets a deterministic factor within ±12% of 1
#     (evenly spaced across the country's regions, ordered by NUTS code);
#   • the capital / main economic-hub region gets an extra +8 p.p. premium;
#   • factors are re-centred so the simple regional mean equals the national value.
# Wages use the full factor. QoL, purchasing power and employment use an
# attenuated factor (half the deviation). Tax rate, Gini and social transfers
# are national policy variables and stay constant within each country.

HUB_REGIONS <- c(
  "AT13",  # Wien
  "BE10",  # Bruxelles-Capitale
  "CH04",  # Zürich
  "CZ01",  # Praha
  "DE21",  # Oberbayern (München)
  "DK01",  # Hovedstaden
  "EL30",  # Attiki
  "ES30",  # Comunidad de Madrid
  "FI1B",  # Helsinki-Uusimaa
  "FR10",  # Île-de-France
  "HR05",  # Grad Zagreb
  "HU11",  # Budapest
  "IE06",  # Eastern and Midland (Dublin)
  "ITC4",  # Lombardia
  "LT01",  # Sostinės regionas (Vilnius)
  "NL32",  # Noord-Holland (Amsterdam)
  "NO08",  # Oslo og Viken
  "PL91",  # Warszawski stołeczny
  "PT1A",  # Grande Lisboa
  "RO32",  # București-Ilfov
  "SE11",  # Stockholm
  "SI04",  # Zahodna Slovenija (Ljubljana)
  "SK01"   # Bratislavský kraj
  # Single-region countries (EE00, LU00, LV00, UKX0) keep factor = 1
)

region_factors <- mapNUTS_geom %>%
  st_drop_geometry() %>%
  arrange(country, nuts_id) %>%
  group_by(country) %>%
  mutate(
    spread      = if (n() == 1) 0 else seq(-0.12, 0.12, length.out = n()),
    spread      = ifelse(nuts_id %in% HUB_REGIONS, max(spread) + 0.08, spread),
    wage_factor = 1 + spread - mean(spread)
  ) %>%
  ungroup() %>%
  transmute(
    nuts_id,
    wage_factor,
    soft_factor = 1 + 0.5 * (wage_factor - 1)
  )

mapNUTS <- mapNUTS_geom %>%
  left_join(region_factors, by = "nuts_id") %>%
  left_join(country_meta,   by = "country") %>%
  mutate(
    qol_index        = round(qol_index        * soft_factor),
    purchasing_power = round(purchasing_power * soft_factor),
    employment_rate  = round(pmin(employment_rate * soft_factor, 95), 1),
    region_label     = paste0(region_name, " (", country_name, ")")
  ) %>%
  st_as_sf()

N_REGIONS <- nrow(mapNUTS)

missing_countries <- setdiff(names(COUNTRIES), unique(mapNUTS$country))
if (length(missing_countries) > 0)
  message("Still missing from map: ", paste(missing_countries, collapse = ", "))

# ── Spatial weights matrix (k-nearest neighbours, k = 4) ─────────────────────
# We use KNN instead of contiguity (poly2nb) so that island regions
# (Ireland, the UK, the Greek islands, Corse, Sardegna, Åland, ...) are always
# guaranteed neighbours. Centroids are computed in a projected CRS to get
# meaningful Euclidean distances.
#
# k = 4 gives each NUTS-2 region four neighbours: large enough to connect
# islands, small enough to avoid spurious long-range neighbours.

mapNUTS_proj <- st_transform(mapNUTS, 3035)              # ETRS89-LAEA (metres)
centroids    <- suppressWarnings(st_centroid(mapNUTS_proj))
coords       <- st_coordinates(centroids)

knn_nb  <- knn2nb(knearneigh(coords, k = 4))    # k-nearest neighbour graph
lw_eu   <- nb2listw(knn_nb, style = "W")        # row-standardised weights

# Sanity check — every region must have exactly 4 neighbours
nb_counts <- card(knn_nb)
if (any(nb_counts == 0))
  message("WARNING: some regions have 0 spatial neighbours — check mapNUTS.")

# ── Colour palette ────────────────────────────────────────────────────────────
REGION_COLORS <- c(
  "Western"  = "#2563EB",
  "Northern" = "#10B981",
  "Southern" = "#F59E0B",
  "Eastern"  = "#EF4444"
)

ACCENT  <- "#2563EB"
ACCENT2 <- "#10B981"

# ── Sentinel ──────────────────────────────────────────────────────────────────
# ui.R / server.R check this flag to verify global.R has fully run.
# Protects against stale .RData workspaces and direct sourcing of ui/server.
GLOBALS_OK <- TRUE
