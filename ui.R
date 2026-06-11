# =============================================================================
# UI.R — European Wages & Quality of Life Dashboard
# =============================================================================

# Make sure global.R has fully run (guards against a stale restored workspace)
if (!isTRUE(get0("GLOBALS_OK", ifnotfound = FALSE))) source("global.R")

# ── Custom CSS ────────────────────────────────────────────────────────────────
custom_css <- "
  /* ── Google Fonts ── */
  @import url('https://fonts.googleapis.com/css2?family=DM+Sans:wght@300;400;500;600&family=DM+Mono:wght@400;500&family=Fraunces:ital,wght@0,300;0,600;1,300&display=swap');

  /* ── Root variables ── */
  :root {
    --accent:   #2563EB;
    --accent2:  #10B981;
    --accent3:  #F59E0B;
    --dark:     #0F172A;
    --card:     #FFFFFF;
    --muted:    #64748B;
    --border:   #E2E8F0;
    --radius:   12px;
    --shadow:   0 1px 3px rgba(0,0,0,.06), 0 4px 16px rgba(0,0,0,.08);
  }

  /* ── Base ── */
  body, .wrapper { background: #F1F5F9 !important; }
  * { font-family: 'DM Sans', sans-serif; }

  /* ── Sidebar ── */
  .main-sidebar, .left-side {
    background: var(--dark) !important;
    box-shadow: 2px 0 20px rgba(0,0,0,.25) !important;
  }
  .sidebar-menu > li > a {
    font-size: 13.5px;
    font-weight: 500;
    letter-spacing: .02em;
    padding: 11px 20px;
    border-left: 3px solid transparent !important;
    transition: all .2s ease;
  }
  .sidebar-menu > li.active > a,
  .sidebar-menu > li > a:hover {
    background: rgba(37,99,235,.18) !important;
    border-left: 3px solid var(--accent) !important;
    color: #F1F5F9 !important;
  }
  .sidebar-menu > li > a > .fa {
    width: 20px;
    margin-right: 10px;
    color: #94A3B8;
  }
  .sidebar-menu > li.active > a > .fa { color: var(--accent) !important; }

  /* ── Logo / header ── */
  .main-header .logo {
    background: #08101F !important;
    font-family: 'Fraunces', serif !important;
    font-weight: 600;
    font-size: 15px !important;
    letter-spacing: .01em;
    color: #F8FAFC !important;
    border-bottom: 1px solid rgba(255,255,255,.06) !important;
  }
  .main-header .navbar { background: #0F172A !important; border-bottom: none !important; }
  .main-header .sidebar-toggle { color: #94A3B8 !important; }
  .main-header .sidebar-toggle:hover { color: #F1F5F9 !important; background: rgba(255,255,255,.08) !important; }

  /* ── Boxes → cards ── */
  .box {
    border-radius: var(--radius) !important;
    border: 1px solid var(--border) !important;
    box-shadow: var(--shadow) !important;
    background: var(--card) !important;
    border-top: none !important;
  }
  .box-header {
    padding: 14px 18px 10px !important;
    border-bottom: 1px solid var(--border) !important;
  }
  .box-header .box-title {
    font-size: 13px !important;
    font-weight: 600 !important;
    text-transform: uppercase;
    letter-spacing: .07em;
    color: var(--muted) !important;
  }
  .box-body { padding: 16px 18px !important; }
  .box.box-solid { border: none !important; }
  .box.box-solid.box-primary { background: var(--accent) !important; }
  .box.box-solid.box-success  { background: var(--accent2) !important; }

  /* ── Value boxes ── */
  .small-box {
    border-radius: var(--radius) !important;
    box-shadow: var(--shadow) !important;
    overflow: hidden;
  }
  .small-box h3 {
    font-family: 'Fraunces', serif !important;
    font-size: 30px !important;
    font-weight: 600 !important;
    margin: 0 !important;
  }
  .small-box p { font-size: 12px !important; font-weight: 500 !important; opacity: .85; }
  .small-box .icon { font-size: 60px !important; top: 10px !important; }
  .small-box:hover { transform: translateY(-2px); transition: transform .2s ease; }

  /* ── Tab boxes ── */
  .nav-tabs-custom { background: var(--card); border-radius: var(--radius); box-shadow: var(--shadow); border: 1px solid var(--border); }
  .nav-tabs-custom > .nav-tabs > li.active > a,
  .nav-tabs-custom > .nav-tabs > li.active > a:hover {
    border-top: 2px solid var(--accent) !important;
    font-weight: 600;
    color: var(--accent) !important;
  }
  .nav-tabs-custom > .nav-tabs { border-bottom: 1px solid var(--border); }
  .nav-tabs-custom > .tab-content { padding: 12px 16px; }

  /* ── Inputs ── */
  .selectize-input {
    border-radius: 8px !important;
    border: 1.5px solid var(--border) !important;
    font-size: 13.5px !important;
    box-shadow: none !important;
    transition: border-color .2s;
  }
  .selectize-input.focus { border-color: var(--accent) !important; }
  .selectize-dropdown { border-radius: 8px !important; border: 1.5px solid var(--border) !important; box-shadow: var(--shadow) !important; }
  .selectize-dropdown-content .option:hover { background: rgba(37,99,235,.08) !important; color: var(--accent) !important; }
  .selectize-dropdown-content .active { background: var(--accent) !important; }

  label { font-size: 12px !important; font-weight: 600 !important; color: var(--muted) !important; text-transform: uppercase; letter-spacing: .05em; margin-bottom: 6px !important; }

  /* Slider */
  .irs--shiny .irs-bar { background: var(--accent) !important; }
  .irs--shiny .irs-handle { border-color: var(--accent) !important; background: var(--accent) !important; }
  .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: var(--accent) !important; }

  /* ── Page layout ── */
  .content-wrapper { background: #F1F5F9 !important; }
  .content { padding: 20px 24px !important; }

  /* ── Section title ── */
  .section-title {
    font-family: 'Fraunces', serif;
    font-size: 22px;
    font-weight: 600;
    color: #0F172A;
    margin-bottom: 6px;
  }
  .section-sub {
    font-size: 13px;
    color: var(--muted);
    margin-bottom: 20px;
  }

  /* ── Stat pill ── */
  .stat-pill {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    background: rgba(37,99,235,.08);
    color: var(--accent);
    border-radius: 99px;
    padding: 4px 12px;
    font-size: 12px;
    font-weight: 600;
    letter-spacing: .04em;
  }
  .stat-pill.green  { background: rgba(16,185,129,.1);  color: var(--accent2); }
  .stat-pill.amber  { background: rgba(245,158,11,.1);  color: var(--accent3); }
  .stat-pill.red    { background: rgba(239,68,68,.1);   color: #EF4444; }

  /* ── LISA legend pills ── */
  .lisa-pill {
    display: inline-block;
    padding: 2px 10px;
    border-radius: 99px;
    font-size: 11px;
    font-weight: 700;
    color: #fff;
    margin-right: 4px;
  }

  /* ── Data table ── */
  .dataTables_wrapper { font-size: 13px; }
  table.dataTable thead th {
    font-weight: 600; font-size: 11px; text-transform: uppercase;
    letter-spacing: .06em; color: var(--muted); border-bottom: 2px solid var(--border) !important;
  }
  table.dataTable tbody tr:hover td { background: rgba(37,99,235,.04) !important; }

  /* ── Scrollbar ── */
  ::-webkit-scrollbar { width: 6px; height: 6px; }
  ::-webkit-scrollbar-track { background: transparent; }
  ::-webkit-scrollbar-thumb { background: #CBD5E1; border-radius: 99px; }

  /* ── Footer stripe on sidebar ── */
  .sidebar-custom-footer {
    position: absolute; bottom: 0; width: 100%;
    padding: 12px 20px;
    font-size: 11px; color: #475569;
    border-top: 1px solid rgba(255,255,255,.06);
  }
"

# ── Helper: section header ────────────────────────────────────────────────────
section_header <- function(title, subtitle = "") {
  tagList(
    tags$p(class = "section-title", title),
    if (nchar(subtitle) > 0) tags$p(class = "section-sub", subtitle)
  )
}

# ── Helper: info pill ─────────────────────────────────────────────────────────
info_pill <- function(text, colour = "blue") {
  tags$span(class = paste("stat-pill", if (colour == "green") "green" else if (colour == "amber") "amber" else if (colour == "red") "red" else ""), text)
}

# =============================================================================
# UI definition
# =============================================================================

ui <- dashboardPage(
  skin = "blue",

  # ── Header ──────────────────────────────────────────────────────────────────
  dashboardHeader(
    title = tags$span(
      tags$i(class = "fa fa-earth-europe", style = "margin-right:8px; color:#2563EB;"),
      "EuroWages"
    ),
    titleWidth = 240
  ),

  # ── Sidebar ─────────────────────────────────────────────────────────────────
  dashboardSidebar(
    width = 240,
    sidebarMenu(
      id = "sidebar",
      menuItem("Home",              tabName = "home",      icon = icon("graduation-cap")),
      menuItem("Overview",          tabName = "overview",  icon = icon("chart-line")),
      menuItem("Wage Explorer",     tabName = "explorer",  icon = icon("magnifying-glass-chart")),
      menuItem("Tax & Transfers",   tabName = "tax",       icon = icon("scale-balanced")),
      menuItem("Quality of Life",   tabName = "qol",       icon = icon("heart-pulse")),
      menuItem("Country Profile",   tabName = "profile",   icon = icon("flag")),
      menuItem("Spatial Analysis",  tabName = "moran",     icon = icon("map-location-dot")),
      menuItem("Data Table",        tabName = "data",      icon = icon("table")),
      menuItem("About",             tabName = "about",     icon = icon("circle-info"))
    ),
    tags$div(
      class = "sidebar-custom-footer",
      tags$span("Data: Eurostat · OECD · ONS · SILC"),
      tags$br(),
      tags$span(paste("Updated:", format(Sys.Date(), "%b %Y")))
    )
  ),

  # ── Body ─────────────────────────────────────────────────────────────────────
  dashboardBody(
    use_theme(euro_theme),
    tags$head(
      tags$style(HTML(custom_css)),
      tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css")
    ),

    tabItems(

      # ════════════════════════════════════════════════════════════════════════
      # 0. HOME — Course & project presentation
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "home",

        fluidRow(
          box(
            width = 12, solidHeader = FALSE,
            tags$div(style = "text-align:center; padding:30px 24px 24px;",
              tags$i(class = "fa fa-earth-europe",
                     style = "font-size:44px; color:#2563EB;"),
              tags$h1(style = "font-family:'Fraunces',serif; font-weight:600; font-size:30px;
                               color:#0F172A; margin:14px 0 6px;",
                "European Wages & Quality of Life"),
              tags$p(style = "font-size:15px; color:#475569; max-width:720px; margin:0 auto 22px;",
                "An interactive dashboard on wages, taxation, well-being and their
                 spatial patterns across 27 European countries"),
              tags$div(style = "display:inline-block; background:#EFF6FF; border:1px solid #BFDBFE;
                                border-radius:12px; padding:18px 32px;",
                tags$p(style = "font-size:13px; font-weight:700; color:#1E3A8A; margin:0 0 8px;
                                text-transform:uppercase; letter-spacing:.06em;",
                  icon("graduation-cap"), " Spatial Data Laboratory · A.Y. 2025/2026"),
                tags$p(style = "font-size:13.5px; color:#334155; margin:0 0 3px;",
                  "M.Sc. in Analytics and Data Science for Economics and Management"),
                tags$p(style = "font-size:13.5px; color:#334155; margin:0 0 3px;",
                  tags$strong("Università degli Studi di Brescia")),
                tags$p(style = "font-size:13.5px; color:#334155; margin:0;",
                  "Course instructor: Prof. Nicola Pontarollo · Author: Filippo Maria Incecchi")
              )
            )
          )
        ),

        fluidRow(
          box(
            title = "What This Dashboard Is About", width = 6, solidHeader = FALSE,
            tags$p(style = "font-size:13.5px; line-height:1.8; color:#334155;",
              "This project compares ", tags$strong("monthly gross wages"), ", ",
              tags$strong("taxation"), " and ", tags$strong("quality of life"),
              " across 27 European countries — 24 EU member states plus Switzerland,
               Norway and the United Kingdom — over the period ",
              tags$strong(paste0(YEAR_MIN, "–", YEAR_MAX)), "."),
            tags$p(style = "font-size:13.5px; line-height:1.8; color:#334155;",
              "Its core question is a spatial one: ",
              tags$em("are wages and well-being scattered randomly across the map of
                      Europe, or do they form geographic clusters?"),
              " Exploratory maps and charts describe the patterns; the ",
              tags$strong("Spatial Analysis"), " tab then tests them formally at the level of ",
              tags$strong("~240 NUTS-2 regions"), " with ",
              tags$strong("global Moran's I"), " and ", tags$strong("LISA cluster maps"),
              " — the standard tools of Exploratory Spatial Data Analysis (ESDA)."),
            tags$p(style = "font-size:12.5px; line-height:1.7; color:#64748B;",
              icon("circle-info"),
              " Wage figures are approximations compiled from OECD, Eurostat and ONS
                statistics; see the About tab for sources and caveats.")
          ),
          box(
            title = "Key Spatial Concepts", width = 6, solidHeader = FALSE,
            tags$p(style = "font-size:13px; line-height:1.7; color:#334155;",
              tags$strong("Spatial autocorrelation"), " — the degree to which a region's
              value resembles that of its neighbours (Tobler's first law of geography:
              near things are more related than distant things)."),
            tags$p(style = "font-size:13px; line-height:1.7; color:#334155;",
              tags$strong("Global Moran's I"), " — a single statistic (≈ −1 to +1) testing
              whether similar values cluster together (I > 0), disperse (I < 0), or are
              arranged randomly (I ≈ 0)."),
            tags$p(style = "font-size:13px; line-height:1.7; color:#334155;",
              tags$strong("LISA (Local Moran's I)"), " — a region-by-region decomposition
              that identifies hot spots (High-High), cold spots (Low-Low) and spatial
              outliers (High-Low, Low-High)."),
            tags$p(style = "font-size:13px; line-height:1.7; color:#334155;",
              tags$strong("Spatial weights (W)"), " — the definition of 'neighbourhood'.
              Here: k = 4 nearest neighbours between NUTS-2 region centroids
              (ETRS89-LAEA), which keeps island regions such as Ireland, the UK
              and the Greek islands connected.")
          )
        ),

        fluidRow(
          box(
            title = "How to Navigate", width = 12, solidHeader = FALSE,
            fluidRow(
              column(6,
                tags$ul(style = "font-size:13px; color:#475569; line-height:2;
                                 padding-left:18px; margin:0;",
                  tags$li(tags$strong("Overview"), " — choropleth map, KPIs and country
                          ranking for a selected year and metric"),
                  tags$li(tags$strong("Wage Explorer"), " — wage trajectories, cumulative
                          growth and regional distributions"),
                  tags$li(tags$strong("Tax & Transfers"), " — taxation, redistribution and
                          inequality versus wages"),
                  tags$li(tags$strong("Quality of Life"), " — composite well-being,
                          purchasing power and employment")
                )
              ),
              column(6,
                tags$ul(style = "font-size:13px; color:#475569; line-height:2;
                                 padding-left:18px; margin:0;",
                  tags$li(tags$strong("Country Profile"), " — single-country deep dive
                          versus the European average"),
                  tags$li(tags$strong("Spatial Analysis"), " — global Moran's I, Moran
                          scatter plot and LISA cluster map"),
                  tags$li(tags$strong("Data Table"), " — full dataset, exportable to
                          CSV / Excel"),
                  tags$li(tags$strong("About"), " — data sources, methodology and caveats")
                )
              )
            )
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 1. OVERVIEW
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "overview",
        section_header("European Wages at a Glance",
                       paste0("Median monthly gross wages (EUR) across 27 countries · ",
                              YEAR_MIN, "–", YEAR_MAX)),

        fluidRow(
          valueBoxOutput("kpi_eu_median",  width = 3),
          valueBoxOutput("kpi_top_earner", width = 3),
          valueBoxOutput("kpi_growth",     width = 3),
          valueBoxOutput("kpi_gap",        width = 3)
        ),

        fluidRow(
          box(
            title = "Median Wage Map — NUTS-2 regions", width = 8,
            solidHeader = FALSE,
            withSpinner(plotlyOutput("map_overview", height = "420px"), color = "#2563EB")
          ),
          box(
            title = "Controls", width = 4, solidHeader = FALSE,
            sliderInput("overview_year", "Select year",
                        min = YEAR_MIN, max = YEAR_MAX, value = YEAR_MAX, step = 1,
                        sep = "", ticks = FALSE),
            br(),
            radioGroupButtons(
              inputId = "overview_metric",
              label = "Metric",
              choices = c("Median" = "median_wage_eur",
                          "Mean"   = "mean_wage_eur"),
              status = "primary", size = "sm", justified = TRUE
            ),
            br(),
            hr(style="border-color:#E2E8F0;"),
            tags$p(style="font-size:12px;color:#64748B;",
              icon("circle-info"), " The map shows NUTS-2 regions (national wage ×
              synthetic regional factor — see About); the KPIs and ranking below
              remain at country level. Hover for region details.")
          )
        ),

        fluidRow(
          box(
            title = "Country Ranking", width = 12, solidHeader = FALSE,
            withSpinner(plotlyOutput("bar_ranking", height = "320px"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 2. WAGE EXPLORER
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "explorer",
        section_header("Wage Explorer",
                       "Compare wage trajectories and growth rates across countries"),

        fluidRow(
          box(
            title = "Select Countries", width = 4, solidHeader = FALSE,
            pickerInput(
              inputId  = "exp_countries",
              label    = "Countries (up to 8)",
              choices  = setNames(names(COUNTRIES), unname(COUNTRIES)),
              selected = c("DE","FR","IT","ES","CH","PL","SE","RO"),
              multiple = TRUE,
              options  = list(
                `max-options` = 8,
                `live-search` = TRUE,
                `actions-box` = TRUE,
                `selected-text-format` = "count > 3"
              )
            ),
            br(),
            radioGroupButtons(
              inputId  = "exp_metric",
              label    = "Metric",
              choices  = c("Median" = "median_wage_eur",
                           "Mean"   = "mean_wage_eur"),
              status   = "primary", size = "sm", justified = TRUE
            ),
            br(),
            materialSwitch(
              inputId = "exp_index",
              label   = HTML(paste0("<span style='font-size:12px;font-weight:600;color:#64748B;text-transform:uppercase;letter-spacing:.05em'>Index (", YEAR_MIN, "=100)</span>")),
              value   = FALSE,
              status  = "primary"
            )
          ),
          box(
            title = "Wage Trends Over Time", width = 8, solidHeader = FALSE,
            withSpinner(plotlyOutput("line_trends", height = "360px"), color = "#2563EB")
          )
        ),

        fluidRow(
          box(
            title = paste0("Cumulative Growth ", YEAR_MIN, "–", YEAR_MAX, " (%)"), width = 6, solidHeader = FALSE,
            withSpinner(plotlyOutput("bar_growth", height = "300px"), color = "#2563EB")
          ),
          box(
            title = "Wage Distribution by Region", width = 6, solidHeader = FALSE,
            withSpinner(plotlyOutput("box_region", height = "300px"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 3. TAX & TRANSFERS
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "tax",
        section_header("Tax Burden & Social Transfers",
                       "Income tax rates, redistribution, and their relationship with wages"),

        fluidRow(
          box(title = "X axis", width = 3, solidHeader = FALSE,
            selectInput("tax_x", NULL,
              choices = c(
                "Tax rate (%)"             = "tax_rate_pct",
                "Social transfers (% GDP)" = "social_transfers_pct",
                "Gini coefficient"         = "gini"
              ), selected = "tax_rate_pct")
          ),
          box(title = "Y axis", width = 3, solidHeader = FALSE,
            selectInput("tax_y", NULL,
              choices = c(
                "Median wage (EUR)"      = "median_wage_eur",
                "Purchasing power index" = "purchasing_power",
                "Employment rate (%)"    = "employment_rate",
                "Quality of life index"  = "qol_index"
              ), selected = "median_wage_eur")
          ),
          box(title = "Colour by", width = 3, solidHeader = FALSE,
            selectInput("tax_color", NULL,
              choices = c("Region" = "region", "Country" = "country"),
              selected = "region")
          ),
          box(title = "Year", width = 3, solidHeader = FALSE,
            sliderInput("tax_year", NULL,
              min = YEAR_MIN, max = YEAR_MAX, value = YEAR_MAX, step = 1, sep = "", ticks = FALSE)
          )
        ),

        fluidRow(
          box(
            title = "Interactive Scatter", width = 8, solidHeader = FALSE,
            withSpinner(plotlyOutput("scatter_tax", height = "420px"), color = "#2563EB")
          ),
          box(
            title = "Tax Rate Ranking", width = 4, solidHeader = FALSE,
            withSpinner(plotlyOutput("bar_tax_rank", height = "420px"), color = "#2563EB")
          )
        ),

        fluidRow(
          box(
            title = "Gini Inequality vs. Median Wage — by Region", width = 12, solidHeader = FALSE,
            withSpinner(plotlyOutput("scatter_gini", height = "320px"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 4. QUALITY OF LIFE
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "qol",
        section_header("Quality of Life",
                       "Composite well-being, purchasing power, and employment across Europe"),

        fluidRow(
          box(
            title = "QoL Index Map — NUTS-2 regions", width = 8, solidHeader = FALSE,
            withSpinner(plotlyOutput("map_qol", height = "400px"), color = "#2563EB")
          ),
          box(
            title = "Legend & Notes", width = 4, solidHeader = FALSE,
            tags$p(style="font-size:13px;color:#475569;line-height:1.6;",
              "The ", tags$strong("Quality of Life index"), " is a composite score (0–200)
               drawing on Numbeo's city-level data and Eurostat well-being indicators.
               It incorporates: purchasing power, safety, healthcare,
               cost of living, traffic commute time, and pollution."),
            br(),
            tags$p(style="font-size:12px;color:#94A3B8;", icon("lightbulb"),
              " Switzerland, Norway and Luxembourg consistently rank at the top,
               driven by high wages and robust public services.")
          )
        ),

        fluidRow(
          box(
            title = "Purchasing Power vs. Median Wage", width = 6, solidHeader = FALSE,
            withSpinner(plotlyOutput("scatter_pp", height = "300px"), color = "#2563EB")
          ),
          box(
            title = "Employment Rate by Region", width = 6, solidHeader = FALSE,
            withSpinner(plotlyOutput("box_emp", height = "300px"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 5. COUNTRY PROFILE
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "profile",
        section_header("Country Profile", "Deep-dive into a single country"),

        fluidRow(
          box(
            title = "Select country", width = 3, solidHeader = FALSE,
            selectInput("prof_country", NULL,
              choices  = setNames(names(COUNTRIES), unname(COUNTRIES)),
              selected = "CH")
          ),
          valueBoxOutput("prof_vb1", width = 3),
          valueBoxOutput("prof_vb2", width = 3),
          valueBoxOutput("prof_vb3", width = 3)
        ),

        fluidRow(
          box(
            title = "Wage history vs. European average", width = 7, solidHeader = FALSE,
            withSpinner(plotlyOutput("prof_wage_line", height = "320px"), color = "#2563EB")
          ),
          box(
            title = "Radar: country vs. European average", width = 5, solidHeader = FALSE,
            withSpinner(plotlyOutput("prof_radar", height = "320px"), color = "#2563EB")
          )
        ),

        fluidRow(
          box(
            title = "Position within region", width = 12, solidHeader = FALSE,
            withSpinner(plotlyOutput("prof_region_bar", height = "280px"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 6. SPATIAL ANALYSIS — Moran's I
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "moran",
        section_header("Spatial Autocorrelation — Moran's I",
                       "Are wages and well-being indicators spatially clustered across ~240 European NUTS-2 regions?"),

        # ── Controls ──
        fluidRow(
          box(title = "Variable", width = 4, solidHeader = FALSE,
            selectInput("moran_var", NULL,
              choices = c(
                "Median wage (€)"         = "median_wage_eur",
                "Tax rate (%)"            = "tax_rate_pct",
                "Gini coefficient"        = "gini",
                "Quality of life index"   = "qol_index",
                "Employment rate (%)"     = "employment_rate",
                "Purchasing power index"  = "purchasing_power"
              ), selected = "median_wage_eur"),
            br(),
            conditionalPanel(
              condition = "input.moran_var == 'median_wage_eur'",
              sliderInput("moran_year", "Year",
                          min = YEAR_MIN, max = YEAR_MAX, value = YEAR_MAX,
                          step = 1, sep = "", ticks = FALSE)
            ),
            br(),
            tags$p(style = "font-size:12px; color:#64748B; line-height:1.6;",
              icon("circle-info"),
              " Unit of analysis: NUTS-2 regions (Eurostat 2024 boundaries; the UK
                enters as a single national region). Spatial weights: k = 4 nearest
                neighbours (centroid distances in ETRS89-LAEA), which guarantees
                island regions always have neighbours."
            )
          ),
          box(title = "Global Moran's I", width = 8, solidHeader = FALSE,
            withSpinner(uiOutput("moran_kpi_ui"), color = "#2563EB")
          )
        ),

        # ── Moran scatter + LISA map ──
        fluidRow(
          box(title = "Moran Scatter Plot", width = 5, solidHeader = FALSE,
            withSpinner(plotlyOutput("moran_scatter", height = "400px"), color = "#2563EB"),
            tags$p(style = "font-size:11px; color:#94A3B8; margin-top:6px;",
              "Each point is a NUTS-2 region. The slope of the dashed line equals Moran's I.",
              " Quadrant colours match the LISA map.")
          ),
          box(title = "LISA Map — Local Spatial Clusters", width = 7, solidHeader = FALSE,
            withSpinner(plotlyOutput("lisa_map", height = "400px"), color = "#2563EB")
          )
        ),

        # ── Interpretation ──
        fluidRow(
          box(title = "Interpretation", width = 12, solidHeader = FALSE,
            withSpinner(uiOutput("moran_interp_ui"), color = "#2563EB")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 7. DATA TABLE
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "data",
        section_header("Full Dataset", "Browse, filter, and export all indicators"),

        fluidRow(
          box(
            width = 12, solidHeader = FALSE,
            DT::dataTableOutput("full_table")
          )
        )
      ),

      # ════════════════════════════════════════════════════════════════════════
      # 8. ABOUT
      # ════════════════════════════════════════════════════════════════════════
      tabItem(tabName = "about",
        section_header("About this Dashboard"),

        fluidRow(
          box(
            title = "Scope & Data Sources", width = 6, solidHeader = FALSE,
            tags$p(style="font-size:13.5px;line-height:1.75;color:#334155;",
              "This dashboard compares ", tags$strong("wages, taxation, and quality of life"),
              " across 27 European countries (24 EU member states — EU-27 excluding Bulgaria,
               Cyprus and Malta — plus Switzerland, Norway and the United Kingdom),
               covering the period ", tags$strong(paste0(YEAR_MIN, "–", YEAR_MAX)), "."),
            br(),
            tags$ul(style="font-size:13px;color:#475569;line-height:2;",
              tags$li(tags$strong("Eurostat EU-SILC"), " — median/mean wages, inequality (Gini)"),
              tags$li(tags$strong("OECD Taxing Wages 2022"), " — effective tax rates (single worker at average wage)"),
              tags$li(tags$strong("ONS ASHE"), " — UK earnings data (GBP → EUR via ECB annual average rates)"),
              tags$li(tags$strong("Numbeo 2023"), " — quality of life & purchasing power indices"),
              tags$li(tags$strong("Eurostat LFS"), " — employment rates, age 20–64"),
              tags$li(tags$strong("Eurostat GISCO"), " — NUTS 2024 level-2 boundaries,
                       1:20m scale, EPSG:4326 (shapefile in the data folder)"),
              tags$li(tags$strong("Natural Earth"), " — UK national boundary only
                       (the UK left the NUTS classification after 2021), loaded
                       via the rnaturalearth R package")
            )
          ),
          box(
            title = "Methodology & Notes", width = 6, solidHeader = FALSE,
            tags$p(style="font-size:13.5px;line-height:1.75;color:#334155;",
              "Wages are expressed in nominal EUR. For cross-country growth comparisons,
               a ", tags$strong(paste0(YEAR_MIN, "=100 index")), " is available in the Wage Explorer tab.
               The tax rate shown is the all-in average effective rate on labour (employee + employer)."),
            br(),
            tags$p(style="font-size:13.5px;line-height:1.75;color:#334155;",
              "The ", tags$strong("Spatial Analysis"), " tab uses Moran's I to test for spatial
               autocorrelation at the level of ", tags$strong("NUTS-2 regions"),
              " (Eurostat 2024 boundaries). Spatial weights are constructed as ",
              tags$strong("k = 4 nearest neighbours"),
              " (centroid-to-centroid distances in the ETRS89-LAEA projection, EPSG:3035).
               KNN weights — unlike contiguity-based weights — guarantee that island regions
               (Ireland, the UK, the Greek islands, Corse, Sardegna, Åland) are always
               included with at least k neighbours. Outermost territories (French overseas
               departments, Canarias, Açores, Madeira, Ceuta, Melilla, Svalbard) are
               excluded, since their distant centroids would distort the KNN graph."),
            br(),
            tags$p(style="font-size:13.5px;line-height:1.75;color:#334155;",
              tags$strong("Regional disaggregation: "),
              "no free harmonised NUTS-2 wage series covers Switzerland, Norway and the UK,
               so regional values are derived from the national figures with a documented
               synthetic scheme: each region receives a deterministic factor within ±12% of
               the national value, the capital / main economic-hub region an extra +8 p.p.
               premium, with factors re-centred so the regional mean matches the national
               figure. QoL, purchasing power and employment use half of that deviation;
               tax rate, Gini and social transfers remain constant within each country
               (they are national policy variables). The UK enters the spatial analysis
               as a single national region, since it is no longer part of NUTS."),
            br(),
            tags$p(style="font-size:13px;color:#94A3B8;",
              "Note: Switzerland, Norway and the United Kingdom are included for comparative
               purposes; none of them is an EU member. UK wages show a nominal EUR dip in
               2016–2018 reflecting GBP depreciation following the Brexit referendum.
               Wage figures are rounded approximations of the cited sources; the median
               is estimated as 88% of the mean (Eurostat SES ratio). Regional (NUTS-2)
               values are synthetic illustrations, not official statistics.")
          )
        )
      )

    ) # end tabItems
  )   # end dashboardBody
)
