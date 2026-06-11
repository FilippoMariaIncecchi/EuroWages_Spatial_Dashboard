# =============================================================================
# SERVER.R — European Wages & Quality of Life Dashboard
# =============================================================================

# Make sure global.R has fully run (guards against a stale restored workspace)
if (!isTRUE(get0("GLOBALS_OK", ifnotfound = FALSE))) source("global.R")

server <- function(input, output, session) {

  # ── Shared reactive: wages joined with meta for a given year ────────────────
  wages_year <- reactive({
    wages_long %>%
      filter(year == input$overview_year) %>%
      left_join(country_meta, by = c("country", "country_name"))
  })

  tax_year_data <- reactive({
    wages_long %>%
      filter(year == input$tax_year) %>%
      left_join(country_meta, by = c("country", "country_name"))
  })

  # ═══════════════════════════════════════════════════════════════════════════
  # 1. OVERVIEW — KPIs
  # ═══════════════════════════════════════════════════════════════════════════

  output$kpi_eu_median <- renderValueBox({
    med <- median(wages_year()$median_wage_eur, na.rm = TRUE)
    valueBox(
      value    = paste0("€", format(round(med), big.mark = ",")),
      subtitle = "European median wage (selected year)",
      icon     = icon("euro-sign"),
      color    = "blue"
    )
  })

  output$kpi_top_earner <- renderValueBox({
    top <- wages_year() %>% slice_max(median_wage_eur, n = 1)
    valueBox(
      value    = top$country_name,
      subtitle = paste0("Highest median · €", format(round(top$median_wage_eur), big.mark = ",")),
      icon     = icon("trophy"),
      color    = "green"
    )
  })

  output$kpi_growth <- renderValueBox({
    avg_base <- wages_long %>% filter(year == YEAR_MIN) %>% summarise(m = mean(median_wage_eur)) %>% pull(m)
    avg_now  <- wages_long %>% filter(year == input$overview_year) %>% summarise(m = mean(median_wage_eur)) %>% pull(m)
    growth   <- round((avg_now / avg_base - 1) * 100, 1)
    valueBox(
      value    = paste0("+", growth, "%"),
      subtitle = paste0("Avg. growth since ", YEAR_MIN),
      icon     = icon("arrow-trend-up"),
      color    = "yellow"
    )
  })

  output$kpi_gap <- renderValueBox({
    d     <- wages_year()
    ratio <- round(max(d$median_wage_eur) / min(d$median_wage_eur), 1)
    valueBox(
      value    = paste0(ratio, "×"),
      subtitle = "Top-to-bottom wage ratio",
      icon     = icon("arrows-left-right"),
      color    = "red"
    )
  })

  # ── Overview map ────────────────────────────────────────────────────────────
  output$map_overview <- renderPlotly({
    d      <- wages_year()
    metric <- input$overview_metric
    label  <- switch(metric,
                     median_wage_eur = "Median wage (€)",
                     mean_wage_eur   = "Mean wage (€)",
                     min_wage_eur    = "Min. wage (€)")

    wage_yr <- wages_long %>%
      filter(year == input$overview_year) %>%
      select(country, nat_val = all_of(metric))

    # NUTS-2: national wage × synthetic regional factor (see global.R)
    map_data <- mapNUTS %>%
      left_join(wage_yr, by = "country") %>%
      mutate(wage_val = round(nat_val * wage_factor))

    p <- ggplot(map_data) +
      geom_sf(aes(fill = wage_val,
                  text = paste0(region_label, "\n", label, ": €",
                                format(round(wage_val), big.mark = ","))),
              colour = "white", linewidth = 0.15) +
      scale_fill_gradient(low = "#EFF6FF", high = "#1E3A8A",
                          name = label, na.value = "#E2E8F0",
                          labels = scales::comma) +
      coord_sf(xlim = c(-12, 35), ylim = c(34, 72)) +
      theme_void() +
      theme(legend.position  = "right",
            legend.title     = element_text(size = 9, colour = "#64748B"),
            legend.text      = element_text(size = 8))

    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)",
             plot_bgcolor  = "rgba(0,0,0,0)",
             font          = list(family = "DM Sans, sans-serif"),
             margin        = list(t = 0, b = 0, l = 0, r = 0))
  })

  # ── Overview ranking bar ────────────────────────────────────────────────────
  output$bar_ranking <- renderPlotly({
    d      <- wages_year() %>% arrange(desc(.data[[input$overview_metric]]))
    metric <- input$overview_metric
    label  <- switch(metric,
                     median_wage_eur = "Median wage (€)",
                     mean_wage_eur   = "Mean wage (€)",
                     min_wage_eur    = "Min. wage (€)")

    cols <- ifelse(d$country == "CH", "#F59E0B",
            ifelse(d$region  == "Northern", "#10B981",
            ifelse(d$region  == "Western",  "#2563EB",
            ifelse(d$region  == "Southern", "#F97316", "#EF4444"))))

    plot_ly(
      x         = ~reorder(d$country_name, d[[metric]]),
      y         = d[[metric]],
      type      = "bar",
      marker    = list(color = cols, line = list(color = "white", width = 0.5)),
      text      = paste0("€", format(round(d[[metric]]), big.mark = ",")),
      textposition = "outside",
      hovertemplate = paste0("<b>%{x}</b><br>", label, ": €%{y:,.0f}<extra></extra>")
    ) %>%
      layout(
        xaxis         = list(title = "", tickfont = list(size = 11)),
        yaxis         = list(title = label, gridcolor = "#E2E8F0", zerolinecolor = "#E2E8F0"),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        font          = list(family = "DM Sans, sans-serif", color = "#334155"),
        margin        = list(t = 10, b = 80, l = 60, r = 10),
        bargap        = 0.35
      )
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 2. WAGE EXPLORER
  # ═══════════════════════════════════════════════════════════════════════════

  exp_data <- reactive({
    req(input$exp_countries)
    wages_long %>%
      filter(country %in% input$exp_countries) %>%
      left_join(select(country_meta, country, country_name, region), by = c("country","country_name"))
  })

  output$line_trends <- renderPlotly({
    req(nrow(exp_data()) > 0)
    d      <- exp_data()
    metric <- input$exp_metric

    if (isTRUE(input$exp_index)) {
      base <- d %>% filter(year == YEAR_MIN) %>% select(country, base_val = all_of(metric))
      d    <- d %>% left_join(base, by = "country") %>%
                    mutate(plot_val = (.data[[metric]] / base_val) * 100)
      ylab <- paste0("Index (", YEAR_MIN, " = 100)")
    } else {
      d    <- d %>% mutate(plot_val = .data[[metric]])
      ylab <- switch(metric,
                     median_wage_eur = "Median wage (€)",
                     mean_wage_eur   = "Mean wage (€)",
                     min_wage_eur    = "Min. wage (€)")
    }

    palette <- c("#2563EB","#10B981","#F59E0B","#EF4444","#8B5CF6","#EC4899","#0EA5E9","#F97316")
    countries <- unique(d$country)

    fig <- plot_ly()
    for (i in seq_along(countries)) {
      sub <- filter(d, country == countries[i])
      fig <- fig %>% add_trace(
        data       = sub,
        x          = ~year,
        y          = ~plot_val,
        type       = "scatter",
        mode       = "lines+markers",
        name       = sub$country_name[1],
        line       = list(color = palette[i], width = 2.5, shape = "spline"),
        marker     = list(color = palette[i], size = 5),
        hovertemplate = paste0("<b>", sub$country_name[1], "</b><br>Year: %{x}<br>",
                               ylab, ": %{y:,.0f}<extra></extra>")
      )
    }
    fig %>% layout(
      xaxis         = list(title = "Year", gridcolor = "#E2E8F0", dtick = 2),
      yaxis         = list(title = ylab,   gridcolor = "#E2E8F0"),
      legend        = list(orientation = "h", y = -0.2, x = 0),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 60, l = 70, r = 10),
      hovermode     = "x unified"
    )
  })

  output$bar_growth <- renderPlotly({
    req(nrow(exp_data()) > 0)
    metric <- input$exp_metric
    d <- exp_data() %>%
      filter(year %in% c(YEAR_MIN, YEAR_MAX)) %>%
      select(country, country_name, year, val = all_of(metric)) %>%
      group_by(country, country_name) %>%
      summarise(
        growth_pct = round((val[year == YEAR_MAX] / val[year == YEAR_MIN] - 1) * 100, 1),
        .groups    = "drop"
      ) %>%
      arrange(desc(growth_pct))

    bar_col <- ifelse(d$growth_pct >= median(d$growth_pct), "#10B981", "#2563EB")

    plot_ly(
      x             = ~reorder(d$country_name, d$growth_pct),
      y             = d$growth_pct,
      type          = "bar",
      marker        = list(color = bar_col),
      text          = paste0(d$growth_pct, "%"),
      textposition  = "outside",
      hovertemplate = "<b>%{x}</b><br>Growth: %{y:.1f}%<extra></extra>"
    ) %>% layout(
      xaxis         = list(title = "", tickangle = -40, tickfont = list(size = 10)),
      yaxis         = list(title = "Cumulative growth (%)", gridcolor = "#E2E8F0"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 90, l = 60, r = 10),
      bargap        = 0.4
    )
  })

  output$box_region <- renderPlotly({
    metric <- input$exp_metric
    d <- wages_long %>%
      filter(year == YEAR_MAX) %>%
      left_join(country_meta, by = c("country", "country_name"))

    fig <- plot_ly(
      data       = d,
      x          = ~region,
      y          = d[[metric]],
      type       = "box",
      color      = ~region,
      colors     = REGION_COLORS,
      boxpoints  = "all",
      jitter     = 0.35,
      pointpos   = -1.6,
      marker     = list(size = 5, opacity = 0.7),
      hovertemplate = "<b>%{text}</b><br>Wage: €%{y:,.0f}<extra></extra>",
      text       = ~country_name
    ) %>% layout(
      xaxis         = list(title = "Region"),
      yaxis         = list(title = paste0("Wage (€, ", YEAR_MAX, ")"), gridcolor = "#E2E8F0"),
      showlegend    = FALSE,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 50, l = 70, r = 10)
    )
    fig
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 3. TAX & TRANSFERS
  # ═══════════════════════════════════════════════════════════════════════════

  output$scatter_tax <- renderPlotly({
    d   <- tax_year_data()
    xv  <- input$tax_x
    yv  <- input$tax_y
    col <- input$tax_color

    xlabel <- switch(xv,
                     tax_rate_pct          = "Effective tax rate (%)",
                     social_transfers_pct  = "Social transfers (% GDP)",
                     gini                  = "Gini coefficient")
    ylabel <- switch(yv,
                     median_wage_eur       = "Median wage (€)",
                     purchasing_power      = "Purchasing power index",
                     employment_rate       = "Employment rate (%)",
                     qol_index             = "Quality of life index")

    if (col == "region") {
      colour_vals <- REGION_COLORS[d$region]
      col_legend  <- d$region
    } else {
      set.seed(1)
      pal <- colorRampPalette(c("#2563EB","#10B981","#F59E0B","#EF4444","#8B5CF6"))(nrow(d))
      colour_vals <- pal
      col_legend  <- d$country
    }

    fit_df  <- data.frame(xvar = d[[xv]], yvar = d[[yv]])
    fit     <- lm(yvar ~ xvar, data = fit_df)
    xseq    <- seq(min(d[[xv]], na.rm = TRUE), max(d[[xv]], na.rm = TRUE), length.out = 60)
    yhat    <- predict(fit, newdata = data.frame(xvar = xseq), interval = "confidence")

    ribbon_df <- data.frame(
      xr  = c(xseq, rev(xseq)),
      yr  = c(yhat[, "lwr"], rev(yhat[, "upr"]))
    )
    trend_df <- data.frame(xt = xseq, yt = yhat[, "fit"])

    fig <- plot_ly()
    fig <- fig %>% add_trace(
      data       = ribbon_df,
      x          = ~xr,
      y          = ~yr,
      type       = "scatter",
      mode       = "lines",
      fill       = "toself",
      fillcolor  = "rgba(37,99,235,0.10)",
      line       = list(color = "transparent"),
      showlegend = FALSE,
      hoverinfo  = "skip"
    )
    fig <- fig %>% add_trace(
      data       = trend_df,
      x          = ~xt,
      y          = ~yt,
      type       = "scatter",
      mode       = "lines",
      line       = list(color = "#2563EB", width = 1.8, dash = "dot"),
      showlegend = FALSE,
      hoverinfo  = "skip"
    )
    fig <- fig %>% add_trace(
      x             = d[[xv]],
      y             = d[[yv]],
      type          = "scatter",
      mode          = "markers+text",
      text          = d$country,
      textposition  = "top center",
      textfont      = list(size = 9, color = "#64748B"),
      marker        = list(size = 11, color = colour_vals,
                           line = list(color = "white", width = 1.5)),
      hovertemplate = paste0("<b>%{customdata}</b><br>",
                             xlabel, ": %{x:.1f}<br>",
                             ylabel, ": %{y:,.1f}<extra></extra>"),
      customdata    = d$country_name,
      showlegend    = FALSE
    )

    fig %>% layout(
      xaxis         = list(title = xlabel, gridcolor = "#E2E8F0", zerolinecolor = "#E2E8F0"),
      yaxis         = list(title = ylabel, gridcolor = "#E2E8F0", zerolinecolor = "#E2E8F0"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 60, l = 70, r = 10)
    )
  })

  output$bar_tax_rank <- renderPlotly({
    d <- country_meta %>% arrange(desc(tax_rate_pct))
    cols <- ifelse(d$tax_rate_pct > median(d$tax_rate_pct), "#EF4444", "#10B981")
    plot_ly(
      x             = d$tax_rate_pct,
      y             = reorder(d$country_name, d$tax_rate_pct),
      type          = "bar",
      orientation   = "h",
      marker        = list(color = cols),
      hovertemplate = "<b>%{y}</b><br>Tax rate: %{x:.1f}%<extra></extra>"
    ) %>% layout(
      xaxis         = list(title = "Effective tax rate (%)", gridcolor = "#E2E8F0"),
      yaxis         = list(title = "", tickfont = list(size = 10)),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 50, l = 120, r = 20),
      bargap        = 0.35
    )
  })

  output$scatter_gini <- renderPlotly({
    d <- tax_year_data()
    plot_ly(
      data          = d,
      x             = ~gini,
      y             = ~median_wage_eur,
      color         = ~region,
      colors        = REGION_COLORS,
      type          = "scatter",
      mode          = "markers+text",
      text          = ~country,
      textposition  = "top center",
      textfont      = list(size = 9),
      marker        = list(size = 10, line = list(color = "white", width = 1.5)),
      hovertemplate = paste0("<b>%{customdata}</b><br>",
                             "Gini: %{x:.1f}<br>",
                             "Median wage: €%{y:,.0f}<extra></extra>"),
      customdata    = ~country_name
    ) %>% layout(
      xaxis         = list(title = "Gini coefficient (inequality ↑)", gridcolor = "#E2E8F0"),
      yaxis         = list(title = "Median wage (€)", gridcolor = "#E2E8F0"),
      legend        = list(orientation = "h", y = -0.2),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 70, l = 70, r = 10)
    )
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 4. QUALITY OF LIFE
  # ═══════════════════════════════════════════════════════════════════════════

  output$map_qol <- renderPlotly({
    p <- ggplot(mapNUTS) +
      geom_sf(aes(fill = qol_index,
                  text = paste0(region_label,
                                "\nQoL index: ", qol_index,
                                "\nPurchasing power: ", purchasing_power)),
              colour = "white", linewidth = 0.15) +
      scale_fill_gradient(low = "#FFF7ED", high = "#9A3412",
                          name = "QoL Index", na.value = "#E2E8F0") +
      coord_sf(xlim = c(-12, 35), ylim = c(34, 72)) +
      theme_void() +
      theme(legend.position = "right",
            legend.title    = element_text(size = 9, colour = "#64748B"),
            legend.text     = element_text(size = 8))

    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)",
             plot_bgcolor  = "rgba(0,0,0,0)",
             font          = list(family = "DM Sans, sans-serif", colour = "#334155"),
             margin        = list(t = 0, b = 0, l = 0, r = 0))
  })

  output$scatter_pp <- renderPlotly({
    d <- wages_long %>%
      filter(year == YEAR_MAX) %>%
      left_join(country_meta, by = c("country","country_name"))
    plot_ly(
      data          = d,
      x             = ~median_wage_eur,
      y             = ~purchasing_power,
      color         = ~region,
      colors        = REGION_COLORS,
      type          = "scatter",
      mode          = "markers+text",
      text          = ~country,
      textposition  = "top center",
      textfont      = list(size = 9),
      marker        = list(size = 10, line = list(color = "white", width = 1.5)),
      hovertemplate = paste0("<b>%{customdata}</b><br>",
                             "Median wage: €%{x:,.0f}<br>",
                             "Purchasing power: %{y}<extra></extra>"),
      customdata    = ~country_name
    ) %>% layout(
      xaxis         = list(title = paste0("Median wage (€, ", YEAR_MAX, ")"), gridcolor = "#E2E8F0"),
      yaxis         = list(title = "Purchasing power index", gridcolor = "#E2E8F0"),
      showlegend    = FALSE,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 60, l = 70, r = 10)
    )
  })

  output$box_emp <- renderPlotly({
    plot_ly(
      data       = country_meta,
      x          = ~region,
      y          = ~employment_rate,
      type       = "box",
      color      = ~region,
      colors     = REGION_COLORS,
      boxpoints  = "all",
      jitter     = 0.4,
      pointpos   = -1.5,
      marker     = list(size = 6, opacity = 0.75),
      hovertemplate = "<b>%{text}</b><br>Employment: %{y}%<extra></extra>",
      text       = ~country_name
    ) %>% layout(
      xaxis         = list(title = "Region"),
      yaxis         = list(title = "Employment rate (%)", gridcolor = "#E2E8F0"),
      showlegend    = FALSE,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 50, l = 60, r = 10)
    )
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 5. COUNTRY PROFILE
  # ═══════════════════════════════════════════════════════════════════════════

  prof_meta <- reactive({
    country_meta %>% filter(country == input$prof_country)
  })

  output$prof_vb1 <- renderValueBox({
    valueBox(
      value    = paste0("€", format(round(wages_long %>% filter(country == input$prof_country, year == YEAR_MAX) %>% pull(median_wage_eur)), big.mark = ",")),
      subtitle = paste0("Median wage (", YEAR_MAX, ")"),
      icon     = icon("money-bill-wave"),
      color    = "blue"
    )
  })

  output$prof_vb2 <- renderValueBox({
    m <- prof_meta()
    valueBox(
      value    = paste0(m$tax_rate_pct, "%"),
      subtitle = "Effective tax rate",
      icon     = icon("receipt"),
      color    = "yellow"
    )
  })

  output$prof_vb3 <- renderValueBox({
    m <- prof_meta()
    valueBox(
      value    = m$qol_index,
      subtitle = "Quality of life index",
      icon     = icon("star"),
      color    = "green"
    )
  })

  output$prof_wage_line <- renderPlotly({
    country_wages <- wages_long %>%
      filter(country == input$prof_country) %>%
      select(year, median_wage_eur)

    eu_avg <- wages_long %>%
      group_by(year) %>%
      summarise(median_wage_eur = mean(median_wage_eur), .groups = "drop") %>%
      mutate(label = "European average")

    cname <- COUNTRIES[input$prof_country]

    fig <- plot_ly() %>%
      add_trace(
        data          = eu_avg,
        x             = ~year,
        y             = ~median_wage_eur,
        type          = "scatter",
        mode          = "lines",
        name          = "European average",
        line          = list(color = "#94A3B8", width = 2, dash = "dot"),
        hovertemplate = "European average<br>Year: %{x}<br>€%{y:,.0f}<extra></extra>"
      ) %>%
      add_trace(
        data          = country_wages,
        x             = ~year,
        y             = ~median_wage_eur,
        type          = "scatter",
        mode          = "lines+markers",
        name          = cname,
        fill          = "tonexty",
        fillcolor     = "rgba(37,99,235,0.10)",
        line          = list(color = "#2563EB", width = 3, shape = "spline"),
        marker        = list(color = "#2563EB", size = 6),
        hovertemplate = paste0(cname, "<br>Year: %{x}<br>€%{y:,.0f}<extra></extra>")
      ) %>%
      layout(
        xaxis         = list(title = "Year", dtick = 2, gridcolor = "#E2E8F0"),
        yaxis         = list(title = "Median wage (€)", gridcolor = "#E2E8F0"),
        legend        = list(orientation = "h", y = -0.2),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        font          = list(family = "DM Sans, sans-serif", color = "#334155"),
        margin        = list(t = 10, b = 60, l = 70, r = 10)
      )
    fig
  })

  output$prof_radar <- renderPlotly({
    m    <- prof_meta()
    eu   <- country_meta %>%
      summarise(
        tax_rate_pct         = mean(tax_rate_pct),
        qol_index            = mean(qol_index),
        purchasing_power     = mean(purchasing_power),
        employment_rate      = mean(employment_rate),
        social_transfers_pct = mean(social_transfers_pct),
        gini_inv             = 100 - mean(gini)
      )

    norm_range <- function(val, col) {
      mn <- min(country_meta[[col]], na.rm = TRUE)
      mx <- max(country_meta[[col]], na.rm = TRUE)
      (val - mn) / (mx - mn) * 100
    }

    dims     <- c("tax_rate_pct","qol_index","purchasing_power","employment_rate","social_transfers_pct")
    labels_r <- c("Tax burden","Quality of life","Purchasing power","Employment","Social transfers")

    c_vals  <- sapply(dims, function(d) norm_range(m[[d]], d))
    eu_vals <- sapply(dims, function(d) norm_range(eu[[d]], d))

    fig <- plot_ly(type = "scatterpolar", fill = "toself") %>%
      add_trace(
        r     = c(eu_vals, eu_vals[1]),
        theta = c(labels_r, labels_r[1]),
        name  = "European average",
        fillcolor = "rgba(148,163,184,0.2)",
        line  = list(color = "#94A3B8", width = 2)
      ) %>%
      add_trace(
        r     = c(c_vals, c_vals[1]),
        theta = c(labels_r, labels_r[1]),
        name  = COUNTRIES[input$prof_country],
        fillcolor = "rgba(37,99,235,0.18)",
        line  = list(color = "#2563EB", width = 2.5)
      ) %>%
      layout(
        polar = list(
          radialaxis = list(visible = TRUE, range = c(0, 100),
                            gridcolor = "#E2E8F0", tickfont = list(size = 9)),
          angularaxis = list(tickfont = list(size = 11))
        ),
        legend        = list(orientation = "h", y = -0.15),
        paper_bgcolor = "rgba(0,0,0,0)",
        font          = list(family = "DM Sans, sans-serif", color = "#334155"),
        margin        = list(t = 20, b = 40, l = 40, r = 40)
      )
    fig
  })

  output$prof_region_bar <- renderPlotly({
    m      <- prof_meta()
    region <- m$region
    d      <- wages_long %>%
      filter(year == YEAR_MAX) %>%
      left_join(country_meta, by = c("country","country_name")) %>%
      filter(region == !!region) %>%
      arrange(desc(median_wage_eur))

    cols <- ifelse(d$country == input$prof_country, "#2563EB", "#CBD5E1")

    plot_ly(
      x             = reorder(d$country_name, d$median_wage_eur),
      y             = d$median_wage_eur,
      type          = "bar",
      marker        = list(color = cols, line = list(color = "white", width = 0.5)),
      text          = paste0("€", format(round(d$median_wage_eur), big.mark=",")),
      textposition  = "outside",
      hovertemplate = "<b>%{x}</b><br>Median wage: €%{y:,.0f}<extra></extra>"
    ) %>% layout(
      title         = list(text = paste0(region, " Europe · Median wage ", YEAR_MAX), font = list(size = 13)),
      xaxis         = list(title = "", tickangle = -30),
      yaxis         = list(title = "Median wage (€)", gridcolor = "#E2E8F0"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 30, b = 80, l = 70, r = 10),
      bargap        = 0.4
    )
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 6. SPATIAL ANALYSIS — Moran's I
  # ═══════════════════════════════════════════════════════════════════════════

  # Reactive: assemble the NUTS-2 spatial data frame for the chosen variable
  moran_sf <- reactive({
    var <- input$moran_var

    if (var == "median_wage_eur") {
      d <- wages_long %>%
        filter(year == input$moran_year) %>%
        select(country, nat_val = median_wage_eur)
      mapNUTS %>%
        left_join(d, by = "country") %>%
        mutate(value = nat_val * wage_factor)
    } else {
      # qol_index / purchasing_power / employment_rate carry synthetic regional
      # variation; tax_rate_pct and gini are constant within each country.
      mapNUTS %>% mutate(value = .data[[var]])
    }
  })

  # Reactive: run Global Moran's I and return the test object
  moran_test_result <- reactive({
    vec <- moran_sf()$value
    req(!all(is.na(vec)))
    moran.test(vec, lw_eu, randomisation = TRUE, alternative = "two.sided")
  })

  # ── KPI row ─────────────────────────────────────────────────────────────────
  output$moran_kpi_ui <- renderUI({
    mt  <- moran_test_result()
    I   <- round(mt$estimate["Moran I statistic"], 3)
    pv  <- mt$p.value
    ev  <- round(mt$estimate["Expectation"], 4)
    sdv <- round(sqrt(mt$estimate["Variance"]), 4)

    sig_col   <- if (pv < 0.05) "#10B981" else "#EF4444"
    sig_label <- if (pv < 0.001) "p < 0.001 ✓"
                 else if (pv < 0.01) paste0("p = ", round(pv,3), " ✓")
                 else if (pv < 0.05) paste0("p = ", round(pv,3), " ✓")
                 else paste0("p = ", round(pv,3), " ✗")

    patt <- if (I > 0.2 & pv < 0.05)  "Positive clustering"
            else if (I < -0.2 & pv < 0.05) "Negative clustering (dispersion)"
            else if (pv >= 0.05)        "No significant pattern"
            else                         "Weak / inconclusive"

    fluidRow(
      column(3,
        tags$div(class = "small-box bg-blue", style = "padding:16px; border-radius:10px;",
          tags$div(style = "font-size:28px; font-weight:600; font-family:'Fraunces',serif; color:#fff;", I),
          tags$p(style = "font-size:12px; color:rgba(255,255,255,.85); margin:0;", "Global Moran's I")
        )
      ),
      column(3,
        tags$div(class = "small-box bg-green", style = paste0("padding:16px; border-radius:10px; background:", sig_col, " !important;"),
          tags$div(style = "font-size:28px; font-weight:600; font-family:'Fraunces',serif; color:#fff;", sig_label),
          tags$p(style = "font-size:12px; color:rgba(255,255,255,.85); margin:0;", "Significance")
        )
      ),
      column(3,
        tags$div(class = "small-box bg-yellow", style = "padding:16px; border-radius:10px;",
          tags$div(style = "font-size:28px; font-weight:600; font-family:'Fraunces',serif; color:#fff;", ev),
          tags$p(style = "font-size:12px; color:rgba(255,255,255,.85); margin:0;", "Expected I under H₀")
        )
      ),
      column(3,
        tags$div(class = "small-box bg-red", style = "padding:16px; border-radius:10px;",
          tags$div(style = "font-size:24px; font-weight:600; font-family:'Fraunces',serif; color:#fff;", patt),
          tags$p(style = "font-size:12px; color:rgba(255,255,255,.85); margin:0;", "Pattern")
        )
      )
    )
  })

  # ── Moran scatter plot ───────────────────────────────────────────────────────
  output$moran_scatter <- renderPlotly({
    sf_d <- moran_sf()
    vec  <- sf_d$value

    z     <- as.numeric(scale(vec))
    lag_z <- as.numeric(scale(lag.listw(lw_eu, vec)))

    quad_col <- case_when(
      z > 0 & lag_z > 0 ~ "#EF4444",   # HH
      z < 0 & lag_z < 0 ~ "#3B82F6",   # LL
      z > 0 & lag_z < 0 ~ "#F59E0B",   # HL
      z < 0 & lag_z > 0 ~ "#A78BFA",   # LH
      TRUE               ~ "#CBD5E1"
    )
    quad_label <- case_when(
      z > 0 & lag_z > 0 ~ "HH",
      z < 0 & lag_z < 0 ~ "LL",
      z > 0 & lag_z < 0 ~ "HL",
      z < 0 & lag_z > 0 ~ "LH",
      TRUE               ~ "—"
    )

    # OLS slope = Moran's I
    rng      <- max(3, ceiling(max(abs(c(z, lag_z)), na.rm = TRUE)))
    fit      <- lm(lag_z ~ z)
    xseq     <- seq(-rng, rng, length.out = 60)
    yfit     <- predict(fit, newdata = data.frame(z = xseq))

    fig <- plot_ly() %>%
      # Trend line (slope = Moran's I)
      add_trace(
        x = xseq, y = yfit,
        type = "scatter", mode = "lines",
        line = list(color = "#2563EB", width = 2, dash = "dot"),
        showlegend = FALSE, hoverinfo = "skip"
      ) %>%
      # Reference lines at 0
      add_segments(x = -rng, xend = rng, y = 0, yend = 0,
                   line = list(color = "#E2E8F0", width = 1, dash = "dot"),
                   showlegend = FALSE, hoverinfo = "skip") %>%
      add_segments(x = 0, xend = 0, y = -rng, yend = rng,
                   line = list(color = "#E2E8F0", width = 1, dash = "dot"),
                   showlegend = FALSE, hoverinfo = "skip") %>%
      # Points — ~240 NUTS-2 regions, so no permanent text labels (hover only)
      add_trace(
        x             = z,
        y             = lag_z,
        type          = "scatter",
        mode          = "markers",
        marker        = list(size = 7, color = quad_col, opacity = 0.85,
                             line = list(color = "white", width = 1)),
        hovertemplate = paste0(
          "<b>%{customdata[0]}</b><br>",
          "z-score: %{x:.2f}<br>",
          "Spatial lag: %{y:.2f}<br>",
          "Quadrant: %{customdata[1]}<extra></extra>"
        ),
        customdata    = cbind(sf_d$region_label, quad_label),
        showlegend    = FALSE
      )

    fig %>% layout(
      xaxis         = list(title = "Standardised value (z)", gridcolor = "#E2E8F0",
                           range = c(-rng, rng), zeroline = FALSE),
      yaxis         = list(title = "Spatial lag (z)", gridcolor = "#E2E8F0",
                           range = c(-rng, rng), zeroline = FALSE),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font          = list(family = "DM Sans, sans-serif", color = "#334155"),
      margin        = list(t = 10, b = 60, l = 70, r = 10)
    )
  })

  # ── LISA choropleth ──────────────────────────────────────────────────────────
  output$lisa_map <- renderPlotly({
    sf_d <- moran_sf()
    vec  <- sf_d$value

    z     <- as.numeric(scale(vec))
    lag_v <- lag.listw(lw_eu, vec)
    lag_z <- as.numeric(scale(lag_v))

    # Local Moran's I (localmoran returns a matrix)
    lm_mat <- localmoran(vec, lw_eu)
    # p-value column name differs across spdep versions — use index 5
    pvals  <- lm_mat[, 5]

    quad <- case_when(
      pvals >= 0.05              ~ "NS",
      z > 0 & lag_z > 0         ~ "HH",
      z < 0 & lag_z < 0         ~ "LL",
      z > 0 & lag_z < 0         ~ "HL",
      z < 0 & lag_z > 0         ~ "LH",
      TRUE                       ~ "NS"
    )

    quad_colors <- c(
      HH = "#EF4444",  # high-high cluster (hot spot)
      LL = "#3B82F6",  # low-low cluster  (cold spot)
      HL = "#F59E0B",  # high surrounded by low (outlier)
      LH = "#A78BFA",  # low surrounded by high (outlier)
      NS = "#E2E8F0"   # not significant
    )

    map_d <- sf_d %>%
      mutate(
        quad     = quad,
        fill_col = quad_colors[quad],
        tip      = paste0(region_label, "\nCluster: ", quad,
                          "\nValue: ", round(value, 1),
                          "\np-value: ", round(pvals, 3))
      )

    p <- ggplot(map_d) +
      geom_sf(aes(fill = quad, text = tip), colour = "white", linewidth = 0.15) +
      scale_fill_manual(
        values = quad_colors,
        name   = "LISA cluster",
        breaks = c("HH","LL","HL","LH","NS"),
        labels = c("High-High","Low-Low","High-Low","Low-High","Not significant"),
        na.value = "#E2E8F0"
      ) +
      coord_sf(xlim = c(-12, 35), ylim = c(34, 72)) +
      theme_void() +
      theme(legend.position = "right",
            legend.title    = element_text(size = 9, colour = "#64748B"),
            legend.text     = element_text(size = 8))

    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)",
             plot_bgcolor  = "rgba(0,0,0,0)",
             font          = list(family = "DM Sans, sans-serif"),
             margin        = list(t = 0, b = 0, l = 0, r = 0))
  })

  # ── Interpretation panel ─────────────────────────────────────────────────────
  output$moran_interp_ui <- renderUI({
    mt <- moran_test_result()
    I  <- round(mt$estimate["Moran I statistic"], 3)
    pv <- mt$p.value

    direction <- if (I > 0) "positive spatial autocorrelation (similar values cluster together)"
                 else "negative spatial autocorrelation (dissimilar values cluster together)"
    strength  <- if (abs(I) > 0.5) "strong"
                 else if (abs(I) > 0.3) "moderate"
                 else if (abs(I) > 0.1) "weak"
                 else "negligible"
    sig_text  <- if (pv < 0.001) "highly significant (p < 0.001)"
                 else if (pv < 0.01) paste0("significant (p = ", round(pv, 3), ")")
                 else if (pv < 0.05) paste0("significant (p = ", round(pv, 3), ")")
                 else paste0("not statistically significant (p = ", round(pv, 3), ")")

    tags$div(style = "font-size:13px; color:#475569; line-height:1.9;",
      tags$p(
        tags$strong("Global result: "),
        paste0("Moran's I = ", I, " — ", strength, " ", direction, ", ", sig_text, ".")
      ),
      tags$hr(style = "border-color:#E2E8F0; margin:10px 0;"),
      tags$p(tags$strong("LISA legend:")),
      tags$ul(style = "padding-left:16px; margin:0;",
        tags$li(tags$span(style="color:#EF4444; font-weight:700;", "HH"),
                " — High-value region surrounded by high-value neighbours (hot spot)"),
        tags$li(tags$span(style="color:#3B82F6; font-weight:700;", "LL"),
                " — Low-value region surrounded by low-value neighbours (cold spot)"),
        tags$li(tags$span(style="color:#F59E0B; font-weight:700;", "HL"),
                " — High-value outlier in a low-value neighbourhood"),
        tags$li(tags$span(style="color:#A78BFA; font-weight:700;", "LH"),
                " — Low-value outlier in a high-value neighbourhood"),
        tags$li(tags$span(style="color:#94A3B8; font-weight:700;", "NS"),
                " — Not significant (p ≥ 0.05)")
      ),
      tags$hr(style = "border-color:#E2E8F0; margin:10px 0;"),
      tags$p(style = "font-size:11px; color:#94A3B8;",
        icon("circle-info"), " Spatial weights: k = 4 nearest neighbours between the ",
        N_REGIONS, " NUTS-2 region centroids (ETRS89-LAEA projection). KNN weights",
        " ensure island regions (Ireland, the UK, the Greek islands, Corse, ...)",
        " are always included. Note: tax rate, Gini and social transfers are",
        " national variables — identical for all regions of a country — so their",
        " spatial autocorrelation at NUTS-2 level is mechanically inflated."
      )
    )
  })


  # ═══════════════════════════════════════════════════════════════════════════
  # 7. DATA TABLE
  # ═══════════════════════════════════════════════════════════════════════════

  output$full_table <- DT::renderDataTable({
    d <- wages_long %>%
      filter(year == YEAR_MAX) %>%
      left_join(country_meta, by = c("country","country_name")) %>%
      select(
        Country              = country_name,
        Region               = region,
        `Median wage (€)`    = median_wage_eur,
        `Mean wage (€)`      = mean_wage_eur,
        `Tax rate (%)`       = tax_rate_pct,
        `Gini`               = gini,
        `QoL index`          = qol_index,
        `Purch. power`       = purchasing_power,
        `Employment (%)`     = employment_rate,
        `Soc. transfers (%)` = social_transfers_pct
      ) %>%
      arrange(desc(`Median wage (€)`))

    DT::datatable(
      d,
      extensions = "Buttons",
      options    = list(
        dom        = "Bfrtip",
        buttons    = list("csv", "excel"),
        pageLength = 27,
        scrollX    = TRUE,
        columnDefs = list(list(className = "dt-center", targets = "_all"))
      ),
      rownames   = FALSE,
      class      = "stripe hover compact"
    ) %>%
      DT::formatCurrency(c("Median wage (€)", "Mean wage (€)"),
                         currency = "€", digits = 0) %>%
      DT::formatStyle(
        "Median wage (€)",
        background         = DT::styleColorBar(d$`Median wage (€)`, "#BFDBFE"),
        backgroundSize     = "100% 80%",
        backgroundRepeat   = "no-repeat",
        backgroundPosition = "center"
      )
  })

}
