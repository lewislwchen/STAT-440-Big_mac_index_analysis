# STAT 440 Final Portfolio — Shiny Dashboard
# "STAT 440 Final Project: The Big Mac Index"
# Author: Lewis Chen
# Data: The Economist Big Mac Index (MIT licence), cleaned by etl.R

library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)

# Data (written by etl.R into app/data/)
# This reads the local copy in app/data/; if it is missing (e.g. if someone runs only app.R),
# it falls back to the same cleaned files in the project's GitHub repo
repo_raw <- "https://raw.githubusercontent.com/lewislwchen/STAT-440-Big_mac_index_analysis/main/app/data/"
read_data <- function(file) {
  local <- file.path("data", file)
  if (file.exists(local)) read_csv(local, show_col_types = FALSE)
  else read_csv(paste0(repo_raw, file), show_col_types = FALSE)
}
bigmac      <- read_data("bigmac_clean.csv")
summary_tbl <- read_data("bigmac_country_summary.csv")

dates       <- sort(unique(bigmac$date))
latest_date <- max(dates)
regions     <- sort(unique(bigmac$region))
countries   <- bigmac %>% distinct(iso_a3, name) %>% arrange(name)
country_choices <- setNames(countries$iso_a3, countries$name)

# Euro area is one row (EUZ)
# we use the expected years those countries used euro
euro_join <- c(AUT = 1999, BEL = 1999, FIN = 1999, FRA = 1999, DEU = 1999, IRL = 1999,
               ITA = 1999, LUX = 1999, NLD = 1999, PRT = 1999, ESP = 1999, GRC = 2001,
               SVN = 2007, CYP = 2008, MLT = 2008, SVK = 2009, EST = 2011, LVA = 2014,
               LTU = 2015, HRV = 2023, BGR = 2026)
euro_members <- names(euro_join)

# All on-screen text
txt <- list(
  app_title        = "Big Mac Index",
  overview_note    = "This map shows which countries' currencies are overvalued or undervalued against the base currency (USD by default).",
  overview_red     = c("Red", " means more expensive (overvalued currency)."),
  overview_blue    = c("Blue", " means cheaper (undervalued currency)."),
  vb_countries     = "Countries & Areas",
  vb_us            = "US Big Mac price",
  vb_top           = "Most expensive Big Mac",
  explorer_sidebar_title = "Data",
  explorer_header  = "All releases of the Big Mac",
  explorer_note_title = "<strong>How to read the Raw index (%):</strong>",
  explorer_note    = c("<strong>Positive (+):</strong> a Big Mac costs more than in the USA.",
                       "<strong>Negative (−):</strong> a Big Mac costs less than in the USA."),
  tab_inflation    = "Burger inflation",
  inflation_footnote = "The y-axis uses a log scale.",
  tab_valuation    = "Valuation today",
  tab_ppp          = "Purchasing power parity",
  tab_table        = "Price growth table",
  metric_inflation = c(r"-(<strong>Price index:</strong> \( \small \frac{\text{Local Big Mac price}}{\text{Local Big Mac price at first release}} \))-",
                       "A value of 3 means the burger costs three times as much in local currency."),
  metric_valuation = c(r"-(<strong>Raw index:</strong> \( \small \frac{\text{Dollar price of a Big Mac}}{\text{Dollar price in the base country}} - 1 \))-",
                       "Above 0: the currency looks overvalued.",
                       "Below 0: undervalued.",
                       "<strong>GDP-adjusted index:</strong> the same comparison after controlling for GDP per person (available from 2011)."),
  metric_ppp       = c(r"-(<strong>Relative purchasing power parity (PPP):</strong> a currency should lose value one-for-one with its extra inflation, so the slope should be 1: \( \small \text{Currency depreciation} = \text{Local inflation} - \text{US inflation} \))-",
                       "<span style='color:#2166AC; font-weight:700;'>Blue dots:</span> the currency fell more than its extra inflation, so the Big Mac got cheaper in dollars.",
                       "<span style='color:#DA291C; font-weight:700;'>Red dots:</span> the currency fell less than its extra inflation (or rose), so the Big Mac got more expensive in dollars."),
  metric_table     = c(r"-(<strong>Yearly growth:</strong> \( \small \left( \frac{\text{Latest local price}}{\text{First local price}} \right)^{1/\text{years}} - 1 \), the average yearly rise in the local Big Mac price since the country's first release.)-",
                       "<em>How to use this metric: it lets you compare countries fairly, even though they entered the data in different years.</em>"),
  about_title      = "STAT 440 Final Project: The Big Mac Index",
  about_byline     = "Lewis Chen 2026",
  about_question   = "In this Shiny app, I used data from <em>The Economist</em> to track changes in prices and currencies through the Big Mac (2000–2026).",
  about_focus_lead = "The primary focuses of the Big Mac Index visualization are:",
  about_focus      = c("Inflation in a particular country, measured by the price of a Big Mac.",
                       "Whether any currencies are overvalued or undervalued with regard to the USD (or another base currency offered by <em>The Economist</em>)."),
  about_data       = c("Source: <em>The Economist</em>, Big Mac Index (github.com/TheEconomist/big-mac-data), MIT licence.",
                       "2,056 rows, 56 countries and areas, 2000–2026."),
  about_terms_lead = "Key terms:",
  about_terms      = c("<strong>Raw index:</strong> % difference between a country's Big Mac price in dollars and the price in the base country.",
                       "<strong>GDP-adjusted index:</strong> the same comparison after controlling for GDP per person (from 2011)."),
  about_limits     = c("Solely measuring the Big Mac from McDonald's might not be an exhaustive measurement of the prices of local goods.",
                       "The euro is one currency shared by all euro-area countries (21 as of 2026), so a single series fails to provide an accurate reflection of inflation or value for each member country."),
  about_disclaimer = "Not affiliated with McDonald's."
)

# Colours (McDonald's-inspired palette; no logos)
mc_red    <- "#DA291C"
mc_yellow <- "#FFC72C"
mc_dark   <- "#27251F"
mc_blue   <- "#2166AC"
mc_grey   <- "#4D4D4D"
mc_cream  <- "#FFF4C6"

# Colored label
color_chip <- function(label, colour) {
  span(label, style = paste0("background:", colour, "; color: white; padding: 0.05rem 0.4rem; border-radius: 4px;"))
}

# Overview number card
stat_card <- function(value, label) {
  div(class = "stat-card", div(class = "stat-value", value), div(class = "stat-label", label))
}

fmt_times <- function(x) if (x >= 100) format(round(x), big.mark = ",") else sprintf("%.2f", x)

# A vector of HTML strings as <li> items
html_items <- function(x) lapply(x, function(i) tags$li(HTML(i)))

# Shared DT options: 50 rows, length menu under the table, sorted on one column
table_options <- function(sort_col) {
  list(pageLength = 50, scrollX = TRUE, dom = "tlip", order = list(list(sort_col, "desc")))
}

# Dynamic summary as bullet points
summary_bullets <- function(...) {
  items <- Filter(Negate(is.null), list(...))
  div(class = "summary-box", strong("Summary"),
      tags$ul(class = "summary-grid", html_items(items)))
}

# Light yellow rows for the countries section
highlight_selected <- function(dt, names_sel) {
  if (length(names_sel) == 0) return(dt)
  formatStyle(dt, "Country", target = "row",
              backgroundColor = styleEqual(names_sel, rep("#FFE9A8", length(names_sel))))
}

# Nearest release on or before a chosen date
release_on <- function(d) max(dates[dates <= d])

# Base currencies available in the Economist data
base_choices <- c("US dollar" = "USD", "Euro" = "EUR", "British pound" = "GBP",
                  "Japanese yen" = "JPY", "Chinese yuan" = "CNY")
base_country <- c(USD = "USA", EUR = "EUZ", GBP = "GBR", JPY = "JPN", CNY = "CHN")
base_name    <- setNames(names(base_choices), base_choices)

# Long-run PPP data: one row per country observed in 2000 and in the latest release
ppp_data <- bigmac %>%
  group_by(iso_a3, name, region) %>%
  filter(min(date) == min(dates), max(date) == latest_date) %>%
  summarize(burger_infl = log(last(local_price) / first(local_price)),
            fx_change   = log(last(dollar_ex) / first(dollar_ex)),
            .groups = "drop")
us_infl  <- ppp_data$burger_infl[ppp_data$iso_a3 == "USA"]
ppp_data <- ppp_data %>%
  filter(iso_a3 != "USA") %>%
  mutate(rel_infl = burger_infl - us_infl,
         drift    = fx_change - rel_infl,           # IF > 0: Big Mac got cheaper in dollars
         dollar_chg_pct = 100 * (exp(-drift) - 1))  # change in dollar price relative to the US

# UI
theme <- bs_theme(
  version = 5,
  bg = "#FFFFFF", fg = mc_dark,
  primary = mc_red, secondary = mc_yellow,
  base_font = font_collection("Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("Helvetica Neue", "Arial", "sans-serif")
) %>%
  bs_add_rules(glue::glue(.open = "[[", .close = "]]", ".main-search label { font-size: 1.3rem; font-weight: 700; }
                .about-compact h4 { margin-bottom: 0.15rem; }
                .about-compact h5 { margin: 0.9rem 0 0.3rem; }
                .about-compact p, .about-compact ul, .about-compact ol { margin-bottom: 0.3rem; }
                .about-compact li { margin-bottom: 0.1rem; }
                .about-compact .card-body { padding-top: 0.75rem; padding-bottom: 0.75rem; gap: 0; }
                .main-search input { font-size: 1.15rem; padding: 0.6rem 0.75rem; border: 2px solid [[mc_red]]; }
                .main-search .selectize-input { font-size: 1.1rem; border: 2px solid [[mc_red]]; }
                .main-search .selectize-input input { border: none; padding: 0; }
                .summary-box { margin-top: 0.5rem; }
                .map-title { font-size: 1.35rem; font-weight: 700; }  /* larger card titles: map, explorer table, About */
                .stat-card { background: [[mc_cream]];
                             border-radius: 6px; padding: 0.6rem 0.9rem; margin-bottom: 0; }
                .stat-value { font-size: 1.8rem; font-weight: 700; line-height: 1.15; color: [[mc_dark]]; }
                .stat-label { font-size: 0.75rem; text-transform: uppercase; letter-spacing: 0.04em; color: #6B6B6B; margin-top: 0.2rem; }
                .metric-note { background: [[mc_cream]]; border-radius: 4px;
                               padding: 0.6rem 0.9rem; font-size: 0.95rem; }
                .summary-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr));
                                column-gap: 2rem; row-gap: 0.3rem; padding-left: 1.2rem; margin: 0.3rem 0 0; }"))

ui <- page_navbar(
  title = txt$app_title,
  theme = theme,
  bg = mc_red,

  nav_panel(
    "Overview",
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        p(txt$overview_note),
        stat_card(textOutput("vb_countries"), txt$vb_countries),
        stat_card(textOutput("vb_under"), textOutput("vb_under_title")),
        stat_card(textOutput("vb_us"), txt$vb_us),
        stat_card(textOutput("vb_top"), txt$vb_top)
      ),
      layout_columns(
        col_widths = c(9, 3),
        fill = FALSE,
        card(
          full_screen = TRUE,
          card_header(class = "map-title", textOutput("map_title")),
          plotlyOutput("map", height = "460px")
        ),
        card(
          p(strong(color_chip(txt$overview_red[1], mc_red), txt$overview_red[2])),
          p(strong(color_chip(txt$overview_blue[1], mc_blue), txt$overview_blue[2])),
          hr(),
          selectInput("base", "Base currency", choices = base_choices),
          sliderInput("map_date", "Release date",
                      min = min(dates), max = latest_date, value = latest_date,
                      timeFormat = "%Y-%m", step = 30, animate = TRUE),
          textOutput("map_release")
        )
      )
    )
  ),

  nav_panel(
    "Data Explorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        h3(class = "fw-bold mb-0", txt$explorer_sidebar_title),
        div(class = "main-search",
            textInput("ex_search", "Search country", placeholder = "e.g. United States")),
        dateRangeInput("ex_dates", "Dates",
                       start = min(dates), end = latest_date,
                       min = min(dates), max = latest_date),
        checkboxGroupInput("ex_regions", "Regions", choices = regions, selected = regions)
      ),
      div(class = "metric-note",
          div(HTML(txt$explorer_note_title)),
          tags$ul(class = "mb-0", html_items(txt$explorer_note))),
      card(
        full_screen = TRUE,
        card_header(class = "map-title", txt$explorer_header),
        DTOutput("explorer_table")
      )
    )
  ),

  nav_panel(
    "Results",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        div(class = "main-search",
            selectizeInput("res_countries",
                           tagList("Select countries to compare",
                                   tags$small(class = "d-block text-muted fw-normal fs-6",
                                              "(applies to all four tabs)")),
                           choices = country_choices,
                           selected = c("USA", "CHN", "JPN", "EUZ", "CHE", "BRA", "GBR", "KOR", "MEX", "ZAF"),
                           multiple = TRUE),
            selectInput("res_base", "Base currency", choices = base_choices)),
        radioButtons("res_measure", strong("Valuation measure"),
                     choices = c("Raw index" = "raw", "GDP-adjusted index" = "adj")),
        checkboxInput("res_add_arg", "Include Argentina in the PPP test", value = FALSE)
      ),
      uiOutput("metric_note"),
      navset_card_underline(
        id = "res_tab",
        nav_panel(
          txt$tab_inflation, value = "inflation",
          plotlyOutput("plot_index", height = "420px"),
          uiOutput("sum_index"),
          p(class = "small text-muted fst-italic mt-2", txt$inflation_footnote)
        ),
        nav_panel(
          txt$tab_valuation, value = "valuation",
          plotlyOutput("plot_valuation", height = "520px"),
          uiOutput("sum_valuation")
        ),
        nav_panel(
          txt$tab_ppp, value = "ppp",
          plotlyOutput("plot_ppp", height = "420px"),
          uiOutput("sum_ppp")
        ),
        nav_panel(
          txt$tab_table, value = "table",
          DTOutput("growth_table"),
          uiOutput("sum_table")
        )
      )
    )
  ),

  nav_panel(
    "About the Project",
    card(
      fill = FALSE,
      class = "about-compact",
      card_header(class = "map-title", "About the Project"),
      h4(txt$about_title),
      p(txt$about_byline),
      h5(strong("Question")),
      p(HTML(txt$about_question)),
      p(txt$about_focus_lead),
      tags$ol(html_items(txt$about_focus)),
      h5(strong("Data")),
      tags$ul(html_items(txt$about_data),
              tags$li(txt$about_terms_lead,
                      tags$ul(html_items(txt$about_terms)))),
      h5(strong("Limitations")),
      tags$ul(lapply(txt$about_limits, tags$li)),
      p(em(txt$about_disclaimer))
    )
  )
)

# Server
server <- function(input, output) {

  output$metric_note <- renderUI({
    lines <- txt[[paste0("metric_", input$res_tab)]]
    withMathJax(div(class = "metric-note",
                    lapply(lines, function(x) div(HTML(x)))))
  })

  map_df <- reactive({
    d <- bigmac %>% filter(date == release_on(input$map_date))
    euz <- d %>% filter(iso_a3 == "EUZ")
    if (nrow(euz) == 1) {
      members <- names(euro_join)[euro_join <= year(euz$date)]
      d <- bind_rows(d, tibble(iso_a3 = members) %>%
                       bind_cols(select(euz, -iso_a3)))
    }
    d
  })

  output$map_release <- renderText({
    paste("Showing release:", format(release_on(input$map_date), "%B %Y"))
  })

  latest_map <- reactive(map_df() %>% filter(!iso_a3 %in% euro_members))

  output$vb_countries <- renderText(nrow(latest_map()))
  output$vb_under <- renderText({
    d <- latest_map()
    v <- d %>% filter(iso_a3 != base_country[[input$base]]) %>% pull(paste0(input$base, "_raw"))
    paste0(sum(v < -0.10, na.rm = TRUE), " of ", sum(!is.na(v)))
  })
  output$vb_us <- renderText({
    us <- latest_map() %>% filter(iso_a3 == "USA")
    if (nrow(us) == 0) "—" else scales::dollar(us$dollar_price)
  })
  output$vb_top <- renderText({
    top <- latest_map() %>% slice_max(dollar_price, n = 1, with_ties = FALSE)
    paste0(top$name, " (", scales::dollar(top$dollar_price), ")")
  })

  output$vb_under_title <- renderText(paste0("Undervalued vs ", input$base, " (>10%)"))
  output$map_title <- renderText(paste0("Big Mac valuation against the ", base_name[[input$base]], " (raw index, %)"))

  output$map <- renderPlotly({
    d <- map_df() %>% mutate(value = round(100 * .data[[paste0(input$base, "_raw")]], 1))
    plot_geo(d) %>%
      add_trace(
        type = "choropleth",
        locations = ~iso_a3, z = ~value,
        text = ~paste0(name, "<br>Big Mac: ", scales::dollar(dollar_price),
                       "<br>vs ", input$base, ": ", value, "%"),
        hoverinfo = "text",
        zmid = 0, zmin = -80, zmax = 80,
        colorscale = list(c(0, mc_blue), c(0.5, mc_cream), c(1, mc_red)),
        marker = list(line = list(color = "white", width = 0.4)),
        colorbar = list(title = paste("% vs", input$base))
      ) %>%
      layout(geo = list(showframe = FALSE, showcoastlines = FALSE,
                        projection = list(type = "natural earth")),
             margin = list(l = 0, r = 0, t = 0, b = 0))
  })

  explorer_data <- reactive({
    d <- bigmac %>%
      filter(region %in% input$ex_regions,
             date >= input$ex_dates[1], date <= input$ex_dates[2])
    if (nzchar(input$ex_search)) {
      d <- d %>% filter(str_detect(tolower(name), fixed(tolower(input$ex_search))))
    }
    d %>%
      transmute(Date = date, Country = name, Region = region, Currency = currency_code,
                `Local price` = local_price, `Local currency per USD` = round(dollar_ex, 3),
                `Dollar price` = round(dollar_price, 2),
                `Raw index (%)` = usd_raw_pct, `GDP-adjusted (%)` = usd_adjusted_pct,
                Valuation = valuation)
  })

  output$explorer_table <- renderDT({
    datatable(explorer_data(), rownames = FALSE, filter = "top",
              options = table_options(0))
  })

  output$plot_index <- renderPlotly({
    req(input$res_countries)
    d <- bigmac %>% filter(iso_a3 %in% input$res_countries)
    plot_ly(d, x = ~date, y = ~local_price_index, color = ~name,
                 type = "scatter", mode = "lines",
                 text = ~paste0(name, ", ", format(date, "%Y-%m"),
                                "<br>Index: ", round(local_price_index, 2),
                                "<br>Local price: ", local_price, " ", currency_code),
                 hoverinfo = "text") %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Local price (first release = 1, log scale)",
                          type = "log"),
             legend = list(orientation = "h"))
  })

  output$sum_index <- renderUI({
    s <- summary_tbl %>% filter(iso_a3 %in% input$res_countries) %>% arrange(desc(price_multiple))
    req(nrow(s) > 0)
    top <- s[1, ]; low <- s[nrow(s), ]; us <- summary_tbl %>% filter(iso_a3 == "USA")
    summary_bullets(
      sprintf("<strong>Rose the most:</strong> %s, %s times since %s (%.1f%% a year).",
              top$name, fmt_times(top$price_multiple), format(top$first_date, "%Y"), top$cagr_pct),
      sprintf("<strong>Rose the least:</strong> %s, %s times since %s (%.1f%% a year).",
              low$name, fmt_times(low$price_multiple), format(low$first_date, "%Y"), low$cagr_pct),
      sprintf("<strong>For reference:</strong> the US Big Mac rose %s times (%.1f%% a year).",
              fmt_times(us$price_multiple), us$cagr_pct))
  })

  valuation_data <- reactive({
    col <- paste0(input$res_base, if (input$res_measure == "raw") "_raw" else "_adjusted")
    bigmac %>%
      filter(date == latest_date, iso_a3 != base_country[[input$res_base]]) %>%
      mutate(value = round(100 * .data[[col]], 1), selected = iso_a3 %in% input$res_countries) %>%
      filter(!is.na(value)) %>%
      arrange(value)
  })

  output$plot_valuation <- renderPlotly({
    d <- valuation_data() %>% filter(selected)
    req(nrow(d) > 0)
    d <- d %>% mutate(name = factor(name, levels = name),
                     bar_col = if_else(value > 0, mc_red, mc_blue))
    plot_ly(d, x = ~value, y = ~name, type = "bar", orientation = "h",
            marker = list(color = ~bar_col),
            text = ~sprintf("%+.0f%%", value), textposition = "outside",
            hovertext = ~paste0(name, ": ", value, "%"), hoverinfo = "text") %>%
      layout(xaxis = list(title = paste("% vs", base_name[[input$res_base]]), zeroline = TRUE),
             yaxis = list(title = ""),
             margin = list(l = 140))
  })

  output$sum_valuation <- renderUI({
    d <- valuation_data()
    sel <- d %>% filter(selected)
    label <- if (input$res_measure == "raw") "raw" else "GDP-adjusted"
    summary_bullets(
      sprintf("%d of %d currencies are undervalued against the %s, %d of them by more than 10%% (%s index, %s).",
              sum(d$value < 0), nrow(d), base_name[[input$res_base]], sum(d$value < -10),
              label, format(latest_date, "%B %Y")),
      if (nrow(sel) > 0) sprintf("<strong>Cheapest in your selection:</strong> %s (%+.0f%%).",
                                 sel$name[which.min(sel$value)], min(sel$value)),
      if (nrow(sel) > 0) sprintf("<strong>Most expensive in your selection:</strong> %s (%+.0f%%).",
                                 sel$name[which.max(sel$value)], max(sel$value)),
      "Changing the base currency moves the zero line, not the order of the bars.")
  })

  ppp_fit_data <- reactive({
    if (input$res_add_arg) ppp_data else ppp_data %>% filter(iso_a3 != "ARG")
  })
  ppp_fit <- reactive(lm(fx_change ~ rel_infl, data = ppp_fit_data()))

  output$plot_ppp <- renderPlotly({
    d <- ppp_fit_data() %>%
      mutate(dot_colour = if_else(drift > 0, mc_blue, mc_red),
             hover = sprintf("%s<br>Dollar price vs US since 2000: %+.0f%%", name, dollar_chg_pct))
    sel <- d %>% filter(iso_a3 %in% input$res_countries)
    line <- tibble(rel_infl = range(d$rel_infl))
    line$fx_change <- predict(ppp_fit(), newdata = line)
    lims <- range(c(d$rel_infl, d$fx_change))
    ppp_line <- tibble(rel_infl = lims, fx_change = lims)
    plot_ly(d, x = ~rel_infl, y = ~fx_change, type = "scatter", mode = "markers",
            marker = list(color = ~dot_colour, size = 9, line = list(color = "white", width = 1)),
            text = ~hover, hoverinfo = "text", name = "Country") %>%
      add_trace(data = sel, x = ~rel_infl, y = ~fx_change, type = "scatter", mode = "markers+text",
                inherit = FALSE, text = ~name, textposition = "top center",
                marker = list(color = ~dot_colour, size = 12, line = list(color = mc_dark, width = 2)),
                hoverinfo = "skip", name = "Selected") %>%
      add_lines(data = ppp_line, x = ~rel_infl, y = ~fx_change, inherit = FALSE,
                line = list(color = mc_grey, width = 1), name = "PPP line (slope = 1)") %>%
      add_lines(data = line, x = ~rel_infl, y = ~fx_change, inherit = FALSE,
                line = list(color = mc_dark, dash = "dash"), name = "Fitted line") %>%
      layout(xaxis = list(title = "Burger inflation relative to the US, 2000–2026 (log)"),
             yaxis = list(title = "Currency depreciation vs USD (log change)"),
             annotations = list(list(x = lims[2], y = lims[2], text = "PPP line (slope = 1)",
                                     showarrow = FALSE, xanchor = "right", yanchor = "bottom",
                                     font = list(color = mc_grey))),
             showlegend = FALSE)
  })

  output$sum_ppp <- renderUI({
    d <- ppp_fit_data()
    b <- coef(ppp_fit())[["rel_infl"]]; r2 <- summary(ppp_fit())$r.squared
    sel <- d %>% filter(iso_a3 %in% input$res_countries) %>% arrange(desc(drift))
    summary_bullets(
      sprintf("Across %d countries, each 1%% of extra burger inflation goes with %.2f%% of currency depreciation (R-squared = %.2f); PPP predicts 1.",
              nrow(d), b, r2),
      if (nrow(sel) >= 2) sprintf("<strong>Moved most toward cheap:</strong> %s (%+.0f%% in dollars vs the US since 2000).",
                                  sel$name[1], sel$dollar_chg_pct[1])
      else "Select at least two countries observed since 2000 to compare them here.",
      if (nrow(sel) >= 2) sprintf("<strong>Moved most toward expensive:</strong> %s (%+.0f%%).",
                                  sel$name[nrow(sel)], sel$dollar_chg_pct[nrow(sel)]),
      if (input$res_add_arg) "Argentina alone pulls the slope close to 1; untick it to see the other 25 countries."
      else "Tick 'Include Argentina' to see how much one country changes the fit.")
  })

  output$growth_table <- renderDT({
    summary_tbl %>%
      arrange(desc(cagr_pct)) %>%
      transmute(Country = name, Region = region, `First release` = first_date,
                `First price` = first_local_price, `Latest price` = last_local_price,
                `Times more expensive` = round(price_multiple, 2),
                `Yearly growth (%)` = cagr_pct,
                `Latest dollar price` = round(last_dollar_price, 2),
                `Latest raw index (%)` = last_usd_raw_pct) %>%
      datatable(rownames = FALSE,
                options = table_options(6)) %>%
      highlight_selected(summary_tbl$name[summary_tbl$iso_a3 %in% input$res_countries])
  })

  output$sum_table <- renderUI({
    fast <- summary_tbl %>% slice_max(cagr_pct, n = 1, with_ties = FALSE)
    sel <- summary_tbl %>% filter(iso_a3 %in% input$res_countries) %>% arrange(desc(cagr_pct))
    summary_bullets(
      sprintf("<strong>Fastest yearly growth overall:</strong> %s (%.1f%% a year since %s).",
              fast$name, fast$cagr_pct, format(fast$first_date, "%Y")),
      if (nrow(sel) >= 2) sprintf("<strong>In your selection (yellow rows):</strong> %s grew fastest (%.1f%% a year), %s slowest (%.1f%%).",
                                  sel$name[1], sel$cagr_pct[1], sel$name[nrow(sel)], sel$cagr_pct[nrow(sel)]),
      "'Times more expensive' mixes start years; sort by yearly growth to compare fairly.")
  })
}

shinyApp(ui = ui, server = server)
