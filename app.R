library(shiny)
library(bslib)
library(bsicons)
library(ggplot2)
library(plotly)
library(dplyr)
library(readr)
library(sf)
library(leaflet)
library(scales)
library(DT)
library(tigris)

# Chart scripts
source("R_codes/chart_scatter.R")
source("R_codes/chart_bubble.R")
source("R_codes/chart_circular.R")
source("R_codes/chart_correlation.R")
source("R_codes/chart_regression.R")

# ==============================================================================
# Setting Up Data:

## Loading the compiled dataset
dashboard_data <- read_csv("data/data_compiled/dfw_ev_analysis.csv", show_col_types = FALSE)

## Checking the dataset
stopifnot(
  nrow(dashboard_data) == 80,
  ncol(dashboard_data) == 24,
  anyDuplicated(dashboard_data[c("county", "year")]) == 0,
  !anyNA(dashboard_data$median_household_income)
)

## Loading county boundaries
boundary_file <- "data/data_compiled/dfw_counties.geojson"

if (file.exists(boundary_file)) {
  dfw_map_leaflet <- st_read(boundary_file, quiet = TRUE)
  
  ### Checking the county column name
  if ("County" %in% names(dfw_map_leaflet)) {
    dfw_map_leaflet <- dfw_map_leaflet %>%
      rename(county = County)
  }
  
  dfw_map_leaflet <- dfw_map_leaflet %>%
    select(county) %>% st_transform(4326)
} else {
  options(tigris_use_cache = TRUE)
  
  dfw_map_leaflet <- tigris::counties(state = "TX", cb = TRUE, year = 2025) %>%
    filter(NAME %in% dashboard_data$county) %>%
    select(county = NAME) %>%
    st_transform(4326)
}

## Checking county boundaries
stopifnot(
  nrow(dfw_map_leaflet) == 16,
  setequal(dfw_map_leaflet$county, dashboard_data$county)
)

map_bounds <- st_bbox(dfw_map_leaflet)

## Variables available for the choropleth map
map_metric_choices <- scatter_variables

## Formatting the selected variables
metric_formatter <- function(metric) {
  switch(
    metric,
    median_household_income = label_dollar(accuracy = 1),
    ev_per_port = label_number(accuracy = 0.1),
    ev_per_1000 = label_number(accuracy = 0.1),
    ports_per_1000 = label_number(accuracy = 0.001),
    population_density = label_comma(accuracy = 0.1),
    homeownership_rate = label_number(accuracy = 0.1, suffix = "%"),
    multifamily_share = label_number(accuracy = 0.1, suffix = "%"),
    label_comma(accuracy = 1)
  )
}

format_metric_values <- function(x, metric) {
  ifelse(is.na(x), "N/A", metric_formatter(metric)(x))
}

get_metric_label <- function(metric) {
  names(map_metric_choices)[match(metric, map_metric_choices)]
}

# Do not turn an entirely missing selection into zero.
reported_sum <- function(x) {
  if (!length(x) || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

## Dashboard theme
ev_bs_theme <- bs_theme(
  version = 5,
  base_font = font_google("Quattrocento"),
  heading_font = font_google("Quattrocento"),
  bg = "white",
  fg = ev_colors_plotly[["text"]],
  primary = ev_colors_plotly[["primary"]],
  secondary = ev_colors_plotly[["secondary"]]
)

# ==============================================================================
# User Interface:

navigation_color <- rgb(
  t(col2rgb("purple4")) * 0.65, maxColorValue = 255
)

ui <- page_navbar(
  title = "Electric Vehicle Adoption & Infrastructure in North Central Texas",
  theme = ev_bs_theme,
  navbar_options = navbar_options(
    bg = navigation_color, theme = "dark"
  ),
  fillable = FALSE,
  header = tags$head(
    tags$style(HTML("
      .chart-title {
        text-align: center;
        font-size: 26px;
        font-weight: bold;
        margin-top: 12px;
      }
      .chart-subtitle {
        text-align: center;
        font-size: 15px;
        color: dimgray;
        margin-bottom: 12px;
      }
      .chart-caption {
        text-align: left;
        font-size: 13px;
        color: dimgray;
        margin-top: 8px;
      }
      .navbar .navbar-brand {
        font-size: 1.25rem;
        font-weight: bold;
        margin-right: 2rem;
      }
      .navbar .nav-link {
        color: white !important;
        font-size: 1.1rem;
        padding-left: 0.8rem;
        padding-right: 0.8rem;
      }
      .navbar .nav-link.active {
        border-bottom-color: lightpink !important;
      }
      .sidebar .sidebar-title {
        font-size: 1.15rem;
      }
      .sidebar #county_filter .shiny-options-group {
        display: grid;
        grid-template-columns: 1fr 1fr;
        gap: 4px 8px;
      }
      .sidebar #county_filter .checkbox {
        margin: 0;
      }
      .sidebar input[type='checkbox']:checked {
        background-color: lightpink !important;
        border-color: lightpink !important;
      }
      .sidebar input[type='checkbox']:checked {
        background-image: url('data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 viewBox=%220 0 20 20%22%3E%3Cpath fill=%22none%22 stroke=%22indigo%22 stroke-linecap=%22round%22 stroke-linejoin=%22round%22 stroke-width=%223%22 d=%22m6 10 3 3 6-6%22/%3E%3C/svg%3E') !important;
      }
      .sidebar a {
        color: lightpink !important;
      }
      .sidebar .irs-grid-text {
        color: white !important;
      }
      .sidebar .irs--shiny .irs-line {
        background: rgba(255, 255, 255, 0.3);
        border-color: transparent;
      }
      .sidebar .irs--shiny .irs-bar,
      .sidebar .irs--shiny .irs-handle,
      .sidebar .irs--shiny .irs-handle:hover,
      .sidebar .irs--shiny .irs-handle.state_hover,
      .sidebar .irs--shiny .irs-handle:active {
        background: lightpink !important;
        border-color: lightpink !important;
        box-shadow: none !important;
      }
      .sidebar .irs--shiny .irs-single,
      .sidebar .irs--shiny .irs-min,
      .sidebar .irs--shiny .irs-max {
        background: transparent;
        color: white;
      }
    "))
  ),
  sidebar = sidebar(
    width = 300,
    bg = navigation_color,
    fg = "white",
    title = "County Selection",
    gap = "0.75rem",
    checkboxGroupInput(
      inputId = "county_filter",
      label = NULL,
      choices = sort(unique(dashboard_data$county)),
      selected = sort(unique(dashboard_data$county))
    ),
    layout_columns(
      fill = FALSE, col_widths = c(6, 6),
      actionLink("reset_counties", "Select all"),
      actionLink("deselect_counties", "Deselect all")
    ),
    hr(),
    sliderInput(
      "year_filter", tags$strong("Timeline:"),
      min = min(dashboard_data$year), max = max(dashboard_data$year),
      value = max(dashboard_data$year), step = 1, sep = "",
      animate = animationOptions(interval = 1200, loop = TRUE)
    ),
    hr(),
  ),
  
  ## Overview and charts
  nav_panel(
    title = "Overview & Charts",
    layout_columns(
      fill = FALSE, col_widths = c(4, 4, 4),
      value_box(
        title = "Total EV Registrations",
        value = textOutput("vb_total_evs"),
        showcase = bs_icon("ev-front-fill"),
        theme = "primary"
      ),
      value_box(
        title = "Reported Charging Ports",
        value = textOutput("vb_total_ports"),
        showcase = bs_icon("speedometer2"),
        theme = "purple"
      ),
      value_box(
        title = "Reported Charging Stations",
        value = textOutput("vb_total_stations"),
        showcase = bs_icon("lightning-charge-fill"),
        theme = "secondary"
      )
    ),
    br(),
    navset_card_tab(
      full_screen = TRUE,
      
      ## Interactive scatterplot
      nav_panel(
        title = "Bivariate Charts",
        layout_columns(
          fill = FALSE, col_widths = c(4, 4),
          selectInput(
            "scatter_x", "X-axis:",
            choices = scatter_variables,
            selected = "ev_per_1000"
          ),
          selectInput(
            "scatter_y", "Y-axis:",
            choices = scatter_variables,
            selected = "ports_per_1000"
          ),
        ),
        layout_columns(
          fill = FALSE, col_widths = c(3, 3, 3, 3),
          checkboxInput("scatter_fit", "Fitted regression line", TRUE),
          checkboxInput("scatter_ci", "95% confidence interval", FALSE),
          checkboxInput("scatter_labels", "Show county labels", FALSE),
        ),
        plotlyOutput("chart_scatter_output", height = "600px")
      ),
      
      ## Annual growth bubble chart
      nav_panel(
        title = "Growth of EVs",
        layout_columns(
          fill = FALSE, col_widths = c(6, 3, 3),
          selectInput(
            "bubble_view", "Viewing range:",
            choices = c(
              "Focused view" = "focused",
              "Full view" = "full"
            ),
            selected = "focused"
          ),
          div(
            style = "padding-top: 2rem;",
            checkboxInput("bubble_line", "Show reference line", TRUE)
          ),
          div(
            style = "padding-top: 2rem;",
            checkboxInput("bubble_labels", "Show county labels", TRUE)
          )
        ),
        plotlyOutput("chart_bubble_output", height = "600px")
      ),
      
      ## County profiles
      nav_panel(
        title = "County Profiles",
        layout_columns(
          fill = FALSE, col_widths = c(4, 4, 4),
          selectInput(
            "circular_county", "Select county:",
            choices = sort(unique(dashboard_data$county)),
            selected = "Collin"
          ),
          selectInput(
            "circular_comparison", "Compare with:",
            choices = c(
              "None" = "none",
              sort(unique(dashboard_data$county))
            ),
            selected = "Dallas"
          ),
          actionButton("circular_reset", "Reset Filters")
        ),
        layout_columns(
          fill = FALSE, col_widths = c(8, 4),
          plotlyOutput("chart_circular_output", height = "650px"),
          card(
            card_header("County-Level Measurements"),
            tableOutput("circular_summary")
          )
        )
      )
    )
  ),
  
  ## Map
  nav_panel(
    title = "Map",
    layout_columns(
      fill = FALSE, col_widths = c(6, 6),
      selectInput(
        inputId = "map_metric",
        label = "Map Measure:",
        choices = map_metric_choices,
        selected = "ev_registrations",
        width = "50%"
      ),
      div()
    ),
    
    layout_columns(
      fill = FALSE, col_widths = c(6, 6),
      value_box(
        title = "Counties Shown",
        value = textOutput("vb_map_counties"),
        showcase = bs_icon("geo-alt-fill"),
        theme = "primary"
      ),
      value_box(
        title = textOutput("vb_map_metric_title"),
        value = textOutput("vb_map_median"),
        showcase = bs_icon("bar-chart-line-fill"),
        theme = "secondary"
      )
    ),
    br(),
    layout_columns(
      fill = FALSE, col_widths = c(7, 5),
      card(
        full_screen = TRUE,
        card_header("Interactive DFW county Choropleth Map"),
        leafletOutput("dfw_leaflet_map", height = "500px"),
        p("Gray indicates missing data. Color scale fixed across 2022–2026.", class = "chart-caption")
      ),
      card(
        full_screen = TRUE,
        card_header("Top 10 DFW Counties"),
        plotlyOutput("map_top10_chart", height = "500px"),
        p("Selected counties only.", class = "chart-caption")
      )
    )
  ),
  
  ## Historical trends
  nav_panel(
    title = "Historical Trends",
    card(
      full_screen = TRUE,
      card_header("EV Demand and Charging Infrastructure Over Time"),
      selectInput(
        inputId = "timeseries_metric",
        label = "Historical measure:",
        choices = c(
          "Reported Charging Stations" = "charging_stations",
          "Reported Charging Ports" = "charging_ports",
          "EV Registrations" = "ev_registrations",
          "Indexed EV and Port Growth" = "indexed"
        ),
        selected = "indexed"
      ),
      p(
        "January snapshots, 2022–2026 (independent of the year filter).",
        class = "chart-subtitle"
      ),
      plotlyOutput("timeseries_output", height = "500px"),
      textOutput("history_note"),
      p(
        "Sources: DFW Clean Cities and AFDC. Reported totals exclude missing data. Indexed growth uses counties with complete EV and port data in all five years.",
        class = "chart-caption"
      )
    )
  ),
  
  ## Statistical analysis
  nav_panel(
    title = "Statistical Analysis",
    navset_card_tab(
      full_screen = TRUE,
      
      ## Correlation analysis
      nav_panel(
        title = "Correlation Analysis",
        plotlyOutput("chart_correlation_output", height = "700px"),
        p(
          "Pearson correlation coefficients using pairwise complete observations.",
          tags$br(),
          "Sources: DFW Clean Cities, AFDC and U.S. Census Bureau.",
          class = "chart-caption"
        )
      ),
      
      ## Regression analysis
      regression_panel()
    )
  ),
  
  ## County statistics
  nav_panel(
    title = "County Statistics",
    card(
      full_screen = TRUE, fill = FALSE,
      card_header("County-Level Statistics"),
      card_body(
        gap = "0.25rem",
        p(
          "County-level measurements for the selected January snapshot.",
          class = "chart-subtitle",
          style = "margin: 0;"
        ),
        DTOutput("county_table", fill = FALSE)
      ),
      card_footer("Sources: DFW Clean Cities, AFDC and U.S. Census Bureau.")
    )
  )
)

# ==============================================================================
# Server:
server <- function(input, output, session) {
  ## County and year filters
  observeEvent(input$reset_counties, {
    updateCheckboxGroupInput(
      session, "county_filter",
      selected = sort(unique(dashboard_data$county))
    )
  })
  observeEvent(input$deselect_counties, {
    updateCheckboxGroupInput(
      session, "county_filter", selected = character(0)
    )
  })
  
  ## All years for the selected counties
  filtered_history <- reactive({
    req(length(input$county_filter) > 0)
    dashboard_data %>%
      filter(county %in% input$county_filter)
  })
  
  filtered_data <- reactive({
    req(input$year_filter)
    filtered_history() %>% filter(year == input$year_filter)
  })
  
  filtered_map_sf <- reactive({
    dfw_map_leaflet %>%
      inner_join(filtered_data(), by = "county")
  })
  setup_regression(
    input, output, session,
    filtered_data, filtered_history
  )
  
  ## Overview totals
  output$vb_total_evs <- renderText({
    format_metric_values(reported_sum(filtered_data()$ev_registrations), "ev_registrations")
  })
  output$vb_total_ports <- renderText({
    format_metric_values(reported_sum(filtered_data()$charging_ports), "charging_ports")
  })
  output$vb_total_stations <- renderText({
    format_metric_values(reported_sum(filtered_data()$charging_stations), "charging_stations")
  })
  
  ## Map summary
  output$vb_map_counties <- renderText(nrow(filtered_map_sf()))
  output$vb_map_metric_title <- renderText({
    paste("Median", get_metric_label(input$map_metric))
  })
  output$vb_map_median <- renderText({
    req(input$map_metric)
    vals <- st_drop_geometry(filtered_map_sf())[[input$map_metric]]
    format_metric_values(median(vals, na.rm = TRUE), input$map_metric)
  })
  
  ## Choropleth map
  # Preserve zoom when updating county polygons.
  output$dfw_leaflet_map <- renderLeaflet({
    leaflet() %>% addTiles() %>%
      fitBounds(map_bounds[["xmin"]], map_bounds[["ymin"]],
                map_bounds[["xmax"]], map_bounds[["ymax"]])
  })
  outputOptions(output, "dfw_leaflet_map", suspendWhenHidden = FALSE)
  observe({
    req(input$map_metric)
    sf_obj <- filtered_map_sf()
    metric <- input$map_metric
    metric_label <- get_metric_label(metric)
    vals <- st_drop_geometry(sf_obj)[[metric]]
    domain <- dashboard_data[[metric]]
    domain <- domain[is.finite(domain)]
    proxy <- leafletProxy("dfw_leaflet_map", session = session) %>%
      clearShapes() %>% clearControls()
    if (nrow(sf_obj) == 0 || length(domain) == 0) return(invisible(NULL))
    pal <- colorNumeric("Purples", domain = domain, na.color = ev_colors_plotly[["grid"]])
    popups <- sprintf(
      "<strong>%s county</strong><br/>January %s<br/>%s: %s<br/>EV Registrations: %s<br/>Charging Stations: %s<br/>Charging Ports: %s<br/>EVs per Port: %s<br/>Median Income (2024 ACS): %s",
      sf_obj$county, sf_obj$year, metric_label, format_metric_values(vals, metric),
      format_metric_values(sf_obj$ev_registrations, "ev_registrations"),
      format_metric_values(sf_obj$charging_stations, "charging_stations"),
      format_metric_values(sf_obj$charging_ports, "charging_ports"),
      format_metric_values(sf_obj$ev_per_port, "ev_per_port"),
      format_metric_values(sf_obj$median_household_income, "median_household_income")
    )
    proxy %>%
      addPolygons(
        data = sf_obj, fillColor = pal(vals), weight = 1.5,
        color = ev_colors_plotly[["primary"]], fillOpacity = 0.8,
        highlightOptions = highlightOptions(
          weight = 3, color = ev_colors_plotly[["text"]],
          fillOpacity = 0.92, bringToFront = TRUE
        ),
        popup = popups,
        label = paste0(sf_obj$county, ": ", format_metric_values(vals, metric))
      ) %>%
      addLegend(
        pal = pal, values = c(domain, NA_real_), opacity = 0.85,
        title = metric_label, position = "bottomright", na.label = "Missing",
        labFormat = labelFormat(
          prefix = if (metric == "median_household_income") "$" else "",
          suffix = if (metric %in% c("homeownership_rate", "multifamily_share")) "%" else "",
          digits = if (metric == "ports_per_1000") {
            3
          } else if (metric %in% c(
            "ev_per_1000", "ev_per_port", "population_density",
            "homeownership_rate", "multifamily_share"
          )) {
            1
          } else {
            0
          }
        )
      )
  })
  
  ## County rankings
  output$map_top10_chart <- renderPlotly({
    metric <- input$map_metric
    req(metric)
    metric_label <- get_metric_label(metric)
    top_df <- st_drop_geometry(filtered_map_sf()) %>%
      mutate(metric_val = .data[[metric]]) %>%
      filter(!is.na(metric_val)) %>%
      arrange(desc(metric_val)) %>% slice_head(n = 10) %>%
      mutate(county_ord = factor(county, levels = rev(county)),
             hover_text = paste0(county, " county<br>", metric_label, ": ",
                                 format_metric_values(metric_val, metric)))
    validate(need(nrow(top_df) > 0, "No reported values for this selection."))
    p_top <- ggplot(top_df, aes(x = metric_val, y = county_ord, text = hover_text)) +
      geom_col(fill = ev_colors_plotly[["primary"]]) +
      scale_x_continuous(labels = metric_formatter(metric)) +
      labs(x = metric_label, y = NULL) +
      theme_minimal(base_family = "Quattrocento", base_size = 14)
    ggplotly(p_top, tooltip = "text") %>%
      plotly::layout(font = list(family = "Quattrocento", size = 12))
  })
  
  ## Interactive scatterplot
  output$chart_scatter_output <- renderPlotly({
    req(input$scatter_x, input$scatter_y)
    
    make_chart_scatter(
      data = filtered_data(),
      reference_data = dashboard_data,
      x_variable = input$scatter_x,
      y_variable = input$scatter_y,
      size_variable = "none",
      show_fit = input$scatter_fit,
      show_ci = input$scatter_ci,
      show_labels = input$scatter_labels,
      highlight_county = "none"
    )
  })
  
  ## Annual growth bubble chart
  output$chart_bubble_output <- renderPlotly({
    req(input$year_filter, input$bubble_view)
    validate(need(input$year_filter > 2022, "Select a year from 2023 onward to view annual growth."))
    make_chart_bubble(
      data = filtered_history(),
      reference_data = dashboard_data,
      end_year = input$year_filter,
      view_mode = input$bubble_view,
      show_labels = input$bubble_labels,
      show_line = input$bubble_line
    )
  })
  
  ## County profiles
  
  ### Preparing data for the selected counties
  circular_selected_data <- reactive({
    req(input$circular_county, input$circular_comparison)
    req(input$year_filter)
    
    selected_counties <- unique(c(
      input$circular_county,
      input$circular_comparison
    ))
    
    dashboard_data %>%
      filter(year == input$year_filter, county %in% selected_counties)
  })
  
  ### Rendering the county profiles
  output$chart_circular_output <- renderPlotly({
    make_chart_circular(
      data = circular_selected_data(),
      reference_data = dashboard_data,
      county_selected = input$circular_county,
      county_comparison = input$circular_comparison
    )
  })
  
  ### Resetting the county selections
  observeEvent(input$circular_reset, {
    updateSelectInput(session, "circular_county", selected = "Collin")
    updateSelectInput(session, "circular_comparison", selected = "Dallas")
  })
  
  ### Displaying actual county-level measurements
  output$circular_summary <- renderTable({
    circular_selected_data() %>%
      mutate(
        dc_fast_share = if_else(charging_ports > 0, 100 * dc_fast_ports / charging_ports, NA_real_)
      ) %>%
      transmute(
        county,
        `EVs per 1,000 residents` =
          format_metric_values(ev_per_1000, "ev_per_1000"),
        `Ports per 1,000 residents` =
          format_metric_values(ports_per_1000, "ports_per_1000"),
        `Median household income` =
          format_metric_values(median_household_income, "median_household_income"),
        `Population density` =
          format_metric_values(population_density, "population_density"),
        `Multifamily housing share` =
          format_metric_values(multifamily_share, "multifamily_share"),
        `DC fast port share` =
          if_else(
            is.na(dc_fast_share),
            "N/A",
            paste0(round(dc_fast_share, 1), "%")
          )
      ) %>%
      tidyr::pivot_longer(cols = -county, names_to = "Metric", values_to = "value") %>%
      tidyr::pivot_wider(names_from = county, values_from = value)
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  ## Historical trends
  # Keep the same counties in each year for indexed comparisons.
  matched_history <- reactive({
    filtered_history() %>% group_by(county) %>%
      filter(n_distinct(year) == n_distinct(dashboard_data$year),
             all(!is.na(charging_ports)), all(!is.na(ev_registrations))) %>%
      ungroup()
  })
  output$history_note <- renderText({
    if (identical(input$timeseries_metric, "indexed")) {
      paste0("Common coverage: ", n_distinct(matched_history()$county),
             " of ", n_distinct(filtered_history()$county), " selected counties.")
    } else {
      "County coverage may vary by year."
    }
  })
  output$timeseries_output <- renderPlotly({
    metric <- input$timeseries_metric
    req(metric)
    if (metric == "indexed") {
      data <- matched_history()
      validate(need(nrow(data) > 0, "No selected counties have complete coverage across all years."))
      totals <- data %>% group_by(year) %>%
        summarise(EVs = sum(ev_registrations), Ports = sum(charging_ports), .groups = "drop") %>%
        arrange(year)
      validate(need(totals$EVs[1] > 0 && totals$Ports[1] > 0, "A positive baseline is needed."))
      ts <- totals %>% mutate(EVs = 100 * EVs / first(EVs), Ports = 100 * Ports / first(Ports)) %>%
        tidyr::pivot_longer(c(EVs, Ports), names_to = "Series", values_to = "Index")
      p <- ggplot(ts, aes(year, Index, color = Series, group = Series,
                          text = paste0("January ", year, "<br>", Series, ": ", round(Index, 1)))) +
        geom_line(linewidth = 1.2) + geom_point(size = 2.5) +
        scale_color_manual(values = c(EVs = ev_colors_plotly[["primary"]], Ports = ev_colors_plotly[["secondary"]]),
                           labels = c(EVs = "EV Registrations", Ports = "Charging Ports")) +
        labs(x = "January snapshot", y = "Index (2022 = 100)", color = NULL)
    } else {
      data <- filtered_history()
      validate(need(nrow(data) > 0, "No counties match the filters."))
      y_label <- get_metric_label(metric)
      ts <- data %>% group_by(year) %>%
        summarise(Value = reported_sum(.data[[metric]]),
                  Coverage = sum(!is.na(.data[[metric]])), Selected = n(), .groups = "drop") %>%
        arrange(year)
      p <- ggplot(ts, aes(year, Value, group = 1,
                          text = paste0("January ", year, "<br>", y_label, ": ",
                                        format_metric_values(Value, metric), "<br>Reported: ",
                                        Coverage, " / ", Selected, " counties"))) +
        geom_line(color = ev_colors_plotly[["primary"]], linewidth = 1.2) +
        geom_point(color = ev_colors_plotly[["secondary"]], size = 2.5) +
        scale_y_continuous(labels = label_comma()) +
        labs(x = "January snapshot", y = y_label)
    }
    p <- p + scale_x_continuous(breaks = sort(unique(dashboard_data$year))) +
      theme_minimal(base_family = "Quattrocento", base_size = 15)
    ggplotly(p, tooltip = "text") %>%
      plotly::layout(font = list(family = "Quattrocento", size = 13))
  })
  
  ## Correlation heatmap
  output$chart_correlation_output <- renderPlotly({
    make_chart_correlation(filtered_data())
  })
  
  ## County statistics table
  output$county_table <- renderDT({
    table <- filtered_data() %>%
      arrange(county) %>%
      transmute(
        County = county,
        Population = population,
        `EV Registrations` = ev_registrations,
        `Charging Stations` = charging_stations,
        `Charging Ports` = charging_ports,
        `EVs per 1,000 Residents` = ev_per_1000,
        `Ports per 1,000 Residents` = ports_per_1000,
        `EVs per Port` = ev_per_port,
        `Median Household Income` = median_household_income,
        `Population Density` = population_density,
        `Homeownership (%)` = homeownership_rate,
        `Multifamily Housing (%)` = multifamily_share
      )
    
    datatable(
      table,
      rownames = FALSE, selection = "multiple",
      options = list(
        pageLength = 16, lengthChange = FALSE, ordering = TRUE,
        searching = TRUE, scrollX = TRUE, dom = "ft"
      )
    ) %>%
      formatRound(
        c("Population", "EV Registrations", "Charging Stations", "Charging Ports"),
        digits = 0
      ) %>%
      formatRound(
        c(
          "EVs per 1,000 Residents",
          "EVs per Port",
          "Population Density",
          "Homeownership (%)",
          "Multifamily Housing (%)"
        ),
        digits = 1
      ) %>%
      formatRound("Ports per 1,000 Residents", digits = 3) %>%
      formatCurrency("Median Household Income", digits = 0)
  }, server = FALSE)
}

shinyApp(ui = ui, server = server)
