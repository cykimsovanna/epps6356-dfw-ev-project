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

# Chart scripts use compiled CSVs, not cleaning_data.R.
source("R_codes/chart_scatter.R")
source("R_codes/chart_bubble.R")
source("R_codes/chart_circular.R")

# One row per county and January snapshot; income is a fixed ACS 2024 measure.
dashboard_data <- read_csv("data/data_compiled/dfw_ev_annual.csv",
                           show_col_types = FALSE) %>%
  left_join(read_csv("data/data_compiled/dfw_counties_income.csv",
                     show_col_types = FALSE), by = "County") %>%
  mutate(EV_per_Port = if_else(Charging_Ports > 0,
                               EV_Registrations / Charging_Ports, NA_real_))

stopifnot(nrow(dashboard_data) == 80,
          anyDuplicated(dashboard_data[c("County", "Year")]) == 0,
          !anyNA(dashboard_data$median_household_income))

income_range <- c(floor(min(dashboard_data$median_household_income) / 5000) * 5000,
                  ceiling(max(dashboard_data$median_household_income) / 5000) * 5000)

# Prefer a local boundary file if available, otherwise retrieve from Census.
boundary_file <- "data/data_compiled/dfw_counties.geojson"
if (file.exists(boundary_file)) {
  dfw_map_leaflet <- st_read(boundary_file, quiet = TRUE) %>%
    select(County) %>% st_transform(4326)
} else {
  options(tigris_use_cache = TRUE)
  dfw_map_leaflet <- tigris::counties(state = "TX", cb = TRUE, year = 2025) %>%
    filter(NAME %in% dashboard_data$County) %>%
    select(County = NAME) %>% st_transform(4326)
}
stopifnot(nrow(dfw_map_leaflet) == 16,
          setequal(dfw_map_leaflet$County, dashboard_data$County))
map_bounds <- st_bbox(dfw_map_leaflet)

map_metric_choices <- c(
  "EV Registrations" = "EV_Registrations",
  "Charging Stations" = "Charging_Stations",
  "Charging Ports" = "Charging_Ports",
  "EVs per Charging Port" = "EV_per_Port",
  "Median Household Income (2024 ACS)" = "median_household_income"
)

metric_formatter <- function(metric) {
  switch(metric,
         median_household_income = label_dollar(accuracy = 1),
         EV_per_Port = label_number(accuracy = 0.1),
         label_comma(accuracy = 1))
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

# bslib theme using your Quattrocento typography and purple palette
ev_bs_theme <- bs_theme(
  version = 5,
  base_font = font_google("Quattrocento"),
  heading_font = font_google("Quattrocento"),
  bg = "#ffffff",
  fg = "#262626",
  primary = "#551A8B",
  secondary = "#9A32CD"
)

ui <- page_navbar(
  title = "DFW Electric Vehicle Dashboard",
  theme = ev_bs_theme,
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
    "))
  ),
  sidebar = sidebar(
    width = 300,
    title = "Filter DFW Counties",
    selectizeInput(
      inputId = "county_filter",
      label = "Select Counties:",
      choices = sort(unique(dashboard_data$County)),
      selected = character(0),
      multiple = TRUE,
      options = list(plugins = list("remove_button")),
      width = "100%"
    ),
    actionLink(
      inputId = "reset_counties",
      label = "Reset to All Counties"
    ),
    hr(),
    sliderInput(
      "year_filter", "January snapshot:",
      min = min(dashboard_data$Year), max = max(dashboard_data$Year),
      value = max(dashboard_data$Year), step = 1, sep = "",
      animate = animationOptions(interval = 1200, loop = TRUE)
    ),
    hr(),
    sliderInput(
      inputId = "income_filter",
      label = "Median Household Income (2020–2024 ACS, USD):",
      min = income_range[1],
      max = income_range[2],
      value = income_range,
      step = 5000,
      pre = "$",
      sep = ",",
      ticks = FALSE,
      width = "100%"
    ),
    hr(),
    radioButtons(
      inputId = "timeseries_metric",
      label = "Historical measure:",
      choices = c(
        "Reported Charging Stations" = "Charging_Stations",
        "Reported Charging Ports" = "Charging_Ports",
        "EV Registrations" = "EV_Registrations",
        "Indexed EV and Port Growth" = "indexed"
      ),
      selected = "indexed"
    )
  ),
  
  nav_panel(
    title = "Overview & Charts",
    layout_columns(
      fill = FALSE,
      col_widths = c(4, 4, 4),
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
    textOutput("coverage_note"),
    br(),
    navset_card_tab(
      full_screen = TRUE,
      nav_panel(
        title = "Demand vs. Supply",
        h3(
          "EV Registrations vs. EV Charging Availability",
          class = "chart-title"
        ),
        p(
          "Across selected counties for the selected January snapshot",
          class = "chart-subtitle"
        ),
        plotlyOutput("chart_scatter_output", height = "500px"),
        p(
          "Sources: DFW Clean Cities and AFDC, selected January snapshot.",
          class = "chart-caption"
        )
      ),
      nav_panel(
        title = "Income & EVs",
        h3(
          "EV Registrations vs. Median Household Income",
          class = "chart-title"
        ),
        p(
          "Bubble size represents the number of public EV charging stations across the selected DFW counties.",
          class = "chart-subtitle"
        ),
        plotlyOutput("chart_bubble_output", height = "500px"),
        p(
          "Income: 2020–2024 ACS (fixed for all years); EV data: selected January snapshot.",
          class = "chart-caption"
        )
      ),
      nav_panel(
        title = "County Comparison",
        div(
          style = "width: 100%; max-width: 1000px; margin: 0 auto;",
          plotlyOutput(
            "chart_circular_output",
            width = "100%",
            height = "750px",
            fill = FALSE
          )
        )
      )
    ),
    br(),
    card(
      card_header("Statistics on EV Registrations & Public Charging Infrastructure Across DFW Counties"),
      DTOutput("county_table")
    )
  ),
  
  nav_panel(
    title = "Map",
    layout_columns(
      fill = FALSE,
      col_widths = c(6, 6),
      selectInput(
        inputId = "map_metric",
        label = "Map Measure:",
        choices = map_metric_choices,
        selected = "EV_Registrations",
        width = "100%"
      ),
      selectizeInput(
        inputId = "map_counties",
        label = "Filter Map Counties (leave blank for all):",
        choices = sort(unique(dfw_map_leaflet$County)),
        selected = character(0),
        multiple = TRUE,
        options = list(plugins = list("remove_button")),
        width = "100%"
      )
    ),
    layout_columns(
      fill = FALSE,
      col_widths = c(6, 6),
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
      fill = FALSE,
      col_widths = c(7, 5),
      card(
        full_screen = TRUE,
        card_header("Interactive DFW County Choropleth Map"),
        leafletOutput("dfw_leaflet_map", height = "500px"),
        p(
          "Hover or click any county for details. Gray = missing data. Map colors use the full 2022–2026 range.",
          class = "chart-caption"
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Top 10 DFW Counties"),
        plotlyOutput("map_top10_chart", height = "500px"),
        p(
          "Ranked among counties currently shown in the map view.",
          class = "chart-caption"
        )
      )
    )
  ),
  
  nav_panel(
    title = "Charging Over Time",
    card(
      full_screen = TRUE,
      card_header("EV Demand and Charging Infrastructure Over Time"),
      p(
        "January snapshots, 2022–2026. County and income filters apply; the year slider does not.",
        class = "chart-subtitle"
      ),
      plotlyOutput("timeseries_output", height = "500px"),
      textOutput("history_note"),
      p(
        "Sources: DFW Clean Cities and AFDC. Reported totals omit missing observations; indexed growth uses only counties with complete EV and port data in all five years.",
        class = "chart-caption"
      )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$reset_counties, {
    updateSelectizeInput(session, "county_filter", selected = character(0))
    updateSelectizeInput(session, "map_counties", selected = character(0))
    updateSliderInput(session, "income_filter", value = income_range)
  })
  
  # All years for the selected counties and income range.
  filtered_history <- reactive({
    req(input$income_filter)
    data <- dashboard_data %>%
      filter(between(median_household_income, input$income_filter[1],
                     input$income_filter[2]))
    if (length(input$county_filter) > 0) {
      data <- filter(data, County %in% input$county_filter)
    }
    data
  })
  
  filtered_data <- reactive({
    req(input$year_filter)
    filtered_history() %>% filter(Year == input$year_filter)
  })
  
  filtered_map_sf <- reactive({
    data <- filtered_data()
    if (length(input$map_counties) > 0) {
      data <- filter(data, County %in% input$map_counties)
    }
    dfw_map_leaflet %>% inner_join(data, by = "County")
  })
  
  output$vb_total_evs <- renderText({
    format_metric_values(reported_sum(filtered_data()$EV_Registrations), "EV_Registrations")
  })
  output$vb_total_ports <- renderText({
    format_metric_values(reported_sum(filtered_data()$Charging_Ports), "Charging_Ports")
  })
  output$vb_total_stations <- renderText({
    format_metric_values(reported_sum(filtered_data()$Charging_Stations), "Charging_Stations")
  })
  output$coverage_note <- renderText({
    data <- filtered_data()
    paste0("January ", input$year_filter, " | Infrastructure reported for ",
           sum(!is.na(data$Charging_Ports)), " of ", nrow(data),
           " selected counties. Missing observations are not treated as zero.")
  })
  
  output$vb_map_counties <- renderText(nrow(filtered_map_sf()))
  output$vb_map_metric_title <- renderText({
    paste("Median", get_metric_label(input$map_metric))
  })
  output$vb_map_median <- renderText({
    req(input$map_metric)
    vals <- st_drop_geometry(filtered_map_sf())[[input$map_metric]]
    format_metric_values(median(vals, na.rm = TRUE), input$map_metric)
  })
  
  # Initialize map once; update polygons without resetting zoom during animation.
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
    pal <- colorNumeric("Purples", domain = domain, na.color = "#eeeeee")
    popups <- sprintf(
      "<strong>%s County</strong><br/>January %s<br/>%s: %s<br/>EV Registrations: %s<br/>Charging Stations: %s<br/>Charging Ports: %s<br/>EVs per Port: %s<br/>Median Income (2024 ACS): %s",
      sf_obj$County, sf_obj$Year, metric_label, format_metric_values(vals, metric),
      format_metric_values(sf_obj$EV_Registrations, "EV_Registrations"),
      format_metric_values(sf_obj$Charging_Stations, "Charging_Stations"),
      format_metric_values(sf_obj$Charging_Ports, "Charging_Ports"),
      format_metric_values(sf_obj$EV_per_Port, "EV_per_Port"),
      format_metric_values(sf_obj$median_household_income, "median_household_income")
    )
    proxy %>%
      addPolygons(data = sf_obj, fillColor = pal(vals), weight = 1.5,
                  color = "#4A235A", fillOpacity = 0.8,
                  highlightOptions = highlightOptions(weight = 3, color = "#262626",
                                                      fillOpacity = 0.92, bringToFront = TRUE),
                  popup = popups,
                  label = paste0(sf_obj$County, ": ", format_metric_values(vals, metric))) %>%
      addLegend(pal = pal, values = c(domain, NA_real_), opacity = 0.85,
                title = metric_label, position = "bottomright", na.label = "Missing",
                labFormat = labelFormat(
                  prefix = if (metric == "median_household_income") "$" else "",
                  digits = if (metric == "EV_per_Port") 1 else 0))
  })
  
  output$map_top10_chart <- renderPlotly({
    metric <- input$map_metric
    req(metric)
    metric_label <- get_metric_label(metric)
    top_df <- st_drop_geometry(filtered_map_sf()) %>%
      mutate(metric_val = .data[[metric]]) %>%
      filter(!is.na(metric_val)) %>%
      arrange(desc(metric_val)) %>% slice_head(n = 10) %>%
      mutate(county_ord = factor(County, levels = rev(County)),
             hover_text = paste0(County, " County<br>", metric_label, ": ",
                                 format_metric_values(metric_val, metric)))
    validate(need(nrow(top_df) > 0, "No reported values for this selection."))
    p_top <- ggplot(top_df, aes(x = metric_val, y = county_ord, text = hover_text)) +
      geom_col(fill = "#551A8B") +
      scale_x_continuous(labels = metric_formatter(metric)) +
      labs(x = metric_label, y = NULL) +
      theme_minimal(base_family = "Quattrocento", base_size = 14)
    ggplotly(p_top, tooltip = "text") %>%
      plotly::layout(font = list(family = "Quattrocento", size = 12))
  })
  
  # Reuse the plot objects defined in the renamed chart scripts.
  output$chart_scatter_output <- renderPlotly({
    chart_scatter_interactive
  })
  output$chart_bubble_output <- renderPlotly({
    data <- filtered_data() %>% filter(!is.na(Charging_Stations))
    validate(need(nrow(data) > 0, "No reported charging stations for this selection."))
    p <- chart_bubble
    p$data <- data
    p <- p + labs(title = NULL, subtitle = NULL, caption = NULL)
    ggplotly(p, tooltip = "text")
  })
  output$chart_circular_output <- renderPlotly({
    data <- filtered_data()
    
    validate(
      need(nrow(data) > 0, "No counties match the filters.")
    )
    
    make_chart_circular(data, dashboard_data)
  })
  
  # For indexed comparisons, keep the same counties in every year.
  matched_history <- reactive({
    filtered_history() %>% group_by(County) %>%
      filter(n_distinct(Year) == n_distinct(dashboard_data$Year),
             all(!is.na(Charging_Ports)), all(!is.na(EV_Registrations))) %>%
      ungroup()
  })
  output$history_note <- renderText({
    if (identical(input$timeseries_metric, "indexed")) {
      paste0("Common coverage: ", n_distinct(matched_history()$County),
             " of ", n_distinct(filtered_history()$County), " selected counties.")
    } else {
      "Hover over each year to see how many counties contributed to the reported total."
    }
  })
  output$timeseries_output <- renderPlotly({
    metric <- input$timeseries_metric
    req(metric)
    if (metric == "indexed") {
      data <- matched_history()
      validate(need(nrow(data) > 0, "No selected counties have complete coverage across all years."))
      totals <- data %>% group_by(Year) %>%
        summarise(EVs = sum(EV_Registrations), Ports = sum(Charging_Ports), .groups = "drop") %>%
        arrange(Year)
      validate(need(totals$EVs[1] > 0 && totals$Ports[1] > 0, "A positive baseline is needed."))
      ts <- totals %>% mutate(EVs = 100 * EVs / first(EVs), Ports = 100 * Ports / first(Ports)) %>%
        tidyr::pivot_longer(c(EVs, Ports), names_to = "Series", values_to = "Index")
      p <- ggplot(ts, aes(Year, Index, color = Series, group = Series,
                          text = paste0("January ", Year, "<br>", Series, ": ", round(Index, 1)))) +
        geom_line(linewidth = 1.2) + geom_point(size = 2.5) +
        scale_color_manual(values = c(EVs = "#551A8B", Ports = "#C05C9B"),
                           labels = c(EVs = "EV Registrations", Ports = "Charging Ports")) +
        labs(x = "January snapshot", y = "Index (2022 = 100)", color = NULL)
    } else {
      data <- filtered_history()
      validate(need(nrow(data) > 0, "No counties match the filters."))
      y_label <- get_metric_label(metric)
      ts <- data %>% group_by(Year) %>%
        summarise(Value = reported_sum(.data[[metric]]),
                  Coverage = sum(!is.na(.data[[metric]])), Selected = n(), .groups = "drop") %>%
        arrange(Year)
      p <- ggplot(ts, aes(Year, Value, group = 1,
                          text = paste0("January ", Year, "<br>", y_label, ": ",
                                        format_metric_values(Value, metric), "<br>Reported: ",
                                        Coverage, " / ", Selected, " counties"))) +
        geom_line(color = "#551A8B", linewidth = 1.2) +
        geom_point(color = "#9A32CD", size = 2.5) +
        scale_y_continuous(labels = label_comma()) +
        labs(x = "January snapshot", y = y_label)
    }
    p <- p + scale_x_continuous(breaks = sort(unique(dashboard_data$Year))) +
      theme_minimal(base_family = "Quattrocento", base_size = 15)
    ggplotly(p, tooltip = "text") %>% plotly::layout(font = list(family = "Quattrocento", size = 13))
  })
  
  output$county_table <- renderDT({
    table <- filtered_data() %>% transmute(
      County, `EV Registrations` = EV_Registrations,
      `Charging Stations` = Charging_Stations, `Charging Ports` = Charging_Ports,
      `EVs per Port` = EV_per_Port, `Median Income (2024 ACS)` = median_household_income
    ) %>% arrange(County)
    datatable(table, rownames = FALSE,
              options = list(pageLength = 16, lengthChange = FALSE,
                             ordering = TRUE, searching = TRUE, scrollX = TRUE, dom = "ft")) %>%
      formatRound(c("EV Registrations", "Charging Stations", "Charging Ports"), digits = 0) %>%
      formatRound("EVs per Port", digits = 1) %>%
      formatCurrency("Median Income (2024 ACS)", digits = 0)
  }, server = FALSE)
}

shinyApp(ui = ui, server = server)
