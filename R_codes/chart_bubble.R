# Setting Up
library(dplyr)
library(ggplot2)
library(readr)

source("R_codes/theme_settings.R")

# ==============================================================================
# Creating Chart:
## Comparing growth in EV registrations and public charging ports
make_chart_bubble <- function(
    data, reference_data,
    start_year = 2022,
    view_mode = "focused",
    end_year = 2026,
    show_labels = FALSE,
    show_line = TRUE) {
  
  ## Preparing the data for the selected years
  start_year <- end_year - 1
  
  stopifnot(
    start_year %in% reference_data$year,
    end_year %in% reference_data$year,
    view_mode %in% c("focused", "full")
  )
  
  start_data <- data %>%
    filter(year == start_year) %>%
    select(county, ev_start = ev_registrations,
           ports_start = charging_ports)
  
  end_data <- data %>%
    filter(year == end_year) %>%
    select(county, ev_end = ev_registrations,
           ports_end = charging_ports)
  
  growth_data <- full_join(start_data, end_data, by = "county") %>%
    mutate(
      ev_growth = if_else(ev_start > 0,
                          100 * (ev_end - ev_start) / ev_start, NA_real_),
      ports_growth = if_else(ports_start > 0,
                             100 * (ports_end - ports_start) / ports_start,
                             NA_real_)
    )
  ### Missing data and zero starting values cannot yield percentage growth.
  chart_data <- growth_data %>%
    filter(is.finite(ev_growth), is.finite(ports_growth)) %>%
    arrange(desc(ev_end))
  
  excluded <- nrow(growth_data) - nrow(chart_data)
  
  ## Axis and bubble size scales
  ### Fixed axis limits across all years
  x_limits <- c(-25, 125)
  ### Y-axis limits depending on the selected viewing mode
  y_limits <- if (view_mode == "focused") {
    c(-60, 125)
  } else {
    c(-60, 1700)
  }
  
  ### Counting observations outside the displayed axis ranges
  outside_view <- sum(
    chart_data$ev_growth < x_limits[1] |
      chart_data$ev_growth > x_limits[2] |
      chart_data$ports_growth < y_limits[1] |
      chart_data$ports_growth > y_limits[2]
  )
  
  ### Range of the equal-growth reference line
  line_limits <- c(
    max(x_limits[1], y_limits[1]),
    min(x_limits[2], y_limits[2])
  )
  
  ### Bubble sizes use a fixed maximum across all county-years.
  reference_max <- max(reference_data$ev_registrations, na.rm = TRUE)
  size_reference <- if (is.finite(reference_max) && reference_max > 0) {
    2 * reference_max / 40^2
  } else {
    1
  }
  
  ## Preparing the tooltips
  chart_data <- chart_data %>%
    mutate(
      growth_gap = ev_growth - ports_growth,
      hover = paste0(
        "<b>", county, " County</b>",
        "<br>EV registrations: ", scales::comma(ev_start),
        " to ", scales::comma(ev_end),
        "<br>EV growth: ", scales::number(ev_growth, accuracy = 0.1), "%",
        "<br>Public charging ports: ", scales::comma(ports_start),
        " to ", scales::comma(ports_end),
        "<br>Port growth: ", scales::number(ports_growth, accuracy = 0.1), "%",
        "<br>EV growth minus port growth: ",
        scales::number(growth_gap, accuracy = 0.1), " percentage points"
      ),
      point_label = if (show_labels) county else ""
    )
  
  ## Creating the interactive bubble chart
  chart_bubble <- plotly::plot_ly()
  
  if (show_line) {
    chart_bubble <- chart_bubble %>%
      plotly::add_lines(
        x = line_limits,
        y = line_limits,
        line = list(color = ev_colors_plotly[["muted"]], dash = "dash", width = 1),
        name = "Equal growth",
        hoverinfo = "skip",
        inherit = FALSE
      )
  }
  
  if (nrow(chart_data) > 0) {
    chart_bubble <- chart_bubble %>%
      plotly::add_trace(
        type = "scatter",
        mode = "markers+text",
        x = chart_data$ev_growth,
        y = chart_data$ports_growth,
        text = chart_data$point_label,
        textposition = "top center",
        textfont = list(size = 11),
        hovertext = chart_data$hover,
        hoverinfo = "text",
        marker = list(
          color = ev_colors_plotly[["primary"]],
          opacity = 0.65,
          size = chart_data$ev_end,
          sizemode = "area",
          sizeref = size_reference,
          sizemin = 4,
          line = list(color = "white", width = 0.6)
        ),
        name = "Counties",
        showlegend = FALSE,
        inherit = FALSE
      )
  }
  
  ## Chart title and notes
  chart_notes <- paste0(
    "Bubble size represents EV registrations in ", end_year, ".",
    if (show_line) "<br>Above the diagonal, charging ports grew faster than EV registrations." else "",
    if (excluded > 0) paste0("<br>", excluded,
                             " counties excluded due to missing data or zero initial values.") else "",
    if (outside_view > 0) paste0("<br>", outside_view,
                                 " counties outside the current viewing range.") else "",
    "<br>Sources: DFW Clean Cities and AFDC."
  )
  
  chart_annotations <- list(list(
    x = 0, y = 0, yshift = -75, yanchor = "top", xref = "paper", yref = "paper",
    text = chart_notes, showarrow = FALSE,
    xanchor = "left", align = "left", font = list(size = 11)
  ))
  
  if (nrow(chart_data) == 0) {
    chart_annotations <- c(chart_annotations, list(list(
      x = 0.5, y = 0.5, xref = "paper", yref = "paper",
      text = "No comparable county data for the selected years.",
      showarrow = FALSE
    )))
  }
  
  chart_bubble %>%
    plotly::layout(
      title = list(text = paste0(
        "Annual Growth in EV Registrations and Public Charging Ports",
        "<br><sup>Jan. ", start_year, " to Jan. ", end_year,
        ", ", nrow(chart_data), " comparable counties</sup>"
      ), x = 0.5),
      font = list(family = "Quattrocento", size = 13,
                  color = ev_colors_plotly[["text"]]),
      xaxis = list(
        title = "EV registration growth (%)",
        range = x_limits,
        ticksuffix = "%",
        tickformat = ",.0f",
        gridcolor = ev_colors_plotly[["grid"]],
        zeroline = TRUE
      ),
      yaxis = list(
        title = "Public charging port growth (%)",
        range = y_limits,
        ticksuffix = "%",
        tickformat = ",.0f",
        gridcolor = ev_colors_plotly[["grid"]],
        zeroline = TRUE
      ),
      plot_bgcolor = "white", paper_bgcolor = "white",
      hovermode = "closest", showlegend = FALSE,
      margin = list(l = 90, r = 35, t = 85, b = 145),
      annotations = chart_annotations
    ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

# ==============================================================================
# UI
panel_bubble <- function() {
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
  )
}

# ==============================================================================
# Server
setup_bubble <- function(input, output, filtered_history, dashboard_data) {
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
}