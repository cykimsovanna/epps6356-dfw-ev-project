# Setting Up
library(dplyr)
library(plotly)
library(scales)

source("R_codes/theme_settings.R")

# ==============================================================================
# Preparing Chart:

## Variables available for the scatterplot
scatter_variables <- c(
  "EV registrations" = "ev_registrations",
  "Public charging stations" = "charging_stations",
  "Public charging ports" = "charging_ports",
  "Level 1 charging ports" = "level1_ports",
  "Level 2 charging ports" = "level2_ports",
  "DC fast charging ports" = "dc_fast_ports",
  "EVs per 1,000 residents" = "ev_per_1000",
  "Ports per 1,000 residents" = "ports_per_1000",
  "EVs per public charging port" = "ev_per_port",
  "Median household income (2024 USD)" = "median_household_income",
  "Population" = "population",
  "Population density (people per sq. mi.)" = "population_density",
  "Homeownership rate" = "homeownership_rate",
  "Multifamily housing share" = "multifamily_share"
)

scatter_size_variables <- c(
  "None" = "none",
  "Population" = "population",
  "EV registrations" = "ev_registrations",
  "Public charging ports" = "charging_ports"
)

## Formatting the selected variables
scatter_label <- function(variable) {
  names(scatter_variables)[match(variable, scatter_variables)]
}

scatter_format <- function(values, variable) {
  if (variable == "median_household_income") {
    scales::dollar(values, accuracy = 1)
  } else if (variable %in% c("homeownership_rate", "multifamily_share")) {
    scales::number(values, accuracy = 0.1, suffix = "%", big.mark = ",")
  } else if (variable == "ports_per_1000") {
    scales::number(values, accuracy = 0.001, big.mark = ",")
  } else if (variable %in% c("ev_per_1000", "ev_per_port", "population_density")) {
    scales::number(values, accuracy = 0.01, big.mark = ",")
  } else {
    scales::comma(values, accuracy = 1)
  }
}

## Keeping the axis ranges fixed across all years and county selections
scatter_axis <- function(reference_data, variable) {
  values <- reference_data[[variable]]
  values <- values[is.finite(values)]
  limits <- if (length(values) > 0) range(values) else c(0, 1)
  
  ### Income and housing rates do not need to start at zero.
  if (!variable %in% c("median_household_income", "homeownership_rate",
                       "multifamily_share")) {
    limits[1] <- 0
  }
  
  padding <- 0.08 * diff(limits)
  if (padding == 0) padding <- 0.08 * max(abs(limits), 1)
  
  list(
    title = scatter_label(variable),
    range = c(max(0, limits[1] - padding), limits[2] + padding),
    tickformat = if (variable == "ports_per_1000") ",.3f" else if (
      variable %in% c("ev_per_1000", "ev_per_port", "population_density",
                      "homeownership_rate", "multifamily_share")
    ) ",.1f" else ",.0f",
    tickprefix = if (variable == "median_household_income") "$" else "",
    ticksuffix = if (variable %in% c("homeownership_rate", "multifamily_share")) "%" else "",
    gridcolor = "#e5e5e5",
    zeroline = FALSE
  )
}

# ==============================================================================
# Creating Chart:

## Interactive scatterplot and bubble chart
make_chart_scatter <- function(
    data, reference_data,
    x_variable = "ev_per_1000",
    y_variable = "ports_per_1000",
    size_variable = "none",
    show_fit = TRUE,
    show_ci = FALSE,
    show_labels = FALSE,
    highlight_county = "none") {
  
  ## Preparing the selected data
  stopifnot(
    x_variable %in% scatter_variables,
    y_variable %in% scatter_variables,
    size_variable %in% scatter_size_variables,
    length(unique(data$year)) <= 1,
    anyDuplicated(data$county) == 0
  )
  
  chart_data <- data %>%
    transmute(
      county,
      x_value = .data[[x_variable]],
      y_value = .data[[y_variable]],
      size_value = if (size_variable == "none") 1 else .data[[size_variable]]
    ) %>%
    filter(is.finite(x_value), is.finite(y_value), is.finite(size_value)) %>%
    arrange(desc(size_value))
  
  chart_year <- if (nrow(data) > 0) unique(data$year) else ""
  observations <- nrow(chart_data)
  excluded <- nrow(data) - observations
  
  ## Correlation and simple linear regression
  correlation <- NA_real_
  if (observations >= 2 && n_distinct(chart_data$x_value) > 1 &&
      n_distinct(chart_data$y_value) > 1) {
    correlation <- cor(chart_data$x_value, chart_data$y_value)
  }
  
  chart_scatter <- plotly::plot_ly()
  
  ### Fitted line and 95% confidence interval
  if ((show_fit || show_ci) && observations >= 2 &&
      n_distinct(chart_data$x_value) > 1) {
    
    model_fit <- lm(y_value ~ x_value, data = chart_data)
    fit_data <- data.frame(x_value = seq(
      min(chart_data$x_value), max(chart_data$x_value), length.out = 100
    ))
    fit_data$fit <- predict(model_fit, newdata = fit_data)
    
    if (show_ci && df.residual(model_fit) > 0) {
      fit_interval <- predict(model_fit, newdata = fit_data,
                              interval = "confidence", level = 0.95)
      chart_scatter <- chart_scatter %>%
        plotly::add_ribbons(
          x = fit_data$x_value, ymin = fit_interval[, "lwr"],
          ymax = fit_interval[, "upr"],
          fillcolor = "rgba(154,50,205,0.16)",
          line = list(color = "transparent"),
          name = "95% confidence interval", hoverinfo = "skip",
          showlegend = FALSE, inherit = FALSE
        )
    }
    
    if (show_fit || show_ci) {
      chart_scatter <- chart_scatter %>%
        plotly::add_lines(
          x = fit_data$x_value, y = fit_data$fit,
          line = list(color = ev_colors_plotly[["secondary"]], dash = "dash", width = 2),
          name = "OLS fitted line", hoverinfo = "skip",
          showlegend = FALSE, inherit = FALSE
        )
    }
  }
  
  ## County points and tooltips
  if (observations > 0) {
    chart_data <- chart_data %>%
      mutate(
        highlighted = county %in% highlight_county,
        point_label = if_else(show_labels | highlighted, county, ""),
        hover = paste0(
          "<b>", county, " County</b>",
          "<br>", scatter_label(x_variable), ": ", scatter_format(x_value, x_variable),
          "<br>", scatter_label(y_variable), ": ", scatter_format(y_value, y_variable)
        )
      )
    
    ### Uniform point size or bubble area proportional to the selected variable
    marker_settings <- list(
      color = ifelse(chart_data$highlighted, "#C58B36", ev_colors_plotly[["primary"]]),
      size = 9,
      opacity = 0.8,
      line = list(color = "#ffffff", width = 0.6)
    )
    
    if (size_variable != "none") {
      reference_sizes <- reference_data[[size_variable]]
      reference_sizes <- reference_sizes[is.finite(reference_sizes)]
      reference_max <- if (length(reference_sizes) > 0) max(reference_sizes) else 0
      
      marker_settings$size <- if (reference_max > 0) chart_data$size_value else 4
      marker_settings$sizemode <- "area"
      marker_settings$sizeref <- if (reference_max > 0) 2 * reference_max / 36^2 else 1
      marker_settings$sizemin <- 4
      marker_settings$opacity <- 0.6
      
      chart_data$hover <- paste0(
        chart_data$hover, "<br>",
        switch(size_variable,
               population = "Population",
               ev_registrations = "No. of EV registrations",
               charging_ports = "No. of public charging ports"),
        ": ", scatter_format(chart_data$size_value, size_variable)
      )
    }
    
    chart_scatter <- chart_scatter %>%
      plotly::add_trace(
        type = "scatter", mode = "markers+text",
        x = chart_data$x_value, y = chart_data$y_value,
        text = chart_data$point_label, textposition = "top center",
        textfont = list(size = 10), hovertext = chart_data$hover,
        hoverinfo = "text", marker = marker_settings,
        showlegend = FALSE, inherit = FALSE
      )
  } else {
    chart_scatter <- plotly::plot_ly(
      x = numeric(0), y = numeric(0), type = "scatter", mode = "markers"
    )
  }
  
  ## Chart title, statistical summary and layout
  statistics <- paste0(
    "Jan. ", chart_year, ", ", observations, " counties observed",
    ", r = ", if (is.na(correlation)) "N/A" else sprintf("%.3f", correlation),
    ", R² = ", if (is.na(correlation)) "N/A" else sprintf("%.3f", correlation^2)
  )
  
  chart_notes <- paste0(
    if (excluded > 0) paste0(excluded, " counties excluded due to missing data.<br>") else "",
    "Income and housing estimates from the 2020–2024 ACS.",
    "<br>Sources: DFW Clean Cities, AFDC and U.S. Census Bureau."
  )
  
  chart_annotations <- list(list(
    x = 0, y = -0.24, xref = "paper", yref = "paper",
    text = chart_notes, showarrow = FALSE, xanchor = "left",
    align = "left", font = list(size = 10)
  ))
  
  if (observations == 0) {
    chart_annotations <- c(chart_annotations, list(list(
      x = 0.5, y = 0.5, xref = "paper", yref = "paper",
      text = "No available data for the selected variables and counties.",
      showarrow = FALSE
    )))
  }
  
  chart_scatter %>%
    plotly::layout(
      title = list(
        text = paste0(
          scatter_label(y_variable), " vs. ",
          scatter_label(x_variable),
          "<br><sup>", statistics, "</sup>"
        ),
        x = 0.5
      ),
      font = list(family = "Quattrocento", size = 13),
      xaxis = scatter_axis(reference_data, x_variable),
      yaxis = scatter_axis(reference_data, y_variable),
      plot_bgcolor = "white", paper_bgcolor = "white",
      hovermode = "closest", showlegend = FALSE,
      margin = list(l = 85, r = 35, t = 85, b = 145),
      annotations = chart_annotations
    ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

# ==============================================================================
# UI
panel_scatter <- function() {
  nav_panel(
    title = "Bivariate Charts",
    layout_columns(
      fill = FALSE, col_widths = c(4, 4, 4),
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
      selectInput(
        "scatter_size", "Point size:",
        choices = scatter_size_variables,
        selected = "none"
      )
    ),
    layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      checkboxInput("scatter_fit", "Fitted regression line", TRUE),
      checkboxInput("scatter_ci", "95% confidence interval", FALSE),
      checkboxInput("scatter_labels", "Show county labels", FALSE),
    ),
    plotlyOutput("chart_scatter_output", height = "600px")
  )
}

# ==============================================================================
# Server
setup_scatter <- function(input, output, filtered_data, dashboard_data) {
  output$chart_scatter_output <- renderPlotly({
    req(input$scatter_x, input$scatter_y, input$scatter_size)
    
    make_chart_scatter(
      data = filtered_data(),
      reference_data = dashboard_data,
      x_variable = input$scatter_x,
      y_variable = input$scatter_y,
      size_variable = input$scatter_size,
      show_fit = input$scatter_fit,
      show_ci = input$scatter_ci,
      show_labels = input$scatter_labels,
      highlight_county = "none"
    )
  })
}