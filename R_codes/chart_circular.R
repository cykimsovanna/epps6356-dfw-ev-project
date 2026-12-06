library(plotly)
library(dplyr)
library(tidyr)

source("R_codes/theme_settings.R")

# ============================================================
# Circular Area Chart:
make_chart_circular <- function(
    data, reference_data,
    county_selected = "Collin",
    county_comparison = "none") {
  
  ## Selecting variables
  metrics <- c(
    "ev_per_1000",
    "ports_per_1000",
    "median_household_income",
    "population_density",
    "multifamily_share",
    "dc_fast_share"
  )
  
  labels <- c(
    "EVs per 1,000 Residents",
    "Ports per 1,000 Residents",
    "Median Household Income",
    "Population Density",
    "Multifamily Housing Share",
    "DC Fast Port Share"
  )
  
  colors <- c(
    ev_colors_plotly[["primary"]],
    ev_colors_plotly[["secondary"]]
  )
  
  ## Selecting counties
  counties <- unique(c(county_selected, county_comparison))
  counties <- counties[counties != "none"]
  
  stopifnot(
    length(counties) > 0,
    !anyDuplicated(data$county),
    length(unique(data$year)) == 1
  )
  
  ## Calculating the percentage of DC fast charging ports
  data <- data %>%
    mutate(
      dc_fast_share = if_else(
        charging_ports > 0,
        100 * dc_fast_ports / charging_ports,
        NA_real_
      )
    )
  
  reference_data <- reference_data %>%
    mutate(
      dc_fast_share = if_else(
        charging_ports > 0,
        100 * dc_fast_ports / charging_ports,
        NA_real_
      )
    )
  
  maxima <- reference_data %>%
    summarise(across(all_of(metrics), ~ if (all(is.na(.x))) NA_real_ else max(.x, na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "metric", values_to = "reference_max")
  
  ## Preparing data for the selected counties
  chart_data <- data %>%
    filter(county %in% counties) %>%
    select(county, all_of(metrics)) %>%
    pivot_longer(all_of(metrics), names_to = "metric", values_to = "actual_value") %>%
    left_join(maxima, by = "metric") %>%
    mutate(
      metric_index = match(metric, metrics),
      metric_label = labels[metric_index],
      normalized_value = case_when(
        is.na(actual_value) | is.na(reference_max) ~ NA_real_,
        reference_max == 0 ~ 0,
        TRUE ~ 100 * actual_value / reference_max
      ),
      formatted_value = case_when(
        metric == "median_household_income" ~
          scales::dollar(actual_value, accuracy = 1),
        metric %in% c("multifamily_share", "dc_fast_share") ~
          paste0(round(actual_value, 2), "%"),
        metric == "population_density" ~
          paste0(scales::comma(actual_value, accuracy = 0.1), " per sq. mi."),
        TRUE ~ scales::comma(actual_value, accuracy = 0.001)
      ),
      hover = paste0(
        "<b>", county, " County</b><br>",
        metric_label, ": ", formatted_value,
        "<br>Normalized: ", round(normalized_value, 1), " / 100"
      )
    )
  
  ## Creating the circular area chart
  p <- plotly::plot_ly()
  for (i in seq_along(counties)) {
    d <- chart_data %>%
      filter(county == counties[i]) %>%
      arrange(metric_index)
    if (nrow(d) == 0) next
    complete_profile <- all(!is.na(d$normalized_value))

    ### Connecting the last point to the first point
    d <- bind_rows(d, slice_head(d, n = 1))
    p <- plotly::add_trace(
      p,
      type = "scatterpolar",
      mode = "lines+markers",
      inherit = FALSE,
      r = d$normalized_value,
      theta = d$metric_label,
      fill = if (complete_profile) "toself" else "none",
      fillcolor = grDevices::adjustcolor(colors[i], alpha.f = 0.2),
      connectgaps = FALSE,
      name = counties[i],
      line = list(
        color = colors[i],
        width = 2
      ),
      marker = list(
        color = colors[i],
        size = 6
      ),
      text = d$hover,
      hoverinfo = "text"
    )
  }
  
  ## Formatting the circular area chart
  p %>% plotly::layout(
    title = list(
      text = paste0(
        "County Profiles",
        "<br><sup>January ", unique(data$year), "</sup>"
      ),
      x = 0.5
    ),
    
    font = list(
      family = "Quattrocento",
      size = 13,
      color = ev_colors_plotly[["text"]]
    ),
    
    polar = list(
      angularaxis = list(
        type = "category",
        categoryorder = "array",
        categoryarray = labels,
        direction = "clockwise",
        rotation = 90,
        tickfont = list(size = 12),
        gridcolor = ev_colors_plotly[["grid"]]
      ),
      
      radialaxis = list(
        range = c(0, 100),
        tickvals = c(0, 25, 50, 75, 100),
        gridcolor = ev_colors_plotly[["grid"]]
      )
    ),
    
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.10,
      yanchor = "Top"
    ),
    
    margin = list(l = 120, r = 120, t = 85, b = 180),
    
    annotations = list(
      list(
        x = 0,
        y = 0,
        xref = "paper",
        yref = "paper",
        xanchor = "left",
        yanchor = "top",
        yshift = -110,
        align = "left",
        text = paste0(
          "Each metric is scaled to its maximum across all county-years.",
          "<br>Hover over each point to view actual values.",
          "<br>Sources: DFW Clean Cities, AFDC and U.S. Census Bureau."
        ),
        showarrow = FALSE,
        font = list(size = 11)
      )
    )
  ) %>%
    plotly::config(
      displaylogo = FALSE,
      responsive = TRUE
    )
}