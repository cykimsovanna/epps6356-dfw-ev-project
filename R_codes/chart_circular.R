# Interactive circular chart. Call from renderPlotly() in app.R.
# Reference maxima remain fixed across all county-years.
library(plotly)
library(dplyr)
library(tidyr)

make_chart_circular <- function(data, reference_data) {
  metrics <- c("EV_Registrations", "Charging_Stations", "Charging_Ports")
  labels <- c("EV Registrations", "Charging Stations", "Charging Ports")
  colors <- c("#551A8B", "#9A32CD", "#EE82EE")
  counties <- sort(unique(data$County))
  stopifnot(length(counties) > 0, !anyDuplicated(data$County),
            length(unique(data$Year)) == 1)
  
  slots <- length(metrics) + 2
  step <- 360 / (length(counties) * slots)
  inner <- 25
  
  maxima <- reference_data %>%
    summarise(across(all_of(metrics), ~ if (all(is.na(.x))) NA_real_ else max(.x, na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "metric", values_to = "reference_max")
  
  chart_data <- data %>%
    select(County, all_of(metrics)) %>%
    pivot_longer(all_of(metrics), names_to = "metric", values_to = "actual_value") %>%
    left_join(maxima, by = "metric") %>%
    mutate(
      metric_index = match(metric, metrics),
      theta = ((match(County, counties) - 1) * slots + metric_index - 0.5) * step,
      bar_height = case_when(
        is.na(actual_value) | is.na(reference_max) ~ NA_real_,
        reference_max == 0 ~ 0,
        TRUE ~ 100 * actual_value / reference_max
      ),
      hover = paste0("<b>", County, " County</b><br>",
                     labels[metric_index], ": ", scales::comma(actual_value),
                     "<br>Normalized: ", round(bar_height, 1), " / 100")
    )
  
  p <- plotly::plot_ly()
  for (i in seq_along(metrics)) {
    d <- chart_data %>% filter(metric == metrics[i], !is.na(bar_height), bar_height > 0)
    if (nrow(d) > 0) {
      p <- plotly::add_trace(p, type = "barpolar", inherit = FALSE,
                             r = d$bar_height, theta = d$theta, thetaunit = "degrees",
                             base = rep(inner, nrow(d)), width = rep(step * 0.9, nrow(d)),
                             name = labels[i], legendgroup = metrics[i],
                             marker = list(color = colors[i], line = list(color = "white", width = 0.5)),
                             text = d$hover, hoverinfo = "text")
    }
    # A small point makes reported zero values hoverable without inventing a bar.
    z <- chart_data %>% filter(metric == metrics[i], !is.na(bar_height), bar_height == 0)
    if (nrow(z) > 0) {
      p <- plotly::add_trace(p, type = "scatterpolar", mode = "markers", inherit = FALSE,
                             r = rep(inner, nrow(z)), theta = z$theta, thetaunit = "degrees",
                             marker = list(color = colors[i], size = 5, symbol = "circle-open"),
                             name = labels[i], legendgroup = metrics[i], showlegend = nrow(d) == 0,
                             text = z$hover, hoverinfo = "text")
    }
  }
  
  missing <- chart_data %>% filter(is.na(bar_height))
  if (nrow(missing) > 0) {
    p <- plotly::add_trace(p, type = "scatterpolar", mode = "markers", inherit = FALSE,
                           r = rep(inner + 3, nrow(missing)), theta = missing$theta, thetaunit = "degrees",
                           marker = list(color = "#777777", size = 7, symbol = "x"),
                           name = "Missing data",
                           text = paste0("<b>", missing$County, " County</b><br>",
                                         labels[missing$metric_index], ": Not reported"), hoverinfo = "text")
  }
  
  p %>% plotly::layout(
    title = list(text = paste0("EV Demand and Charging Infrastructure<br><sup>January ",
                               unique(data$Year), "; fixed 0–100 scale</sup>"), x = 0.5),
    font = list(family = "Quattrocento", size = 13),
    polar = list(
      barmode = "overlay",
      angularaxis = list(type = "linear", thetaunit = "degrees", direction = "clockwise",
                         rotation = 90, tickmode = "array",
                         tickvals = ((seq_along(counties) - 1) * slots + length(metrics)/2) * step,
                         ticktext = counties, tickfont = list(size = 12), showgrid = FALSE),
      radialaxis = list(range = c(0, inner + 110), tickmode = "array",
                        tickvals = inner + c(0, 25, 50, 75, 100),
                        ticktext = c("0", "25", "50", "75", "100"),
                        showticklabels = FALSE, ticks = "", showline = FALSE, gridcolor = "#e5e5e5")
    ),
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08),
    margin = list(l = 100, r = 100, t = 85, b = 125),
    annotations = list(list(x = 0.5, y = -0.18, xref = "paper", yref = "paper",
                            text = "Each metric is scaled to its maximum across all county-years.<br>Sources: DFWCC and AFDC.",
                            showarrow = FALSE, font = list(size = 11)))
  ) %>% plotly::config(displaylogo = FALSE, responsive = TRUE)
}
