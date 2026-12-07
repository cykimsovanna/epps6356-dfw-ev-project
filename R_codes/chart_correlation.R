source("R_codes/theme_settings.R")

# Setting up functions
correlation_variables <- c(
  "EVs per 1,000 Residents" = "ev_per_1000",
  "Ports per 1,000 Residents" = "ports_per_1000",
  "EVs per Port" = "ev_per_port",
  "Median Household Income" = "median_household_income",
  "Population Density" = "population_density",
  "Homeownership Rate" = "homeownership_rate",
  "Multifamily Housing Share" = "multifamily_share"
)

calculate_correlation <- function(data) {
  correlation_data <- as.matrix(data[, unname(correlation_variables)])
  correlation_data[!is.finite(correlation_data)] <- NA_real_
  sample_matrix <- crossprod(!is.na(correlation_data))
  variable_labels <- names(correlation_variables)
  n_variables <- length(correlation_variables)
  correlation_matrix <- matrix(
    NA_real_, nrow = n_variables, ncol = n_variables,
    dimnames = list(variable_labels, variable_labels)
  )
  for (i in seq_len(n_variables)) {
    for (j in seq_len(n_variables)) {
      valid <- complete.cases(correlation_data[, c(i, j)])
      x <- correlation_data[valid, i]
      y <- correlation_data[valid, j]
      
      if (sample_matrix[i, j] >= 3 &&
          length(unique(x)) > 1 &&
          length(unique(y)) > 1) {
        correlation_matrix[i, j] <- cor(x, y, method = "pearson")
      }
    }
  }
  return(correlation_matrix)
}

# Creating the heatmap
make_chart_correlation <- function(data) {
  correlation_matrix <- calculate_correlation(data)
  correlation_data <- as.matrix(data[, unname(correlation_variables)])
  sample_matrix <- crossprod(is.finite(correlation_data))
  sample_text <- matrix(
    as.character(sample_matrix),
    nrow = nrow(sample_matrix),
    ncol = ncol(sample_matrix)
  )
  correlation_colors <- vapply(
    c("darkorange3", "white", "darkorchid4"),
    function(color) rgb(t(col2rgb(color)), maxColorValue = 255),
    character(1)
  )
  
  p <- plotly::plot_ly(
    x = colnames(correlation_matrix),
    y = rownames(correlation_matrix),
    z = correlation_matrix,
    text = sample_text,
    type = "heatmap",
    zmin = -1, zmax = 1,
    colorscale = list(
      c(0, correlation_colors[1]),
      c(0.5, correlation_colors[2]),
      c(1, correlation_colors[3])
    ),
    texttemplate = "%{z:.2f}",
    xgap = 2, ygap = 2,
    hovertemplate = paste0(
      "%{y}<br>%{x}<br><br>",
      "Correlation coefficient: %{z:.3f}<br>",
      "Observations: %{text}",
      "<extra></extra>"
    ),
    colorbar = list(
      title = "Correlation",
      tickvals = seq(-1, 1, 0.5),
      len = 0.85,
      thickness = 20,
      y = 0.5,
      yanchor = "middle"
    )
  )
  
  p <- p %>%
    plotly::layout(
      title = list(
        text = paste0(
          "Correlation Matrix",
          "<br><sup>Jan. ", unique(data$year), "</sup>"
        ),
        x = 0.5
      ),
      font = list(
        family = "Quattrocento", 
        color = ev_colors_plotly[["text"]], 
        size = 13
        ),
      xaxis = list(
        title = "",
        tickangle = -45,
        automargin = TRUE,
        constrain = "domain",
        showgrid = FALSE
      ),
      yaxis = list(
        title = "",
        autorange = "reversed",
        automargin = TRUE,
        scaleanchor = "x",
        scaleratio = 1,
        constrain = "domain",
        showgrid = FALSE
      ),
      margin = list(l = 180, r = 80, t = 85, b = 150)
    ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
  
  return(p)
}