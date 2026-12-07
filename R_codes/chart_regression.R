source("R_codes/theme_settings.R")

# Setting up functions
regression_variables <- c(
  "EV Registrations" = "ev_registrations",
  "Public Charging Ports" = "charging_ports",
  "Public Charging Stations" = "charging_stations",
  "EVs per 1,000 Residents" = "ev_per_1000",
  "Ports per 1,000 Residents" = "ports_per_1000",
  "EVs per Port" = "ev_per_port",
  "Population" = "population",
  "Median Household Income" = "median_household_income",
  "Population Density" = "population_density",
  "Homeownership Rate" = "homeownership_rate",
  "Multifamily Housing Share" = "multifamily_share"
)

regression_models <- c(
  "Cross-sectional OLS" = "cross",
  "Pooled OLS" = "pooling",
  "County Fixed Effects" = "within",
  "County Random Effects" = "random"
)

regression_label <- function(term) {
  label <- names(regression_variables)[match(term, regression_variables)]
  label[is.na(label)] <- term[is.na(label)]
  sub("^factor\\(year\\)", "Year ", label)
}

fit_regression <- function(data, dependent, predictors, specification,
                           year_effects = TRUE, robust = TRUE, tests = character(0)) {
  predictors <- unique(predictors)
  if (!length(predictors)) stop("Select at least one explanatory variable.")
  if (dependent %in% predictors) stop("The dependent variable cannot also be a predictor.")
  if (!all(c(dependent, predictors) %in% regression_variables) ||
      !specification %in% regression_models) stop("Invalid model specification.")
  
  ## Common estimation sample
  variables <- c(dependent, predictors)
  model_data <- as.data.frame(data[, unique(c("county", "year", variables))])
  valid <- Reduce(`&`, lapply(model_data[variables], is.finite))
  model_data <- model_data[valid, , drop = FALSE]
  n_counties <- length(unique(model_data$county))
  years <- sort(unique(model_data$year))
  panel <- specification != "cross"
  if (nrow(model_data) <= length(predictors) + 1L) stop("Insufficient complete observations.")
  if (panel && (length(years) < 2 || n_counties < 2)) stop("Panel models require multiple years and counties.")
  if (panel && robust && n_counties < 3) stop("County-clustered errors require at least three counties.")
  if (length(unique(model_data[[dependent]])) < 2) stop("The dependent variable has no variation.")
  if (!panel && length(years) != 1) stop("Cross-sectional OLS requires one year.")
  if (anyDuplicated(model_data[c("county", "year")])) stop("Duplicate county-year observations.")
  
  terms <- c(predictors, if (panel && year_effects) "factor(year)")
  formula <- reformulate(terms, response = dependent)
  
  ## Estimation
  fit_panel <- function(method) {
    plm::plm(formula, data = model_data, index = c("county", "year"),
             model = method, effect = "individual", random.method = "walhus")
  }
  model <- if (panel) fit_panel(specification) else lm(formula, data = model_data)
  if (df.residual(model) <= 0 || any(!is.finite(coef(model)))) {
    stop("Model has insufficient residual degrees of freedom or collinear predictors.")
  }
  
  ## Standard errors and confidence intervals
  covariance <- if (!robust) {
    vcov(model)
  } else if (panel) {
    plm::vcovHC(model, method = "arellano", type = "HC1", cluster = "group")
  } else {
    sandwich::vcovHC(model, type = "HC3")
  }
  test_df <- if (panel && robust) n_counties - 1 else if (specification == "random") Inf else df.residual(model)
  estimates <- lmtest::coeftest(model, vcov. = covariance, df = test_df)
  critical <- qt(0.975, df = test_df)
  coefficients <- data.frame(
    Term = rownames(estimates), Estimate = estimates[, 1], SE = estimates[, 2],
    p_value = estimates[, 4], row.names = NULL
  )
  if (any(!is.finite(coefficients$SE))) stop("Standard errors could not be estimated for this model.")
  coefficients$Lower <- coefficients$Estimate - critical * coefficients$SE
  coefficients$Upper <- coefficients$Estimate + critical * coefficients$SE
  omitted <- setdiff(predictors, coefficients$Term)
  
  ## Specification tests (conventional, not cluster-robust)
  run_test <- function(test) {
    tryCatch({
      result <- switch(test,
                       bp = lmtest::bptest(model),
                       f = plm::pFtest(fit_panel("within"), fit_panel("pooling")),
                       lm = plm::plmtest(fit_panel("pooling"), effect = "individual", type = "bp"),
                       hausman = plm::phtest(fit_panel("within"), fit_panel("random"))
      )
      data.frame(Test = unname(test_labels[test]),
                 Statistic = signif(unname(result$statistic)[1], 4),
                 `p-value` = signif(result$p.value, 4),
                 Status = if (is.finite(result$p.value)) "" else "Unavailable",
                 check.names = FALSE)
    }, error = function(e) {
      data.frame(Test = unname(test_labels[test]), Statistic = NA_real_,
                 `p-value` = NA_real_, Status = conditionMessage(e), check.names = FALSE)
    })
  }
  test_labels <- c(bp = "Breusch-Pagan heteroskedasticity", f = "FE vs. pooled F-test",
                   lm = "Random effects LM test", hausman = "Hausman test")
  tests <- intersect(tests, if (panel) c("f", "lm", "hausman") else "bp")
  diagnostics <- if (length(tests)) do.call(rbind, lapply(tests, run_test)) else NULL
  
  ## Model summary
  r_squared <- tryCatch({
    s <- summary(model)
    if (panel) unname(s$r.squared[1]) else s$r.squared
  }, error = function(e) NA_real_)
  se_label <- if (!robust) "Conventional" else if (panel) "County-clustered HC1" else "HC3 robust"
  list(model = model, coefficients = coefficients, diagnostics = diagnostics,
       dependent = dependent, predictors = predictors, specification = specification,
       formula = paste(deparse(formula, width.cutoff = 500), collapse = " "),
       model_data = model_data, n_counties = n_counties, years = years,
       se_label = se_label, omitted = omitted, r_squared = r_squared)
}

# ==============================================================================
# Coefficients
make_chart_regression <- function(result) {
  chart_data <- result$coefficients
  chart_data <- chart_data[chart_data$Term %in% result$predictors, , drop = FALSE]
  shiny::validate(shiny::need(nrow(chart_data) > 0, "No estimable explanatory coefficients."))
  
  ## Effects per one sample standard deviation of each predictor
  scale <- vapply(chart_data$Term, function(x) sd(result$model_data[[x]]), numeric(1))
  chart_data$effect <- chart_data$Estimate * scale
  chart_data$lower <- chart_data$Lower * scale
  chart_data$upper <- chart_data$Upper * scale
  chart_data$label <- regression_label(chart_data$Term)
  hover <- paste0(chart_data$label, "<br>Effect per 1 SD: ", signif(chart_data$effect, 4),
                  "<br>95% CI: [", signif(chart_data$lower, 4), ", ",
                  signif(chart_data$upper, 4), "]<br>p-value: ", signif(chart_data$p_value, 4))
  
  plotly::plot_ly(
    x = chart_data$effect, y = chart_data$label, type = "scatter", mode = "markers",
    marker = list(color = ev_colors_plotly[["primary"]], size = 10),
    error_x = list(type = "data", symmetric = FALSE, array = chart_data$upper - chart_data$effect,
                   arrayminus = chart_data$effect - chart_data$lower,
                   color = ev_colors_plotly[["primary"]], thickness = 1.5),
    text = hover, hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(text = "Regression Coefficients", x = 0.5),
      font = list(family = "Quattrocento", size = 13),
      xaxis = list(title = paste("Change in", regression_label(result$dependent), "per 1 SD of predictor"),
                   zeroline = TRUE, zerolinecolor = ev_colors_plotly[["muted"]]),
      yaxis = list(title = "", automargin = TRUE, autorange = "reversed"),
      margin = list(l = 190, r = 35, t = 65, b = 80),
      showlegend = FALSE
    ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

# ==============================================================================
# UI

regression_panel <- function() {
  bslib::nav_panel(
    title = "Regression Analysis",
    p("Cross-sectional models use the selected year; panel models use all five available years for the selected counties.",
      class = "chart-caption"),
    bslib::layout_columns(
      fill = FALSE, col_widths = c(6, 6),
      shiny::selectInput("reg_y", "Dependent variable:", regression_variables, selected = "ports_per_1000"),
      shiny::selectInput("reg_model", "Model specification:", regression_models, selected = "random")
    ),
    shiny::selectizeInput(
      "reg_x", "Explanatory variables:", regression_variables[regression_variables != "ports_per_1000"],
      selected = c("ev_per_1000", "median_household_income", "population_density",
                   "homeownership_rate", "multifamily_share"),
      multiple = TRUE, options = list(plugins = list("remove_button")), width = "100%"
    ),
    bslib::layout_columns(
      fill = FALSE, col_widths = c(4, 4, 4),
      shiny::conditionalPanel("input.reg_model != 'cross'", shiny::checkboxInput("reg_year", "Year effects", TRUE)),
      shiny::checkboxInput("reg_robust", "Robust standard errors", TRUE),
      shiny::actionButton("reg_run", "Run Regression", class = "btn-primary")
    ),
    shiny::conditionalPanel(
      "input.reg_model == 'cross'",
      shiny::checkboxGroupInput("reg_cross_tests", "Specification tests:",
                                choices = c("Breusch-Pagan heteroskedasticity" = "bp"), inline = TRUE)
    ),
    shiny::conditionalPanel(
      "input.reg_model != 'cross'",
      shiny::checkboxGroupInput("reg_panel_tests", "Specification tests:",
                                choices = c("F-test" = "f", "Breusch-Pagan LM" = "lm", "Hausman" = "hausman"),
                                inline = TRUE)
    ),
    shiny::hr(),
    shiny::textOutput("reg_summary"),
    shiny::textOutput("reg_formula"),
    plotly::plotlyOutput("reg_plot", height = "440px"),
    p("Effects and 95% confidence intervals are scaled to one sample standard deviation of each predictor. The table reports coefficients in original units.",
      class = "chart-caption"),
    shiny::tableOutput("reg_table"),
    shiny::textOutput("reg_omitted"),
    shiny::uiOutput("reg_diagnostics_heading"),
    shiny::tableOutput("reg_diagnostics"),
    p("Exploratory associations, not causal estimates. Inference is limited by the small county sample; specification tests use conventional assumptions.",
      class = "chart-caption"),
    p("Sources: DFW Clean Cities, AFDC and U.S. Census Bureau.", class = "chart-caption")
  )
}

# ==============================================================================
# Server
setup_regression <- function(input, output, session, filtered_data, filtered_history) {
  shiny::observeEvent(input$reg_y, {
    shiny::updateSelectizeInput(
      session, "reg_x", choices = regression_variables[regression_variables != input$reg_y],
      selected = setdiff(input$reg_x, input$reg_y)
    )
  }, ignoreInit = TRUE)
  
  result <- shiny::eventReactive(input$reg_run, {
    data <- if (input$reg_model == "cross") filtered_data() else filtered_history()
    tests <- if (input$reg_model == "cross") input$reg_cross_tests else input$reg_panel_tests
    tryCatch(
      fit_regression(data, input$reg_y, input$reg_x, input$reg_model,
                     year_effects = isTRUE(input$reg_year), robust = isTRUE(input$reg_robust), tests = tests),
      error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
    )
  })
  
  output$reg_summary <- shiny::renderText({
    r <- result()
    period <- paste(range(r$years), collapse = "–")
    if (length(r$years) == 1) period <- as.character(r$years)
    r2 <- if (is.finite(r$r_squared)) sprintf("%.3f", r$r_squared) else "N/A"
    r2_label <- if (r$specification == "within") "within R-squared" else if (r$specification == "random") "RE transformed R-squared" else "R-squared"
    paste0(names(regression_models)[match(r$specification, regression_models)], ", ", period,
           ", ", nrow(r$model_data), " observations, ", r$n_counties, " counties, ",
           r2_label, " = ", r2, ", ", r$se_label, " SEs")
  })
  output$reg_formula <- shiny::renderText(result()$formula)
  output$reg_plot <- plotly::renderPlotly(make_chart_regression(result()))
  output$reg_table <- shiny::renderTable({
    d <- result()$coefficients
    data.frame(Variable = regression_label(d$Term), Estimate = formatC(d$Estimate, digits = 4, format = "g"),
               SE = formatC(d$SE, digits = 4, format = "g"),
               `p-value` = formatC(d$p_value, digits = 4, format = "g"),
               `CI lower` = formatC(d$Lower, digits = 4, format = "g"),
               `CI upper` = formatC(d$Upper, digits = 4, format = "g"), check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  output$reg_omitted <- shiny::renderText({
    omitted <- result()$omitted
    if (length(omitted)) paste("Not estimated (time-invariant or collinear):", paste(regression_label(omitted), collapse = ", ")) else ""
  })
  output$reg_diagnostics_heading <- shiny::renderUI({
    if (!is.null(result()$diagnostics)) shiny::h4("Specification Tests")
  })
  output$reg_diagnostics <- shiny::renderTable(result()$diagnostics, digits = 4, striped = TRUE)
}
