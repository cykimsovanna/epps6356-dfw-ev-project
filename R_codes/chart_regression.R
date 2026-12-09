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

## Variance inflation factors
calculate_vif <- function(model, predictors) {
  x <- model.matrix(model)
  x <- x[, intersect(colnames(x), names(coef(model))), drop = FALSE]
  
  ## Account for the intercept, if present
  if ("(Intercept)" %in% colnames(x)) {
    intercept <- x[, "(Intercept)", drop = FALSE]
    x <- x[, colnames(x) != "(Intercept)", drop = FALSE]
    x <- qr.resid(qr(intercept), x)
  }
  
  predictors <- intersect(predictors, colnames(x))
  if (!length(predictors)) return(NULL)
  
  ## Standardize column magnitudes
  x <- sweep(x, 2, sqrt(colSums(x^2)), "/")
  
  vif <- vapply(predictors, function(variable) {
    y <- x[, variable]
    others <- x[, colnames(x) != variable, drop = FALSE]
    
    if (ncol(others) == 0) return(1)
    
    residuals <- lm.fit(others, y)$residuals
    sum(y^2) / sum(residuals^2)
  }, numeric(1))
  
  data.frame(
    Variable = regression_label(predictors),
    VIF = round(unname(vif), 3),
    Tolerance = round(1 / unname(vif), 3)
  )
}

## Fitting regression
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
  if (!panel && nrow(model_data) <= length(predictors) + 1L) {
    stop(paste0(
      "Given your selection, there are only ", nrow(model_data),
      " observations, while there are ", length(predictors), " explanatory variables. ",
      "You cannot estimate the model when the degrees of freedom are ",
      nrow(model_data) - length(predictors) - 1L, ". ",
      "Try selecting more counties or fewer independent variables."
    ))
  }
  if (panel && (length(years) < 2 || n_counties < 2)) stop("Panel models require multiple years and counties.")
  if (panel && robust && n_counties < 3) stop("County-clustered errors require at least three counties.")
  if (length(unique(model_data[[dependent]])) < 2) stop("The dependent variable has no variation.")
  if (specification == "within" &&
      all(vapply(split(model_data[[dependent]], model_data$county),
                 function(x) length(unique(x)) < 2, logical(1)))) {
    stop("The dependent variable has no variation at all over time across your selected counties. Try selecting another dependent variable or estimator.")
  }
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
  if (df.residual(model) <= 0) {
    stop(paste0(
      "Given your selection, there are only ", nrow(model_data),
      " observations, while there are ", length(predictors), " explanatory variables. ",
      "You cannot estimate the model when the degrees of freedom are ",
      df.residual(model), ". ",
      "Try selecting more counties or fewer independent variables."
    ))
  }
  
  if (any(!is.finite(coef(model)))) {
    stop("Some coefficients could not be estimated.")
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
    Term = rownames(estimates),
    Estimate = estimates[, 1],
    SE = estimates[, 2],
    Statistic = estimates[, 3],
    p_value = estimates[, 4],
    row.names = NULL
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
      statistic <- unname(result$statistic)[1]
      valid_test <- is.finite(statistic) && is.finite(result$p.value)
      
      data.frame(
        Test = unname(test_labels[test]),
        Statistic = if (valid_test) signif(statistic, 4) else NA_real_,
        `p-value` = if (valid_test) result$p.value else NA_real_,
        Status = if (valid_test) "" else "Unavailable",
        check.names = FALSE
      )
      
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
  
  ## Coefficient estimates and confidence intervals
  chart_data$effect <- chart_data$Estimate
  chart_data$lower <- chart_data$Lower
  chart_data$upper <- chart_data$Upper
  chart_data$label <- regression_label(chart_data$Term)
  
  hover <- paste0(
    chart_data$label,
    "<br>Coefficient: ", signif(chart_data$effect, 4),
    "<br>95% CI: [", signif(chart_data$lower, 4), ", ",
    signif(chart_data$upper, 4), "]",
    "<br>p-value: ", signif(chart_data$p_value, 4)
  )
  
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
      xaxis = list(
        title = "Estimated Coefficient",
        rangemode = "tozero",
        zeroline = TRUE,
        zerolinecolor = ev_colors_plotly[["muted"]]
      ),
      yaxis = list(title = "", automargin = TRUE, autorange = "reversed"),
      margin = list(l = 190, r = 35, t = 65, b = 80),
      showlegend = FALSE
    ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

# ==============================================================================
# UI
regression_panel <- function() {
  ## Labels with information tooltips
  info_label <- function(label, description) {
    shiny::span(
      label, " ",
      bslib::tooltip(
        bsicons::bs_icon("info-circle", title = paste("About", label)),
        description
      )
    )
  }
  
  bslib::nav_panel(
    title = "Regressions",
    bslib::layout_columns(
      fill = FALSE, col_widths = c(8, 4),
      
      ## Left column: regression results
      shiny::div(
        class = "d-flex flex-column gap-3",
        
        bslib::card(
          fill = FALSE,
          bslib::card_header("Model Results"),
          shiny::uiOutput("reg_error"),
          shiny::uiOutput("reg_formula"),
          bslib::layout_columns(
            fill = FALSE, col_widths = c(8, 4),
            shiny::div(
              style = "overflow-x: auto;",
              shiny::tableOutput("reg_table")
            ),
            shiny::uiOutput("reg_summary")
          ),
          p(
            "Significance levels: *** 0.001, ** 0.01, * 0.05",
            class = "chart-caption"
          ),
          shiny::uiOutput("reg_omitted")
        ),
        
        bslib::card(
          fill = FALSE,
          bslib::card_header(shiny::textOutput("reg_diagnostics_heading")),
          shiny::uiOutput("reg_test_error"),
          shiny::tableOutput("reg_diagnostics"),
          shiny::uiOutput("reg_selection_guidance")
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Multicollinearity Diagnostics"),
          shiny::tableOutput("reg_vif"),
          shiny::uiOutput("reg_vif_guidance")
        )
      ),
      
      ## Right column: model controls
      shiny::div(
        class = "d-flex flex-column gap-3",
        
        ### Model formulation
        bslib::card(
          fill = FALSE,
          bslib::card_header("Model Formulation"),
          
          shiny::radioButtons(
            "reg_structure",
            info_label("Data structure", "Cross-sectional data use the selected year, while panel data use all available years."),
            choices = c(
              "Cross-sectional" = "cross",
              "Panel" = "panel"
            ),
            selected = "panel"
          ),
          
          shiny::selectInput(
            "reg_y",
            "Dependent variable",
            choices = regression_variables,
            selected = "ports_per_1000",
            width = "100%"
          ),
          
          shiny::selectizeInput(
            "reg_x",
            "Explanatory variables",
            choices = regression_variables[regression_variables != "ports_per_1000"],
            selected = c(
              "ev_per_1000",
              "median_household_income",
              "population_density",
              "homeownership_rate"
            ),
            multiple = TRUE,
            options = list(plugins = list("remove_button")),
            width = "100%"
          ),
          
          shiny::actionLink("reg_clear_x", "Clear All"),
          
          shiny::conditionalPanel(
            "input.reg_structure == 'panel'",
            shiny::checkboxInput(
              "reg_year",
              info_label("Year effects", "Year effects account for unobserved variables that may affect all counties in a given year, which may include any change to government EV policies, gas/electric and vehicle prices, or economic conditions."),
              TRUE
            )
          )
        ),
        
          ### Model selection
          shiny::conditionalPanel(
            "input.reg_structure == 'panel'",
            bslib::card(
              fill = FALSE,
              bslib::card_header("Model Selection"),
            shiny::checkboxGroupInput(
              "reg_panel_tests", label = NULL,
              choiceNames = list(
                info_label("F-test", "The F-test determines whether county fixed effects are necessary compared to pooled OLS. Fixed effects account for unobserved, time-invariant differences among counties by allowing each county to have its own intercept."),
                info_label("Breusch-Pagan LM", "The Breusch-Pagan LM test determines whether county random effects are necessary compared to pooled OLS. Random effects account for unobserved differences among counties by treating them as random components that are assumed to be uncorrelated with the explanatory variables."),
                info_label("Hausman", "The Hausman test helps determine which effect is more appropriate. If result is statistically significant, fixed effects would be the preferred option.")
              ),
              choiceValues = c("f", "lm", "hausman"),
              selected = c("f", "lm", "hausman")
            ),
            shiny::actionButton(
              "reg_test_run", "Run Specification Tests",
              class = "btn-primary", width = "100%"
            )
            )
          ),
          
          ### Model estimation
          bslib::card(
            fill = FALSE,
            bslib::card_header("Model Estimation"),
            
            shiny::conditionalPanel(
              "input.reg_structure == 'panel'",
              shiny::selectInput(
                "reg_model",
                "Estimator",
                choices = regression_models[regression_models != "cross"],
                selected = "pooling",
                width = "100%"
              )
            ),
            
            shiny::checkboxInput(
              "reg_robust",
              info_label("Robust standard errors", "These account for potential issues with heteroskedasticity. For panel data, standard errors are also clustered by county in case of possible correlations between errors within the same county over time."),
              TRUE
            ),
            
            shiny::conditionalPanel(
              "input.reg_structure == 'cross'",
              shiny::checkboxGroupInput(
                "reg_cross_tests", label = NULL,
                choiceNames = list(
                  info_label("Breusch-Pagan", "This test checks for heteroskedasticity, which happens when the error variance is not constant across all observations. If the result is statistically significant, normal standard errors may be unreliable, so consider using robust standard errors.")
                ),
                choiceValues = c("bp")
              )
            ),
            
            shiny::actionButton(
              "reg_run", "Run Regression",
              class = "btn-primary", width = "100%"
            )
          )
      )
    )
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
  
  shiny::observeEvent(input$reg_clear_x, {
    shiny::updateSelectizeInput(session, "reg_x", selected = character(0))
  })
  
  ## Model selection settings
  panel_test_settings <- shiny::reactive({
    req(input$reg_y)
    
    list(
      data = if (length(input$county_filter) > 0) filtered_history() else NULL,
      dependent = input$reg_y,
      predictors = input$reg_x,
      year_effects = isTRUE(input$reg_year),
      tests = input$reg_panel_tests
    )
  })
  
  ## Panel specification tests
  panel_test_attempt <- shiny::eventReactive(input$reg_test_run, {
    settings <- panel_test_settings()
    if (is.null(settings$data) && length(settings$predictors) == 0) {
      return(list(settings = settings, error = "Your model cannot be estimated because you haven't selected any county or explanatory variable."))
    }
    if (is.null(settings$data)) {
      return(list(settings = settings, error = "Your model cannot be estimated because you haven't selected any county."))
    }
    if (length(settings$predictors) == 0) {
      return(list(settings = settings, error = "Your model cannot be estimated because you haven't selected any explanatory variable."))
    }
    req(length(settings$tests) > 0)
    
    tryCatch({
      test_result <- fit_regression(
        settings$data, settings$dependent, settings$predictors,
        specification = "pooling",
        year_effects = settings$year_effects,
        robust = FALSE,
        tests = settings$tests
      )
      
      list(
        settings = settings,
        diagnostics = test_result$diagnostics
      )
    }, error = function(e) {
      list(settings = settings, error = conditionMessage(e))
    })
  })
  
  ## Specification test results and error handling
  panel_tests <- shiny::reactive({
    r <- panel_test_attempt()
    req(is.null(r$error))
    r
  })
  
  output$reg_test_error <- shiny::renderUI({
    req(input$reg_structure == "panel")
    r <- panel_test_attempt()
    req(identical(r$settings, panel_test_settings()))
    req(!is.null(r$error))
    
    shiny::div(
      class = "alert alert-warning",
      r$error
    )
  })
  
  reg_attempt <- shiny::eventReactive(input$reg_run, {
    if (length(input$county_filter) == 0 && length(input$reg_x) == 0) {
      return(list(error = "Your model cannot be estimated because you haven't selected any county or explanatory variable."))
    }
    if (length(input$county_filter) == 0) {
      return(list(error = "Your model cannot be estimated because you haven't selected any county."))
    }
    if (length(input$reg_x) == 0) {
      return(list(error = "Your model cannot be estimated because you haven't selected any explanatory variable."))
    }
    req(input$reg_structure)
    specification <- if (input$reg_structure == "cross") "cross" else req(input$reg_model)
    data <- if (specification == "cross") filtered_data() else filtered_history()
    tests <- if (specification == "cross") input$reg_cross_tests else character(0)
    
    tryCatch(
      fit_regression(
        data, input$reg_y, input$reg_x, specification,
        year_effects = isTRUE(input$reg_year),
        robust = isTRUE(input$reg_robust),
        tests = tests
      ),
      error = function(e) list(error = conditionMessage(e))
    )
  })
  
  ## Regression results and error handling
  result <- shiny::reactive({
    r <- reg_attempt()
    shiny::req(is.null(r$error))
    r
  })
  
  output$reg_error <- shiny::renderUI({
    r <- reg_attempt()
    shiny::req(!is.null(r$error))
    
    shiny::div(
      class = "alert alert-warning",
      r$error
    )
  })
  
  ## Model summary
  output$reg_summary <- shiny::renderUI({
    r <- result()
    period <- if (length(r$years) == 1) as.character(r$years) else paste(range(r$years), collapse = "–")
    model_name <- names(regression_models)[match(r$specification, regression_models)]
    r2 <- if (is.finite(r$r_squared)) sprintf("%.3f", r$r_squared) else "N/A"
    year_effects <- grepl("factor(year)", r$formula, fixed = TRUE)
    se_type <- if (r$se_label == "Conventional") "Conventional" else "Robust"
    
    shiny::div(
      style = "font-size: 0.9rem; line-height: 1.8;",
      shiny::h6("Summary"),
      shiny::hr(style = "margin: 8px 0;"),
      shiny::div(shiny::strong("Model: "), model_name),
      shiny::div(shiny::strong("Period: "), period),
      shiny::div(shiny::strong("Counties: "), r$n_counties),
      shiny::div(shiny::strong("Observations: "), nrow(r$model_data)),
      shiny::div(shiny::strong("Residual degrees of freedom: "), df.residual(r$model)),
      shiny::div(shiny::strong("R²: "), r2),
      if (r$specification != "cross") {
        shiny::tagList(
          shiny::div(shiny::strong("Panel structure: "),
                     if (plm::is.pbalanced(r$model)) "Balanced" else "Unbalanced"),
          shiny::div(shiny::strong("Year effects: "),
                     if (year_effects) "Included" else "Excluded")
        )
      },
      shiny::div(shiny::strong("Standard errors: "), se_type)
    )
  })
  
  ## Model equation
  output$reg_formula <- shiny::renderUI({
    r <- result()
    panel <- r$specification != "cross"
    index <- if (panel) "it" else "i"
    predictors <- intersect(r$predictors, r$coefficients$Term)
    time_invariant <- c("median_household_income", "homeownership_rate",
                        "multifamily_share")
    predictor_index <- ifelse(
      predictors %in% time_invariant, "i", index
    )
    dependent <- paste0("\\text{", regression_label(r$dependent), "}_{", index, "}")
    intercept <- if (r$specification == "within") "\\alpha_i" else "\\beta_0"
    terms <- if (length(predictors) > 0) {
      paste0(
        "\\beta_{", seq_along(predictors), "}\\,",
        "\\text{", regression_label(predictors), "}_{", predictor_index, "}"
      )
    } else character(0)
    rhs <- c(intercept, terms)
    if (panel && grepl("factor(year)", r$formula, fixed = TRUE)) {
      rhs <- c(rhs, "\\lambda_t")
    }
    if (r$specification == "random") {
      rhs <- c(rhs, "u_i")
    }
    rhs <- c(rhs, paste0("\\epsilon_{", index, "}"))
    rows <- split(rhs, ceiling(seq_along(rhs) / 2))
    rows <- vapply(rows, paste, collapse = " + ", FUN.VALUE = character(1))
    equation <- paste0(
      "$$\\begin{aligned}",
      dependent, " &= ",
      paste(rows, collapse = " \\\\ &\\quad + "),
      "\\end{aligned}$$"
    )
    shiny::withMathJax(
      shiny::div(
        style = "overflow-x: auto; font-size: 0.9rem;",
        equation
      )
    )
  })
  
  output$reg_plot <- plotly::renderPlotly(make_chart_regression(result()))
  output$reg_table <- shiny::renderTable({
    d <- result()$coefficients
    significance <- ifelse(d$p_value < 0.001, "***",
                           ifelse(d$p_value < 0.01, "**",
                                  ifelse(d$p_value < 0.05, "*", "")))
    p_values <- ifelse(
      d$p_value < 0.0001,
      formatC(d$p_value, digits = 2, format = "e"),
      sprintf("%.4f", d$p_value)
    )
    data.frame(
      Variable = regression_label(d$Term),
      Estimate = formatC(d$Estimate, digits = 4, format = "g"),
      `Std. Error` = formatC(d$SE, digits = 4, format = "g"),
      Statistic = sprintf("%.3f", d$Statistic),
      `p-value` = p_values,
      Signif. = significance,
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s")
  
  ## Multicollinearity diagnostics
  output$reg_vif <- shiny::renderTable({
    r <- result()
    d <- calculate_vif(r$model, r$predictors)
    validate(need(!is.null(d), "No estimable explanatory variables."))
    d
  }, striped = TRUE, digits = 3)
  
  output$reg_vif_guidance <- shiny::renderUI({
    r <- result()
    d <- calculate_vif(r$model, r$predictors)
    req(!is.null(d))
    high <- d$Variable[which(d$VIF >= 10)]
    moderate <- d$Variable[which(d$VIF >= 5 & d$VIF < 10)]
    
    guidance <- if (length(high) > 0) {
      shiny::tagList(
        shiny::p("Yes, your model may have a serious problem with multicollinearity, given that the following explanatory variables have a VIF of 10 or higher."),
        shiny::p(
          "Check these variables: ", shiny::strong(paste(high, collapse = ", ")), ". ",
          "Remove some of these highly correlated variables if they are not necessary for your model."
        )
      )
    } else if (length(moderate) > 0) {
      shiny::tagList(
        shiny::p("Your model may have a problem with multicollinearity, given that the following explanatory variables have a VIF between 5 and 10."),
        shiny::p("Check these variables: ", shiny::strong(paste(moderate, collapse = ", ")), "."),
      )
    } else {
      shiny::p("All of your explanatory variables have a VIF below 5. Your model is fine.")
    }
    
    shiny::div(
      class = "border rounded p-3",
      shiny::h5("Does my model suffer from multicollinearity?"),
      guidance
    )
  })
  
  ## Omitted
  output$reg_omitted <- shiny::renderUI({
    r <- result()
    omitted <- r$omitted
    if (!length(omitted)) return("")
    time_invariant <- c(
      "median_household_income",
      "homeownership_rate",
      "multifamily_share"
    )
    
    absorbed <- if (r$specification == "within") intersect(omitted, time_invariant) else character(0)
    other <- setdiff(omitted, absorbed)
    messages <- character(0)
    
    if (length(absorbed)) {
      messages <- c(messages, paste0(
        paste(regression_label(absorbed), collapse = ", "),
        " cannot be estimated with county fixed effects because their values are constant over the observed period. Including them would only make the model remove these variables entirely."
      ))
    }
    
    if (length(other)) {
      messages <- c(messages, paste0(
        "The following variables were omitted due to perfect multicollinearity, where their values are linearly dependent on other variables, making it impossible to estimate their individual coefficients:",
        paste(regression_label(other), collapse = ", "), "."
      ))
    }
    
    shiny::div(
      class = "alert alert-warning",
      paste(messages, collapse = " ")
    )
  })
  
  output$reg_diagnostics_heading <- shiny::renderText({
    if (input$reg_structure == "panel") "Specification Tests" else "Regression Diagnostics"
  })
  
  ## Interpreting model selection tests
  output$reg_selection_guidance <- shiny::renderUI({
    req(input$reg_structure == "panel")
    tests <- panel_tests()
    req(identical(tests$settings, panel_test_settings()))
    d <- tests$diagnostics
    req(!is.null(d))
    p_f <- d[["p-value"]][match("FE vs. pooled F-test", d$Test)]
    p_lm <- d[["p-value"]][match("Random effects LM test", d$Test)]
    p_hausman <- d[["p-value"]][match("Hausman test", d$Test)]
    alpha <- 0.05
    if (anyNA(c(p_f, p_lm, p_hausman))) {
      guidance <- "You need the results of all three specification tests to continue forward with picking the model."
    } else if (p_f >= alpha && p_lm >= alpha && p_hausman >= alpha) {
      guidance <- "Stick to the Pooled OLS model. There is not enough statistical evidence to justify using either county fixed or random effects."
    } else if (p_f < alpha && p_lm >= alpha) {
      guidance <- "Use the fixed effects model. The F-test shows evidence for fixed effects, while the BP-LM test does not give enough evidence for random effects."
    } else if (p_lm < alpha && p_hausman >= alpha) {
      guidance <- "Use the random effects model. The BP-LM test shows evidence for random effects and the Hausman test does not reject this specification."
    } else if (p_f < alpha && p_hausman < alpha) {
      guidance <- "Use the fixed effects model. The F-test shows evidence for fixed effects, and the Hausman test rejects the random effects specification."
    } else {
      guidance <- "There are conflicting results in these tests. Check your model again."
    }
    
    shiny::div(
      class = "border rounded p-3",
      shiny::h5("What model should I use?"),
      shiny::p(guidance)
    )
  })
  
  output$reg_diagnostics <- shiny::renderTable({
    if (input$reg_structure == "panel") {
      tests <- panel_tests()
      validate(need(
        identical(tests$settings, panel_test_settings()),
        "Run specification tests again for the updated model."
      ))
      d <- tests$diagnostics
    } else {
      r <- result()
      req(r$specification == "cross")
      d <- r$diagnostics
    }
    req(!is.null(d))
    
    d[["p-value"]] <- ifelse(
      is.na(d[["p-value"]]), "N/A",
      ifelse(d[["p-value"]] < 0.0001, "<0.0001",
             sprintf("%.4f", d[["p-value"]]))
    )
    d$Statistic[!is.finite(d$Statistic)] <- NA_real_
    if (all(is.na(d$Status) | d$Status == "")) {
      d$Status <- NULL
    }
    d
  }, striped = TRUE, na = "N/A")
}
