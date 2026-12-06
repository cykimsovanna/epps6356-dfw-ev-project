library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(scales)
library(plm)

# ==============================================================================
# Brief Overview:
# - This R file is for exploratory data analysis and regressions of EV 
#   registrations and public charging infrastructure.
# - Analysis is based on January snapshots from 2022 to 2026 (treated as annual
#   observations) across 16 DFW counties
# - Main dataset is dfw_ev_analysis.csv

dfw_ev_analysis <- read_csv(
  "data/data_compiled/dfw_ev_analysis.csv",
  show_col_types = FALSE
)

# ==============================================================================
# Exploratory Data Analysis:

## Regional annual summary statistics
dfw_annual_summary <- dfw_ev_analysis %>%
  group_by(year) %>%
  summarise(
    ev_registrations = sum(ev_registrations),
    charging_stations = sum(charging_stations, na.rm = TRUE),
    charging_ports = sum(charging_ports, na.rm = TRUE),
    population = sum(population),
    .groups = "drop"
  )

View(dfw_annual_summary)
print(dfw_annual_summary, width = Inf)

## Selecting counties with complete annual infrastructure data
### Notes:
###  - Only 12 of the 16 counties have complete charging infrastructure data
###    across all five years.
###  - Erath, Palo Pinto, Somervell and Wise are excluded entirely from the 
###    matched dataset for consistency across all five years.
###  - Doing this prevents data from being skewed and mistaken for actual growth
###    in the amounts of charging ports/stations.
###  - All 16 counties are still retained in the main dataset though.

dfw_matched_counties <- dfw_ev_analysis %>%
  group_by(county) %>%
  filter(
    n_distinct(year) == 5,
    all(!is.na(charging_ports))
  ) %>%
  ungroup()

View(dfw_matched_counties)
dim(dfw_matched_counties)

## Regional growth based on matched counties
dfw_matched_summary <- dfw_matched_counties %>%
  group_by(year) %>%
  summarise(
    ev_registrations = sum(ev_registrations),
    charging_stations = sum(charging_stations),
    charging_ports = sum(charging_ports),
    population = sum(population),
    .groups = "drop"
  ) %>%
  arrange(year) %>%
  mutate(
    ev_index = 100 * ev_registrations / first(ev_registrations),
    stations_index = 100 * charging_stations / first(charging_stations),
    ports_index = 100 * charging_ports / first(charging_ports),
    ev_per_port = ev_registrations / charging_ports
  )

View(dfw_matched_summary)

## County-level growth from 2022 to 2026 (all counties included)
dfw_county_growth <- dfw_ev_analysis %>%
  filter(year %in% c(2022, 2026)) %>%
  select(
    county,
    year,
    ev_registrations,
    charging_stations,
    charging_ports
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = c(
      ev_registrations,
      charging_stations,
      charging_ports
    )
  ) %>%
  mutate(
    ev_growth = ev_registrations_2026 - ev_registrations_2022,
    stations_growth = charging_stations_2026 - charging_stations_2022,
    ports_growth = charging_ports_2026 - charging_ports_2022,
    ev_growth_pct = 100 * ev_growth / ev_registrations_2022,
    stations_growth_pct = if_else(
      charging_stations_2022 > 0,
      100 * stations_growth / charging_stations_2022,
      NA_real_
    ),
    ports_growth_pct = if_else(
      charging_ports_2022 > 0,
      100 * ports_growth / charging_ports_2022,
      NA_real_
    ),
    growth_gap = ev_growth_pct - ports_growth_pct
  ) %>%
  arrange(desc(ev_growth_pct))

View(dfw_county_growth)
dim(dfw_county_growth)

## Year-over-year growth by county
dfw_county_annual_growth <- dfw_ev_analysis %>%
  group_by(county) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(
    ev_growth = ev_registrations - dplyr::lag(ev_registrations),
    ports_growth = charging_ports - dplyr::lag(charging_ports),
    ev_growth_pct = if_else(
      dplyr::lag(ev_registrations) > 0,
      100 * ev_growth / dplyr::lag(ev_registrations),
      NA_real_
    ),
    ports_growth_pct = if_else(
      dplyr::lag(charging_ports) > 0,
      100 * ports_growth / dplyr::lag(charging_ports),
      NA_real_
    )
  ) %>%
  ungroup() %>%
  filter(year > 2022) %>%
  select(
    county, year,
    ev_registrations, charging_ports,
    ev_growth, ports_growth,
    ev_growth_pct, ports_growth_pct
  )

View(dfw_county_annual_growth)
summary(dfw_county_annual_growth$ev_growth_pct)
summary(dfw_county_annual_growth$ports_growth_pct)

## Population-adjusted EV demand and charging supply
dfw_ev_2026 <- dfw_ev_analysis %>%
  filter(year == 2026)

## Correlation using absolute counts
cor(
  dfw_ev_2026$ev_registrations,
  dfw_ev_2026$charging_ports,
  use = "complete.obs"
)

## Correlation using population-adjusted measures
cor(
  dfw_ev_2026$ev_per_1000,
  dfw_ev_2026$ports_per_1000,
  use = "complete.obs"
)

## Correlation matrix for socioeconomic characteristics
dfw_correlation_data <- dfw_ev_2026 %>%
  select(
    ev_per_1000,
    ports_per_1000,
    ev_per_port,
    median_household_income,
    population_density,
    homeownership_rate,
    multifamily_share
  )

dfw_correlation_matrix <- cor(
  dfw_correlation_data,
  use = "complete.obs",
  method = "pearson"
)

View(dfw_correlation_matrix)
round(dfw_correlation_matrix, 3)

### Notes:
###  - For this part, the correlation matrix is restricted to just the 2026
###    January data.
###  - Strongest positive correlations (r > 0.5):
###    - Population density and multifamily housing share (0.901)
###    - Income and EV registrations per capita (0.771)
###    - Population density and EV registrations per capita (0.596)
###    - Multifamily housing share and EV registrations per capita (0.580)
###  - Strongest negative correlations (r < -0.5):
###    - Homeownership rate and multifamily housing share (-0.918)
###    - Homeownership rate and population density (-0.727)
###    - Charging ports per capita and EVs per charging port (-0.607)
###  - Possible multicollinearity between population density, homeownership
###    rate and multifamily housing share

# ==============================================================================
# Simple Linear Regressions:

## Model 1: Income and EV registrations per capita
model_simple1 <- lm(
  ev_per_1000 ~ median_household_income,
  data = dfw_ev_2026
)
summary(model_simple1)

## Model 2: EV registrations and charging ports per capita
model_simple2 <- lm(
  ports_per_1000 ~ ev_per_1000,
  data = dfw_ev_2026
)
summary(model_simple2)

### Notes:
###  - Model 1:
###    - Coefficient: 0.0003727
###    - P-value: 0.000467
###    - R-squared: 0.5949
###    - Adjusted R-squared: 0.5660
###    - A $10,000 increase in median household income is associated
###      with approximately 3.727 additional EVs per 1,000 residents.
###    - Statistically significant at the 1% level.
###  - Model 2:
###    - Coefficient: 0.002582
###    - P-value: 0.63689
###    - R-squared: 0.01636
###    - Adjusted R-squared: -0.0539
###    - EV registrations per capita have little explanatory power
###      for charging ports per capita in this specification.
###    - Not statistically significant at the 5% level.

# ==============================================================================
# Panel Regressions:

## Setting up panel dataset
dfw_panel <- pdata.frame(
  dfw_ev_analysis,
  index = c("county", "year")
)

pdim(dfw_panel) # Note: n = 16, T = 5, N = 80
is.pbalanced(dfw_panel)

## Specification tests
### Breusch-Pagan LM test (Pooled OLS vs RE)
test_bp1 <- plmtest(
  ports_per_1000 ~ ev_per_1000 + factor(year),
  data = dfw_panel,
  effect = "individual",
  type = "bp"
)
test_bp1

### F-test (Pooled OLS vs. FE)
test_f1 <- pFtest(
  ports_per_1000 ~ ev_per_1000 + factor(year),
  data = dfw_panel,
  effect = "individual"
)

test_f1

### Hausman test (FE vs. RE)
test_hausman1 <- phtest(
  plm(
    ports_per_1000 ~ ev_per_1000 + factor(year),
    data = dfw_panel,
    model = "within",
    effect = "individual"
  ),
  plm(
    ports_per_1000 ~ ev_per_1000 + factor(year),
    data = dfw_panel,
    model = "random",
    effect = "individual",
    random.method = "walhus"
  )
)

test_hausman1

### Notes:
###  - Breusch-Pagan LM test:
###    - Chi-squared = 46.742
###    - P-value = 8.099e-12
###    - Reject H0.
###  - F-test for individual effects:
###    - F-statistic = 19.36
###    - P-value = 3.736e-16
###    - Reject H0.
###  - Hausman test:
###    - Chi-squared = 0.40215
###    - P-value = 0.9953
###    - Fail to reject H0.
###  - Based on these tests, random effects is selected for the
###    baseline panel regression specification.


## Panel regression models
### RE Model 1: Baseline model
model_re1 <- plm(
  ports_per_1000 ~ ev_per_1000 + factor(year),
  data = dfw_panel,
  model = "random",
  effect = "individual",
  random.method = "walhus"
)

### RE Model 2: Controlling for income and population density
model_re2 <- plm(
  ports_per_1000 ~ ev_per_1000 + median_household_income +
    population_density + factor(year),
  data = dfw_panel,
  model = "random",
  effect = "individual",
  random.method = "walhus"
)

### RE Model 3: Controlling for income and homeownership
model_re3 <- plm(
  ports_per_1000 ~ ev_per_1000 + median_household_income +
    homeownership_rate + factor(year),
  data = dfw_panel,
  model = "random",
  effect = "individual",
  random.method = "walhus"
)

### RE Model 4: Controlling for income and multifamily housing
model_re4 <- plm(
  ports_per_1000 ~ ev_per_1000 + median_household_income +
    multifamily_share + factor(year),
  data = dfw_panel,
  model = "random",
  effect = "individual",
  random.method = "walhus"
)

## Regression results
summary(model_re1)
summary(model_re2)
summary(model_re3)
summary(model_re4)

### Notes:
###  - All four models use 73 observations across 16 counties.
###  - EV registrations per capita are not statistically significant
###    across all four specifications.
###  - None of the socioeconomic control variables are statistically
###    significant at the 5% or 10% level.
###  - Homeownership rate has a negative coefficient, while multifamily
###    housing share has a positive coefficient.
###  - The year effects for 2024, 2025 and 2026 are positive and
###    statistically significant at the 1% level.
###  - Approximately 80% of the estimated error variance is attributed
###    to county-specific effects across all four models.
###  - Including socioeconomic controls results in relatively small
###    changes in adjusted R-squared.
###  - These results are based on conventional standard errors.


## Robust standard errors
### Calculating robust standard errors clustered by county
robust_se <- function(model) {
  vcovHC(
    model,
    method = "arellano",
    type = "HC1",
    cluster = "group"
  )
}

### Regression results with robust standard errors
lmtest::coeftest(model_re1, vcov. = robust_se(model_re1), df = 15)
lmtest::coeftest(model_re2, vcov. = robust_se(model_re2), df = 15)
lmtest::coeftest(model_re3, vcov. = robust_se(model_re3), df = 15)
lmtest::coeftest(model_re4, vcov. = robust_se(model_re4), df = 15)

### Notes:
###  - Robust standard errors are clustered by county.
###  - EV registrations per capita remain statistically insignificant
###    across all four specifications.
###  - Median household income remains statistically insignificant.
###  - Population density:
###    - Positive coefficient (0.000037351)
###    - P-value = 0.063498
###    - Significant at the 10% level.
###  - Homeownership rate:
###    - Negative coefficient (-0.0055512)
###    - P-value = 0.0149188
###    - Significant at the 5% level.
###  - Multifamily housing share:
###    - Positive coefficient (0.0044735)
###    - P-value = 0.0169293
###    - Significant at the 5% level.
###  - All year effects are positive and statistically significant
###    at the 1% level across all four specifications.
###  - Results should be interpreted cautiously given the small
###    number of counties (16).
###  - The Hausman test was conducted for the baseline model only.