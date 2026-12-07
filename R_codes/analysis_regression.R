library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(scales)
library(plm)

# ==============================================================================
# Brief Overview:
# - This R file is for regressions of EV registrations and public charging 
#   infrastructure.
# - Analysis is based on January snapshots from 2022 to 2026 (treated as annual
#   observations) across 16 DFW counties
# - Main dataset is dfw_ev_analysis.csv
# - Regression analysis is supplementary to the main dashboard.
# - Results are exploratory and should not be interpreted as causal.

dfw_ev_analysis <- read_csv(
  "data/data_compiled/dfw_ev_analysis.csv",
  show_col_types = FALSE
)

# ==============================================================================
# Regressions:

## Setting up panel dataset
dfw_panel <- pdata.frame(
  dfw_ev_analysis,
  index = c("county", "year")
)

pdim(dfw_panel)
is.pbalanced(dfw_panel)

## For EV registrations
### Pooled OLS regression
model_ols_registrations <- plm(
  ev_per_1000 ~ median_household_income +
    population_density +
    homeownership_rate +
    multifamily_share +
    factor(year),
  data = dfw_panel,
  model = "pooling"
)

summary(model_ols_registrations)

### Notes:
###  - Balanced panel: 80 observations across 16 counties.
###  - R-squared = 0.81521
###  - Adjusted R-squared = 0.79439
###  - Median household income is positively associated with EV
###    registrations per capita and is significant at the 1% level.
###  - Population density and multifamily housing share are
###    statistically significant at the 10% level.
###  - Homeownership rate is statistically insignificant.
###  - Year effects for 2024, 2025 and 2026 are positive and
###    statistically significant at the 1% level.
###  - Results are based on conventional standard errors and do
###    not yet account for county-specific effects.

### Specification tests
#### Breusch-Pagan LM test (Pooled OLS vs. RE)
test_bp_registrations <- plmtest(
  model_ols_registrations,
  effect = "individual",
  type = "bp"
)

test_bp_registrations

#### Notes:
####  - Chi-squared = 0.65502
####  - P-value = 0.4183
####  - Fail to reject H0.
####  - Insufficient evidence to favor random effects over
####    pooled OLS.

#### F-test (Pooled OLS vs. FE)
test_f_registrations <- pFtest(
  formula(model_ols_registrations),
  data = dfw_panel,
  effect = "individual"
)

test_f_registrations

### Notes:
###  - F-statistic = 24.454
###  - P-value < 2.2e-16
###  - Reject H0 at the 1% significance level.
###  - Fixed effects is favored over pooled OLS.
###  - The BP and F-tests provide mixed evidence regarding
###    the appropriate panel specification.

#### Hausman test (FE vs. RE)
test_hausman_registrations <- phtest(
  plm(
    formula(model_ols_registrations),
    data = dfw_panel,
    model = "within",
    effect = "individual"
  ),
  plm(
    formula(model_ols_registrations),
    data = dfw_panel,
    model = "random",
    effect = "individual",
    random.method = "walhus"
  )
)

test_hausman_registrations

### Notes:
###  - Chi-squared = 211.88
###  - Degrees of freedom = 5
###  - P-value < 2.2e-16
###  - Reject H0.
###  - Fixed effects is favored over random effects.
###  - However, county fixed effects absorb time-invariant
###    socioeconomic variables in our dataset.

### Fixed-effects panel regression
model_fe_registrations <- plm(
  formula(model_ols_registrations),
  data = dfw_panel,
  model = "within",
  effect = "individual"
)

summary(model_fe_registrations)

### Notes:
###  - 80 observations across 16 counties.
###  - Income, homeownership rate and multifamily housing share
###    are absorbed by county fixed effects because they are
###    time-invariant in our dataset.
###  - Population density is positively associated with EV
###    registrations per capita within counties over time.
###  - Within R-squared = 0.91276
###  - Results are based on conventional standard errors.
###  - This specification cannot fully address our research
###    question concerning socioeconomic differences across counties.

## For charging ports
### Pooled OLS regression
model_ols_charging <- plm(
  ports_per_1000 ~ ev_per_1000 +
    median_household_income +
    population_density +
    homeownership_rate +
    multifamily_share +
    factor(year),
  data = dfw_panel,
  model = "pooling"
)

summary(model_ols_charging)

### Notes:
###  - Unbalanced panel: 73 observations across 16 counties.
###  - R-squared = 0.43803
###  - Adjusted R-squared = 0.35775
###  - EV registrations per capita and all socioeconomic control
###    variables are statistically insignificant at the 5% level.
###  - Year effects for 2025 and 2026 are positive and
###    statistically significant at the 5% level.
###  - Results are based on conventional standard errors and do
###    not account for county-specific effects.

### Specification tests
#### Breusch-Pagan LM test (Pooled OLS vs. RE)
test_bp_charging <- plmtest(
  model_ols_charging,
  effect = "individual",
  type = "bp"
)

test_bp_charging

#### Notes:
####  - Chi-squared = 34.536
####  - P-value = 4.185e-09
####  - Reject H0 at the 1% significance level.
####  - Random effects is favored over pooled OLS.

#### F-test (Pooled OLS vs. FE)
test_f_charging <- pFtest(
  formula(model_ols_charging),
  data = dfw_panel,
  effect = "individual"
)

test_f_charging

#### Notes:
####  - F-statistic = 21.674
####  - P-value = 6.225e-16
####  - Reject H0 at the 1% significance level.
####  - Fixed effects is favored over pooled OLS.

#### Hausman test (FE vs. RE)
test_hausman_charging <- phtest(
  plm(
    formula(model_ols_charging),
    data = dfw_panel,
    model = "within",
    effect = "individual"
  ),
  plm(
    formula(model_ols_charging),
    data = dfw_panel,
    model = "random",
    effect = "individual",
    random.method = "walhus"
  )
)

test_hausman_charging

#### Notes:
####  - Chi-squared = 5.8335
####  - Degrees of freedom = 6
####  - P-value = 0.4421
####  - Fail to reject H0.
####  - Based on the three specification tests, random effects
####    is selected for the charging infrastructure regression.
####  - Random effects also allows for the estimation of
####    time-invariant socioeconomic variables.
####  - Failure to reject H0 does not establish that all
####    random-effects assumptions are satisfied.
####  - The Hausman test only compares coefficients that can
####    be estimated under both FE and RE.

### Random-effects panel regression
model_re_charging <- plm(
  formula(model_ols_charging),
  data = dfw_panel,
  model = "random",
  effect = "individual",
  random.method = "walhus"
)

summary(model_re_charging)

### Notes:
###  - Unbalanced panel: 73 observations across 16 counties.
###  - County random effects and year fixed effects are included.
###  - EV registrations per capita and all socioeconomic control
###    variables are statistically insignificant at the 5% level.
###  - Homeownership rate has a negative coefficient, while
###    multifamily housing share has a positive coefficient.
###  - Year effects for 2024, 2025 and 2026 are positive and
###    statistically significant at the 1% level.
###  - Approximately 82.8% of the estimated composite error
###    variance is attributed to county-specific effects.
###  - R-squared = 0.64531
###  - Adjusted R-squared = 0.59464
###  - Potential multicollinearity among the socioeconomic
###    control variables should be taken into consideration.
###  - Results are based on conventional standard errors.

### Robust standard errors
robust_se <- function(model) {
  vcovHC(
    model,
    method = "arellano",
    type = "HC1",
    cluster = "group"
  )
}

model_re_charging_robust <- lmtest::coeftest(
  model_re_charging,
  vcov. = robust_se(model_re_charging),
  df = 15
)

model_re_charging_robust

### Notes:
###  - Robust standard errors are clustered by county.
###  - HC1 correction is applied to the covariance matrix.
###  - 15 degrees of freedom are used for statistical inference
###    based on the number of county clusters (16 - 1).
###  - EV registrations per capita remain statistically
###    insignificant after accounting for socioeconomic
###    characteristics and year effects.
###  - None of the socioeconomic control variables are
###    statistically significant at the 5% or 10% level.
###  - All year effects are positive and statistically
###    significant at the 1% level.
###  - Compared to 2022, the estimated year effect for 2026
###    corresponds to approximately 0.203 additional public
###    charging ports per 1,000 residents, holding the other
###    explanatory variables constant.
###  - Potential multicollinearity among socioeconomic
###    variables may make their individual associations
###    difficult to distinguish.
###  - Results should be interpreted cautiously due to the
###    small number of counties and short observation period.
###  - Statistical insignificance does not necessarily imply
###    the absence of a relationship.
###  - Results represent associations rather than causality.