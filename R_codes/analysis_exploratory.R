library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(scales)

# ==============================================================================
# Brief Overview:
# - This R file is for exploratory data analysis of EV registrations and 
#   public charging infrastructure.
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

