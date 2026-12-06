library(readxl)
library(readr)
library(dplyr)
library(sf)
library(tidyr)
library(tigris)
library(tidycensus)
library(purrr)
library(ggplot2)

# ==============================================================================
# Brief Overview: 
# - This R file is for compiling datasets and making sure the variables
#   are lined up appropriately for the subsequent analysis and dashboard.
# - The datasets here will include EV registrations and public charging
#   infrastructure across all 16 counties in the DFW area.
# - The unit of analysis is county-year, with 80 total observations
#   (16 counties x 5 years).

# Data Sources:
# - DFW Clean Cities (DFWCC)
#   - Has monthly EV registration data by county from Sep 2021 to Jan 2026
#   - Monthly data are retained, but main analysis still focuses on annual
#     observations (January snapshots) from 2022 to 2026
# - Alternative Fuels Data Center (AFDC)
#   - Has a lot of historical data that can give a snapshot on any given day
#   - Only public EV charging stations with available status are included
#   - Each station location are matched with the 16 DFW counties
#   - Number of charging stations and ports are aggregated by county and month
# - US Census Bureau - Population Estimates Program (PEP)
#   - Gives annual county-level population estimates
#   - Vintage 2025 dataset is used for consistency across populations from 
#     2021 to 2025
# - US Census Bureau - American Community Survey (ACS)
#   - 2020-2024 data is used
#   - Data for median household income, homeownership rate and multifamily
#     housing share (these variables held constant across all five years)
# - US Census Bureau - TIGER/Line Shapefiles
#   - Used to assign each charging station to their respective counties
#   - Also used to calculate land areas for each county to determine population
#     density

# CSV Files Overview:
# Note all compiled datasets are saved in data/data_compiled/
# - dfw_ev_registrations.csv (848 x 4)
#   - Monthly EV registrations by county
#   - Source is DFW Clean Cities
# - dfw_ev_stations.csv (47,769 x 10)
#   - Individual charging station locations and port counts by month. 
#     Intended for station-level mapping
#   - Source is AFDC
# - dfw_ev_infrastructure.csv (848 x 7)
#   - Monthly charging station and port counts by county
#   - Aggregated from dfw_ev_stations
# - dfw_ev_monthly.csv (848 x 9)
#   - Combined EV registration and infrastructure data for all 53 monthly 
#     snapshots
# - dfw_ev_annual.csv (80 x 10)
#   - Annual January snapshots from 2022 to 2026
#   - Base dataset for historical EV and infrastructure analysis
# - dfw_counties_income.csv (16 x 2)
#   - Median household income by county
#   - Source is 2020-2024 ACS 5-year estimates
# - dfw_counties_population.csv (80 x 4)
#   - Annual county population estimates matched to each January EV snapshot
#   - Source is Vintage 2025
# - dfw_counties_density.csv (80 x 6)
#   - Annual population, county land area, and population density
# - dfw_counties_housing.csv (16 x 7)
#   - Housing counts, homeownership rates and multifamily housing shares by 
#     county
#   - Source is 2020-2024 ACS 5-year estimates
# - dfw_ev_analysis.csv (80 x 24)
#   - Final county-year analytical dataset, 2022-2026
#   - Combines EV registrations, charging infrastructure, population, density, 
#     income and housing characteristics
#   - Also the primary dataset for analysis and final dashboard

# Notes and Observations from Data Cleaning:
# - January 2022 DFWCC data is dated Jan 11, while the corresponding AFDC data 
#   is dated Jan 1.
# - Total vehicle registrations are not consistently available across DFWCC 
#   datasets, so EV registration counts are used instead of historical EV 
#   adoption rates.
# - June 2024 DFWCC registration totals were divided by two after confirming 
#   double counting in the Grand Total column.
# - Missing county-month charging infrastructure observations are retained as 
#   NA rather than assumed to be zero.
# - Missing individual port-type counts are treated as zero when aggregating 
#   ports from recorded charging stations, even though their value is not 
#   imputed as zero.
# - Only 12 of the 16 counties have complete charging infrastructure data 
#   across all five January snapshots; these include Erath (2022), Palo Pinto
#   (2022-2023), Somervell (from 2022-2024) and Wise (2022).
# - EV registrations per 1,000 residents is a population-adjusted measure, 
#   not an EV adoption rate.
# - EV registrations indicate potential demand for charging, but they don't show
#   how often drivers use public charging stations.
# - Charging ports indicate availability, but they don't show how easily drivers
#   can access it.

# ==============================================================================
# DFW Clean Cities Data

## Listing registration datasets
dfwcc_files <- list.files(
  "data/data_dfwcc",
  pattern = "^dfwcc_.*\\.xlsx$",
  full.names = TRUE
)
length(dfwcc_files)

## Checking worksheet availability
dfwcc_sheets <- tibble(
  file = basename(dfwcc_files),
  sheets = map(dfwcc_files, excel_sheets)
) %>%
  mutate(
    has_county = map_lgl(
      sheets, ~ "County" %in% .x
    ),
    has_adoption = map_lgl(
      sheets, ~ "County - Adoption" %in% .x
    )
  )
View(dfwcc_sheets)
table(dfwcc_sheets$has_county)
table(dfwcc_sheets$has_adoption)

dfwcc_sheets %>%
  filter(has_adoption) %>%
  select(file)
sort(unique(unlist(dfwcc_sheets$sheets)))

## Checking column names across all County worksheets
dfwcc_columns <- tibble(
  file = basename(dfwcc_files),
  columns = map(
    dfwcc_files,
    ~ names(read_excel(.x, sheet = "County", n_max = 0))
  )
) %>%
  mutate(
    has_county = map_lgl(
      columns, ~ "County" %in% .x
    ),
    has_total = map_lgl(
      columns, ~ "Grand Total" %in% .x
    )
  )

table(dfwcc_columns$has_county)
table(dfwcc_columns$has_total)

## Choosing the 16 DFW Counties
dfw_counties <- c(
  "Collin",
  "Dallas",
  "Denton",
  "Ellis",
  "Erath",
  "Hood",
  "Hunt",
  "Johnson",
  "Kaufman",
  "Navarro",
  "Palo Pinto",
  "Parker",
  "Rockwall",
  "Somervell",
  "Tarrant",
  "Wise"
)

## Extracting the registrations by county
read_dfwcc <- function(file) {
  snapshot_date <- as.Date(
    substr(basename(file), 7, 14),
    format = "%Y%m%d"
  )
  read_excel(file, sheet = "County") %>%
    filter(County %in% dfw_counties) %>%
    select(
      County,
      EV_Registrations = `Grand Total`
    ) %>%
    mutate(
      Snapshot_Date = snapshot_date,
      Month = as.Date(format(snapshot_date, "%Y-%m-01")),
      
      # Correcting verified double counting in June 2024
      EV_Registrations = if_else(
        Month == as.Date("2024-06-01"),
        EV_Registrations / 2,
        EV_Registrations
      )
    )
}

## Combining all registration datasets
dfw_ev_registrations <- map_dfr(
  dfwcc_files,
  read_dfwcc
) %>%
  arrange(Month, County)

## Checking integrity
View(dfw_ev_registrations)
dim(dfw_ev_registrations)
str(dfw_ev_registrations)
colSums(is.na(dfw_ev_registrations))
table(dfw_ev_registrations$County)
table(dfw_ev_registrations$Month)
anyDuplicated(
  dfw_ev_registrations[c("County", "Month")]
)

stopifnot(
  nrow(dfw_ev_registrations) == 848,
  !anyNA(dfw_ev_registrations),
  anyDuplicated(
    dfw_ev_registrations[c("County", "Month")]
  ) == 0
)

dir.create("data/data_compiled", showWarnings = FALSE)
write_csv(
  dfw_ev_registrations,
  "data/data_compiled/dfw_ev_registrations.csv"
)

# ==============================================================================
# AFDC Data

## Listing AFDC datasets
afdc_files <- list.files(
  "data/data_afdc",
  pattern = "^afdc_.*\\.csv$",
  full.names = TRUE
)
length(afdc_files)

## Choosing the needed variables
afdc_variables <- c(
  "ID",
  "Latitude",
  "Longitude",
  "State",
  "Status Code",
  "Access Code",
  "Fuel Type Code",
  "EV Level1 EVSE Num",
  "EV Level2 EVSE Num",
  "EV DC Fast Count"
)

## Checking column consistency
afdc_columns <- tibble(
  file = basename(afdc_files),
  columns = map(
    afdc_files,
    ~ names(read.csv(
      .x,
      nrows = 0,
      check.names = FALSE
    ))
  )
) %>%
  mutate(
    has_variables = map_lgl(
      columns,
      ~ all(afdc_variables %in% .x)
    )
  )

table(afdc_columns$has_variables)

## Extracting charging station data
read_afdc <- function(file) {
  snapshot_date <- as.Date(
    substr(basename(file), 6, 13),
    format = "%Y%m%d"
  )
  read_csv(
    file,
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  ) %>%
    filter(
      State == "TX",
      `Fuel Type Code` == "ELEC",
      `Status Code` == "E",
      `Access Code` == "public"
    ) %>%
    select(
      Station_ID = ID,
      Latitude,
      Longitude,
      Level1_Ports = `EV Level1 EVSE Num`,
      Level2_Ports = `EV Level2 EVSE Num`,
      DC_Fast_Ports = `EV DC Fast Count`
    ) %>%
    mutate(
      across(
        c(Latitude, Longitude, Level1_Ports,
          Level2_Ports, DC_Fast_Ports),
        as.numeric
      ),
      Snapshot_Date = snapshot_date,
      Month = as.Date(format(snapshot_date, "%Y-%m-01"))
    )
}

## Combining all AFDC datasets
afdc_stations <- map_dfr(
  afdc_files,
  read_afdc
) %>%
  arrange(Month, Station_ID)

## Checking integrity
View(afdc_stations)
dim(afdc_stations)
str(afdc_stations)
colSums(is.na(afdc_stations))
table(afdc_stations$Month)
anyDuplicated(
  afdc_stations[c("Station_ID", "Month")]
)


# ==============================================================================
# Texas County Boundaries
## Retrieving TX county boundaries
tx_counties_sf <- counties(
  state = "TX",
  cb = FALSE,
  year = 2025
)

## Selecting the 16 DFW counties
dfw_counties_sf <- tx_counties_sf %>%
  filter(NAME %in% dfw_counties) %>%
  select(
    County = NAME,
    GEOID
  ) %>%
  st_transform(crs = 4326)

nrow(dfw_counties_sf)
plot(dfw_counties_sf["County"])

## Converting charging stations into spatial points
afdc_stations_sf <- afdc_stations %>%
  st_as_sf(
    coords = c("Longitude", "Latitude"),
    crs = 4326,
    remove = FALSE
  )

## Assigning charging stations to DFW counties
dfw_ev_stations <- st_join(
  afdc_stations_sf,
  dfw_counties_sf,
  join = st_within,
  left = FALSE
) %>%
  st_drop_geometry() %>%
  arrange(Month, County, Station_ID)

dim(dfw_ev_stations)
str(dfw_ev_stations)
colSums(is.na(dfw_ev_stations))
table(dfw_ev_stations$County)
table(dfw_ev_stations$Month)
anyDuplicated(
  dfw_ev_stations[c("Station_ID", "Month")]
)

## Aggregating charging infrastructure by county and month
dfw_ev_infrastructure <- dfw_ev_stations %>%
  group_by(County, Month) %>%
  summarise(
    Charging_Stations = n_distinct(Station_ID),
    Level1_Ports = sum(Level1_Ports, na.rm = TRUE),
    Level2_Ports = sum(Level2_Ports, na.rm = TRUE),
    DC_Fast_Ports = sum(DC_Fast_Ports, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Charging_Ports = Level1_Ports +
      Level2_Ports +
      DC_Fast_Ports
  )

## Completing absent county-month combinations
dfw_ev_infrastructure <- dfw_ev_infrastructure %>%
  complete(
    County = dfw_counties,
    Month = sort(unique(dfw_ev_registrations$Month))
  ) %>%
  arrange(Month, County)

dim(dfw_ev_infrastructure)
table(dfw_ev_infrastructure$County)
colSums(is.na(dfw_ev_infrastructure))

## Exporting compiled AFDC datasets
write_csv(
  dfw_ev_stations,
  "data/data_compiled/dfw_ev_stations.csv"
)

write_csv(
  dfw_ev_infrastructure,
  "data/data_compiled/dfw_ev_infrastructure.csv"
)


# ==============================================================================
# Combining EV Registration and Charging Infrastructure Data

dfw_ev_monthly <- dfw_ev_registrations %>%
  left_join(
    dfw_ev_infrastructure,
    by = c("County", "Month")
  ) %>%
  arrange(Month, County)

View(dfw_ev_monthly)
dim(dfw_ev_monthly)
colSums(is.na(dfw_ev_monthly))


## Extracting annual January snapshots
dfw_ev_annual <- dfw_ev_monthly %>%
  filter(format(Month, "%m") == "01") %>%
  mutate(Year = as.integer(format(Month, "%Y"))) %>%
  arrange(Year, County)

View(dfw_ev_annual)
dim(dfw_ev_annual)
table(dfw_ev_annual$Year)
colSums(is.na(dfw_ev_annual))

## Final data integrity checks
stopifnot(
  nrow(dfw_ev_monthly) == 848,
  nrow(dfw_ev_annual) == 80,
  anyDuplicated(dfw_ev_monthly[c("County", "Month")]) == 0,
  anyDuplicated(dfw_ev_annual[c("County", "Year")]) == 0
)

## Exporting monthly and annual compiled datasets
write_csv(
  dfw_ev_monthly,
  "data/data_compiled/dfw_ev_monthly.csv"
)

write_csv(
  dfw_ev_annual,
  "data/data_compiled/dfw_ev_annual.csv"
)

# ==============================================================================
# Census Socioeconomic Data

## Median household income (2020–2024 ACS)
dfw_counties_income <- get_acs(
  geography = "county",
  variables = "B19013_001",
  state = "TX",
  county = dfw_counties,
  year = 2024,
  survey = "acs5"
) %>%
  mutate(
    County = sub(" County, Texas$", "", NAME)
  ) %>%
  select(
    County,
    median_household_income = estimate
  )

### Checking integrity
View(dfw_counties_income)
dim(dfw_counties_income)
colSums(is.na(dfw_counties_income))

stopifnot(
  nrow(dfw_counties_income) == 16,
  !anyNA(dfw_counties_income),
  anyDuplicated(dfw_counties_income$County) == 0
)

## Population
population_url <- paste0(
  "https://www2.census.gov/programs-surveys/popest/",
  "datasets/2020-2025/counties/totals/",
  "co-est2025-alldata.csv"
)

population_counties <- read_csv(
  "data/data_compiled/dfw_ev_annual.csv",
  show_col_types = FALSE
) %>%
  distinct(County) %>%
  pull(County)

dfw_counties_population <- read_csv(
  population_url,
  locale = locale(encoding = "ISO-8859-1"),
  show_col_types = FALSE
) %>%
  filter(STNAME == "Texas") %>%
  mutate(County = sub(" County$", "", CTYNAME)) %>%
  filter(County %in% population_counties) %>%
  select(
    County,
    POPESTIMATE2021:POPESTIMATE2025
  ) %>%
  pivot_longer(
    cols = starts_with("POPESTIMATE"),
    names_to = "Population_Year",
    names_prefix = "POPESTIMATE",
    names_transform = list(Population_Year = as.integer),
    values_to = "Population"
  ) %>%
  mutate(Year = Population_Year + 1L) %>%
  select(County, Year, Population_Year, Population) %>%
  arrange(Year, County)

### Checking integrity
View(dfw_counties_population)
dim(dfw_counties_population)
table(dfw_counties_population$Year)
colSums(is.na(dfw_counties_population))

stopifnot(
  nrow(dfw_counties_population) == 80,
  !anyNA(dfw_counties_population),
  all(dfw_counties_population$Population > 0),
  anyDuplicated(
    dfw_counties_population[c("County", "Year")]
  ) == 0
)

## County land area (using 2025 TIGER boundaries)
options(tigris_use_cache = TRUE)

dfw_counties_land_area <- tigris::counties(
  state = "TX",
  cb = FALSE,
  year = 2025
) %>%
  sf::st_drop_geometry() %>%
  filter(NAME %in% dfw_counties_population$County) %>%
  transmute(
    County = NAME,
    Land_Area_sq_mi = ALAND / 2589988.110336
  ) %>%
  arrange(County)

### Checking integrity
View(dfw_counties_land_area)
dim(dfw_counties_land_area)
colSums(is.na(dfw_counties_land_area))

stopifnot(
  nrow(dfw_counties_land_area) == 16,
  !anyNA(dfw_counties_land_area),
  all(dfw_counties_land_area$Land_Area_sq_mi > 0),
  anyDuplicated(dfw_counties_land_area$County) == 0
)

## Calculating the annual population density
dfw_counties_density <- dfw_counties_population %>%
  left_join(
    dfw_counties_land_area,
    by = "County"
  ) %>%
  mutate(
    Population_Density = Population / Land_Area_sq_mi
  ) %>%
  arrange(Year, County)

### Checking integrity
View(dfw_counties_density)
dim(dfw_counties_density)
colSums(is.na(dfw_counties_density))

stopifnot(
  nrow(dfw_counties_density) == 80,
  !anyNA(dfw_counties_density),
  all(dfw_counties_density$Population_Density > 0),
  anyDuplicated(
    dfw_counties_density[c("County", "Year")]
  ) == 0
)

## Home-Ownership rate (using the 2020-2024 ACS data)
dfw_counties_homeownership <- tidycensus::get_acs(
  geography = "county",
  variables = c(
    Occupied_Housing = "B25003_001",
    Owner_Occupied = "B25003_002"
  ),
  state = "TX",
  county = unique(dfw_counties_population$County),
  year = 2024,
  survey = "acs5",
  output = "wide"
) %>%
  transmute(
    County = sub(" County, Texas$", "", NAME),
    Occupied_Housing = Occupied_HousingE,
    Owner_Occupied = Owner_OccupiedE,
    Homeownership_Rate = 100 * Owner_Occupied / Occupied_Housing
  ) %>%
  arrange(County)

### Checking integrity
View(dfw_counties_homeownership)
dim(dfw_counties_homeownership)
colSums(is.na(dfw_counties_homeownership))

stopifnot(
  nrow(dfw_counties_homeownership) == 16,
  !anyNA(dfw_counties_homeownership),
  all(dfw_counties_homeownership$Occupied_Housing > 0),
  all(between(dfw_counties_homeownership$Homeownership_Rate, 0, 100)),
  anyDuplicated(dfw_counties_homeownership$County) == 0
)

## Multifamily housing share (2020–2024 ACS)
dfw_counties_multifamily <- tidycensus::get_acs(
  geography = "county",
  variables = c(
    Total_Housing = "B25024_001",
    Units_2 = "B25024_004",
    Units_3_4 = "B25024_005",
    Units_5_9 = "B25024_006",
    Units_10_19 = "B25024_007",
    Units_20_49 = "B25024_008",
    Units_50_Plus = "B25024_009"
  ),
  state = "TX",
  county = unique(dfw_counties_population$County),
  year = 2024,
  survey = "acs5",
  output = "wide"
) %>%
  transmute(
    County = sub(" County, Texas$", "", NAME),
    Total_Housing = Total_HousingE,
    Multifamily_Units = Units_2E +
      Units_3_4E +
      Units_5_9E +
      Units_10_19E +
      Units_20_49E +
      Units_50_PlusE,
    Multifamily_Share = 100 * Multifamily_Units / Total_Housing
  ) %>%
  arrange(County)

### Checking integrity
View(dfw_counties_multifamily)
dim(dfw_counties_multifamily)
colSums(is.na(dfw_counties_multifamily))

stopifnot(
  nrow(dfw_counties_multifamily) == 16,
  !anyNA(dfw_counties_multifamily),
  all(dfw_counties_multifamily$Total_Housing > 0),
  all(between(dfw_counties_multifamily$Multifamily_Share, 0, 100)),
  anyDuplicated(dfw_counties_multifamily$County) == 0
)

## Combining all the housing data
dfw_counties_housing <- dfw_counties_homeownership %>%
  left_join(
    dfw_counties_multifamily,
    by = "County"
  ) %>%
  arrange(County)

### Checking integrity
View(dfw_counties_housing)
dim(dfw_counties_housing)
colSums(is.na(dfw_counties_housing))

stopifnot(
  nrow(dfw_counties_housing) == 16,
  !anyNA(dfw_counties_housing),
  anyDuplicated(dfw_counties_housing$County) == 0
)

## Exporting the data
write_csv(
  dfw_counties_income,
  "data/data_compiled/dfw_counties_income.csv"
)

write_csv(
  dfw_counties_population,
  "data/data_compiled/dfw_counties_population.csv"
)

write_csv(
  dfw_counties_density,
  "data/data_compiled/dfw_counties_density.csv"
)

write_csv(
  dfw_counties_housing,
  "data/data_compiled/dfw_counties_housing.csv"
)


# ==============================================================================
# Final Analytical Dataset
# January snapshots, 2022-2026
# 16 DFW counties, 80 county-year observations
#
# Population: Annual July estimates, preceding year
# Land area: 2025 TIGER county boundaries
# Income and housing: 2020-2024 ACS (fixed across years)
dfw_ev_analysis <- read_csv(
  "data/data_compiled/dfw_ev_annual.csv",
  show_col_types = FALSE
) %>%
  left_join(
    read_csv(
      "data/data_compiled/dfw_counties_income.csv",
      show_col_types = FALSE
    ),
    by = "County"
  ) %>%
  left_join(
    read_csv(
      "data/data_compiled/dfw_counties_density.csv",
      show_col_types = FALSE
    ),
    by = c("County", "Year")
  ) %>%
  left_join(
    read_csv(
      "data/data_compiled/dfw_counties_housing.csv",
      show_col_types = FALSE
    ),
    by = "County"
  ) %>%
  arrange(Year, County)

### Checking integrity
View(dfw_ev_analysis)
dim(dfw_ev_analysis)
str(dfw_ev_analysis)
colSums(is.na(dfw_ev_analysis))
table(dfw_ev_analysis$Year)

stopifnot(
  nrow(dfw_ev_analysis) == 80,
  ncol(dfw_ev_analysis) == 21,
  anyDuplicated(
    dfw_ev_analysis[c("County", "Year")]
  ) == 0
)

## Calculating derived indicators
dfw_ev_analysis <- dfw_ev_analysis %>%
  mutate(
    EV_per_Port = if_else(
      Charging_Ports > 0,
      EV_Registrations / Charging_Ports,
      NA_real_
    ),
    EV_per_1000 = 1000 * EV_Registrations / Population,
    Ports_per_1000 = 1000 * Charging_Ports / Population
  )

### Checking integrity
View(dfw_ev_analysis)
dim(dfw_ev_analysis)
colSums(is.na(dfw_ev_analysis))

stopifnot(
  nrow(dfw_ev_analysis) == 80,
  ncol(dfw_ev_analysis) == 24,
  all(dfw_ev_analysis$Population > 0),
  !anyNA(dfw_ev_analysis$EV_per_1000),
  anyDuplicated(
    dfw_ev_analysis[c("County", "Year")]
  ) == 0
)

## Final analytical dataset validation
stopifnot(
  nrow(dfw_ev_analysis) == 80,
  ncol(dfw_ev_analysis) == 24,
  n_distinct(dfw_ev_analysis$County) == 16,
  all(table(dfw_ev_analysis$Year) == 16),
  anyDuplicated(
    dfw_ev_analysis[c("County", "Year")]
  ) == 0
)

### Checking missing observations
colSums(is.na(dfw_ev_analysis))

## Exporting the final analytical dataset
write_csv(
  dfw_ev_analysis,
  "data/data_compiled/dfw_ev_analysis.csv"
)