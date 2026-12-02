library(readxl)
library(readr)
library(dplyr)
library(sf)
library(tidyr)
library(tigris)
library(tidycensus)
library(purrr)
library(ggplot2)

# ============================================================
# COMPILED DATASETS
# Study period: September 2021 - January 2026
# Geographic coverage: 16 DFW counties
#
# All compiled datasets are saved in data/data_compiled/
#
# dfw_ev_registrations.csv (848 x 4)
#   Monthly EV registrations by county.
#   Source: DFW Clean Cities.
#
# dfw_ev_stations.csv (47,769 x 10)
#   Individual charging station locations and port counts
#   by month. Intended for station-level mapping.
#   Source: AFDC.
#
# dfw_ev_infrastructure.csv (848 x 7)
#   Monthly charging station and port counts by county.
#   Aggregated from dfw_ev_stations.
#
# dfw_ev_monthly.csv (848 x 9)
#   Combined EV registration and infrastructure data
#   for all 53 monthly snapshots.
#
# dfw_ev_annual.csv (80 x 10)
#   Annual January snapshots from 2022 to 2026.
#   PRIMARY DATASET FOR THE FINAL PROJECT.
#
# Notes:
# - Missing county-month infrastructure observations are
#   retained as NA rather than replaced with zero.
# - June 2024 EV registrations were corrected for verified
#   double counting in the original DFWCC workbook.
# - January 2022 EV registration report is dated Jan 11,
#   while the corresponding AFDC snapshot is dated Jan 1.


# ============================================================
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

# ============================================================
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


# ============================================================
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


# ============================================================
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

# ============================================================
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

## Checking integrity
View(dfw_counties_income)
dim(dfw_counties_income)
colSums(is.na(dfw_counties_income))

stopifnot(
  nrow(dfw_counties_income) == 16,
  !anyNA(dfw_counties_income),
  anyDuplicated(dfw_counties_income$County) == 0
)

## Exporting income data
write_csv(
  dfw_counties_income,
  "data/data_compiled/dfw_counties_income.csv"
)