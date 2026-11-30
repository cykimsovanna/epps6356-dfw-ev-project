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

