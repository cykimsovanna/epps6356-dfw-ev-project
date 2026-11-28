# ============================================================
# AFDC EV Charging Infrastructure Data (Sep 2021 - Jan 2026)
output_dir <- "data/data_afdc"

dir.create(
  output_dir,download_afdc(as.Date("2021-09-01")),
  recursive = TRUE,
  showWarnings = FALSE
)

## Setting monthly snapshot dates
snapshot_dates <- seq.Date(
  from = as.Date("2021-09-01"),
  to   = as.Date("2026-01-01"),
  by   = "month"
)

## Download function
download_afdc <- function(date) {
  
  date <- as.Date(date)
  
  url <- sub(
    "2021-09-01",
    format(date, "%Y-%m-%d"),
    afdc_url,
    fixed = TRUE
  )
  filename <- file.path(
    output_dir,
    paste0("afdc_", format(date, "%Y%m%d"), ".csv")
  )
  # Skipping existing files
  if (file.exists(filename)) {
    message("Already downloaded: ", date)
    return(invisible(NULL))
  }
  # Downloading to a temporary file
  temp_file <- tempfile(fileext = ".csv")
  on.exit(unlink(temp_file), add = TRUE)
  download.file(
    url,
    destfile = temp_file,
    mode = "wb",
    quiet = TRUE
  )
  # Checking for station data
  headers <- names(read.csv(
    temp_file,
    nrows = 0,
    check.names = FALSE
  ))
  stopifnot(
    all(c("ID", "Latitude", "Longitude") %in% headers)
  )
  stopifnot(file.copy(temp_file, filename))
  message("Downloaded: ", date)
  Sys.sleep(2)
}

## Looping the download
for (i in seq_along(snapshot_dates)) {
  download_afdc(snapshot_dates[i])
}