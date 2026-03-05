# Kills my PC. Need to figure out a work around

library(data.table)
library(arrow)
library(dplyr)

# Detections --------------------------------------------------------------

ebd <- fread(
  "data/ebd_eucdov_smp_relJan-2026.txt",
  sep         = "\t",
  quote       = "",
  encoding    = "UTF-8",
  fill        = TRUE,
  na.strings  = ""
)

usa <- ebd[
  `COUNTRY CODE` == "US" &
    `EXOTIC CODE` == "N" &
    year(`OBSERVATION DATE`) >= 1980L &
    APPROVED == 1L
]

usa[, year := year(`OBSERVATION DATE`)]

cols <- c(
  "SAMPLING EVENT IDENTIFIER",
  "LATITUDE", "LONGITUDE",
  "year",
  "PROTOCOL NAME",
  "DURATION MINUTES",
  "EFFORT DISTANCE KM",
  "NUMBER OBSERVERS",
  "ALL SPECIES REPORTED",
  "OBSERVATION COUNT"
)

setdiff(cols, names(usa))

usa <- usa[, ..cols]

setnames(usa, c(
  "event_id", "lat", "lon", "year",
  "protocol", "duration", "distance",
  "observers", "complete", "count"
))

usa[, detected := fcase(
  count == "X",                                    1L,
  suppressWarnings(as.numeric(count)) > 0,         1L,
  default =                                        NA_integer_
)]

usa <- usa[
  complete == 1L &
    !is.na(duration) & duration > 0 &
    !is.na(lat) & !is.na(lon) &
    protocol %in% c("Stationary", "Traveling", "Area")
]

nrow(usa)
usa[, .N, by = detected]
usa[, range(year)]

# Surveys -----------------------------------------------------------------

smp <- open_dataset(
  "data/ebd_sampling_relJan-2026.txt",
  format    = "tsv",
  col_names = col_names
) |>
  filter(
    `COUNTRY CODE` == "US",
    `ALL SPECIES REPORTED` == "1",
    `PROTOCOL NAME` %in% c("Stationary", "Traveling", "Area")
  ) |>
  select(
    `SAMPLING EVENT IDENTIFIER`,
    LATITUDE,
    LONGITUDE,
    `OBSERVATION DATE`,
    `PROTOCOL NAME`,
    `DURATION MINUTES`,
    `EFFORT DISTANCE KM`,
    `NUMBER OBSERVERS`
  ) |>
  collect()