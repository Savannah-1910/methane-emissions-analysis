# 01_download_ghgrp.R
# Download EPA GHGRP Subpart W (Petroleum and Natural Gas Systems) data from
# the Envirofacts API:
#   - emissions by facility x industry segment x source type, per year
#   - facility metadata (location, NAICS, parent company), per year
# Raw files are cached in data/raw/; delete a file to re-download it.

library(httr2)
library(readr)
library(dplyr)
library(purrr)
library(here)

base_url <- "https://data.epa.gov/efservice"
years    <- 2011:2023   # RY2024+ not published as of Nov 2026
page     <- 10000       # Envirofacts returns at most 10,000 rows per request

raw_dir <- here("data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

ef_request <- function(path) {
  request(paste0(base_url, "/", path)) |>
    req_retry(max_tries = 5, backoff = ~ 10) |>
    req_timeout(300)
}

ef_count <- function(query) {
  ef_request(paste0(query, "/COUNT/JSON")) |>
    req_perform() |>
    resp_body_json() |>
    pluck(1, "TOTALQUERYRESULTS")
}

# Read everything as character so pages always bind cleanly; types are set
# during cleaning.
ef_page <- function(query, start) {
  ef_request(sprintf("%s/ROWS/%d:%d/CSV", query, start, start + page - 1)) |>
    req_perform() |>
    resp_body_string() |>
    I() |>
    read_csv(col_types = cols(.default = col_character()), na = c("", "NA"))
}

ef_fetch <- function(query) {
  n <- ef_count(query)
  if (n == 0) return(tibble())
  map(seq(0, n - 1, by = page), \(start) ef_page(query, start)) |>
    list_rbind()
}

# Each year is saved as soon as it downloads, so a failure partway through
# only costs the year in progress. The yearly files are then combined.
download_by_year <- function(name, query_for_year) {
  year_dir <- file.path(raw_dir, name)
  dir.create(year_dir, showWarnings = FALSE)

  for (yr in years) {
    year_file <- file.path(year_dir, paste0(yr, ".csv"))
    if (file.exists(year_file)) next
    message(name, " ", yr)
    write_csv(ef_fetch(query_for_year(yr)), year_file)
  }

  out <- file.path(raw_dir, paste0(name, ".csv"))
  df <- list.files(year_dir, pattern = "\\.csv$", full.names = TRUE) |>
    map(\(f) read_csv(f, col_types = cols(.default = col_character()))) |>
    list_rbind()
  write_csv(df, out)
  message("Wrote ", nrow(df), " rows to ", out)
  invisible(out)
}

download_by_year(
  "subpart_w_emissions",
  \(yr) paste0("EF_W_EMISSIONS_SOURCE_GHG/reporting_year/", yr)
)

download_by_year(
  "subpart_w_facilities",
  \(yr) paste0("PUB_DIM_FACILITY/year/", yr, "/reported_subparts/CONTAINING/W")
)
