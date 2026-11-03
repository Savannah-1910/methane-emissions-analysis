# 02_clean_ghgrp.R
# Turn the raw Subpart W downloads into two analysis tables:
#   - emissions_by_source.rds : facility x year x segment x source type
#   - facility_year.rds       : facility x year x segment totals, with location
# Emissions are in metric tons of each gas (not CO2e).

library(tidyverse)
library(here)

raw_dir  <- here("data", "raw")
proc_dir <- here("data", "processed")
dir.create(proc_dir, showWarnings = FALSE)

# Read everything as text, then convert explicitly. EPA writes zero as
# "0E-10", which readr's type guessing reads as text, not a number.
em_raw <- read_csv(file.path(raw_dir, "subpart_w_emissions.csv"),
                   col_types = cols(.default = col_character()))
fa_raw <- read_csv(file.path(raw_dir, "subpart_w_facilities.csv"),
                   col_types = cols(.default = col_character()))


# Source types ---------------------------------------------------------------
# The same emission source is named three ways over time:
#   2011-2014  "PneumaticDeviceVentingDetails"
#   2015+      "Natural Gas Pneumatic Devices [98.236(b)]"
#   2015-2017  "Natural Gas Pneumatic Devices [98.236(c)(1)]" (older citation)
# Strip the citation and punctuation to get a key, then map keys to one name.
# Distribution leaks were their own category before 2015 ("Local Distribution
# Companies") and moved into equipment leaks after, so both map to
# "Equipment leaks" to avoid a false break in the trend.
# Order matters: EOR pump blowdowns must match before generic "blowdown",
# and pneumatic pumps before pneumatic devices.
source_type_from <- function(category) {
  key <- category |>
    str_remove("\\[.*$") |>
    str_remove_all("[^A-Za-z]") |>
    str_to_lower() |>
    str_remove("details$")

  case_when(
    str_detect(key, "^(facilityoverview|onshoreproduction|subbasinselection)$")
                                                 ~ "(not an emission source)",
    str_detect(key, "enhancedoilrecovery")      ~ "Enhanced oil recovery",
    str_detect(key, "pneumaticpump")            ~ "Pneumatic pumps",
    str_detect(key, "pneumaticdevice")          ~ "Pneumatic devices",
    str_detect(key, "equipmentleak|localdistribution")
                                                 ~ "Equipment leaks",
    str_detect(key, "liquidsunloading|wellventing")
                                                 ~ "Liquids unloading",
    str_detect(key, "completion")               ~ "Completions & workovers",
    str_detect(key, "welltesting")              ~ "Well testing",
    str_detect(key, "associatedgas")            ~ "Associated gas venting & flaring",
    str_detect(key, "flarestack")               ~ "Flare stacks",
    str_detect(key, "blowdown")                 ~ "Blowdown vent stacks",
    str_detect(key, "tank")                     ~ "Storage tanks",
    str_detect(key, "acidgas")                  ~ "Acid gas removal",
    str_detect(key, "dehydrator")               ~ "Dehydrators",
    str_detect(key, "centrifugal")              ~ "Centrifugal compressors",
    str_detect(key, "reciprocating")            ~ "Reciprocating compressors",
    str_detect(key, "offshore")                 ~ "Offshore production",
    str_detect(key, "combustion")               ~ "Combustion",
  )
}


# Industry segments ----------------------------------------------------------
# Short names, plus the supply-chain stage each segment belongs to.
segment_from <- function(segment) {
  case_when(
    str_detect(segment, "^Onshore petroleum and natural gas production") ~ "Onshore production",
    str_detect(segment, "^Offshore")                     ~ "Offshore production",
    str_detect(segment, "gathering and boosting")        ~ "Gathering & boosting",
    str_detect(segment, "processing")                    ~ "Processing",
    str_detect(segment, "transmission compression")      ~ "Transmission compression",
    str_detect(segment, "transmission pipeline")         ~ "Transmission pipeline",
    str_detect(segment, "^Underground")                  ~ "Underground storage",
    str_detect(segment, "^Liquefied natural gas")        ~ "LNG storage",
    str_detect(segment, "^LNG import")                   ~ "LNG import/export",
    str_detect(segment, "distribution")                  ~ "Distribution",
  )
}

stage_from <- function(segment) {
  case_when(
    segment %in% c("Onshore production", "Offshore production",
                   "Gathering & boosting")                ~ "Upstream",
    segment == "Distribution"                             ~ "Downstream",
    !is.na(segment)                                       ~ "Midstream",
  )
}


# Emissions by source --------------------------------------------------------
emissions_by_source <- em_raw |>
  transmute(
    facility_id   = as.integer(facility_id),
    year          = as.integer(reporting_year),
    segment       = segment_from(industry_segment),
    source_type   = source_type_from(reporting_category),
    # Basins are reported as "430 - Permian Basin"; blank for non-upstream.
    basin_code    = na_if(str_trim(str_extract(basin_associated_with_facility, "^[^-]+")), ""),
    basin         = na_if(str_trim(str_remove(basin_associated_with_facility, "^[^-]+-")), ""),
    ch4_t         = as.numeric(total_reported_ch4_emissions),
    co2_t         = as.numeric(total_reported_co2_emissions),
    n2o_t         = as.numeric(total_reported_n2o_emissions),
    raw_segment   = industry_segment,
    raw_category  = reporting_category
  )

# Stop if EPA adds a category or segment the mappings above don't cover,
# rather than silently dropping its emissions.
unmapped <- emissions_by_source |>
  filter(is.na(source_type) | is.na(segment)) |>
  distinct(raw_segment, raw_category)
if (nrow(unmapped) > 0) {
  print(unmapped)
  stop("Unmapped Subpart W categories or segments; update the mappings.")
}

emissions_by_source <- emissions_by_source |>
  filter(source_type != "(not an emission source)") |>
  mutate(stage = stage_from(segment), .after = segment) |>
  select(-raw_segment, -raw_category)

# Basin is blank in every 2011-2014 record. An onshore production facility
# is defined by its basin (one operator's wells in one basin), so fill those
# years from the facility's own 2015+ reports. Facilities that stopped
# reporting before 2015 stay missing. Gathering & boosting has no basin in
# this table at all.
basin_lookup <- emissions_by_source |>
  filter(segment == "Onshore production", !is.na(basin)) |>
  count(facility_id, basin_code, basin) |>
  slice_max(n, by = facility_id, with_ties = FALSE) |>
  select(-n)

emissions_by_source <- emissions_by_source |>
  left_join(basin_lookup, by = "facility_id", suffix = c("", "_later")) |>
  mutate(
    basin_from_later_year = segment == "Onshore production" &
                            is.na(basin) & !is.na(basin_later),
    basin_code = if_else(basin_from_later_year, basin_code_later, basin_code),
    basin      = if_else(basin_from_later_year, basin_later, basin)
  ) |>
  select(-ends_with("_later"))


# Facility locations ---------------------------------------------------------
# One row per facility per year. For onshore production and gathering &
# boosting, a "facility" is all of one operator's wells in one basin, so the
# coordinates are a single representative point, not a well site.
facilities <- fa_raw |>
  transmute(
    facility_id    = as.integer(facility_id),
    year           = as.integer(year),
    facility_name,
    parent_company,
    state,
    county,
    county_fips,
    latitude       = as.numeric(latitude),
    longitude      = as.numeric(longitude),
    naics_code
  )


# Facility-year totals -------------------------------------------------------
# A facility can report under more than one segment, so the grain is
# facility x year x segment.
facility_year <- emissions_by_source |>
  group_by(facility_id, year, segment, stage, basin_code, basin,
           basin_from_later_year) |>
  summarise(across(c(ch4_t, co2_t, n2o_t), \(x) sum(x, na.rm = TRUE)),
            .groups = "drop") |>
  left_join(facilities, by = c("facility_id", "year"))


# Checks ---------------------------------------------------------------------
# Cleaning should regroup emissions, never add or lose them.
raw_total   <- sum(as.numeric(em_raw$total_reported_ch4_emissions), na.rm = TRUE)
clean_total <- sum(facility_year$ch4_t)
stopifnot(abs(raw_total - clean_total) / raw_total < 1e-9)

stopifnot(
  !anyNA(facility_year$latitude),
  !anyDuplicated(select(facility_year, facility_id, year, segment))
)


write_rds(emissions_by_source, file.path(proc_dir, "emissions_by_source.rds"))
write_rds(facility_year,       file.path(proc_dir, "facility_year.rds"))
message("emissions_by_source: ", nrow(emissions_by_source), " rows")
message("facility_year: ",       nrow(facility_year),       " rows")
