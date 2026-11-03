# Methane Emissions from U.S. Oil & Gas: Sources, Trends, and Hot Spots

Which parts of the U.S. petroleum and natural gas supply chain report the most
methane, is the reported decline real, and where are emissions concentrated?

This project analyzes facility-level data reported to the EPA Greenhouse Gas
Reporting Program (GHGRP) under **Subpart W** (Petroleum and Natural Gas
Systems), 2011–2023: about 500,000 records from 3,400 facilities, pulled from
EPA's Envirofacts API and analyzed in R.

## Summary

- **Two equipment types dominate.** Pneumatic devices and equipment leaks make
  up two-thirds of reported methane.
- **Reported methane fell 33% from 2016 to 2023, and most of the decline is
  real reduction at facilities that kept reporting.** Facilities entering and
  leaving the program explain the rest. A typical continuing facility's
  emissions fell about 29%.
- **Emissions cluster geographically.** 205 counties, 7% of the U.S. total,
  hold 57% of methane from processing plants, compressor stations, and
  storage sites, led by the Permian Basin and the Gulf Coast.
- **These are reported, calculated emissions, not measurements.** Independent
  aerial and satellite studies generally find more methane than inventories
  report.

## Research questions

1. **Sources.** Which industry segments and emission source types account for
   most reported methane?
2. **Trends.** Reported methane fell from 2016 to 2023. Is that reduction at
   facilities, or facilities leaving the program?
3. **Geography.** Are there statistically significant spatial hot spots?

## Findings

Figures are in `output/figures/`, result tables in `output/tables/`.

### 1. Two source types dominate

Pneumatic devices (36%) and equipment leaks (32%) made up 67% of reported
methane in 2023. These are also the sources federal oil and gas methane
standards focus on most.

![Reported methane by source type, 2023](output/figures/01_sources.png)

### 2. The 2016 jump is a reporting change; the decline since is not

Reported methane rose sharply in 2016 because gathering & boosting and
transmission pipelines entered the program that year, adding about 250
facilities. It then fell 33%, from 3.60 to 2.42 million t, by 2023. All
change comparisons start in 2016, the first year with today's segments.

![Reported methane by supply-chain stage](output/figures/02_trend_by_stage.png)

### 3. Facilities that kept reporting account for 59% of the net decline

| Component, 2016 → 2023 | kt CH4 |
|---|---|
| Change at 1,543 continuing facility-segments | −696 |
| 667 facility-segments that exited | −904 |
| 730 facility-segments that entered | +417 |
| **Net change** | **−1,183** |

Exits and entries are large in upstream, where a "facility" is one operator
in one basin, so an acquisition retires one facility ID and creates another.
Part of this turnover is ownership change, not shutdowns.

![Decomposition of the 2016–2023 change](output/figures/03_decomposition.png)

### 4. The decline at continuing facilities is statistically clear

Among the 1,529 facility-segments with positive emissions in both years, the
typical (geometric mean) change was **−28.9% (95% CI −33.3% to −24.3%)**.
A paired t-test on the change in log emissions gives t = −10.6, p < 0.001; a
Wilcoxon signed-rank test agrees. 63% of these facility-segments declined.

### 5. Within the same facility, emissions fell in every segment

A log-linear regression with facility fixed effects, which compares each
facility only with itself, estimates a typical **−5.2% per year (95% CI
−5.9% to −4.4%)** across all segments, 2016–2023. Standard errors are
clustered by facility. Every segment's confidence interval is below zero,
from −1.8%/yr in distribution to −7.9%/yr in onshore production.

![Within-facility annual change by segment](output/figures/04_within_facility_trend.png)

### 6. Midstream methane clusters in producing regions

Only processing plants, compressor stations, underground storage, and LNG
facilities have coordinates that mark a real site, so the spatial tests use
only those. They are summed by county (log scale, queen contiguity, lower 48).

- **Global Moran's I = 0.31 (z = 28.5, p < 0.001).** High-emitting counties
  sit next to each other far more often than chance would produce.
- **Getis-Ord Gi\* hot spots.** With Benjamini-Hochberg false discovery rate
  correction across ~3,100 county tests, 205 hot-spot counties hold 57% of
  midstream-site methane. The leaders are the Permian (Reeves, Upton,
  Winkler, Pecos, and Midland in Texas; Eddy in New Mexico), the
  Texas–Louisiana Gulf Coast, the Anadarko, and the Marcellus.
- **No cold spots.** Counties without sites are all zero, and a cluster of
  zeros is not unusual enough to be significant.

![Methane hot-spot counties](output/figures/06_hotspots.png)

![Every reporting facility, 2023](output/figures/05_facility_map.png)

### 7. One basin leads onshore production

The Permian reports 19% of onshore production methane (210 kt), followed by
the Gulf Coast (12%) and the Anadarko (10%). The top ten basins report 80%.

![Onshore production methane by basin](output/figures/07_basins.png)

## Limitations

- **Reported, not measured.** Subpart W emissions are mostly calculated from
  emission factors and equipment counts. A decline in reported emissions can
  reflect changes in equipment, practices, or calculation inputs, not only
  measured reductions.
- **Large sources only.** The program covers facilities above 25,000 t
  CO2e/yr; smaller sources are missing.
- **Coordinates are not always sites.** For onshore production and
  gathering & boosting, a facility is all of one operator's wells in a basin,
  and its coordinates are one representative point. Distribution and
  transmission pipeline points stand for a whole service territory or
  system. Spatial tests therefore use only site-level segments, and
  upstream geography is analyzed by basin.
- **County size varies.** A large western county can hold several plants, so
  county hot spots partly reflect county area.
- **Data ends in 2023.** Reporting-year 2024+ data had not been published as
  of November 2026.

## Data

| Source | What | Access |
|---|---|---|
| EPA GHGRP, Envirofacts API | Subpart W emissions by facility, segment, and source type; facility locations | Public, no key |
| U.S. Census Bureau (via `tigris`) | State and county boundaries | Public, no key |

## Reproduce

```r
source("R/01_download_ghgrp.R")   # ~10 min; cached after the first run
source("R/02_clean_ghgrp.R")
source("R/03_trends_and_tests.R")
source("R/04_spatial.R")          # downloads Census boundaries on first run
```

Requires R ≥ 4.4 with `tidyverse`, `httr2`, `here`, `fixest`, `scales`, `sf`,
`tigris`, and `spdep`.

```
R/                 analysis scripts, run in numbered order
data/raw/          downloaded source data (not committed)
data/processed/    cleaned analysis tables (not committed)
output/figures/    charts and maps
output/tables/     result tables (decomposition, tests, regressions, hot spots)
```

## Cleaning decisions

- **Numeric parsing.** EPA writes zero as `0E-10`, which readr's type
  guessing treats as text, so every column is read as text and converted
  explicitly.
- **Source types.** The same source appears under three naming schemes:
  2011–2014 camel case, 2015+ names with new rule citations, and 2015–2017
  names with older citations. All 68 raw names map to 18 source types, and
  the script stops if EPA introduces a name the mapping does not cover.
  Distribution leaks were reported as "Local Distribution Companies" before
  2015 and as equipment leaks after, so both map to *Equipment leaks*. Every
  source type continues smoothly across 2014→2015, which checks the mapping.
- **Non-emission records.** "Facility Overview", "Onshore Production
  [98.236(aa)(1)]", and "Sub-Basin Selection" carry activity data, not
  emissions, and are dropped. Their reported CH4 is zero.
- **Basins.** Basin is blank in every 2011–2014 record. Onshore production
  facilities are defined by basin, so those years are filled from the same
  facility's 2015+ reports (`basin_from_later_year = TRUE`). This covers
  90–97% of 2011–2014 onshore production CH4; facilities that stopped
  reporting before 2015 stay missing. Gathering & boosting has no basin in
  this table.
- **Checks.** Total CH4 is identical before and after cleaning, every
  facility-year has coordinates, and facility × year × segment is unique.

| Cleaned table | Grain |
|---|---|
| `emissions_by_source.rds` | facility × year × segment × source type |
| `facility_year.rds` | facility × year × segment, with location, state, county FIPS, parent company |

Emissions are in metric tons of each gas (CH4, CO2, N2O), not CO2-equivalent.

## Known data quirks

- **County names** are inconsistent ("DUTCHESS" vs "DUTCHESS COUNTY"); join
  on `county_fips`.
- **Parent company** names vary in spelling and case across years and need
  their own cleaning before any company-level analysis.

## Possible extensions

- **Equity.** Compare demographics of census tracts near hot-spot sites with
  state baselines (Census ACS).
- **Intensity.** Divide emissions by gas production (EIA) to compare basins
  on methane per unit of gas produced.
- **Measured vs. reported.** Compare reported basin totals with aerial or
  satellite methane estimates.
