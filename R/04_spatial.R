# 04_spatial.R
# Q3  Where are reported methane emissions concentrated?
#   a. map of every reporting facility, 2023
#   b. hotspot analysis (Getis-Ord Gi*) of county totals, for segments whose
#      coordinates are real sites
#   c. upstream emissions by basin
#
# Which coordinates mean what:
#   - Onshore production and gathering & boosting: one point stands for all of
#     an operator's wells in a basin. Not a site.
#   - Distribution and transmission pipeline: one point stands for a whole
#     service territory or pipeline system. Not a site.
#   - Processing, transmission compression, underground storage, and LNG:
#     the point is the plant or station. These are the only segments used for
#     the hotspot analysis.
# Lower 48 only: Gi* needs contiguous neighbors, and Alaska and Hawaii have none.

library(tidyverse)
library(sf)
library(tigris)
library(spdep)
library(scales)
library(here)

options(tigris_use_cache = TRUE)

proc_dir <- here("data", "processed")
fig_dir  <- here("output", "figures")
tab_dir  <- here("output", "tables")

facility_year <- read_rds(file.path(proc_dir, "facility_year.rds"))

map_year      <- 2023
albers        <- 5070   # CONUS Albers equal-area, in meters
non_conus_fips <- c("02", "15", "60", "66", "69", "72", "78")
non_conus_abbr <- c("AK", "HI", "PR", "VI", "GU", "MP", "AS")
site_segments <- c("Processing", "Transmission compression", "Underground storage",
                   "LNG storage", "LNG import/export")


# Chart style (matches 03_trends_and_tests.R) ---------------------------------
ink      <- "#0b0b0b"
ink_soft <- "#52514e"
surface  <- "#fcfcfb"
land     <- "#f0efec"
blue     <- "#2a78d6"
orange   <- "#eb6834"
aqua     <- "#1baf7a"
hot      <- "#d03b3b"
cold     <- "#2a78d6"

theme_map <- function() {
  theme_void(base_size = 12) +
    theme(
      plot.background       = element_rect(fill = surface, colour = NA),
      text                  = element_text(colour = ink),
      plot.title            = element_text(face = "bold", size = 14),
      plot.subtitle         = element_text(colour = ink_soft, margin = margin(b = 8)),
      plot.caption          = element_text(colour = ink_soft, size = 9, hjust = 0),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.margin           = margin(12, 12, 12, 12),
      legend.position       = "bottom",
      legend.title          = element_text(colour = ink_soft, size = 10),
      legend.text           = element_text(colour = ink_soft)
    )
}

save_fig <- function(plot, name, width = 9, height = 6.2) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 200, bg = surface)
}

source_note <- "Source: EPA Greenhouse Gas Reporting Program, Subpart W; U.S. Census Bureau boundaries."


# Boundaries -----------------------------------------------------------------
states <- states(cb = TRUE, resolution = "20m", year = map_year, progress_bar = FALSE) |>
  filter(!STATEFP %in% non_conus_fips) |>
  st_transform(albers)

counties <- counties(cb = TRUE, resolution = "20m", year = map_year, progress_bar = FALSE) |>
  filter(!STATEFP %in% non_conus_fips) |>
  st_transform(albers) |>
  select(GEOID, county = NAME, state = STUSPS)


# Q3a. Facility map ----------------------------------------------------------
facilities <- facility_year |>
  filter(year == map_year, !state %in% non_conus_abbr) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(albers) |>
  mutate(stage = factor(stage, levels = c("Upstream", "Midstream", "Downstream"))) |>
  arrange(desc(ch4_t))   # draw big circles first so small ones stay visible

fig_map <- ggplot() +
  geom_sf(data = states, fill = land, colour = "white", linewidth = 0.4) +
  geom_sf(data = facilities, aes(size = ch4_t / 1e3, fill = stage),
          shape = 21, colour = surface, stroke = 0.25, alpha = 0.85) +
  scale_fill_manual(values = c(Upstream = blue, Midstream = orange, Downstream = aqua),
                    name = NULL) +
  scale_size_area(max_size = 10, breaks = c(1, 10, 50), name = "Thousand t CH4") +
  guides(fill = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = sprintf("Every facility reporting under Subpart W, %d", map_year),
    subtitle = "Circle area shows reported methane",
    caption  = paste0("Upstream and distribution points are representative locations for a basin ",
                      "or service territory, not individual sites. Lower 48 only.\n", source_note)
  ) +
  theme_map()

save_fig(fig_map, "05_facility_map")


# Q3b. Hotspots of site-level emissions ---------------------------------------
# Assign each site to the county it sits in, then total by county. Counties
# with no site get zero. log1p() tames the heavy right skew so a single giant
# plant doesn't dominate every neighborhood.
county_ch4 <- facilities |>
  filter(segment %in% site_segments) |>
  st_join(counties["GEOID"]) |>
  st_drop_geometry() |>
  filter(!is.na(GEOID)) |>
  group_by(GEOID) |>
  summarise(ch4_t = sum(ch4_t), n_sites = n())

county_values <- counties |>
  left_join(county_ch4, by = "GEOID") |>
  mutate(
    ch4_t   = replace_na(ch4_t, 0),
    n_sites = replace_na(n_sites, 0L),
    log_ch4 = log1p(ch4_t)
  )

# Neighbors share a border or a corner (queen contiguity). A handful of
# island counties have none; zero.policy keeps them in with no neighbors.
neighbors <- poly2nb(county_values, queen = TRUE)

# Global test: are high-emitting counties next to each other more than chance?
moran <- moran.test(county_values$log_ch4,
                    nb2listw(neighbors, style = "W", zero.policy = TRUE),
                    zero.policy = TRUE)

# Local test: Gi* compares each county-plus-neighbors total to the national
# average, giving a z-score per county. With ~3,100 counties tested at once,
# p-values are adjusted with the Benjamini-Hochberg false discovery rate.
gi_star <- localG(county_values$log_ch4,
                  nb2listw(include.self(neighbors), style = "W", zero.policy = TRUE),
                  zero.policy = TRUE)

county_values <- county_values |>
  mutate(
    gi_z    = as.numeric(gi_star),
    p_fdr   = p.adjust(2 * pnorm(-abs(gi_z)), method = "BH"),
    cluster = case_when(
      p_fdr < 0.05 & gi_z > 0 ~ "Hot spot",
      p_fdr < 0.05 & gi_z < 0 ~ "Cold spot",
      TRUE                    ~ "Not significant"
    ) |> factor(levels = c("Hot spot", "Not significant", "Cold spot"))
  )

hotspot_summary <- county_values |>
  st_drop_geometry() |>
  group_by(cluster) |>
  summarise(counties = n(), sites = sum(n_sites), ch4_t = sum(ch4_t)) |>
  mutate(share_of_site_ch4 = ch4_t / sum(ch4_t))

hotspot_counties <- county_values |>
  st_drop_geometry() |>
  as_tibble() |>
  filter(cluster == "Hot spot") |>
  arrange(desc(ch4_t)) |>
  select(GEOID, county, state, n_sites, ch4_t, gi_z, p_fdr)

write_csv(hotspot_summary,  file.path(tab_dir, "hotspot_summary.csv"))
write_csv(hotspot_counties, file.path(tab_dir, "hotspot_counties.csv"))

hot_share <- hotspot_summary |> filter(cluster == "Hot spot") |> pull(share_of_site_ch4)

fig_hotspots <- ggplot() +
  geom_sf(data = county_values, aes(fill = cluster), colour = "white", linewidth = 0.05) +
  geom_sf(data = states, fill = NA, colour = "white", linewidth = 0.4) +
  # Counties without sites are all zero, so cold spots rarely survive the
  # FDR adjustment; the legend shows only the classes that occur.
  scale_fill_manual(values = c(`Hot spot` = hot, `Not significant` = land, `Cold spot` = cold),
                    name = NULL, drop = TRUE) +
  labs(
    title    = sprintf("Hot-spot counties hold %.0f%% of methane from midstream sites",
                       hot_share * 100),
    subtitle = sprintf("Getis-Ord Gi* clusters of county methane totals, %d (FDR-adjusted p < 0.05)",
                       map_year),
    caption  = paste0("Counties' log(1 + t CH4) from processing plants, transmission compressor stations, ",
                      "underground storage, and LNG facilities; queen contiguity.\n",
                      sprintf("Global Moran's I = %.2f (p < 0.001). ", moran$estimate[["Moran I statistic"]]),
                      source_note)
  ) +
  theme_map()

save_fig(fig_hotspots, "06_hotspots")


# Q3c. Upstream by basin -----------------------------------------------------
# Basin is the meaningful geography for onshore production. Gathering &
# boosting has no basin in this data, so it is left out here.
basins <- facility_year |>
  filter(year == map_year, segment == "Onshore production", !is.na(basin)) |>
  group_by(basin) |>
  summarise(ch4_t = sum(ch4_t), facilities = n()) |>
  mutate(share = ch4_t / sum(ch4_t)) |>
  arrange(desc(ch4_t))

write_csv(basins, file.path(tab_dir, "onshore_production_by_basin.csv"))

top_basins <- basins |>
  mutate(basin = if_else(row_number() <= 10, basin, "All other basins")) |>
  group_by(basin) |>
  summarise(ch4_t = sum(ch4_t), share = sum(share)) |>
  mutate(basin = fct_reorder(basin, ch4_t) |> fct_relevel("All other basins"))

top_basin <- basins |> slice(1)

fig_basins <- top_basins |>
  ggplot(aes(ch4_t / 1e3, basin)) +
  geom_col(fill = blue, width = 0.7) +
  geom_text(aes(label = sprintf("%s kt  (%.0f%%)", comma(round(ch4_t / 1e3)), share * 100)),
            hjust = -0.08, colour = ink_soft, size = 3.4) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.25))) +
  labs(
    title    = sprintf("The %s alone reports %.0f%% of onshore production methane",
                       top_basin$basin, top_basin$share * 100),
    subtitle = sprintf("Reported CH4 from onshore production by basin, %d (thousand metric tons)", map_year),
    x = NULL, y = NULL,
    caption  = "Source: EPA Greenhouse Gas Reporting Program, Subpart W."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background       = element_rect(fill = surface, colour = NA),
    panel.grid.minor      = element_blank(),
    panel.grid.major.y    = element_blank(),
    panel.grid.major.x    = element_line(colour = "#e4e3df", linewidth = 0.3),
    axis.text             = element_text(colour = ink_soft),
    plot.title            = element_text(face = "bold", size = 14),
    plot.subtitle         = element_text(colour = ink_soft, margin = margin(b = 10)),
    plot.caption          = element_text(colour = ink_soft, size = 9, hjust = 0),
    plot.title.position   = "plot",
    plot.caption.position = "plot"
  )

save_fig(fig_basins, "07_basins", width = 8, height = 5)


# Print results --------------------------------------------------------------
print(moran)
print(hotspot_summary, width = Inf)
print(head(hotspot_counties, 15), width = Inf)
print(head(basins, 10), width = Inf)
