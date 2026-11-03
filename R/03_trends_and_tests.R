# 03_trends_and_tests.R
# Q1  Which sources drive reported methane?
# Q2  Reported CH4 fell ~33% from 2016 to 2023. Is that real reduction at
#     facilities, or facilities leaving the program?
#       a. decomposition: continuing facilities vs. exits vs. entries
#       b. paired t-test on continuing facilities' change, with a 95% CI
#       c. within-facility trend by segment (facility fixed effects)
# 2016 is the baseline because it is the first year with the current set of
# segments (gathering & boosting and transmission pipelines joined then).

library(tidyverse)
library(fixest)
library(scales)
library(here)

proc_dir <- here("data", "processed")
fig_dir  <- here("output", "figures")
tab_dir  <- here("output", "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

by_source     <- read_rds(file.path(proc_dir, "emissions_by_source.rds"))
facility_year <- read_rds(file.path(proc_dir, "facility_year.rds"))

base_year <- 2016
end_year  <- 2023


# Chart style ----------------------------------------------------------------
ink      <- "#0b0b0b"
ink_soft <- "#52514e"
surface  <- "#fcfcfb"
grid_col <- "#e4e3df"
blue     <- "#2a78d6"
orange   <- "#eb6834"
aqua     <- "#1baf7a"

theme_report <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background    = element_rect(fill = surface, colour = NA),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = grid_col, linewidth = 0.3),
      text               = element_text(colour = ink),
      axis.text          = element_text(colour = ink_soft),
      plot.title         = element_text(face = "bold", size = 14),
      plot.subtitle      = element_text(colour = ink_soft, margin = margin(b = 10)),
      plot.caption       = element_text(colour = ink_soft, size = 9, hjust = 0),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position    = "top",
      legend.justification = "left",
      legend.title       = element_blank()
    )
}

save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 200, bg = surface)
}

source_note <- "Source: EPA Greenhouse Gas Reporting Program, Subpart W."


# Q1. Sources ----------------------------------------------------------------
# Keep the top 8 source types and fold the rest into one bar.
sources_end <- by_source |>
  filter(year == end_year) |>
  group_by(source_type) |>
  summarise(ch4_t = sum(ch4_t, na.rm = TRUE)) |>
  arrange(desc(ch4_t)) |>
  mutate(source_type = if_else(row_number() <= 8, source_type, "All other sources")) |>
  group_by(source_type) |>
  summarise(ch4_t = sum(ch4_t)) |>
  mutate(share = ch4_t / sum(ch4_t))

top_two_share <- sources_end |>
  filter(source_type != "All other sources") |>
  slice_max(ch4_t, n = 2) |>
  pull(share) |>
  sum()

fig_sources <- sources_end |>
  mutate(source_type = fct_reorder(source_type, ch4_t) |>
           fct_relevel("All other sources")) |>
  ggplot(aes(ch4_t / 1e3, source_type)) +
  geom_col(fill = blue, width = 0.7) +
  geom_text(aes(label = sprintf("%s kt  (%.0f%%)", comma(round(ch4_t / 1e3)), share * 100)),
            hjust = -0.08, colour = ink_soft, size = 3.4) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.25))) +
  labs(
    title    = sprintf("Two source types account for %.0f%% of reported methane",
                       top_two_share * 100),
    subtitle = sprintf("Reported CH4 by source type, %d (thousand metric tons)", end_year),
    x = NULL, y = NULL, caption = source_note
  ) +
  theme_report() +
  theme(panel.grid.major.y = element_blank())

save_fig(fig_sources, "01_sources")


# Q2. Trend by supply-chain stage --------------------------------------------
by_stage <- facility_year |>
  group_by(year, stage) |>
  summarise(ch4_kt = sum(ch4_t) / 1e3, .groups = "drop") |>
  mutate(stage = factor(stage, levels = c("Upstream", "Midstream", "Downstream")))

fig_trend <- by_stage |>
  ggplot(aes(year, ch4_kt, colour = stage)) +
  geom_vline(xintercept = base_year - 0.5, colour = ink_soft, linetype = "dashed",
             linewidth = 0.4) +
  annotate("text", x = base_year - 0.4, y = 1400, hjust = 0, vjust = 1,
           size = 3.2, colour = ink_soft,
           label = "2016: gathering & boosting and\ntransmission pipelines join the program") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_text(data = filter(by_stage, year == end_year), aes(label = stage),
            hjust = -0.15, size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = c(Upstream = blue, Midstream = orange, Downstream = aqua)) +
  scale_x_continuous(breaks = seq(2011, end_year, 2),
                     expand = expansion(mult = c(0.02, 0.16))) +
  scale_y_continuous(labels = comma, limits = c(0, NA)) +
  labs(
    title    = "Upstream emissions drive both the 2016 jump and the decline since",
    subtitle = "Reported CH4 by supply-chain stage (thousand metric tons)",
    x = NULL, y = NULL, caption = source_note
  ) +
  theme_report()

save_fig(fig_trend, "02_trend_by_stage")


# Q2a. Decomposition of the 2016-2023 change ---------------------------------
# A unit is a facility in a segment. Units in both years are "continuing".
panel <- full_join(
  facility_year |> filter(year == base_year) |> select(facility_id, segment, stage, ch4_start = ch4_t),
  facility_year |> filter(year == end_year)  |> select(facility_id, segment, stage, ch4_end = ch4_t),
  by = c("facility_id", "segment", "stage")
) |>
  mutate(status = case_when(
    !is.na(ch4_start) & !is.na(ch4_end) ~ "Continuing",
    is.na(ch4_end)                      ~ "Exited",
    TRUE                                ~ "Entered"
  ))

decomposition_by_stage <- panel |>
  group_by(stage) |>
  summarise(
    total_start        = sum(ch4_start, na.rm = TRUE),
    exited             = -sum(ch4_start[status == "Exited"]),
    entered            = sum(ch4_end[status == "Entered"]),
    continuing_change  = sum(ch4_end[status == "Continuing"] - ch4_start[status == "Continuing"]),
    total_end          = sum(ch4_end, na.rm = TRUE),
    n_continuing       = sum(status == "Continuing"),
    n_exited           = sum(status == "Exited"),
    n_entered          = sum(status == "Entered")
  )

decomposition <- bind_rows(
  decomposition_by_stage,
  summarise(decomposition_by_stage, stage = "All", across(where(is.numeric), sum))
)

# The three components must add up to the total change.
with(decomposition, stopifnot(
  all(abs(total_start + exited + entered + continuing_change - total_end) < 1e-6)
))

write_csv(decomposition, file.path(tab_dir, "decomposition_2016_2023.csv"))

# Exits are larger than the change at continuing facilities, but entries
# offset much of them, so compare continuing facilities with the net change.
continuing_share <- with(filter(decomposition, stage == "All"),
                         continuing_change / (total_end - total_start))

waterfall <- decomposition |>
  filter(stage == "All") |>
  transmute(
    step  = list(c(as.character(base_year), "Facilities that exited",
                   "Facilities that entered", "Change at continuing facilities",
                   as.character(end_year))),
    value = list(c(total_start, exited, entered, continuing_change, total_end))
  ) |>
  unnest(c(step, value)) |>
  mutate(
    is_total = step %in% c(base_year, end_year),
    # Each change bar starts where the previous bar ended.
    running  = first(value) + cumsum(if_else(is_total, 0, value)),
    end      = if_else(is_total, value, running),
    start    = if_else(is_total, 0, end - value),
    step     = factor(step, levels = step),
    label    = if_else(is_total, comma(round(value / 1e3)),
                       paste0(if_else(value > 0, "+", "−"), comma(round(abs(value) / 1e3))))
  )

fig_waterfall <- waterfall |>
  ggplot(aes(x = step)) +
  geom_rect(aes(xmin = as.integer(step) - 0.35, xmax = as.integer(step) + 0.35,
                ymin = start / 1e3, ymax = end / 1e3,
                fill = if_else(is_total, "Total", "Change"))) +
  geom_text(aes(y = pmax(start, end) / 1e3, label = label),
            vjust = -0.5, size = 3.5, colour = ink) +
  scale_fill_manual(values = c(Total = blue, Change = orange), guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.08))) +
  scale_x_discrete(labels = label_wrap(14)) +
  labs(
    title    = sprintf("Facilities that kept reporting account for %.0f%% of the net decline",
                       continuing_share * 100),
    subtitle = sprintf("Change in reported CH4, %d to %d (thousand metric tons)", base_year, end_year),
    x = NULL, y = NULL,
    caption  = paste0("A unit is one facility in one industry segment. Exits include units that ",
                      "fell below the reporting threshold or closed. An onshore facility is one\n",
                      "operator in one basin, so an acquisition retires one ID and creates another: ",
                      "exits and entries partly reflect ownership changes.\n", source_note)
  ) +
  theme_report() +
  theme(panel.grid.major.x = element_blank())

save_fig(fig_waterfall, "03_decomposition", height = 5.4)


# Q2b. Paired t-test on continuing facilities --------------------------------
# Emissions are heavily right-skewed, so test the change in log emissions.
# The mean log change back-transforms to the typical (geometric mean)
# percent change. Units with zero emissions in either year are excluded.
continuing <- panel |>
  filter(status == "Continuing", ch4_start > 0, ch4_end > 0) |>
  mutate(log_change = log(ch4_end) - log(ch4_start))

paired_test <- t.test(continuing$log_change)
wilcox      <- wilcox.test(continuing$log_change)

paired_summary <- tibble(
  n_units               = nrow(continuing),
  typical_pct_change    = exp(paired_test$estimate) - 1,
  ci_low                = exp(paired_test$conf.int[1]) - 1,
  ci_high               = exp(paired_test$conf.int[2]) - 1,
  t_statistic           = paired_test$statistic,
  p_value               = paired_test$p.value,
  wilcoxon_p_value      = wilcox$p.value,
  share_units_declining = mean(continuing$log_change < 0)
)

write_csv(paired_summary, file.path(tab_dir, "paired_test_2016_2023.csv"))


# Q2c. Within-facility trend by segment --------------------------------------
# log(CH4) ~ year with a fixed effect for each facility, so the slope is the
# typical annual change *within* a facility, not driven by which facilities
# report. Standard errors are clustered by facility because a facility's
# years are not independent. Segments with fewer than 30 facilities are
# left out as too thin to estimate.
trend_data <- facility_year |>
  filter(year >= base_year, ch4_t > 0)

fit_trend <- function(data, fe = "facility_id") {
  fit <- feols(as.formula(paste("log(ch4_t) ~ year |", fe)),
               data = data, cluster = ~facility_id)
  ci <- confint(fit)
  tibble(
    beta         = coef(fit)[["year"]],
    ci_low       = ci[1, 1],
    ci_high      = ci[1, 2],
    p_value      = fixest::pvalue(fit)[["year"]],  # scales::pvalue masks it
    n_facilities = n_distinct(data$facility_id),
    n_obs        = nobs(fit)
  )
}

trend_by_segment <- trend_data |>
  group_by(segment) |>
  filter(n_distinct(facility_id) >= 30) |>
  group_modify(\(d, key) fit_trend(d)) |>
  ungroup() |>
  bind_rows(
    fit_trend(trend_data, fe = "facility_id^segment") |> mutate(segment = "All segments")
  ) |>
  mutate(across(c(beta, ci_low, ci_high), \(x) exp(x) - 1, .names = "{.col}_pct"))

write_csv(trend_by_segment, file.path(tab_dir, "within_facility_trend_2016_2023.csv"))

fig_trend_coef <- trend_by_segment |>
  mutate(
    segment = fct_reorder(segment, beta_pct, .desc = TRUE),
    pooled  = segment == "All segments"
  ) |>
  ggplot(aes(beta_pct, segment)) +
  geom_vline(xintercept = 0, colour = ink_soft, linewidth = 0.4) +
  geom_errorbar(aes(xmin = ci_low_pct, xmax = ci_high_pct), width = 0,
                orientation = "y", colour = blue, linewidth = 0.8) +
  geom_point(aes(shape = pooled), colour = blue, fill = surface, size = 3, stroke = 1.2) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
  scale_x_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title    = "Within the same facility, reported methane fell in most segments",
    subtitle = sprintf("Typical annual change in a facility's reported CH4, %d–%d, with 95%% CI",
                       base_year, end_year),
    x = NULL, y = NULL,
    caption  = paste0("Log-linear regression with facility fixed effects; SEs clustered by facility. ",
                      "Open circle pools all segments.\n", source_note)
  ) +
  theme_report() +
  theme(panel.grid.major.y = element_blank())

save_fig(fig_trend_coef, "04_within_facility_trend")


# Print results --------------------------------------------------------------
print(decomposition |> mutate(across(total_start:total_end, \(x) round(x / 1e3))), width = Inf)
print(paired_summary, width = Inf)
print(trend_by_segment |> select(segment, beta_pct, ci_low_pct, ci_high_pct, p_value,
                                 n_facilities), width = Inf)
