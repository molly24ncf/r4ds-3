#
#
#
#
#
#
#
#
#
library(tidyverse)
library(DBI)
library(duckdb)
library(dbplyr)
#
#
#
con <- dbConnect(duckdb(), "data/seda_2025.duckdb")
dbplyr_dist <- tbl(con, "district_scores")
#
#
#
atus_con <- dbConnect(duckdb(), "data/atus.duckdb")
dbplyr_act <- tbl(atus_con, "activities")
dbplyr_resp <- tbl(atus_con, "respondents")
dbplyr_codes <- tbl(atus_con, "activity_codes")
table_row_counts <- tibble(
  table = c("activities", "respondents", "activity_codes"),
  rows = c(
    dbplyr_act |> summarise(rows = n()) |> collect() |> pull(rows),
    dbplyr_resp |> summarise(rows = n()) |> collect() |> pull(rows),
    dbplyr_codes |> summarise(rows = n()) |> collect() |> pull(rows)
  )
)
table_row_counts
activity_counts_by_major <- dbplyr_act |>
  left_join(dbplyr_codes, by = "activity_code") |>
  count(major_name, sort = TRUE) |>
  collect()
activity_counts_by_major
average_duration_by_major <- dbplyr_act |>
  left_join(dbplyr_codes, by = "activity_code") |>
  group_by(major_name) |>
  summarise(average_duration_min = mean(duration_min, na.rm = TRUE)) |>
  arrange(desc(average_duration_min)) |>
  collect()
average_duration_by_major
respondent_counts <- dbplyr_resp |>
  count(sex, employment_status, sort = TRUE) |>
  collect()
respondent_counts
respondent_counts_by_year <- dbplyr_resp |>
  count(year) |>
  arrange(year) |>
  collect()
respondent_counts_by_year
weekday_not_labor_force_minutes <- dbplyr_act |>
  inner_join(
    dbplyr_resp |>
      filter(day_type == "Weekday", employment_status == "Not in labor force") |>
      select(tucaseid, sex),
    by = "tucaseid"
  ) |>
  left_join(dbplyr_codes, by = "activity_code") |>
  group_by(tucaseid, sex, major_name) |>
  summarise(minutes = sum(duration_min, na.rm = TRUE)) |>
  collect()
weekday_not_labor_force_minutes
activity_avg <- weekday_not_labor_force_minutes |>
  group_by(sex, major_name) |>
  summarise(mean_weekday_minutes = mean(minutes))
activity_avg
#
#
#
hourly_avg <- dbplyr_act |>
  inner_join(
    dbplyr_resp |>
      filter(day_type == "Weekday", employment_status == "Not in labor force") |>
      select(tucaseid, sex),
    by = "tucaseid"
  ) |>
  left_join(dbplyr_codes, by = "activity_code") |>
  mutate(start_hour = floor(start_hhmm / 100)) |>
  filter(
    major_name %in% c(
      "Traveling",
      "Personal Care Activities",
      "Socializing, Relaxing, and Leisure",
      "Household Activities"
    ),
    start_hour %in% 6:23
  ) |>
  group_by(sex, major_name, start_hour) |>
  summarise(mean_minutes = mean(duration_min, na.rm = TRUE)) |>
  collect()
hourly_avg
dbDisconnect(atus_con, shutdown = TRUE)
#
#
#
activity_avg |>
  filter(major_name != "Data Codes") |>
  mutate(major_name = fct_reorder(major_name, mean_weekday_minutes, .fun = mean)) |>
  ggplot(aes(x = mean_weekday_minutes, y = major_name, fill = sex)) +
  geom_col(position = "dodge") +
  labs(
    title = "Average Daily Minutes by Major Activity Category",
    subtitle = "Weekday respondents not in the labor force, shown by sex",
    x = "Average minutes per day",
    y = "Major activity category",
    fill = "Sex",
    caption = "Source: American Time Use Survey data in atus.duckdb"
  )
#
#
#
#| cache: true
#| cache.extra: !expr file.mtime("data/seda_2025.duckdb")
score_change <- dbplyr_dist |>
  filter(year %in% c(2015, 2023)) |>
  select(district_id, district_name, state, year, rla_score) |>
  pivot_wider(names_from = year, values_from = rla_score, names_prefix = "rla_") |>
  filter(!is.na(rla_2015), !is.na(rla_2023)) |>
  mutate(score_change = rla_2023 - rla_2015) |>
  select(district_id, district_name, state, score_change) |>
  collect()

state_change <- tbl(con, "state_scores") |>
  filter(year %in% c(2015, 2023)) |>
  select(stateabb, state_name, year, rla_score) |>
  pivot_wider(names_from = year, values_from = rla_score, names_prefix = "rla_") |>
  filter(!is.na(rla_2015), !is.na(rla_2023)) |>
  mutate(rla_change = rla_2023 - rla_2015) |>
  select(stateabb, state_name, rla_2015, rla_2023, rla_change) |>
  arrange(rla_change) |>
  collect()
state_change
#
#
#
score_change |>
  mutate(
    rla_change = score_change,
    change_direction = case_when(
      rla_change > 0 ~ "Positive",
      rla_change < 0 ~ "Negative",
      TRUE ~ "No change"
    )
  ) |>
  ggplot(aes(x = rla_change, fill = change_direction)) +
  geom_histogram(bins = 30) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Distribution of District Reading Score Changes",
    subtitle = paste("District count:", nrow(score_change)),
    x = "Reading score change",
    y = "Number of districts",
    fill = "Change direction",
    caption = "Source: seda_2025.duckdb district_scores table; 2023 score minus 2015 score"
  )
#
#
#
state_change_plot <- state_change |>
  arrange(rla_2023) |>
  mutate(
    state_name = factor(state_name, levels = state_name),
    change_direction = case_when(
      rla_change > 0 ~ "Positive",
      rla_change < 0 ~ "Negative",
      TRUE ~ "No change"
    )
  )

ggplot(state_change_plot, aes(y = state_name)) +
  geom_segment(
    aes(x = rla_2015, xend = rla_2023, color = change_direction),
    arrow = grid::arrow(length = grid::unit(0.12, "inches"), type = "closed"),
    linewidth = 0.7
  ) +
  geom_point(aes(x = rla_2015), color = "gray50", size = 2) +
  labs(
    title = "State Reading Score Changes, 2015 to 2023",
    subtitle = "Arrows show each state's change from its 2015 score to its 2023 score",
    x = "Reading score",
    y = NULL,
    color = "Change direction",
    caption = "Source: seda_2025.duckdb state_scores table"
  )
#
#
#
#
