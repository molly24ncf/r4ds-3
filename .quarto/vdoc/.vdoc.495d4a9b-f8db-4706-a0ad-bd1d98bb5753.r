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
  mutate(state_change = rla_2023 - rla_2015) |>
  select(stateabb, state_name, state_change) |>
  collect()
#
#
#
district_scores_2023 <- dbplyr_dist |>
  filter(year == 2023, !is.na(rla_score)) |>
  select(rla_score) |>
  collect()

ggplot(district_scores_2023, aes(x = rla_score)) +
  geom_histogram(bins = 30) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Distribution of 2023 Reading Scores",
    subtitle = paste("District count:", nrow(district_scores_2023)),
    x = "Reading score",
    y = "Number of districts",
    caption = "Source: seda_2025.duckdb district_scores table"
  )
#
#
#
#
