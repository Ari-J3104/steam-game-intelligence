# Prepare the initial archive and fixed 2020 cohort. Run from the project root.
# Derived from the original R Markdown cleaning and cohort-selection chunks.
library(tidyverse)
library(lubridate)
if (!file.exists("data/steamcharts.csv")) {
  stop("Download the original steamcharts.csv archive from the Kaggle source in README.md into data/ first.")
}
raw_activity <- read_csv("data/steamcharts.csv", show_col_types = FALSE)
archive <- raw_activity |>
  rename(appid = steam_appid) |>
  mutate(
    appid = as.character(appid),
    month = as.Date(
      paste0("01-", month),
      format = "%d-%b-%y"
    ),
    name = str_squish(name),
    gain = suppressWarnings(as.numeric(gain)),
    source = "SteamCharts historical archive"
  ) |>
  filter(
    !is.na(appid),
    !is.na(month),
    appid != "",
    !is.na(avg_players),
    avg_players >= 0
  ) |>
  arrange(appid, month) |>
  distinct(appid, month, .keep_all = TRUE)

# Inspect cleaned dataset

glimpse(archive)

# Dataset coverage

archive |>
  summarise(
    observations = n(),
    unique_games = n_distinct(appid),
    earliest_month = min(month),
    latest_month = max(month),
    missing_peak = sum(is.na(peak_players)),
    missing_gain = sum(is.na(gain))
  )

# Historical coverage by year

archive |>
  mutate(year = year(month)) |>
  group_by(year) |>
  summarise(
    unique_games = n_distinct(appid),
    observations = n(),
    months_available = n_distinct(month),
    .groups = "drop"
  )

# Save cleaned historical data

write_csv(archive, "data/historical_activity_clean.csv")


# Calculate annual game statistics

annual_rankings <- archive |>
  mutate(year = year(month)) |>
  filter(year %in% c(2020, 2022, 2024, 2025)) |>
  group_by(year, appid) |>
  summarise(
    name = last(name),
    annual_avg_players = mean(avg_players),
    annual_peak_players = max(peak_players),
    months_tracked = n_distinct(month),
    .groups = "drop"
  ) |>
  filter(months_tracked >= 3) |>
  group_by(year) |>
  arrange(desc(annual_avg_players), appid, .by_group = TRUE) |>
  mutate(rank = row_number()) |>
  ungroup()

# Select the top 1,000 games from 2020

top_2020 <- annual_rankings |>
  filter(year == 2020, rank <= 1000)

# Create the primary AppID list

ids <- top_2020$appid

# Collect all historical observations for these games

activity <- archive |>
  filter(appid %in% ids) |>
  arrange(appid, month)

# Inspect the top 20 games

top_2020 |>
  select(rank, name, annual_avg_players,
         annual_peak_players, months_tracked) |>
  print(n = 20)

# Summarize selected games

activity |>
  summarise(
    unique_games = n_distinct(appid),
    observations = n(),
    earliest_month = min(month),
    latest_month = max(month),
    missing_avg = sum(is.na(avg_players)),
    missing_peak = sum(is.na(peak_players))
  )

# Inspect annual rankings coverage

annual_rankings |>
  count(year, name = "eligible_games")

# Save datasets

write_csv(annual_rankings, "data/cohort_rankings.csv")
write_csv(top_2020, "data/top_2020_games.csv")
write_csv(activity, "data/selected_game_activity.csv")


stopifnot(nrow(top_2020) == 1000L, !anyDuplicated(top_2020$appid))
