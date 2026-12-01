# STEP 27–28: Expanded analytical dataset (no external API calls).
# Reuses merge-player-activity and build-master-analytical-dataset from
# steam_data_collection.Rmd. Original 68-game files under data/ are untouched.
# Execute from the original project root with source("build_expanded_dataset.R").
library(tidyverse)
library(lubridate)
required_files <- c(
  "data/historical_activity_clean.csv", "data/top_2020_games.csv",
  "data/supplemental_activity.csv", "data/supplemental_coverage.csv",
  "data/expansion/game_metadata.rds", "data/expansion/game_reviews.rds",
  "data/expansion/news_events.rds", "data/expansion/news_coverage.csv",
  "data/expansion/steam_metadata.csv", "data/expansion/metadata_coverage.csv"
)
if (any(!file.exists(required_files))) stop("Missing input(s): ",
  paste(required_files[!file.exists(required_files)], collapse = ", "))
cat("\nBuilding expanded datasets using fixed cutoff October 2026.\n")
library(tidyverse)
library(lubridate)
# --------------------------------------------------
# 1. Load saved datasets
# --------------------------------------------------
archive <- read_csv(
  "data/historical_activity_clean.csv",
  col_types = cols(
    appid = col_character(),
    month = col_date()
  )
)
top_2020 <- read_csv(
  "data/top_2020_games.csv",
  col_types = cols(
    appid = col_character()
  )
)
supplemental_activity <- read_csv(
  "data/supplemental_activity.csv",
  col_types = cols(
    appid = col_character(),
    month = col_date()
  )
)
supplemental_coverage <- read_csv(
  "data/supplemental_coverage.csv",
  col_types = cols(
    appid = col_character()
  )
)
# --------------------------------------------------
# 2. Define full and development populations
# --------------------------------------------------
ids <- unique(top_2020$appid)
development_ids <- as.character(readRDS("data/expansion/game_metadata.rds")$appid)
stopifnot(!anyDuplicated(development_ids), all(development_ids %in% ids))
cat("Full population:", length(ids), "\n")
cat("Development population:",
    length(development_ids), "\n")
# --------------------------------------------------
# 3. Create game-name lookup
# --------------------------------------------------
game_lookup <- top_2020 |>
  select(appid, name, rank) |>
  distinct(appid, .keep_all = TRUE)
# --------------------------------------------------
# 4. Combine historical and supplemental activity
# --------------------------------------------------
activity <- bind_rows(
  supplemental_activity,
  archive |>
    filter(appid %in% ids)
) |>
  filter(
    appid %in% ids,
    !is.na(month),
    month <= as.Date("2026-10-01"),
    !is.na(avg_players),
    !is.na(peak_players),
    avg_players >= 0,
    peak_players >= avg_players
  ) |>
  distinct(appid, month, .keep_all = TRUE) |>
  select(-any_of(c("name", "rank"))) |>
  left_join(game_lookup, by = "appid") |>
  arrange(appid, month)
# --------------------------------------------------
# 5. Recalculate monthly changes consistently
# --------------------------------------------------
activity <- activity |>
  group_by(appid) |>
  arrange(month, .by_group = TRUE) |>
  mutate(
    previous_month = lag(month),
    previous_players = lag(avg_players),
    consecutive_month = month ==
      (previous_month %m+% months(1)),
    gain = if_else(
      consecutive_month,
      avg_players - previous_players,
      NA_real_
    ),
    gain_percent = if_else(
      consecutive_month &
        previous_players > 0,
      avg_players / previous_players - 1,
      NA_real_
    )
  ) |>
  ungroup() |>
  select(
    -previous_month,
    -previous_players,
    -consecutive_month
  )
# --------------------------------------------------
# 6. Define full monthly calendar
# --------------------------------------------------
calendar <- seq(
  as.Date("2020-01-01"),
  as.Date("2026-12-01"),
  by = "month"
)
last_complete_month <- as.Date("2026-10-01")
# --------------------------------------------------
# 7. Create full monthly activity panel
# --------------------------------------------------
activity_panel <- expand_grid(
  appid = ids,
  month = calendar
) |>
  left_join(
    activity |>
      select(
        appid,
        month,
        avg_players,
        peak_players,
        gain,
        gain_percent,
        source
      ),
    by = c("appid", "month")
  ) |>
  left_join(
    game_lookup,
    by = "appid"
  ) |>
  mutate(
    year = year(month),
    quarter = quarter(month),
    observed = !is.na(avg_players),
    development_game = appid %in% development_ids,
    observation_status = case_when(
      month > last_complete_month ~
        "Incomplete or future month",
      observed ~ "Observed",
      TRUE ~ "Unavailable"
    )
  ) |>
  arrange(rank, month)
# --------------------------------------------------
# 8. Create eligible-game datasets
# --------------------------------------------------
development_activity <- activity |>
  filter(appid %in% development_ids)
development_panel <- activity_panel |>
  filter(appid %in% development_ids)
# --------------------------------------------------
# 9. Validate primary keys and dimensions
# --------------------------------------------------
stopifnot(
  n_distinct(activity$appid) == length(ids),
  anyDuplicated(
    activity[c("appid", "month")]
  ) == 0,
  anyDuplicated(
    activity_panel[c("appid", "month")]
  ) == 0,
  nrow(activity_panel) ==
    length(ids) * length(calendar),
  nrow(development_panel) ==
    length(development_ids) * length(calendar)
)
cat("\nAll dataset validation checks passed.\n")
# --------------------------------------------------
# 10. Summarize full historical activity
# --------------------------------------------------
activity_summary <- activity |>
  summarise(
    unique_games = n_distinct(appid),
    total_observations = n(),
    earliest_month = min(month),
    latest_month = max(month),
    missing_avg = sum(is.na(avg_players)),
    missing_peak = sum(is.na(peak_players))
  )
print(activity_summary, width = Inf)
# --------------------------------------------------
# 11. Summarize development population
# --------------------------------------------------
development_summary <- development_activity |>
  summarise(
    unique_games = n_distinct(appid),
    total_observations = n(),
    earliest_month = min(month),
    latest_month = max(month),
    missing_avg = sum(is.na(avg_players)),
    missing_peak = sum(is.na(peak_players))
  )
print(development_summary, width = Inf)
# --------------------------------------------------
# 12. Calculate annual coverage
# --------------------------------------------------
annual_coverage <- activity_panel |>
  filter(month <= last_complete_month) |>
  group_by(year) |>
  summarise(
    expected_observations = n(),
    observed_observations = sum(observed),
    missing_observations = sum(!observed),
    coverage_percent = round(
      mean(observed) * 100, 2
    ),
    .groups = "drop"
  )
development_annual_coverage <- development_panel |>
  filter(month <= last_complete_month) |>
  group_by(year) |>
  summarise(
    expected_observations = n(),
    observed_observations = sum(observed),
    missing_observations = sum(!observed),
    coverage_percent = round(
      mean(observed) * 100, 2
    ),
    .groups = "drop"
  )
print(annual_coverage)
print(development_annual_coverage)
# --------------------------------------------------
# --------------------------------------------------
# 14. Save consolidated datasets
# --------------------------------------------------
write_csv(
  activity,
  "data/expansion/player_activity_master.csv"
)
write_csv(
  activity_panel,
  "data/expansion/activity_panel.csv"
)
write_csv(
  development_activity,
  "data/expansion/development_activity.csv"
)
write_csv(
  development_panel,
  "data/expansion/development_panel.csv"
)
write_csv(
  tibble(appid = development_ids),
  "data/expansion/development_ids.csv"
)
write_csv(
  annual_coverage,
  "data/expansion/annual_coverage.csv"
)
write_csv(
  development_annual_coverage,
  "data/expansion/development_annual_coverage.csv"
)
saveRDS(
  activity,
  "data/expansion/player_activity_master.rds"
)
saveRDS(
  activity_panel,
  "data/expansion/activity_panel.rds"
)
saveRDS(
  development_panel,
  "data/expansion/development_panel.rds"
)
cat("\nAll consolidated datasets successfully saved.\n")
library(tidyverse)
library(lubridate)
# --------------------------------------------------
# 1. Load all previously collected datasets
# --------------------------------------------------
activity <- readRDS(
  "data/expansion/player_activity_master.rds"
)
activity_panel <- readRDS(
  "data/expansion/activity_panel.rds"
)
game_metadata <- readRDS(
  "data/expansion/game_metadata.rds"
)
game_reviews <- readRDS(
  "data/expansion/game_reviews.rds"
)
news_events <- readRDS(
  "data/expansion/news_events.rds"
)
news_coverage <- read_csv(
  "data/expansion/news_coverage.csv",
  col_types = cols(
    appid = col_character(),
    collection_complete = col_logical(),
    earliest_news = col_date(),
    latest_news = col_date()
  )
)
valid_game_ids <- unique(
  as.character(game_metadata$appid)
)
stopifnot(
  !anyDuplicated(game_metadata$appid),
  !anyDuplicated(game_reviews$appid),
  !anyDuplicated(news_coverage$appid),
  setequal(game_metadata$appid, game_reviews$appid),
  setequal(game_metadata$appid, news_coverage$appid),
  all(valid_game_ids %in% activity_panel$appid)
)
cat(
  "Eligible games:",
  length(valid_game_ids),
  "\n"
)
# --------------------------------------------------
# 2. Check review collection coverage
# --------------------------------------------------
review_quality <- game_reviews |>
  summarise(
    total_games = n(),
    lifetime_available = sum(
      !is.na(lifetime_reviews)
    ),
    first_30_available = sum(
      !is.na(first_30_total_reviews)
    ),
    first_90_available = sum(
      !is.na(first_90_total_reviews)
    ),
    first_365_available = sum(
      !is.na(first_365_total_reviews)
    ),
    inconsistent_histories = sum(
      !historical_counts_consistent,
      na.rm = TRUE
    )
  )
print(review_quality, width = Inf)
# --------------------------------------------------
# 3. Clean historical review features
# --------------------------------------------------
review_features <- game_reviews |>
  mutate(
    early_review_count = if_else(
      historical_counts_consistent,
      early_review_count,
      NA_real_
    ),
    early_positive_ratio = if_else(
      historical_counts_consistent,
      early_positive_ratio,
      NA_real_
    ),
    early_positive_ratio = if_else(
      between(early_positive_ratio, 0, 1),
      early_positive_ratio,
      NA_real_
    )
  ) |>
  select(
    appid,
    lifetime_reviews,
    lifetime_positive_ratio,
    first_30_total_reviews,
    first_30_positive_ratio,
    early_review_count,
    early_positive_ratio,
    early_review_end,
    first_365_total_reviews,
    first_365_positive_ratio,
    historical_counts_consistent
  )
# --------------------------------------------------
# 4. Identify preview and test announcements
# --------------------------------------------------
news_events <- news_events |>
  mutate(
    planned_or_test = str_detect(
      str_to_lower(coalesce(title, "")),
      paste(
        c(
          "preview",
          "public test",
          "\\bptb\\b",
          "test server",
          "coming soon",
          "upcoming",
          "beta test",
          "roadmap"
        ),
        collapse = "|"
      )
    ),
    release_candidate =
      update_related & !planned_or_test,
    month = floor_date(
      event_date,
      "month"
    )
  )
# --------------------------------------------------
# 5. Recalculate monthly event features
# --------------------------------------------------
monthly_events <- news_events |>
  filter(appid %in% valid_game_ids) |>
  group_by(appid, month) |>
  summarise(
    total_announcements = n(),
    patch_count = sum(
      event_type == "Patch / Hotfix" &
        release_candidate,
      na.rm = TRUE
    ),
    major_update_count = sum(
      event_type == "Major Update" &
        release_candidate,
      na.rm = TRUE
    ),
    general_update_count = sum(
      event_type == "General Update" &
        release_candidate,
      na.rm = TRUE
    ),
    version_update_count = sum(
      event_type == "Version Update" &
        release_candidate,
      na.rm = TRUE
    ),
    dlc_count_month = sum(
      event_type == "DLC / Expansion",
      na.rm = TRUE
    ),
    reported_dlc_releases = sum(
      event_type == "DLC / Expansion" &
        release_status == "Reported released" &
        !planned_or_test,
      na.rm = TRUE
    ),
    promotion_count = sum(
      event_type == "Promotion"
    ),
    roadmap_count = sum(
      event_type == "Roadmap"
    ),
    planned_update_count = sum(
      planned_or_test & update_related,
      na.rm = TRUE
    ),
    total_updates =
      patch_count +
      major_update_count +
      general_update_count +
      version_update_count,
    .groups = "drop"
  )
# --------------------------------------------------
# 6. Check historical news coverage
# --------------------------------------------------
news_quality <- tibble(
  appid = valid_game_ids
) |>
  left_join(
    news_coverage |>
      select(
        appid,
        collection_complete,
        collection_status,
        earliest_news,
        latest_news
      ),
    by = "appid"
  ) |>
  mutate(
    collection_complete = replace_na(
      collection_complete,
      FALSE
    ),
    earliest_news = as.Date(earliest_news),
    latest_news = as.Date(latest_news)
  )
print(
  news_quality |>
    count(collection_complete, collection_status)
)
# --------------------------------------------------
# 7. Define fixed historical calendar
# --------------------------------------------------
calendar <- seq(
  as.Date("2020-01-01"),
  as.Date("2026-12-01"),
  by = "month"
)
last_complete_month <- as.Date("2026-10-01")
# --------------------------------------------------
# 8. Construct complete eligible-game panel
# --------------------------------------------------
master_panel <- activity_panel |>
  filter(appid %in% valid_game_ids) |>
  select(
    appid,
    month,
    avg_players,
    peak_players,
    gain,
    gain_percent,
    source,
    rank,
    observed
  ) |>
  left_join(
    game_metadata,
    by = "appid"
  ) |>
  left_join(
    review_features,
    by = "appid"
  ) |>
  left_join(
    monthly_events,
    by = c("appid", "month")
  ) |>
  left_join(
    news_quality,
    by = "appid"
  ) |>
  arrange(appid, month)
# --------------------------------------------------
# 9. Account for missing news coverage
# --------------------------------------------------
event_columns <- c(
  "total_announcements",
  "patch_count",
  "major_update_count",
  "general_update_count",
  "version_update_count",
  "dlc_count_month",
  "reported_dlc_releases",
  "promotion_count",
  "roadmap_count",
  "planned_update_count",
  "total_updates"
)
master_panel <- master_panel |>
  mutate(
    news_month_covered =
      month >= as.Date("2020-01-01") &
      month <= last_complete_month &
      (
        collection_complete |
        (
          !is.na(earliest_news) &
          month > floor_date(
            earliest_news,
            "month"
          )
        )
      ),
    news_month_covered = replace_na(
      news_month_covered,
      FALSE
    )
  ) |>
  mutate(
    across(
      all_of(event_columns),
      ~ if_else(
        news_month_covered,
        replace_na(as.numeric(.x), 0),
        NA_real_
      )
    )
  )
# --------------------------------------------------
# 10. Identify game release and observation periods
# --------------------------------------------------
master_panel <- master_panel |>
  mutate(
    year = year(month),
    quarter = quarter(month),
    release_month = floor_date(
      release_date,
      "month"
    ),
    months_since_release =
      12 * (year(month) - year(release_month)) +
      month(month) - month(release_month),
    pre_release =
      !is.na(release_month) &
      month < release_month,
    future_or_incomplete =
      month > last_complete_month,
    release_date_conflict =
      pre_release & observed
  )
# --------------------------------------------------
# 11. Identify historical activity baselines
# --------------------------------------------------
activity_baselines <- activity |>
  filter(
    appid %in% valid_game_ids,
    !is.na(avg_players)
  ) |>
  left_join(
    game_metadata |>
      select(appid, release_date),
    by = "appid"
  ) |>
  group_by(appid) |>
  arrange(month, .by_group = TRUE) |>
  summarise(
    first_observed_month = first(month),
    first_observed_players = first(avg_players),
    activity_before_release = any(
      month < floor_date(
        release_date,
        "month"
      ),
      na.rm = TRUE
    ),
    .groups = "drop"
  )
# First complete calendar month after release
launch_baselines <- game_metadata |>
  select(appid, release_date) |>
  mutate(
    baseline_month = ceiling_date(
      release_date,
      unit = "month",
      change_on_boundary = FALSE
    )
  ) |>
  left_join(
    activity |>
      select(
        appid,
        month,
        avg_players
      ),
    by = c(
      "appid",
      "baseline_month" = "month"
    )
  ) |>
  rename(
    launch_baseline_players = avg_players
  ) |>
  select(
    appid,
    baseline_month,
    launch_baseline_players
  )
master_panel <- master_panel |>
  left_join(
    activity_baselines,
    by = "appid"
  ) |>
  left_join(
    launch_baselines,
    by = "appid"
  ) |>
  mutate(
    launch_baseline_valid =
      !activity_before_release &
      !is.na(launch_baseline_players) &
      launch_baseline_players > 0,
    launch_baseline_valid = replace_na(
      launch_baseline_valid,
      FALSE
    ),
    launch_retention = if_else(
      launch_baseline_valid &
        month >= baseline_month,
      avg_players / launch_baseline_players,
      NA_real_
    )
  )
# --------------------------------------------------
# 12. Create benchmark-year retention
# --------------------------------------------------
benchmark_baselines <- master_panel |>
  filter(
    month == as.Date("2020-01-01"),
    observed,
    avg_players > 0
  ) |>
  select(
    appid,
    benchmark_players = avg_players
  )
master_panel <- master_panel |>
  left_join(
    benchmark_baselines,
    by = "appid"
  ) |>
  mutate(
    benchmark_retention = if_else(
      !is.na(benchmark_players) &
        benchmark_players > 0,
      avg_players / benchmark_players,
      NA_real_
    )
  )
# --------------------------------------------------
# 13. Define rolling average helper
# --------------------------------------------------
rolling_mean <- function(x, k = 3) {
  result <- rep(NA_real_, length(x))
  if (length(x) >= k) {
    for (i in seq.int(k, length(x))) {
      values <- x[(i - k + 1):i]
      if (all(!is.na(values))) {
        result[i] <- mean(values)
      }
    }
  }
  result
}
# --------------------------------------------------
# 14. Create time-series features
# --------------------------------------------------
master_panel <- master_panel |>
  group_by(appid) |>
  arrange(month, .by_group = TRUE) |>
  mutate(
    # Historical player counts
    players_lag_1 = lag(avg_players, 1),
    players_lag_2 = lag(avg_players, 2),
    players_lag_3 = lag(avg_players, 3),
    players_lag_6 = lag(avg_players, 6),
    players_lag_12 = lag(avg_players, 12),
    # Current player growth
    monthly_growth = if_else(
      players_lag_1 > 0,
      avg_players / players_lag_1 - 1,
      NA_real_
    ),
    growth_3_months = if_else(
      players_lag_3 > 0,
      avg_players / players_lag_3 - 1,
      NA_real_
    ),
    growth_6_months = if_else(
      players_lag_6 > 0,
      avg_players / players_lag_6 - 1,
      NA_real_
    ),
    growth_12_months = if_else(
      players_lag_12 > 0,
      avg_players / players_lag_12 - 1,
      NA_real_
    ),
    # Trailing averages
    rolling_players_3 = rolling_mean(
      avg_players, 3
    ),
    rolling_players_6 = rolling_mean(
      avg_players, 6
    ),
    rolling_players_12 = rolling_mean(
      avg_players, 12
    ),
    rolling_updates_3 = rolling_mean(
      total_updates, 3
    ),
    rolling_updates_6 = rolling_mean(
      total_updates, 6
    ),
    # Update history
    updates_lag_1 = lag(total_updates, 1),
    patches_lag_1 = lag(patch_count, 1),
    major_updates_lag_1 = lag(
      major_update_count, 1
    ),
    dlc_lag_1 = lag(
      dlc_count_month, 1
    ),
    update_month = if_else(
      news_month_covered,
      total_updates > 0,
      NA
    ),
    # Peak engagement
    peak_to_average_ratio = if_else(
      avg_players > 0,
      peak_players / avg_players,
      NA_real_
    ),
    # Future prediction targets
    next_month_players = lead(
      avg_players, 1
    ),
    next_month_growth = if_else(
      avg_players > 0,
      next_month_players / avg_players - 1,
      NA_real_
    ),
    players_3_months_ahead = lead(
      avg_players, 3
    ),
    players_6_months_ahead = lead(
      avg_players, 6
    ),
    players_12_months_ahead = lead(
      avg_players, 12
    ),
    # Forecast target on the log scale
    target_log_players = log1p(
      next_month_players
    ),
    target_log_growth = log1p(
      next_month_players
    ) - log1p(avg_players)
  ) |>
  ungroup()
# --------------------------------------------------
# 15. Prevent historical review data leakage
# --------------------------------------------------
master_panel <- master_panel |>
  mutate(
    reviews_30_available =
      !is.na(release_date) &
      month >= release_date + 30 &
      historical_counts_consistent,
    reviews_90_available =
      !is.na(early_review_end) &
      month > early_review_end &
      historical_counts_consistent &
      !activity_before_release,
    model_early_review_count = if_else(
      reviews_90_available,
      early_review_count,
      NA_real_
    ),
    model_early_positive_ratio = if_else(
      reviews_90_available,
      early_positive_ratio,
      NA_real_
    ),
    log_early_reviews = log1p(
      model_early_review_count
    ),
    log_players = log1p(avg_players),
    log_peak_players = log1p(peak_players)
  )
# --------------------------------------------------
# 16. Create quarterly activity dataset
# --------------------------------------------------
quarterly_activity <- master_panel |>
  group_by(
    appid,
    steam_name,
    year,
    quarter
  ) |>
  summarise(
    months_observed = sum(observed),
    quarterly_avg_players = if (
      all(!is.na(avg_players)) &&
      n() == 3
    ) {
      mean(avg_players)
    } else {
      NA_real_
    },
    quarterly_peak_players = if (
      all(!is.na(peak_players)) &&
      n() == 3
    ) {
      max(peak_players)
    } else {
      NA_real_
    },
    quarterly_patches = if (
      all(!is.na(patch_count))
    ) {
      sum(patch_count)
    } else {
      NA_real_
    },
    quarterly_updates = if (
      all(!is.na(total_updates))
    ) {
      sum(total_updates)
    } else {
      NA_real_
    },
    quarterly_dlc = if (
      all(!is.na(dlc_count_month))
    ) {
      sum(dlc_count_month)
    } else {
      NA_real_
    },
    .groups = "drop"
  ) |>
  group_by(appid) |>
  arrange(
    year,
    quarter,
    .by_group = TRUE
  ) |>
  mutate(
    quarterly_growth = if_else(
      lag(quarterly_avg_players) > 0,
      quarterly_avg_players /
        lag(quarterly_avg_players) - 1,
      NA_real_
    )
  ) |>
  ungroup()
# --------------------------------------------------
# 17. Calculate game lifecycle statistics
# --------------------------------------------------
safe_mean <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  mean(x, na.rm = TRUE)
}
safe_max <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  max(x, na.rm = TRUE)
}
safe_min <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  min(x, na.rm = TRUE)
}
lifecycle_metrics <- master_panel |>
  filter(
    observed,
    !future_or_incomplete
  ) |>
  group_by(appid) |>
  arrange(month, .by_group = TRUE) |>
  summarise(
    months_observed = n(),
    mean_monthly_players = mean(
      avg_players
    ),
    median_monthly_players = median(
      avg_players
    ),
    highest_monthly_average = max(
      avg_players
    ),
    lowest_monthly_average = min(
      avg_players
    ),
    highest_peak_players = max(
      peak_players
    ),
    peak_month = month[
      which.max(avg_players)
    ],
    lowest_month = month[
      which.min(avg_players)
    ],
    latest_observed_month = last(month),
    latest_avg_players = last(
      avg_players
    ),
    average_monthly_growth = safe_mean(
      monthly_growth
    ),
    player_volatility = sd(
      log1p(avg_players)
    ),
    latest_benchmark_retention = last(
      benchmark_retention
    ),
    latest_launch_retention = last(
      launch_retention
    ),
    average_monthly_updates = safe_mean(
      total_updates
    ),
    average_monthly_patches = safe_mean(
      patch_count
    ),
    .groups = "drop"
  )
# --------------------------------------------------
# 18. Calculate observed player half-life
# --------------------------------------------------
half_life_metrics <- activity |>
  filter(appid %in% valid_game_ids) |>
  inner_join(
    launch_baselines,
    by = "appid"
  ) |>
  inner_join(
    activity_baselines |>
      select(
        appid,
        activity_before_release
      ),
    by = "appid"
  ) |>
  filter(
    !activity_before_release,
    !is.na(launch_baseline_players),
    launch_baseline_players > 0,
    month >= baseline_month,
    month <= last_complete_month
  ) |>
  arrange(appid, month) |>
  group_by(appid) |>
  summarise(
    half_life_observed = any(
      avg_players <=
        0.5 * launch_baseline_players
    ),
    half_life_month = if (
      half_life_observed
    ) {
      min(
        month[
          avg_players <=
            0.5 * launch_baseline_players
        ]
      )
    } else {
      as.Date(NA)
    },
    baseline_month = first(
      baseline_month
    ),
    followup_month = last(month),
    half_life_months = if (
      half_life_observed
    ) {
      12 * (
        year(half_life_month) -
          year(baseline_month)
      ) +
        month(half_life_month) -
        month(baseline_month)
    } else {
      NA_real_
    },
    followup_months =
      12 * (
        year(followup_month) -
          year(baseline_month)
      ) +
      month(followup_month) -
      month(baseline_month),
    .groups = "drop"
  )
lifecycle_metrics <- lifecycle_metrics |>
  left_join(
    half_life_metrics,
    by = "appid"
  )
# --------------------------------------------------
# 19. Calculate update-growth associations
# --------------------------------------------------
update_associations <- master_panel |>
  filter(
    observed,
    news_month_covered,
    !is.na(next_month_growth),
    !is.na(total_updates),
    avg_players > 0
  ) |>
  group_by(appid) |>
  summarise(
    update_months = sum(
      total_updates > 0
    ),
    no_update_months = sum(
      total_updates == 0
    ),
    growth_after_update = safe_mean(
      next_month_growth[
        total_updates > 0
      ]
    ),
    growth_after_no_update = safe_mean(
      next_month_growth[
        total_updates == 0
      ]
    ),
    update_growth_difference =
      growth_after_update -
      growth_after_no_update,
    .groups = "drop"
  )
# --------------------------------------------------
# 20. Create game-level analytical dataset
# --------------------------------------------------
games_master <- game_metadata |>
  left_join(
    review_features,
    by = "appid"
  ) |>
  left_join(
    lifecycle_metrics |> select(-any_of("baseline_month")),
    by = "appid"
  ) |>
  left_join(
    update_associations,
    by = "appid"
  ) |>
  left_join(
    activity_baselines,
    by = "appid"
  ) |>
  left_join(
    launch_baselines,
    by = "appid"
  )
# Add the authoritative launch flag and all available review counts to
# the game-level table without changing the time-gated modeling features.
extra_review_names <- setdiff(names(game_reviews), names(games_master))
games_master <- games_master |>
  left_join(master_panel |> distinct(appid, launch_baseline_valid), by = "appid") |>
  left_join(game_reviews |> select(appid, all_of(extra_review_names)), by = "appid") |>
  left_join(news_quality |> transmute(appid, news_history_complete = collection_complete,
    news_collection_status = collection_status, earliest_news, latest_news), by = "appid")
stopifnot(!anyDuplicated(games_master$appid))
# --------------------------------------------------
# 21. Convert monthly data to wide format
# --------------------------------------------------
games_wide <- master_panel |>
  select(
    appid,
    month,
    avg_players,
    peak_players,
    monthly_growth,
    launch_retention,
    benchmark_retention,
    patch_count,
    major_update_count,
    general_update_count,
    version_update_count,
    dlc_count_month,
    total_announcements,
    reported_dlc_releases,
    promotion_count,
    roadmap_count,
    planned_update_count,
    news_month_covered,
    observed,
    total_updates
  ) |>
  mutate(
    month = format(
      month,
      "%Y_%m"
    )
  ) |>
  pivot_wider(
    names_from = month,
    values_from = c(
      avg_players,
      peak_players,
      monthly_growth,
      launch_retention,
      benchmark_retention,
      patch_count,
      major_update_count,
      general_update_count,
      version_update_count,
      dlc_count_month,
      total_announcements,
      reported_dlc_releases,
      promotion_count,
      roadmap_count,
      planned_update_count,
      news_month_covered,
      observed,
      total_updates
    ),
    names_glue = "{.value}_{month}"
  )
games_wide <- games_master |>
  left_join(
    games_wide,
    by = "appid"
  )
# --------------------------------------------------
# 22. Create preliminary modeling dataset
# --------------------------------------------------
model_data <- master_panel |>
  filter(
    observed,
    !future_or_incomplete,
    news_month_covered,
    !is.na(next_month_players),
    month %m+% months(1) <= last_complete_month,
    !is.na(players_lag_1),
    !is.na(rolling_players_3),
    !is.na(total_updates)
  ) |>
  mutate(
    target_month = month %m+% months(1),
    log_players_lag_1 = log1p(
      players_lag_1
    ),
    log_rolling_players_3 = log1p(
      rolling_players_3
    ),
    season_month = month(month)
  )
# --------------------------------------------------
# 23. Validate final dataset structure
# --------------------------------------------------
stopifnot(
  anyDuplicated(
    master_panel[c("appid", "month")]
  ) == 0,
  anyDuplicated(games_master$appid) == 0,
  anyDuplicated(games_wide$appid) == 0,
  nrow(master_panel) ==
    length(valid_game_ids) *
      length(calendar),
  nrow(games_wide) ==
    length(valid_game_ids)
)
# --------------------------------------------------
# 24. Summarize final analytical data
# --------------------------------------------------
analytical_summary <- tibble(
  unique_games = n_distinct(
    master_panel$appid
  ),
  monthly_panel_rows = nrow(
    master_panel
  ),
  monthly_panel_columns = ncol(
    master_panel
  ),
  observed_player_months = sum(
    master_panel$observed
  ),
  covered_news_months = sum(
    master_panel$news_month_covered
  ),
  quarterly_rows = nrow(
    quarterly_activity
  ),
  wide_dataset_rows = nrow(
    games_wide
  ),
  wide_dataset_columns = ncol(
    games_wide
  ),
  modeling_observations = nrow(
    model_data
  ),
  modeling_games = n_distinct(
    model_data$appid
  ),
  valid_launch_baselines = n_distinct(
    master_panel$appid[
      master_panel$launch_baseline_valid
    ]
  ),
  games_with_observed_half_life = sum(
    lifecycle_metrics$half_life_observed,
    na.rm = TRUE
  ),
  games_with_release_conflicts = n_distinct(
    master_panel$appid[
      which(master_panel$release_date_conflict)
    ]
  )
)
print(
  analytical_summary,
  width = Inf
)
# --------------------------------------------------
# 25. Inspect feature availability
# --------------------------------------------------
feature_availability <- model_data |>
  summarise(
    across(
      c(
        avg_players,
        monthly_growth,
        rolling_players_3,
        rolling_updates_3,
        patch_count,
        major_update_count,
        dlc_count_month,
        model_early_review_count,
        model_early_positive_ratio,
        months_since_release,
        target_log_players
      ),
      ~ mean(!is.na(.x)) * 100
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = "feature",
    values_to = "availability_percent"
  )
print(
  feature_availability,
  n = Inf
)
# --------------------------------------------------
# 26. Save final analytical datasets
# --------------------------------------------------
write_csv(
  master_panel,
  "data/expansion/master_panel.csv"
)
write_csv(
  quarterly_activity,
  "data/expansion/quarterly_activity.csv"
)
write_csv(
  lifecycle_metrics,
  "data/expansion/lifecycle_metrics.csv"
)
write_csv(
  update_associations,
  "data/expansion/update_associations.csv"
)
write_csv(
  games_master,
  "data/expansion/games_master.csv"
)
write_csv(
  games_wide,
  "data/expansion/games_wide.csv"
)
write_csv(
  model_data,
  "data/expansion/model_data.csv"
)
write_csv(
  analytical_summary,
  "data/expansion/analytical_summary.csv"
)
write_csv(
  feature_availability,
  "data/expansion/feature_availability.csv"
)
saveRDS(
  master_panel,
  "data/expansion/master_panel.rds"
)
saveRDS(
  games_master,
  "data/expansion/games_master.rds"
)
saveRDS(
  games_wide,
  "data/expansion/games_wide.rds"
)
saveRDS(
  quarterly_activity,
  "data/expansion/quarterly_activity.rds"
)
saveRDS(
  lifecycle_metrics,
  "data/expansion/lifecycle_metrics.rds"
)
saveRDS(
  model_data,
  "data/expansion/model_data.rds"
)
saveRDS(
  news_events,
  "data/expansion/news_events_analytical.rds"
)
cat("\nAll analytical datasets successfully created.\n")
# --------------------------------------------------
# Export all 1,000 original titles, including excluded and unavailable titles.
# Keep one consistent column per activity measure/month. For ineligible titles,
# only available historical activity and metadata are populated.
# --------------------------------------------------
all_metadata <- read_csv("data/expansion/steam_metadata.csv", show_col_types = FALSE,
  col_types = cols(appid = col_character(), release_date = col_date()))
metadata_status <- read_csv("data/expansion/metadata_coverage.csv", show_col_types = FALSE,
  col_types = cols(appid = col_character())) |>
  transmute(appid, metadata_collection_status = collection_status)
stopifnot(!anyDuplicated(all_metadata$appid), !anyDuplicated(metadata_status$appid))
all_activity_wide <- activity_panel |>
  select(appid, name, rank, month, avg_players, peak_players, gain, gain_percent) |>
  mutate(month = format(month, "%Y_%m")) |>
  pivot_wider(id_cols = c(appid, name, rank), names_from = month,
    values_from = c(avg_players, peak_players, gain, gain_percent),
    names_glue = "{.value}_{month}", names_sort = TRUE)
stopifnot(!anyDuplicated(all_activity_wide$appid), nrow(all_activity_wide) == length(ids))
metadata_extra <- setdiff(names(all_metadata), names(all_activity_wide))
all_1000 <- all_activity_wide |>
  left_join(all_metadata |> select(appid, all_of(metadata_extra)), by = "appid") |>
  left_join(metadata_status, by = "appid") |>
  left_join(supplemental_coverage |> transmute(appid,
    supplemental_collection_status = collection_status,
    supplemental_months_collected = months_collected), by = "appid") |>
  mutate(eligible_game = appid %in% valid_game_ids,
    eligibility = coalesce(eligibility, "Metadata unavailable or unknown"))
analytical_extra <- setdiff(names(games_wide), names(all_1000))
all_1000 <- all_1000 |>
  left_join(games_wide |> select(appid, all_of(analytical_extra)), by = "appid") |>
  relocate(appid, name, rank, eligible_game, eligibility, metadata_collection_status) |>
  arrange(rank)
stopifnot(nrow(all_1000) == length(ids), !anyDuplicated(all_1000$appid),
  sum(all_1000$eligible_game) == length(valid_game_ids),
  !anyDuplicated(names(all_1000)),
  all(model_data$target_month <= last_complete_month))
write_csv(all_1000, "data/expansion/all_1000_games_joined.csv", na = "")
saveRDS(all_1000, "data/expansion/all_1000_games_joined.rds")
expanded_summary <- tibble(
  selected_titles = nrow(all_1000),
  eligible_games = length(valid_game_ids),
  all_titles_csv_columns = ncol(all_1000),
  eligible_wide_rows = nrow(games_wide),
  eligible_wide_columns = ncol(games_wide),
  panel_rows = nrow(master_panel),
  observed_player_months = sum(master_panel$observed),
  covered_news_months = sum(master_panel$news_month_covered),
  model_rows = nrow(model_data),
  model_games = n_distinct(model_data$appid),
  valid_launch_baselines = sum(games_master$launch_baseline_valid, na.rm = TRUE),
  observed_half_lives = sum(games_master$half_life_observed, na.rm = TRUE),
  cutoff = last_complete_month
)
write_csv(expanded_summary, "data/expansion/expanded_analytical_summary.csv")
cat("\n========================================\nEXPANDED ANALYTICAL DATASET SUMMARY\n========================================\n")
print(expanded_summary, width = Inf)
cat("\nFeature availability:\n")
print(feature_availability, n = Inf)
cat("\nJoined all-title CSV: data/expansion/all_1000_games_joined.csv\n")
cat("Eligible games CSV: data/expansion/games_wide.csv\n")
cat("Original 68-game analytical files and model bundles were not overwritten.\n")
