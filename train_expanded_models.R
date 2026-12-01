# Step 29: expanded EDA + one-month model training and validation.
# Extracted from steam_data_collection.Rmd; writes only to data/expansion/.
# Run from the project root: source("train_expanded_models.R")
# No Steam API requests. Installs missing R packages if necessary.

required_files <- file.path("data/expansion", c(
  "master_panel.rds", "games_master.rds", "model_data.rds", "quarterly_activity.rds"
))
if (any(!file.exists(required_files))) stop("Missing input(s): ",
  paste(required_files[!file.exists(required_files)], collapse = ", "))
for (pkg in c("tidyverse", "lubridate", "ranger", "fixest")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, repos = "https://cloud.r-project.org")
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Required package unavailable: ", pkg)
}
model_threads <- as.integer(getOption("steam.models.threads", 2L))
if (length(model_threads) != 1L || is.na(model_threads) || model_threads < 1L) stop("Invalid steam.models.threads option")

# Check unique IDs and validate that this is the expanded cohort.
check_games <- readRDS(required_files[2])
check_model <- readRDS(required_files[3])
stopifnot(nrow(check_games) == 966L, !anyDuplicated(check_games$appid),
          all(as.character(check_model$appid) %in% as.character(check_games$appid)))
cat("Expanded cohort:", nrow(check_games), "games;", nrow(check_model), "model rows\n")
rm(check_games, check_model)
cat("\n=== EXPANDED EXPLORATORY DATA ANALYSIS ===\n")
library(tidyverse)
library(lubridate)

dir.create(
  "data/expansion/eda",
  recursive = TRUE,
  showWarnings = FALSE
)

# --------------------------------------------------
# 1. Load analytical datasets
# --------------------------------------------------

master_panel <- readRDS(
  "data/expansion/master_panel.rds"
)

games_master <- readRDS(
  "data/expansion/games_master.rds"
)

model_data <- readRDS(
  "data/expansion/model_data.rds"
)

quarterly_activity <- readRDS(
  "data/expansion/quarterly_activity.rds"
)

# Use complete historical months only

eda_panel <- master_panel |>
  filter(
    observed,
    !future_or_incomplete
  )

# Helper functions

safe_mean <- function(x) {

  x <- x[is.finite(x)]

  if (length(x) == 0) {
    return(NA_real_)
  }

  mean(x)
}

safe_median <- function(x) {

  x <- x[is.finite(x)]

  if (length(x) == 0) {
    return(NA_real_)
  }

  median(x)
}

safe_cor <- function(x, y,
                     method = "pearson") {

  valid <- is.finite(x) & is.finite(y)

  if (
    sum(valid) < 3 ||
    sd(x[valid]) == 0 ||
    sd(y[valid]) == 0
  ) {
    return(NA_real_)
  }

  cor(
    x[valid],
    y[valid],
    method = method
  )
}

# --------------------------------------------------
# 2. Consistent visualization theme
# --------------------------------------------------

theme_steam <- function() {

  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 15
      ),
      plot.subtitle = element_text(
        color = "gray40"
      ),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

# --------------------------------------------------
# 3. Overall historical market activity
# --------------------------------------------------

market_activity <- eda_panel |>
  group_by(month) |>
  summarise(

    games_observed = n_distinct(appid),

    total_concurrent_players =
      sum(avg_players),

    mean_players = mean(avg_players),

    median_players = median(avg_players),

    median_retention = safe_median(
      benchmark_retention
    ),

    .groups = "drop"

  )

p_market <- ggplot(
  market_activity,
  aes(month, total_concurrent_players)
) +
  geom_area(
    fill = "#2563EB",
    alpha = 0.15
  ) +
  geom_line(
    color = "#2563EB",
    linewidth = 1
  ) +
  scale_y_continuous(
    labels = scales::comma
  ) +
  labs(
    title = "Historical Steam Player Activity",
    subtitle = "Combined activity of observed development games",
    x = NULL,
    y = "Total Average Concurrent Players"
  ) +
  theme_steam()

print(p_market)

# --------------------------------------------------
# 4. Benchmark retention over time
# --------------------------------------------------

retention_trend <- eda_panel |>
  filter(
    !is.na(benchmark_retention),
    is.finite(benchmark_retention)
  ) |>
  group_by(month) |>
  summarise(

    games_observed = n(),

    median_retention = median(
      benchmark_retention
    ),

    lower_retention = quantile(
      benchmark_retention, 0.25
    ),

    upper_retention = quantile(
      benchmark_retention, 0.75
    ),

    .groups = "drop"

  )

p_retention <- ggplot(
  retention_trend,
  aes(month, median_retention)
) +
  geom_ribbon(
    aes(
      ymin = lower_retention,
      ymax = upper_retention
    ),
    fill = "#2563EB",
    alpha = 0.18
  ) +
  geom_line(
    color = "#2563EB",
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  geom_hline(
    yintercept = 0.5,
    linetype = "dashed",
    color = "#DC2626"
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Long-Term Player Retention",
    subtitle = "Median and interquartile range relative to January 2020",
    x = NULL,
    y = "Retention"
  ) +
  theme_steam()

print(p_retention)

# --------------------------------------------------
# 5. Construct reliable update-analysis sample
# --------------------------------------------------

update_analysis <- model_data |>
  filter(
    news_month_covered,
    !is.na(next_month_players),
    !is.na(total_updates),
    !is.na(avg_players),
    avg_players > 0
  ) |>
  mutate(

    log_growth_next =
      log1p(next_month_players) -
      log1p(avg_players),

    update_frequency = case_when(
      total_updates == 0 ~ "No documented updates",
      total_updates == 1 ~ "1 update",
      total_updates <= 3 ~ "2-3 updates",
      TRUE ~ "4+ updates"
    ),

    update_frequency = factor(
      update_frequency,
      levels = c(
        "No documented updates",
        "1 update",
        "2-3 updates",
        "4+ updates"
      )
    )

  )

# --------------------------------------------------
# 6. Update frequency and subsequent growth
# --------------------------------------------------

update_frequency_summary <- update_analysis |>
  group_by(update_frequency) |>
  summarise(

    observations = n(),

    unique_games = n_distinct(appid),

    mean_growth = safe_mean(
      next_month_growth
    ),

    median_growth = safe_median(
      next_month_growth
    ),

    mean_log_growth = safe_mean(
      log_growth_next
    ),

    positive_growth_probability =
      mean(next_month_growth > 0),

    .groups = "drop"

  )

print(update_frequency_summary)

p_frequency <- ggplot(
  update_frequency_summary,
  aes(
    update_frequency,
    median_growth,
    fill = update_frequency
  )
) +
  geom_col(width = 0.65) +
  geom_hline(
    yintercept = 0,
    color = "gray40"
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Update Frequency and Player Growth",
    subtitle = "Median growth in the following month",
    x = "Documented Updates per Month",
    y = "Next-Month Growth"
  ) +
  theme_steam() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    )
  )

print(p_frequency)

# --------------------------------------------------
# 7. Compare different types of updates
# --------------------------------------------------

event_impact <- update_analysis |>
  select(
    appid,
    month,
    next_month_growth,
    log_growth_next,
    patch_count,
    major_update_count,
    general_update_count,
    version_update_count,
    dlc_count_month,
    promotion_count
  ) |>
  pivot_longer(

    cols = c(
      patch_count,
      major_update_count,
      general_update_count,
      version_update_count,
      dlc_count_month,
      promotion_count
    ),

    names_to = "event_type",
    values_to = "event_count"

  ) |>
  mutate(
    event_present = event_count > 0
  ) |>
  group_by(event_type) |>
  summarise(

    months_with_event = sum(event_present),

    months_without_event = sum(!event_present),

    games_with_event = n_distinct(
      appid[event_present]
    ),

    median_growth_with = safe_median(
      next_month_growth[event_present]
    ),

    median_growth_without = safe_median(
      next_month_growth[!event_present]
    ),

    mean_log_growth_with = safe_mean(
      log_growth_next[event_present]
    ),

    mean_log_growth_without = safe_mean(
      log_growth_next[!event_present]
    ),

    growth_difference =
      median_growth_with -
      median_growth_without,

    .groups = "drop"

  ) |>
  mutate(

    event_type = recode(
      event_type,
      patch_count = "Patch / Hotfix",
      major_update_count = "Major Update",
      general_update_count = "General Update",
      version_update_count = "Version Update",
      dlc_count_month = "DLC / Expansion",
      promotion_count = "Promotion"
    )

  )

print(event_impact, width = Inf)

p_impact <- ggplot(
  event_impact,
  aes(
    reorder(event_type, growth_difference),
    growth_difference,
    fill = growth_difference >= 0
  )
) +
  geom_col(width = 0.65) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "TRUE" = "#059669",
      "FALSE" = "#DC2626"
    )
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Update Type and Subsequent Player Growth",
    subtitle = "Median growth difference: event versus no event",
    x = NULL,
    y = "Growth Difference"
  ) +
  theme_steam() +
  theme(legend.position = "none")

print(p_impact)

# --------------------------------------------------
# 8. Within-game update comparisons
# --------------------------------------------------

within_game_impact <- update_analysis |>
  group_by(appid, steam_name) |>
  summarise(

    update_months = sum(total_updates > 0),

    no_update_months = sum(total_updates == 0),

    growth_after_updates = safe_mean(
      log_growth_next[total_updates > 0]
    ),

    growth_after_no_updates = safe_mean(
      log_growth_next[total_updates == 0]
    ),

    update_association =
      growth_after_updates -
      growth_after_no_updates,

    .groups = "drop"

  ) |>
  filter(
    update_months >= 3,
    no_update_months >= 3
  ) |>
  arrange(desc(update_association))

print(
  within_game_impact,
  n = 20,
  width = Inf
)

p_within_game <- ggplot(
  within_game_impact,
  aes(update_association)
) +
  geom_histogram(
    bins = 20,
    fill = "#2563EB",
    color = "white"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Within-Game Update Associations",
    subtitle = "Comparing update and non-update months for the same game",
    x = "Difference in Mean Next-Month Log Growth",
    y = "Number of Games"
  ) +
  theme_steam()

print(p_within_game)

# --------------------------------------------------
# 9. Genre-based benchmark statistics
# --------------------------------------------------

genre_benchmarks <- games_master |>
  filter(!is.na(genre)) |>
  separate_rows(
    genre,
    sep = " \\| "
  ) |>
  distinct(appid, genre, .keep_all = TRUE) |>
  group_by(genre) |>
  summarise(

    games = n_distinct(appid),

    median_monthly_players = safe_median(
      median_monthly_players
    ),

    median_latest_players = safe_median(
      latest_avg_players
    ),

    median_retention = safe_median(
      latest_benchmark_retention
    ),

    median_monthly_updates = safe_median(
      average_monthly_updates
    ),

    median_early_positive_ratio = safe_median(
      early_positive_ratio
    ),

    .groups = "drop"

  ) |>
  arrange(desc(games))

print(genre_benchmarks, n = Inf)

p_genre <- genre_benchmarks |>
  filter(
    games >= 3,
    !is.na(median_retention)
  ) |>
  ggplot(
    aes(
      reorder(genre, median_retention),
      median_retention
    )
  ) +
  geom_col(fill = "#2563EB") +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Player Retention by Genre",
    subtitle = "Genres represented by at least three games",
    x = NULL,
    y = "Median Benchmark Retention"
  ) +
  theme_steam()

print(p_genre)

# --------------------------------------------------
# 10. Early reviews versus launch retention
# --------------------------------------------------

# Use a fixed 12-month lifecycle horizon.
# Do not compare games at different lifecycle ages.

launch_review_analysis <- eda_panel |>
  filter(
    launch_baseline_valid,
    !is.na(early_review_end),
    month > early_review_end,
    month == baseline_month %m+% months(12),
    !is.na(launch_retention),
    !is.na(early_review_count),
    early_review_count > 0,
    !is.na(early_positive_ratio)
  ) |>
  transmute(

    appid,

    steam_name,

    primary_genre,

    early_review_count,

    early_positive_ratio,

    launch_baseline_players,

    players_after_12_months = avg_players,

    retention_after_12_months =
      launch_retention

  )

review_associations <- tibble(

  eligible_games = nrow(
    launch_review_analysis
  ),

  review_volume_correlation = safe_cor(

    log1p(
      launch_review_analysis$early_review_count
    ),

    log1p(
      launch_review_analysis$players_after_12_months
    ),

    method = "spearman"

  ),

  positive_ratio_retention_correlation = safe_cor(

    launch_review_analysis$early_positive_ratio,

    launch_review_analysis$retention_after_12_months,

    method = "spearman"

  )

)

print(review_associations, width = Inf)

p_reviews <- ggplot(
  launch_review_analysis,
  aes(
    early_positive_ratio,
    retention_after_12_months
  )
) +
  geom_point(
    size = 3,
    color = "#2563EB",
    alpha = 0.8
  ) +
  geom_hline(
    yintercept = 0.5,
    linetype = "dashed",
    color = "#DC2626"
  ) +
  scale_x_continuous(
    labels = scales::percent
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Initial Reviews and 12-Month Retention",
    subtitle = paste(
      "Valid launch-aligned observations:",
      nrow(launch_review_analysis)
    ),
    x = "First 90-Day Positive Review Ratio",
    y = "12-Month Player Retention"
  ) +
  theme_steam()

print(p_reviews)

# --------------------------------------------------
# 11. COVID-period sensitivity analysis
# --------------------------------------------------

period_comparison <- model_data |>
  filter(
    !is.na(target_log_growth)
  ) |>
  mutate(

    period = case_when(
      year(month) %in% c(2020, 2021) ~
        "2020-2021",

      year(month) %in% c(2022, 2023, 2024) ~
        "2022-2024",

      TRUE ~ "2025-2026"
    )

  ) |>
  group_by(appid, period) |>
  summarise(

    observations = n(),

    mean_log_growth = mean(
      target_log_growth
    ),

    median_players = median(
      avg_players
    ),

    .groups = "drop"

  )

period_summary <- period_comparison |>
  group_by(period) |>
  summarise(

    games = n_distinct(appid),

    observations = sum(observations),

    median_game_log_growth = median(
      mean_log_growth
    ),

    median_game_activity = median(
      median_players
    ),

    .groups = "drop"

  )

print(period_summary)

p_period <- ggplot(
  period_comparison,
  aes(
    period,
    mean_log_growth,
    fill = period
  )
) +
  geom_boxplot(alpha = 0.75) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Player Growth Across Historical Periods",
    subtitle = "Sensitivity analysis for pandemic-era activity",
    x = NULL,
    y = "Mean Monthly Log Growth per Game"
  ) +
  theme_steam() +
  theme(legend.position = "none")

print(p_period)

# --------------------------------------------------
# 12. Correlation analysis
# --------------------------------------------------

correlation_data <- model_data |>
  transmute(

    log_players = log1p(avg_players),

    monthly_growth,

    growth_3_months,

    log_rolling_players_3 =
      log1p(rolling_players_3),

    patch_count,

    major_update_count,

    general_update_count,

    version_update_count,

    dlc_count_month,

    promotion_count,

    total_updates,

    months_since_release = if_else(
      activity_before_release |
        months_since_release < 0,
      NA_real_,
      as.numeric(months_since_release)
    ),

    log_early_reviews,

    model_early_positive_ratio,

    target_log_growth

  ) |>
  mutate(
    across(
      everything(),
      ~ replace(.x, !is.finite(.x), NA_real_)
    )
  )

correlation_matrix <- cor(
  correlation_data,
  use = "pairwise.complete.obs",
  method = "spearman"
)

# Track sample size behind each correlation

correlation_n <- crossprod(
  1L * !is.na(as.matrix(correlation_data))
)

correlation_table <- as.data.frame(
  as.table(correlation_matrix)
) |>
  as_tibble() |>
  rename(
    variable_1 = Var1,
    variable_2 = Var2,
    correlation = Freq
  )

correlation_sample_sizes <- as.data.frame(
  as.table(correlation_n)
) |>
  as_tibble() |>
  rename(
    variable_1 = Var1,
    variable_2 = Var2,
    observations = Freq
  )

correlation_table <- correlation_table |>
  left_join(
    correlation_sample_sizes,
    by = c("variable_1", "variable_2")
  )

p_correlation <- ggplot(
  correlation_table,
  aes(
    variable_1,
    variable_2,
    fill = correlation
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(
      label = if_else(
        is.na(correlation),
        "",
        sprintf("%.2f", correlation)
      )
    ),
    size = 2.7
  ) +
  scale_fill_gradient2(
    low = "#DC2626",
    mid = "white",
    high = "#2563EB",
    midpoint = 0,
    limits = c(-1, 1),
    na.value = "gray90"
  ) +
  coord_equal() +
  labs(
    title = "Spearman Correlation Matrix",
    subtitle = "Historical activity and predictive features",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_steam() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(p_correlation)

# --------------------------------------------------
# 13. Correlations with prediction target
# --------------------------------------------------

target_correlations <- correlation_table |>
  filter(
    variable_2 == "target_log_growth",
    variable_1 != "target_log_growth"
  ) |>
  arrange(desc(abs(correlation)))

print(
  target_correlations,
  n = Inf
)

# --------------------------------------------------
# 14. Preliminary fixed-effects regression
# --------------------------------------------------

# This is exploratory, not our final forecasting model.
# Game effects control for stable differences.
# Calendar effects control for shared monthly shocks.

regression_data <- update_analysis |>
  mutate(
    calendar_month = format(month, "%Y-%m"),
    log_players = log1p(avg_players)
  ) |>
  filter(

    is.finite(log_growth_next),

    is.finite(log_players),

    complete.cases(
      patch_count,
      major_update_count,
      general_update_count,
      version_update_count,
      dlc_count_month,
      promotion_count
    )

  )

# Absorb game and calendar fixed effects instead of constructing a dense
# dummy-variable matrix. Same additive fixed-effects OLS estimand.
update_regression <- fixest::feols(
  log_growth_next ~ log_players + patch_count + major_update_count +
    general_update_count + version_update_count + dlc_count_month +
    promotion_count | appid + calendar_month,
  data = regression_data,
  fixef.rm = "none"
)

update_predictors <- c(
  "log_players",
  "patch_count",
  "major_update_count",
  "general_update_count",
  "version_update_count",
  "dlc_count_month",
  "promotion_count"
)

regression_results <- tibble(

  variable = names(coef(update_regression)),

  coefficient = unname(coef(update_regression))

) |>
  filter(variable %in% update_predictors) |>
  mutate(

    approximate_change_percent =
      100 * expm1(coefficient)

  )

print(regression_results, width = Inf)

# --------------------------------------------------
# 15. Save EDA tables
# --------------------------------------------------

eda_tables <- list(

  market_activity = market_activity,

  retention_trend = retention_trend,

  update_frequency_summary =
    update_frequency_summary,

  event_impact = event_impact,

  within_game_impact = within_game_impact,

  genre_benchmarks = genre_benchmarks,

  launch_review_analysis =
    launch_review_analysis,

  review_associations = review_associations,

  period_comparison = period_comparison,

  period_summary = period_summary,

  correlation_table = correlation_table,

  target_correlations = target_correlations,

  regression_results = regression_results

)

iwalk(
  eda_tables,
  function(dataset, filename) {

    write_csv(
      dataset,
      file.path(
        "data/expansion/eda",
        paste0(filename, ".csv")
      )
    )

  }
)

saveRDS(
  eda_tables,
  "data/expansion/eda/eda_bundle.rds"
)

saveRDS(
  update_regression,
  "data/expansion/eda/update_regression.rds"
)

# --------------------------------------------------
# 16. Save EDA figures
# --------------------------------------------------

eda_plots <- list(

  market_activity = p_market,

  retention = p_retention,

  update_frequency = p_frequency,

  event_impact = p_impact,

  within_game_impact = p_within_game,

  genre_retention = p_genre,

  early_reviews = p_reviews,

  historical_periods = p_period,

  correlation_matrix = p_correlation

)

iwalk(
  eda_plots,
  function(plot, filename) {

    ggsave(

      filename = file.path(
        "data/expansion/eda",
        paste0(filename, ".png")
      ),

      plot = plot,

      width = ifelse(
        filename == "correlation_matrix",
        13, 10
      ),

      height = ifelse(
        filename == "correlation_matrix",
        11, 6
      ),

      dpi = 300,

      bg = "white"

    )

  }
)

# --------------------------------------------------
# 17. Final EDA summary
# --------------------------------------------------

eda_summary <- tibble(

  games_analyzed = n_distinct(
    eda_panel$appid
  ),

  player_months_analyzed = nrow(
    eda_panel
  ),

  update_analysis_observations = nrow(
    update_analysis
  ),

  within_game_comparisons = nrow(
    within_game_impact
  ),

  launch_review_comparisons = nrow(
    launch_review_analysis
  ),

  regression_observations = nobs(
    update_regression
  ),

  charts_created = length(
    eda_plots
  ),

  analytical_tables_created = length(
    eda_tables
  )

)

print(eda_summary, width = Inf)

write_csv(
  eda_summary,
  "data/expansion/eda/eda_summary.csv"
)

cat("\nExploratory data analysis completed.\n")


cat("\n=== EXPANDED PREDICTIVE MODEL TRAINING ===\n")
library(tidyverse)
library(lubridate)

if (!requireNamespace("ranger", quietly = TRUE)) {
  install.packages("ranger")
}

library(ranger)

set.seed(42)

dir.create(
  "data/expansion/models",
  recursive = TRUE,
  showWarnings = FALSE
)

# --------------------------------------------------
# 1. Load analytical datasets
# --------------------------------------------------

model_data <- readRDS(
  "data/expansion/model_data.rds"
)

master_panel <- readRDS(
  "data/expansion/master_panel.rds"
)

games_master <- readRDS(
  "data/expansion/games_master.rds"
)

# --------------------------------------------------
# 2. Prepare leakage-aware modeling features
# --------------------------------------------------

forecast_data <- model_data |>
  mutate(

    appid = as.character(appid),

    current_players = avg_players,

    actual_next_players = next_month_players,

    target = target_log_growth,

    current_log_players = log1p(avg_players),

    lag_log_players = log1p(players_lag_1),

    rolling_log_players = log1p(rolling_players_3),

    log_growth_1 =
      log1p(avg_players) -
      log1p(players_lag_1),

    log_growth_3 =
      log1p(avg_players) -
      log1p(players_lag_3),

    log_growth_6 =
      log1p(avg_players) -
      log1p(players_lag_6),

    calendar_month = month(target_month),

    season_sin = sin(
      2 * pi * calendar_month / 12
    ),

    season_cos = cos(
      2 * pi * calendar_month / 12
    ),

    game_age = if_else(

      !activity_before_release &
        months_since_release >= 0,

      as.numeric(months_since_release),

      NA_real_

    ),

    genre_group = coalesce(
      primary_genre,
      "Unknown"
    ),

    multiplayer_flag = as.numeric(multiplayer),

    free_flag = as.numeric(is_free),

    early_reviews_log = log1p(
      model_early_review_count
    ),

    early_review_ratio =
      model_early_positive_ratio

  ) |>
  filter(

    is.finite(target),

    is.finite(current_players),

    is.finite(actual_next_players),

    current_players >= 0,

    actual_next_players >= 0

  ) |>
  arrange(appid, month)

# --------------------------------------------------
# 3. Define predictor sets
# --------------------------------------------------

activity_features <- c(

  "current_log_players",

  "lag_log_players",

  "rolling_log_players",

  "log_growth_1",

  "log_growth_3",

  "log_growth_6",

  "season_sin",

  "season_cos"

)

update_features <- c(

  activity_features,

  "patch_count",

  "major_update_count",

  "general_update_count",

  "version_update_count",

  "dlc_count_month",

  "promotion_count",

  "rolling_updates_3"

)

review_features <- c(

  update_features,

  "game_age",

  "genre_group",

  "multiplayer_flag",

  "free_flag",

  "early_reviews_log",

  "early_review_ratio"

)

all_features <- unique(
  c(
    activity_features,
    update_features,
    review_features
  )
)

# --------------------------------------------------
# 4. Define temporal holdout
# --------------------------------------------------

# Models only train on outcomes before 2025.

time_cutoff <- as.Date("2025-01-01")

temporal_train <- forecast_data |>
  filter(target_month < time_cutoff)

temporal_test <- forecast_data |>
  filter(target_month >= time_cutoff)

# --------------------------------------------------
# 5. Define game-level holdout
# --------------------------------------------------

set.seed(42)

available_games <- unique(
  forecast_data$appid
)

heldout_games <- sample(

  available_games,

  size = ceiling(
    length(available_games) * 0.20
  )

)

game_train <- forecast_data |>
  filter(!appid %in% heldout_games)

game_test <- forecast_data |>
  filter(appid %in% heldout_games)

# Combined temporal + unseen-game holdout

combined_train <- forecast_data |>
  filter(

    !appid %in% heldout_games,

    target_month < time_cutoff

  )

combined_test <- forecast_data |>
  filter(

    appid %in% heldout_games,

    target_month >= time_cutoff

  )

split_summary <- bind_rows(

  tibble(
    split = "Temporal",
    training_rows = nrow(temporal_train),
    testing_rows = nrow(temporal_test),
    training_games = n_distinct(
      temporal_train$appid
    ),
    testing_games = n_distinct(
      temporal_test$appid
    )
  ),

  tibble(
    split = "Game Holdout",
    training_rows = nrow(game_train),
    testing_rows = nrow(game_test),
    training_games = n_distinct(
      game_train$appid
    ),
    testing_games = n_distinct(
      game_test$appid
    )
  ),

  tibble(
    split = "Combined Holdout",
    training_rows = nrow(combined_train),
    testing_rows = nrow(combined_test),
    training_games = n_distinct(
      combined_train$appid
    ),
    testing_games = n_distinct(
      combined_test$appid
    )
  )

)

print(split_summary)

# --------------------------------------------------
# 6. Fit preprocessing using training data only
# --------------------------------------------------

fit_preprocessor <- function(data, features) {

  numeric_features <- features[
    vapply(
      data[features],
      is.numeric,
      logical(1)
    )
  ]

  categorical_features <- setdiff(
    features,
    numeric_features
  )

  medians <- map_dbl(

    numeric_features,

    function(feature) {

      values <- data[[feature]]

      values <- values[is.finite(values)]

      if (length(values) == 0) {
        return(0)
      }

      median(values)

    }

  )

  names(medians) <- numeric_features

  category_levels <- map(

    categorical_features,

    function(feature) {

      values <- as.character(
        data[[feature]]
      )

      sort(
        unique(
          c(
            values[!is.na(values)],
            "Unknown"
          )
        )
      )

    }

  )

  names(category_levels) <-
    categorical_features

  list(

    features = features,

    numeric_features = numeric_features,

    categorical_features =
      categorical_features,

    medians = medians,

    category_levels = category_levels

  )
}

# --------------------------------------------------
# 7. Apply preprocessing
# --------------------------------------------------

apply_preprocessor <- function(data, prep) {

  output <- data |>
    select(all_of(prep$features))

  # Impute numeric values and record missingness

  for (feature in prep$numeric_features) {

    missing <- !is.finite(
      output[[feature]]
    )

    output[[
      paste0(feature, "_missing")
    ]] <- as.numeric(missing)

    output[[feature]][missing] <-
      prep$medians[[feature]]

  }

  # Handle unseen categorical levels

  for (feature in prep$categorical_features) {

    values <- as.character(
      output[[feature]]
    )

    allowed <- prep$category_levels[[feature]]

    values[
      is.na(values) |
        !values %in% allowed
    ] <- "Unknown"

    output[[feature]] <- factor(
      values,
      levels = allowed
    )

  }

  output
}

# --------------------------------------------------
# 8. Define prediction conversion
# --------------------------------------------------

growth_to_players <- function(
    current_players,
    predicted_growth
) {

  pmax(

    0,

    expm1(
      log1p(current_players) +
        predicted_growth
    )

  )
}

# --------------------------------------------------
# 9. Train a regression or random forest
# --------------------------------------------------

fit_forecast_model <- function(
    train_data,
    features,
    model_type = "forest"
) {

  prep <- fit_preprocessor(
    train_data,
    features
  )

  x <- apply_preprocessor(
    train_data,
    prep
  )

  # Remove predictors with no training variation

  active_columns <- names(x)[

    vapply(

      x,

      function(z) {
        length(unique(z)) > 1
      },

      logical(1)

    )

  ]

  x <- x |>
    select(all_of(active_columns))

  training_frame <- bind_cols(

    tibble(
      target = train_data$target
    ),

    x

  )

  cat("\nFitting", model_type, "with", nrow(training_frame), "rows and", length(active_columns), "predictors\n")
  if (model_type == "linear") {

    fitted_model <- lm(

      target ~ .,

      data = training_frame

    )

  } else {

    fitted_model <- ranger(

      target ~ .,

      data = training_frame,

      num.trees = 500,

      mtry = max(
        1,
        floor(sqrt(length(active_columns)))
      ),

      min.node.size = 10,

      importance = "permutation",

      respect.unordered.factors = "order",

      seed = 42,

      num.threads = model_threads

    )

  }

  list(

    model = fitted_model,

    preprocessing = prep,

    active_columns = active_columns,

    model_type = model_type,

    features = features

  )
}

# --------------------------------------------------
# 10. Generate model predictions
# --------------------------------------------------

predict_forecast_model <- function(
    fitted,
    new_data
) {

  x <- apply_preprocessor(

    new_data,

    fitted$preprocessing

  ) |>
    select(
      all_of(fitted$active_columns)
    )

  if (fitted$model_type == "linear") {

    prediction <- suppressWarnings(

      predict(
        fitted$model,
        newdata = x
      )

    )

  } else {

    prediction <- predict(

      fitted$model,

      data = x

    )$predictions

  }

  as.numeric(prediction)
}

# --------------------------------------------------
# 11. Construct prediction records
# --------------------------------------------------

prediction_table <- function(
    test_data,
    predicted_growth,
    model_name,
    split_name
) {

  tibble(

    appid = test_data$appid,

    month = test_data$month,

    target_month = test_data$target_month,

    current_players =
      test_data$current_players,

    actual_players =
      test_data$actual_next_players,

    actual_growth =
      test_data$target,

    predicted_growth =
      predicted_growth,

    predicted_players = growth_to_players(

      test_data$current_players,

      predicted_growth

    ),

    model = model_name,

    split = split_name

  )
}

# --------------------------------------------------
# 12. Fit and compare all models for one split
# --------------------------------------------------

evaluate_split <- function(
    train_data,
    test_data,
    split_name
) {

  stopifnot(

    nrow(train_data) > 0,

    nrow(test_data) > 0

  )

  message(
    "\nEvaluating: ",
    split_name
  )

  # Persistence baseline

  persistence <- prediction_table(

    test_data,

    rep(0, nrow(test_data)),

    "Persistence",

    split_name

  )

  # Recent trend baseline

  recent_growth <- test_data$log_growth_3 / 3

  fallback_growth <- test_data$log_growth_1

  recent_growth[
    !is.finite(recent_growth)
  ] <- fallback_growth[
    !is.finite(recent_growth)
  ]

  recent_growth[
    !is.finite(recent_growth)
  ] <- 0

  trend <- prediction_table(

    test_data,

    recent_growth,

    "Recent Trend",

    split_name

  )

  # Linear regression

  message("  Training linear regression")

  linear <- fit_forecast_model(

    train_data,

    update_features,

    model_type = "linear"

  )

  linear_predictions <- prediction_table(

    test_data,

    predict_forecast_model(
      linear,
      test_data
    ),

    "Linear Regression",

    split_name

  )

  # Random forest with player activity only

  message("  Training activity random forest")

  rf_activity <- fit_forecast_model(

    train_data,

    activity_features,

    model_type = "forest"

  )

  activity_predictions <- prediction_table(

    test_data,

    predict_forecast_model(
      rf_activity,
      test_data
    ),

    "Random Forest - Activity",

    split_name

  )

  # Random forest with historical updates

  message("  Training update random forest")

  rf_updates <- fit_forecast_model(

    train_data,

    update_features,

    model_type = "forest"

  )

  update_predictions <- prediction_table(

    test_data,

    predict_forecast_model(
      rf_updates,
      test_data
    ),

    "Random Forest - Updates",

    split_name

  )

  # Random forest with historical reviews

  message("  Training review random forest")

  rf_reviews <- fit_forecast_model(

    train_data,

    review_features,

    model_type = "forest"

  )

  review_predictions <- prediction_table(

    test_data,

    predict_forecast_model(
      rf_reviews,
      test_data
    ),

    "Random Forest - Reviews",

    split_name

  )

  predictions <- bind_rows(

    persistence,

    trend,

    linear_predictions,

    activity_predictions,

    update_predictions,

    review_predictions

  )

  list(

    predictions = predictions,

    models = list(

      linear = linear,

      rf_activity = rf_activity,

      rf_updates = rf_updates,

      rf_reviews = rf_reviews

    )

  )
}

# --------------------------------------------------
# 13. Execute validation experiments
# --------------------------------------------------

cat("\nTraining temporal holdout models...\n")
temporal_results <- evaluate_split(

  temporal_train,

  temporal_test,

  "Temporal"

)

cat("\nTraining whole-game holdout models...\n")
game_results <- evaluate_split(

  game_train,

  game_test,

  "Game Holdout"

)

game_results$models <- NULL
invisible(gc())

cat("\nTraining combined holdout models...\n")
combined_results <- evaluate_split(

  combined_train,

  combined_test,

  "Combined Holdout"

)

combined_results$models <- NULL
invisible(gc())

all_predictions <- bind_rows(

  temporal_results$predictions,

  game_results$predictions,

  combined_results$predictions

)

# --------------------------------------------------
# 14. Calculate model performance
# --------------------------------------------------

model_performance <- all_predictions |>
  group_by(split, model) |>
  summarise(

    expected_observations = n(),

    valid_predictions = sum(

      is.finite(predicted_players) &
        is.finite(predicted_growth)

    ),

    MAE_players = mean(

      abs(
        actual_players -
          predicted_players
      ),

      na.rm = TRUE

    ),

    RMSE_players = sqrt(

      mean(

        (
          actual_players -
            predicted_players
        )^2,

        na.rm = TRUE

      )

    ),

    MAE_log = mean(

      abs(
        actual_growth -
          predicted_growth
      ),

      na.rm = TRUE

    ),

    RMSE_log = sqrt(

      mean(

        (
          actual_growth -
            predicted_growth
        )^2,

        na.rm = TRUE

      )

    ),

    median_absolute_percentage_error =

      median(

        abs(

          actual_players -
            predicted_players

        ) / pmax(actual_players, 1),

        na.rm = TRUE

      ) * 100,

    directional_accuracy = mean(

      sign(actual_growth) ==
        sign(predicted_growth),

      na.rm = TRUE

    ) * 100,

    .groups = "drop"

  ) |>
  mutate(

    complete_predictions =
      expected_observations ==
      valid_predictions

  ) |>
  arrange(split, MAE_log)

print(
  model_performance,
  n = Inf,
  width = Inf
)

# --------------------------------------------------
# 15. Compare improvement against persistence
# --------------------------------------------------

baseline_performance <- model_performance |>
  filter(model == "Persistence") |>
  select(

    split,

    baseline_MAE_log = MAE_log,

    baseline_RMSE_log = RMSE_log

  )

model_performance <- model_performance |>
  left_join(

    baseline_performance,

    by = "split"

  ) |>
  mutate(

    MAE_improvement_percent =

      100 * (

        1 -
          MAE_log / baseline_MAE_log

      ),

    RMSE_improvement_percent =

      100 * (

        1 -
          RMSE_log / baseline_RMSE_log

      )

  )

print(

  model_performance |>
    select(

      split,

      model,

      MAE_log,

      RMSE_log,

      MAE_improvement_percent,

      RMSE_improvement_percent

    ),

  n = Inf,

  width = Inf

)

# --------------------------------------------------
# 16. Calculate game-level performance
# --------------------------------------------------

game_model_performance <- all_predictions |>
  group_by(
    split,
    model,
    appid
  ) |>
  summarise(

    observations = n(),

    MAE_log = mean(

      abs(
        actual_growth -
          predicted_growth
      ),

      na.rm = TRUE

    ),

    RMSE_log = sqrt(

      mean(

        (
          actual_growth -
            predicted_growth
        )^2,

        na.rm = TRUE

      )

    ),

    MAE_players = mean(

      abs(
        actual_players -
          predicted_players
      ),

      na.rm = TRUE

    ),

    .groups = "drop"

  )

# Equal weight for every game

macro_model_performance <- game_model_performance |>
  group_by(split, model) |>
  summarise(

    games = n(),

    macro_MAE_log = mean(
      MAE_log,
      na.rm = TRUE
    ),

    median_game_MAE_log = median(
      MAE_log,
      na.rm = TRUE
    ),

    .groups = "drop"

  )

print(

  macro_model_performance |>
    arrange(split, macro_MAE_log),

  n = Inf,

  width = Inf

)

# --------------------------------------------------
# 17. Compare review model on review-eligible rows
# --------------------------------------------------

review_eligible_predictions <- all_predictions |>
  inner_join(

    forecast_data |>
      filter(

        !is.na(early_reviews_log),

        !is.na(early_review_ratio)

      ) |>
      select(appid, month),

    by = c("appid", "month")

  )

review_model_comparison <-
  review_eligible_predictions |>
  group_by(split, model) |>
  summarise(

    observations = n(),

    MAE_log = mean(

      abs(
        actual_growth -
          predicted_growth
      ),

      na.rm = TRUE

    ),

    RMSE_log = sqrt(

      mean(

        (
          actual_growth -
            predicted_growth
        )^2,

        na.rm = TRUE

      )

    ),

    .groups = "drop"

  )

print(

  review_model_comparison |>
    arrange(split, MAE_log),

  n = Inf,

  width = Inf

)

# --------------------------------------------------
# 18. Select provisional forecasting model
# --------------------------------------------------

# Select based on temporal validation.
# Other splits diagnose generalization.

model_selection <- model_performance |>
  filter(

    split == "Temporal",

    complete_predictions,

    is.finite(MAE_log)

  ) |>
  arrange(MAE_log)

best_model_name <- model_selection$model[1]

cat(
  "\nProvisional selected model:",
  best_model_name,
  "\n"
)

print(model_selection, width = Inf)

# --------------------------------------------------
# 19. Fit deployment models using all available data
# --------------------------------------------------

message(
  "\nTraining deployment models"
)

deployment_models <- list(

  linear = fit_forecast_model(

    forecast_data,

    update_features,

    model_type = "linear"

  ),

  rf_activity = fit_forecast_model(

    forecast_data,

    activity_features,

    model_type = "forest"

  ),

  rf_updates = fit_forecast_model(

    forecast_data,

    update_features,

    model_type = "forest"

  ),

  rf_reviews = fit_forecast_model(

    forecast_data,

    review_features,

    model_type = "forest"

  )

)

# --------------------------------------------------
# 20. Extract random forest variable importance
# --------------------------------------------------

extract_importance <- function(
    fitted,
    model_name
) {

  importance_values <-
    fitted$model$variable.importance

  tibble(

    variable = names(importance_values),

    importance = as.numeric(
      importance_values
    ),

    model = model_name

  ) |>
    arrange(desc(importance))
}

variable_importance <- bind_rows(

  extract_importance(

    temporal_results$models$rf_activity,

    "Activity Model"

  ),

  extract_importance(

    temporal_results$models$rf_updates,

    "Update Model"

  ),

  extract_importance(

    temporal_results$models$rf_reviews,

    "Review Model"

  )

)

print(

  variable_importance |>
    filter(model == "Update Model") |>
    slice_max(
      importance,
      n = 15
    ),

  n = Inf

)

# --------------------------------------------------
# 21. Plot model performance
# --------------------------------------------------

p_model_performance <- ggplot(

  model_performance,

  aes(

    x = reorder(
      model,
      MAE_log
    ),

    y = MAE_log,

    fill = model

  )

) +

  geom_col(width = 0.7) +

  coord_flip() +

  facet_wrap(
    ~ split,
    ncol = 1
  ) +

  labs(

    title = "Out-of-Sample Model Performance",

    subtitle = "Lower mean absolute log error is better",

    x = NULL,

    y = "Mean Absolute Log Error"

  ) +

  theme_minimal() +

  theme(

    legend.position = "none",

    plot.title = element_text(
      face = "bold"
    )

  )

print(p_model_performance)

# --------------------------------------------------
# 22. Plot improvement versus persistence
# --------------------------------------------------

p_improvement <- model_performance |>
  filter(model != "Persistence") |>
  ggplot(

    aes(

      x = reorder(
        model,
        MAE_improvement_percent
      ),

      y = MAE_improvement_percent,

      fill = MAE_improvement_percent > 0

    )

  ) +

  geom_col() +

  geom_hline(
    yintercept = 0
  ) +

  coord_flip() +

  facet_wrap(
    ~ split,
    ncol = 1
  ) +

  scale_fill_manual(

    values = c(

      "TRUE" = "#059669",

      "FALSE" = "#DC2626"

    )

  ) +

  labs(

    title = "Forecast Improvement Over Persistence",

    subtitle = "Positive values indicate better performance",

    x = NULL,

    y = "MAE Improvement (%)"

  ) +

  theme_minimal() +

  theme(
    legend.position = "none"
  )

print(p_improvement)

# --------------------------------------------------
# 23. Plot actual versus predicted player counts
# --------------------------------------------------

p_predictions <- all_predictions |>
  filter(

    split == "Temporal",

    model == best_model_name,

    is.finite(predicted_players)

  ) |>
  ggplot(

    aes(

      x = log1p(actual_players),

      y = log1p(predicted_players)

    )

  ) +

  geom_point(

    alpha = 0.3,

    color = "#2563EB"

  ) +

  geom_abline(

    slope = 1,

    intercept = 0,

    color = "#DC2626",

    linetype = "dashed"

  ) +

  coord_equal() +

  labs(

    title = "Actual Versus Predicted Player Activity",

    subtitle = best_model_name,

    x = "Actual Log Players",

    y = "Predicted Log Players"

  ) +

  theme_minimal()

print(p_predictions)

# --------------------------------------------------
# 24. Plot variable importance
# --------------------------------------------------

p_importance <- variable_importance |>
  filter(model == "Update Model") |>
  slice_max(
    importance,
    n = 12
  ) |>
  ggplot(

    aes(

      reorder(variable, importance),

      importance

    )

  ) +

  geom_col(
    fill = "#2563EB"
  ) +

  coord_flip() +

  labs(

    title = "Random Forest Variable Importance",

    subtitle = "Permutation importance from temporal training",

    x = NULL,

    y = "Predictive Importance"

  ) +

  theme_minimal()

print(p_importance)

# --------------------------------------------------
# 25. Save model performance and predictions
# --------------------------------------------------

model_tables <- list(

  split_summary = split_summary,

  model_performance = model_performance,

  macro_model_performance =
    macro_model_performance,

  game_model_performance =
    game_model_performance,

  review_model_comparison =
    review_model_comparison,

  model_selection = model_selection,

  model_predictions = all_predictions,

  variable_importance = variable_importance

)

iwalk(

  model_tables,

  function(dataset, filename) {

    write_csv(

      dataset,

      file.path(

        "data/expansion/models",

        paste0(filename, ".csv")

      )

    )

  }

)

# --------------------------------------------------
# 26. Save model plots
# --------------------------------------------------

model_plots <- list(

  model_performance = p_model_performance,

  persistence_improvement = p_improvement,

  actual_vs_predicted = p_predictions,

  variable_importance = p_importance

)

iwalk(

  model_plots,

  function(plot, filename) {

    ggsave(

      filename = file.path(

        "data/expansion/models",

        paste0(filename, ".png")

      ),

      plot = plot,

      width = 11,

      height = 8,

      dpi = 300,

      bg = "white"

    )

  }

)

# --------------------------------------------------
# 27. Save dashboard model bundle
# --------------------------------------------------

model_bundle <- list(

  deployment_models = deployment_models,

  temporal_models = temporal_results$models,

  selected_model = best_model_name,

  model_performance = model_performance,

  macro_model_performance =
    macro_model_performance,

  model_predictions = all_predictions,

  variable_importance = variable_importance,

  review_model_comparison =
    review_model_comparison,

  activity_features = activity_features,

  update_features = update_features,

  review_features = review_features,

  heldout_games = heldout_games,

  time_cutoff = time_cutoff,

  training_rows = nrow(forecast_data),

  training_games = n_distinct(
    forecast_data$appid
  ),

  training_date = Sys.Date()

)

saveRDS(

  model_bundle,

  "data/expansion/models/model_bundle.rds"

)

saveRDS(

  forecast_data,

  "data/expansion/models/forecast_data.rds"

)

# --------------------------------------------------
# 28. Final validation
# --------------------------------------------------

stopifnot(

  max(temporal_train$target_month) <
    min(temporal_test$target_month),

  length(

    intersect(

      unique(game_train$appid),

      unique(game_test$appid)

    )

  ) == 0,

  length(

    intersect(

      unique(combined_train$appid),

      unique(combined_test$appid)

    )

  ) == 0,

  max(combined_train$target_month) <
    min(combined_test$target_month),

  file.exists(
    "data/expansion/models/model_bundle.rds"
  )

)

cat(
  "\nAll model validation checks passed.\n"
)

cat(
  "Training observations:",
  nrow(forecast_data),
  "\n"
)

cat(
  "Training games:",
  n_distinct(forecast_data$appid),
  "\n"
)

cat(
  "Provisional forecasting model:",
  best_model_name,
  "\n"
)

cat(
  "Predictive model development completed.\n"
)


cat("\n========================================\nEXPANDED MODEL TRAINING SUMMARY\n========================================\n")
print(eda_summary, width = Inf)
print(split_summary, width = Inf)
print(model_performance |> select(split, model, MAE_log, RMSE_log, MAE_improvement_percent) |> arrange(split, MAE_log), n = Inf, width = Inf)
print(review_associations, width = Inf)
print(regression_results, width = Inf)
cat("\nProvisional temporal winner:", model_bundle$selected_model, "\n")
cat("Model rows:", model_bundle$training_rows, "\nModel games:", model_bundle$training_games, "\n")
cat("Saved: data/expansion/models/model_bundle.rds\n")
cat("Saved: data/expansion/eda/eda_bundle.rds\n")
cat("Original 68-game output files were not overwritten.\n")
