# Expanded launch, strategy and financial simulator.
# Adapted from create-your-own-game-simulator in steam_data_collection.Rmd.
# All inputs and outputs stay under data/expansion. No API calls or training.
# Linear Regression remains the explicit exploratory strategy model; the
# selected Random Forest - Updates is used for established-game forecasts.

library(tidyverse)
library(lubridate)
library(ranger)

set.seed(42)

dir.create(
  "data/expansion/simulator",
  recursive = TRUE,
  showWarnings = FALSE
)

# ==================================================
# 1. LOAD DATA AND TRAINED MODELS
# ==================================================

master_panel <- readRDS("data/expansion/master_panel.rds")
games_master <- readRDS("data/expansion/games_master.rds")
activity <- readRDS("data/expansion/player_activity_master.rds")

forecast_bundle <- readRDS(
  "data/expansion/forecasts/forecast_bundle.rds"
)

model_bundle <- readRDS(
  "data/expansion/models/model_bundle.rds"
)

forecast_engine <- forecast_bundle$engine

stopifnot(nrow(games_master) == 966L,
          !anyDuplicated(games_master$appid),
          n_distinct(master_panel$appid) == nrow(games_master),
          all(c("recursive_forecast", "create_schedule", "summarize_forecast") %in% ls(forecast_engine)),
          !is.null(model_bundle$deployment_models$linear))
cat("Expanded games:", nrow(games_master), "\n")
cat("Established-game default:", forecast_bundle$selected_model, "\n")
cat("Exploratory hypothetical strategy model: Linear Regression\n")

# ==================================================
# 2. HELPER FUNCTIONS
# ==================================================

safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  mean(x)
}

safe_median <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  median(x)
}

safe_quantile <- function(x, probability) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  as.numeric(quantile(x, probability))
}

safe_divide <- function(x, y) {
  if (!is.finite(y) || y == 0) return(NA_real_)
  x / y
}

# ==================================================
# 3. RECOVER VERIFIED LAUNCH BASELINES
# ==================================================

correct_baselines <- master_panel |>
  select(
    appid,
    baseline_month,
    launch_baseline_players,
    launch_baseline_valid,
    activity_before_release
  ) |>
  distinct()

stopifnot(
  anyDuplicated(correct_baselines$appid) == 0
)

games_master <- games_master |>
  select(
    -any_of(c(
      "baseline_month",
      "baseline_month.x",
      "baseline_month.y",
      "launch_baseline_players",
      "launch_baseline_players.x",
      "launch_baseline_players.y",
      "launch_baseline_valid",
      "activity_before_release",
      "activity_before_release.x",
      "activity_before_release.y"
    ))
  ) |>
  left_join(correct_baselines, by = "appid")

# ==================================================
# 4. BUILD HISTORICAL LAUNCH DATA
# ==================================================

launch_games <- games_master |>
  filter(
    launch_baseline_valid,
    !is.na(baseline_month),
    launch_baseline_players > 0,
    !activity_before_release
  ) |>
  select(
    appid,
    steam_name,
    genre,
    primary_genre,
    multiplayer,
    is_free,
    baseline_month,
    launch_baseline_players,
    early_review_count,
    early_positive_ratio
  )

launch_benchmark_data <- activity |>
  inner_join(launch_games, by = "appid") |>
  mutate(
    lifecycle_month =
      12 * (year(month) - year(baseline_month)) +
      month(month) - month(baseline_month),

    retention =
      avg_players / launch_baseline_players
  ) |>
  filter(
    lifecycle_month %in% 0:12,
    is.finite(retention),
    retention >= 0,
    month <= as.Date("2026-10-01")
  ) |>
  distinct(
    appid,
    lifecycle_month,
    .keep_all = TRUE
  )

complete_launch_ids <- launch_benchmark_data |>
  group_by(appid) |>
  summarise(
    complete = all(0:12 %in% lifecycle_month),
    .groups = "drop"
  ) |>
  filter(complete) |>
  pull(appid)

complete_launch_data <- launch_benchmark_data |>
  filter(appid %in% complete_launch_ids)

stopifnot(
  length(complete_launch_ids) >= 3,
  nrow(complete_launch_data) ==
    13 * length(complete_launch_ids)
)

cat(
  "Complete launch trajectories:",
  length(complete_launch_ids),
  "\n"
)

# ==================================================
# 5. GAME-LEVEL LAUNCH STATISTICS
# ==================================================

launch_game_summary <- complete_launch_data |>
  group_by(
    appid,
    steam_name,
    primary_genre,
    multiplayer,
    is_free
  ) |>
  summarise(
    launch_players = first(launch_baseline_players),

    early_reviews = first(early_review_count),

    early_positive_ratio = first(early_positive_ratio),

    months_observed = n_distinct(lifecycle_month),

    retention_3 = safe_mean(
      retention[lifecycle_month == 3]
    ),

    retention_6 = safe_mean(
      retention[lifecycle_month == 6]
    ),

    retention_12 = safe_mean(
      retention[lifecycle_month == 12]
    ),

    half_life_observed = any(retention <= 0.5),

    half_life = if (half_life_observed) {
      min(lifecycle_month[retention <= 0.5])
    } else {
      NA_real_
    },

    .groups = "drop"
  )

# ==================================================
# 6. OVERALL HISTORICAL LAUNCH BENCHMARK
# ==================================================

overall_launch_benchmark <- complete_launch_data |>
  group_by(lifecycle_month) |>
  summarise(
    games = n_distinct(appid),
    median_retention = median(retention),
    lower_retention = quantile(retention, 0.25),
    upper_retention = quantile(retention, 0.75),
    mean_retention = mean(retention),
    .groups = "drop"
  )

# ==================================================
# 7. GENRE BENCHMARKS
# ==================================================

genre_benchmark_data <- complete_launch_data |>
  filter(!is.na(genre)) |>
  separate_rows(genre, sep = "\\s*\\|\\s*") |>
  mutate(genre = str_trim(genre)) |>
  filter(genre != "") |>
  distinct(
    appid,
    genre,
    lifecycle_month,
    .keep_all = TRUE
  )

genre_launch_benchmarks <- genre_benchmark_data |>
  group_by(genre, lifecycle_month) |>
  summarise(
    games = n_distinct(appid),
    median_retention = median(retention),
    lower_retention = quantile(retention, 0.25),
    upper_retention = quantile(retention, 0.75),
    .groups = "drop"
  )

genre_options <- sort(
  unique(genre_benchmark_data$genre)
)

print(genre_options)

# ==================================================
# 8. CORRECTED COMPARABLE-GAME MATCHING
# ==================================================

find_comparable_games <- function(
    genre,
    multiplayer = TRUE,
    is_free = FALSE,
    initial_players = 10000,
    expected_reviews = 5000,
    expected_positive_ratio = 0.85,
    top_n = 10,
    exclude_appid = NULL
) {

  stopifnot(
    is.finite(initial_players),
    initial_players > 0,
    is.finite(expected_reviews),
    expected_reviews >= 0,
    is.finite(expected_positive_ratio),
    between(expected_positive_ratio, 0, 1),
    top_n >= 1
  )

  # Separate input names from dataset columns.

  selected_genre <- as.character(genre)
  selected_multiplayer <- multiplayer
  selected_free <- is_free

  candidates <- games_master |>
    filter(appid %in% complete_launch_ids)

  if (!is.null(exclude_appid)) {
    candidates <- candidates |>
      filter(!appid %in% exclude_appid)
  }

  candidates <- candidates |>
    mutate(
      genre_match = map_lgl(
        coalesce(.data$genre, ""),
        function(game_genres) {

          selected_genre %in%
            str_trim(
              str_split(
                game_genres,
                "\\|"
              )[[1]]
            )

        }
      ),

      genre_distance = if_else(
        genre_match, 0, 2
      ),

      multiplayer_distance = if_else(
        is.na(.data$multiplayer),
        0.5,
        as.numeric(
          .data$multiplayer !=
            .env$selected_multiplayer
        )
      ),

      pricing_distance = if_else(
        is.na(.data$is_free),
        0.5,
        as.numeric(
          .data$is_free !=
            .env$selected_free
        )
      ),

      player_distance = abs(
        log1p(launch_baseline_players) -
          log1p(initial_players)
      ),

      review_volume_distance = if_else(
        !is.na(early_review_count),
        abs(
          log1p(early_review_count) -
            log1p(expected_reviews)
        ),
        1
      ),

      review_ratio_distance = if_else(
        !is.na(early_positive_ratio),
        abs(
          early_positive_ratio -
            expected_positive_ratio
        ),
        0.25
      ),

      similarity_distance =
        genre_distance +
        0.75 * multiplayer_distance +
        0.75 * pricing_distance +
        0.50 * player_distance +
        0.20 * review_volume_distance +
        2.00 * review_ratio_distance
    ) |>
    arrange(similarity_distance, appid) |>
    slice_head(n = top_n)

  candidates |>
    select(
      appid,
      steam_name,
      primary_genre,
      multiplayer,
      is_free,
      launch_baseline_players,
      early_review_count,
      early_positive_ratio,
      genre_match,
      similarity_distance
    ) |>
    left_join(
      launch_game_summary |>
        select(
          appid,
          retention_3,
          retention_6,
          retention_12,
          half_life
        ),
      by = "appid"
    )
}




# ==================================================
# 9. HYPOTHETICAL LAUNCH TRAJECTORY
# ==================================================

simulate_launch_trajectory <- function(
    genre,
    multiplayer = TRUE,
    is_free = FALSE,
    initial_players = 10000,
    expected_reviews = 5000,
    expected_positive_ratio = 0.85,
    launch_month = as.Date("2027-01-01"),
    horizon = 12,
    top_n = 10
) {

  stopifnot(
    horizon >= 1,
    horizon <= 12,
    top_n >= 3
  )

  # Use a distinct name for the comparable-game table.

  matched_games <- find_comparable_games(
    genre = genre,
    multiplayer = multiplayer,
    is_free = is_free,
    initial_players = initial_players,
    expected_reviews = expected_reviews,
    expected_positive_ratio = expected_positive_ratio,
    top_n = top_n
  )

  comparison_ids <- matched_games$appid

  benchmark_source <- "Matched historical games"

  if (length(comparison_ids) < 3) {

    comparison_ids <- complete_launch_ids

    benchmark_source <- "Overall launch benchmark"

  }

  # Calculate summary values before constructing tibble.

  number_of_comparables <- length(comparison_ids)

  number_of_genre_matches <- sum(
    matched_games$genre_match,
    na.rm = TRUE
  )

  trajectory <- complete_launch_data |>
    filter(
      appid %in% comparison_ids,
      lifecycle_month <= horizon
    ) |>
    group_by(lifecycle_month) |>
    summarise(
      benchmark_games = n_distinct(appid),
      median_retention = median(retention),
      lower_retention = quantile(retention, 0.25),
      upper_retention = quantile(retention, 0.75),
      .groups = "drop"
    ) |>
    arrange(lifecycle_month) |>
    mutate(
      month = seq(
        floor_date(
          as.Date(launch_month),
          "month"
        ),
        by = "month",
        length.out = n()
      ),

      predicted_players =
        initial_players * median_retention,

      lower_players =
        initial_players * lower_retention,

      upper_players =
        initial_players * upper_retention,

      benchmark_source = benchmark_source
    )

  half_life_candidates <- trajectory |>
    filter(median_retention <= 0.5)

  historical_half_lives <- complete_launch_data |>
    filter(
      appid %in% comparison_ids,
      lifecycle_month <= horizon
    ) |>
    group_by(appid) |>
    summarise(
      reached_half = any(retention <= 0.5),
      .groups = "drop"
    )

  predicted_half_life_value <- if (
    nrow(half_life_candidates) > 0
  ) {

    min(half_life_candidates$lifecycle_month)

  } else {

    NA_integer_

  }

  historical_half_life_value <- mean(
    historical_half_lives$reached_half
  )

  summary <- tibble(

    genre = genre,

    initial_players = initial_players,

    expected_reviews = expected_reviews,

    expected_positive_ratio =
      expected_positive_ratio,

    comparable_games =
      number_of_comparables,

    exact_genre_matches =
      number_of_genre_matches,

    forecast_horizon = horizon,

    final_predicted_players =
      last(trajectory$predicted_players),

    final_retention =
      last(trajectory$median_retention),

    predicted_half_life =
      predicted_half_life_value,

    historical_half_life_fraction =
      historical_half_life_value,

    benchmark_source =
      benchmark_source

  )

  list(
    trajectory = trajectory,
    comparable_games = matched_games,
    summary = summary
  )

}



# ==================================================
# 10. LEAVE-ONE-GAME-OUT BENCHMARK VALIDATION
# ==================================================

# Compare overall historical median retention
# against persistence.

launch_backtest <- map_dfr(
  complete_launch_ids,
  function(heldout_id) {

    training_benchmark <- complete_launch_data |>
      filter(appid != heldout_id) |>
      group_by(lifecycle_month) |>
      summarise(
        predicted_retention = median(retention),
        .groups = "drop"
      )

    complete_launch_data |>
      filter(appid == heldout_id) |>
      select(
        appid,
        steam_name,
        lifecycle_month,
        actual_retention = retention
      ) |>
      inner_join(
        training_benchmark,
        by = "lifecycle_month"
      ) |>
      mutate(
        persistence_retention = 1,

        benchmark_absolute_error =
          abs(actual_retention - predicted_retention),

        persistence_absolute_error =
          abs(actual_retention - 1)
      )
  }
)

launch_validation <- launch_backtest |>
  filter(lifecycle_month %in% c(3, 6, 12)) |>
  group_by(lifecycle_month) |>
  summarise(
    games = n_distinct(appid),
    benchmark_MAE = mean(benchmark_absolute_error),
    persistence_MAE = mean(persistence_absolute_error),

    improvement_percent = if_else(
      persistence_MAE > 0,
      100 * (1 - benchmark_MAE / persistence_MAE),
      NA_real_
    ),

    .groups = "drop"
  )

print(launch_validation, width = Inf)

# ==================================================
# 11. VALIDATE MATCHED-GAME BENCHMARK
# ==================================================

# Use only games with known matching characteristics.
# The first 90-day reviews are available inputs for
# a scenario assessed after the initial review window.

matched_launch_backtest <- map_dfr(
  complete_launch_ids,
  function(heldout_id) {

    heldout <- games_master |>
      filter(appid == heldout_id) |>
      slice_head(n = 1)

    if (
      is.na(heldout$primary_genre) ||
      is.na(heldout$multiplayer) ||
      is.na(heldout$is_free) ||
      !is.finite(heldout$early_review_count) ||
      !is.finite(heldout$early_positive_ratio)
    ) {
      return(tibble())
    }

    matches <- find_comparable_games(
      genre = heldout$primary_genre,
      multiplayer = heldout$multiplayer,
      is_free = heldout$is_free,
      initial_players = heldout$launch_baseline_players,
      expected_reviews = heldout$early_review_count,
      expected_positive_ratio = heldout$early_positive_ratio,
      top_n = 10,
      exclude_appid = heldout_id
    )

    matched_benchmark <- complete_launch_data |>
      filter(appid %in% matches$appid) |>
      group_by(lifecycle_month) |>
      summarise(
        matched_retention = median(retention),
        .groups = "drop"
      )

    launch_backtest |>
      filter(
        appid == heldout_id,
        lifecycle_month %in% c(6, 12)
      ) |>
      left_join(
        matched_benchmark,
        by = "lifecycle_month"
      ) |>
      mutate(
        matched_absolute_error =
          abs(actual_retention - matched_retention)
      )
  }
)

matched_launch_validation <- if (
  nrow(matched_launch_backtest) > 0
) {

  matched_launch_backtest |>
    group_by(lifecycle_month) |>
    summarise(
      games = n_distinct(appid),
      matched_MAE = mean(matched_absolute_error),
      overall_benchmark_MAE = mean(benchmark_absolute_error),
      persistence_MAE = mean(persistence_absolute_error),
      .groups = "drop"
    )

} else {

  tibble(
    lifecycle_month = integer(),
    games = integer(),
    matched_MAE = double(),
    overall_benchmark_MAE = double(),
    persistence_MAE = double()
  )

}

print(matched_launch_validation, width = Inf)

# ==================================================
# 12. HYPOTHETICAL POST-LAUNCH STRATEGY
# ==================================================

simulate_postlaunch_strategy <- function(
    initial_player_history,
    start_month = as.Date("2027-01-01"),
    horizon = 12,
    patches_per_month = 1,
    general_updates_per_month = 1,
    major_update_every = 3,
    version_update_every = 0,
    dlc_every = 6,
    promotion_every = 3
) {

  stopifnot(
    length(initial_player_history) >= 3,
    all(is.finite(initial_player_history)),
    all(initial_player_history >= 0),
    tail(initial_player_history, 1) > 0,
    horizon >= 1,
    horizon <= 12
  )

  history <- tibble(
    month = seq(
      floor_date(as.Date(start_month), "month"),
      by = "month",
      length.out = length(initial_player_history)
    ),
    avg_players = as.numeric(initial_player_history)
  )

  # Historical update information is unavailable.

  for (variable in forecast_engine$schedule_columns) {
    history[[variable]] <- NA_real_
  }

  game_info <- tibble(
    release_date = as.Date(start_month),
    activity_before_release = FALSE,
    historical_counts_consistent = FALSE
  )

  origin <- max(history$month)

  schedule <- forecast_engine$create_schedule(
    start_month = origin %m+% months(1),
    horizon = horizon,
    patches_per_month = patches_per_month,
    general_updates_per_month = general_updates_per_month,
    major_update_every = major_update_every,
    version_update_every = version_update_every,
    dlc_every = dlc_every,
    promotion_every = promotion_every
  )

  no_update_schedule <- forecast_engine$create_schedule(
    start_month = origin %m+% months(1),
    horizon = horizon,
    patches_per_month = 0,
    general_updates_per_month = 0,
    major_update_every = 0,
    version_update_every = 0,
    dlc_every = 0,
    promotion_every = 0
  )

  fitted_model <- model_bundle$deployment_models$linear

  strategy_forecast <- forecast_engine$recursive_forecast(
    history = history,
    game_info = game_info,
    fitted_model = fitted_model,
    schedule = schedule,
    horizon = horizon,
    method = "Linear Regression"
  ) |>
    mutate(scenario = "Custom Update Schedule")

  no_update_forecast <- forecast_engine$recursive_forecast(
    history = history,
    game_info = game_info,
    fitted_model = fitted_model,
    schedule = no_update_schedule,
    horizon = horizon,
    method = "Linear Regression"
  ) |>
    mutate(scenario = "No Future Updates")

  persistence_forecast <- forecast_engine$recursive_forecast(
    history = history,
    game_info = game_info,
    schedule = no_update_schedule,
    horizon = horizon,
    method = "Persistence"
  ) |>
    mutate(scenario = "Persistence Baseline")

  predictions <- bind_rows(
    strategy_forecast,
    no_update_forecast,
    persistence_forecast
  )

  summary <- predictions |>
    group_by(scenario) |>
    group_modify(
      ~ forecast_engine$summarize_forecast(
        .x,
        tail(initial_player_history, 1)
      )
    ) |>
    ungroup()

  list(
    history = history,
    schedule = schedule,
    predictions = predictions,
    summary = summary
  )
}

# ==================================================
# 13. FINANCIAL SIMULATION ENGINE
# ==================================================

simulate_game_finances <- function(
    game_price = 29.99,
    discount_rate = 0.15,
    organic_unit_sales = 50000,
    advertising_budget = 100000,
    cost_per_click = 0.80,
    conversion_rate = 0.04,
    refund_rate = 0.05,
    platform_fee = 0.30,
    development_cost = 500000,
    monthly_operating_cost = 20000,
    monthly_update_cost = 10000,
    horizon = 12,
    additional_gross_revenue = 0,
    variable_cost_per_unit = 0
) {

  nonnegative_inputs <- c(
    game_price,
    organic_unit_sales,
    advertising_budget,
    development_cost,
    monthly_operating_cost,
    monthly_update_cost,
    additional_gross_revenue,
    variable_cost_per_unit
  )

  rate_inputs <- c(
    discount_rate,
    conversion_rate,
    refund_rate,
    platform_fee
  )

  stopifnot(
    all(is.finite(nonnegative_inputs)),
    all(nonnegative_inputs >= 0),
    all(is.finite(rate_inputs)),
    all(rate_inputs >= 0),
    all(rate_inputs <= 1),
    is.finite(cost_per_click),
    cost_per_click > 0,
    horizon >= 1,
    horizon <= 12
  )

  # Advertising acquisition funnel

  paid_clicks <-
    advertising_budget / cost_per_click

  advertising_unit_sales <-
    paid_clicks * conversion_rate

  total_unit_sales <-
    organic_unit_sales + advertising_unit_sales

  retained_unit_sales <-
    total_unit_sales * (1 - refund_rate)

  # Revenue calculations

  average_selling_price <-
    game_price * (1 - discount_rate)

  gross_game_revenue <-
    retained_unit_sales * average_selling_price

  gross_total_revenue <-
    gross_game_revenue + additional_gross_revenue

  platform_cost <-
    gross_total_revenue * platform_fee

  net_revenue <-
    gross_total_revenue - platform_cost

  # Cost calculations

  operating_cost <-
    horizon * monthly_operating_cost

  update_cost <-
    horizon * monthly_update_cost

  variable_cost <-
    retained_unit_sales * variable_cost_per_unit

  total_cost <-
    development_cost +
    advertising_budget +
    operating_cost +
    update_cost +
    variable_cost

  profit <- net_revenue - total_cost

  roi <- safe_divide(profit, total_cost)

  profit_margin <- safe_divide(profit, net_revenue)

  # Acquisition economics

  acquisition_cost <- safe_divide(
    advertising_budget,
    advertising_unit_sales
  )

  retained_acquisition_cost <- safe_divide(
    advertising_budget,
    advertising_unit_sales * (1 - refund_rate)
  )

  net_revenue_per_sale <-
    average_selling_price *
    (1 - refund_rate) *
    (1 - platform_fee)

  expected_variable_cost_per_sale <-
    variable_cost_per_unit * (1 - refund_rate)

  contribution_per_sale <-
    net_revenue_per_sale -
    expected_variable_cost_per_sale

  fixed_and_marketing_costs <-
    development_cost +
    advertising_budget +
    operating_cost +
    update_cost

  additional_net_revenue <-
    additional_gross_revenue * (1 - platform_fee)

  uncovered_costs <-
    fixed_and_marketing_costs -
    additional_net_revenue

  # Break-even sales require positive contribution.
  # If costs are already covered, zero sales are needed.

  break_even_units <- if (uncovered_costs <= 0) {
    0
  } else if (contribution_per_sale > 0) {
    ceiling(uncovered_costs / contribution_per_sale)
  } else {
    NA_real_
  }

  remaining_costs_after_paid_sales <-
    uncovered_costs -
    advertising_unit_sales * contribution_per_sale

  break_even_organic_units <- if (
    remaining_costs_after_paid_sales <= 0
  ) {
    0
  } else if (contribution_per_sale > 0) {
    ceiling(
      remaining_costs_after_paid_sales /
        contribution_per_sale
    )
  } else {
    NA_real_
  }

  incremental_advertising_contribution <-
    advertising_unit_sales * contribution_per_sale -
    advertising_budget

  advertising_roi <- safe_divide(
    incremental_advertising_contribution,
    advertising_budget
  )

  maximum_profitable_cpc <- pmax(
    0,
    conversion_rate * contribution_per_sale
  )

  tibble(
    game_price = game_price,
    average_selling_price = average_selling_price,
    organic_unit_sales = organic_unit_sales,
    advertising_budget = advertising_budget,
    paid_clicks = paid_clicks,
    advertising_unit_sales = advertising_unit_sales,
    total_unit_sales = total_unit_sales,
    retained_unit_sales = retained_unit_sales,
    gross_game_revenue = gross_game_revenue,
    additional_gross_revenue = additional_gross_revenue,
    gross_total_revenue = gross_total_revenue,
    platform_cost = platform_cost,
    net_revenue = net_revenue,
    development_cost = development_cost,
    operating_cost = operating_cost,
    update_cost = update_cost,
    variable_cost = variable_cost,
    total_cost = total_cost,
    profit = profit,
    roi = roi,
    profit_margin = profit_margin,
    acquisition_cost = acquisition_cost,
    retained_acquisition_cost = retained_acquisition_cost,
    contribution_per_sale = contribution_per_sale,
    break_even_units = break_even_units,
    break_even_organic_units = break_even_organic_units,
    incremental_advertising_contribution =
      incremental_advertising_contribution,
    advertising_roi = advertising_roi,
    maximum_profitable_cpc = maximum_profitable_cpc,
    profitable = profit >= 0
  )
}

# ==================================================
# 14. ADVERTISING SENSITIVITY ANALYSIS
# ==================================================

advertising_sensitivity <- function(
    budgets = seq(0, 500000, by = 25000),
    conversion_rates = c(0.02, 0.04, 0.06),
    financial_inputs = list()
) {

  scenarios <- crossing(
    advertising_budget = budgets,
    conversion_rate = conversion_rates
  )

  pmap_dfr(
    scenarios,
    function(advertising_budget, conversion_rate) {

      inputs <- modifyList(
        financial_inputs,
        list(
          advertising_budget = advertising_budget,
          conversion_rate = conversion_rate
        )
      )

      do.call(simulate_game_finances, inputs) |>
        mutate(conversion_rate = conversion_rate)
    }
  )
}

# ==================================================
# 15. OPTIMISTIC / BASE / PESSIMISTIC SCENARIOS
# ==================================================

financial_scenario_comparison <- function(
    financial_inputs = list()
) {

  defaults <- list(
    organic_unit_sales = 50000,
    conversion_rate = 0.04,
    cost_per_click = 0.80
  )

  inputs <- modifyList(defaults, financial_inputs)

  scenarios <- tibble(
    scenario = c(
      "Pessimistic",
      "Base Case",
      "Optimistic"
    ),
    sales_multiplier = c(0.60, 1.00, 1.40),
    conversion_multiplier = c(0.70, 1.00, 1.30),
    cpc_multiplier = c(1.25, 1.00, 0.85)
  )

  pmap_dfr(
    scenarios,
    function(
        scenario,
        sales_multiplier,
        conversion_multiplier,
        cpc_multiplier
    ) {

      scenario_inputs <- modifyList(
        inputs,
        list(
          organic_unit_sales =
            inputs$organic_unit_sales * sales_multiplier,

          conversion_rate = min(
            1,
            inputs$conversion_rate * conversion_multiplier
          ),

          cost_per_click =
            inputs$cost_per_click * cpc_multiplier
        )
      )

      do.call(simulate_game_finances, scenario_inputs) |>
        mutate(scenario = scenario)
    }
  )
}

# ==================================================
# 16. TEST HYPOTHETICAL GAME
# ==================================================

example_genre <- if ("Action" %in% genre_options) {
  "Action"
} else {
  genre_options[1]
}

hypothetical_game <- simulate_launch_trajectory(
  genre = example_genre,
  multiplayer = TRUE,
  is_free = FALSE,
  initial_players = 10000,
  expected_reviews = 5000,
  expected_positive_ratio = 0.85,
  launch_month = as.Date("2027-01-01"),
  horizon = 12,
  top_n = 10
)

print(
  hypothetical_game$summary,
  width = Inf
)

print(
  hypothetical_game$comparable_games,
  n = Inf,
  width = Inf
)

# ==================================================
# 17. TEST CUSTOM UPDATE STRATEGY
# ==================================================

hypothetical_strategy <- simulate_postlaunch_strategy(
  initial_player_history = c(10000, 8500, 7500),
  start_month = as.Date("2027-01-01"),
  horizon = 12,
  patches_per_month = 1,
  general_updates_per_month = 1,
  major_update_every = 3,
  version_update_every = 0,
  dlc_every = 6,
  promotion_every = 3
)

print(
  hypothetical_strategy$summary,
  width = Inf
)

# ==================================================
# 18. TEST FINANCIAL ENGINE
# ==================================================

example_financial_inputs <- list(
  game_price = 29.99,
  discount_rate = 0.15,
  organic_unit_sales = 50000,
  advertising_budget = 100000,
  cost_per_click = 0.80,
  conversion_rate = 0.04,
  refund_rate = 0.05,
  platform_fee = 0.30,
  development_cost = 500000,
  monthly_operating_cost = 20000,
  monthly_update_cost = 10000,
  horizon = 12,
  additional_gross_revenue = 0,
  variable_cost_per_unit = 0
)

example_finances <- do.call(
  simulate_game_finances,
  example_financial_inputs
)

print(
  example_finances |>
    select(
      total_unit_sales,
      net_revenue,
      total_cost,
      profit,
      roi,
      break_even_units,
      break_even_organic_units,
      acquisition_cost,
      advertising_roi
    ),
  width = Inf
)

# ==================================================
# 19. FINANCIAL SENSITIVITY EXAMPLES
# ==================================================

example_advertising_sensitivity <- advertising_sensitivity(
  budgets = seq(0, 500000, by = 25000),
  conversion_rates = c(0.02, 0.04, 0.06),
  financial_inputs = example_financial_inputs
)

example_financial_scenarios <- financial_scenario_comparison(
  financial_inputs = example_financial_inputs
)

print(
  example_financial_scenarios |>
    select(
      scenario,
      total_unit_sales,
      net_revenue,
      total_cost,
      profit,
      roi
    ),
  width = Inf
)

# ==================================================
# 20. BREAK-EVEN SALES ANALYSIS
# ==================================================

break_even_analysis <- map_dfr(
  seq(0, 150000, by = 2500),
  function(sales) {

    inputs <- modifyList(
      example_financial_inputs,
      list(organic_unit_sales = sales)
    )

    do.call(simulate_game_finances, inputs)
  }
)

# ==================================================
# 21. VISUALIZATION THEME
# ==================================================

theme_simulator <- function() {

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

# ==================================================
# 22. LAUNCH SIMULATION CHART
# ==================================================

p_launch_simulation <- ggplot(
  hypothetical_game$trajectory,
  aes(lifecycle_month, predicted_players)
) +
  geom_ribbon(
    aes(
      ymin = lower_players,
      ymax = upper_players
    ),
    fill = "#2563EB",
    alpha = 0.18
  ) +
  geom_line(
    color = "#2563EB",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#2563EB",
    size = 2
  ) +
  geom_hline(
    yintercept =
      hypothetical_game$summary$initial_players * 0.5,
    color = "#DC2626",
    linetype = "dashed"
  ) +
  scale_x_continuous(breaks = 0:12) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Hypothetical Game Launch Trajectory",
    subtitle = "Comparable-game median and interquartile range",
    x = "Months After Initial Full Month",
    y = "Average Concurrent Players"
  ) +
  theme_simulator()


# ==================================================
# 23. COMPARABLE GAME RETENTION CHART
# ==================================================

p_comparable_games <- hypothetical_game$comparable_games |>
  filter(!is.na(retention_12)) |>
  ggplot(
    aes(
      reorder(steam_name, retention_12),
      retention_12
    )
  ) +
  geom_col(fill = "#2563EB") +
  coord_flip() +
  geom_hline(
    yintercept = 0.5,
    color = "#DC2626",
    linetype = "dashed"
  ) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Comparable Game Retention",
    subtitle = "Observed retention after 12 months",
    x = NULL,
    y = "12-Month Retention"
  ) +
  theme_simulator()


# ==================================================
# 24. UPDATE STRATEGY CHART
# ==================================================

p_strategy_simulation <- ggplot(
  hypothetical_strategy$predictions,
  aes(
    horizon,
    predicted_players,
    color = scenario
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Post-Launch Strategy Comparison",
    subtitle = "Exploratory scenario forecasts",
    x = "Months Ahead",
    y = "Predicted Concurrent Players",
    color = "Strategy"
  ) +
  theme_simulator()


# ==================================================
# 25. FINANCIAL SCENARIO CHART
# ==================================================

p_financial_scenarios <- example_financial_scenarios |>
  mutate(
    scenario = factor(
      scenario,
      levels = c(
        "Pessimistic",
        "Base Case",
        "Optimistic"
      )
    )
  ) |>
  ggplot(
    aes(scenario, profit, fill = profit >= 0)
  ) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(
    values = c(
      "TRUE" = "#059669",
      "FALSE" = "#DC2626"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Commercial Profitability Scenarios",
    subtitle = "Assumption-based financial outcomes",
    x = NULL,
    y = "Estimated Project Profit"
  ) +
  theme_simulator() +
  theme(legend.position = "none")


# ==================================================
# 26. ADVERTISING SENSITIVITY CHART
# ==================================================

p_advertising_sensitivity <- ggplot(
  example_advertising_sensitivity,
  aes(
    advertising_budget,
    profit,
    color = factor(conversion_rate)
  )
) +
  geom_line(linewidth = 1.1) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  scale_color_discrete(
    labels = function(x) {
      scales::percent(as.numeric(x))
    }
  ) +
  labs(
    title = "Advertising Budget Sensitivity",
    subtitle = "Profit under alternative conversion assumptions",
    x = "Advertising Budget",
    y = "Estimated Project Profit",
    color = "Conversion Rate"
  ) +
  theme_simulator()


# ==================================================
# 27. BREAK-EVEN CHART
# ==================================================

p_break_even <- ggplot(
  break_even_analysis,
  aes(organic_unit_sales)
) +
  geom_line(
    aes(y = net_revenue, color = "Net Revenue"),
    linewidth = 1.2
  ) +
  geom_line(
    aes(y = total_cost, color = "Total Cost"),
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = c(
      "Net Revenue" = "#059669",
      "Total Cost" = "#DC2626"
    )
  ) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Game Project Break-Even Analysis",
    subtitle = "Revenue and costs under assumed organic sales",
    x = "Organic Unit Sales",
    y = "US Dollars",
    color = NULL
  ) +
  theme_simulator()


# ==================================================
# 28. LAUNCH BENCHMARK VALIDATION CHART
# ==================================================

p_launch_validation <- launch_validation |>
  select(
    lifecycle_month,
    benchmark_MAE,
    persistence_MAE
  ) |>
  pivot_longer(
    cols = c(benchmark_MAE, persistence_MAE),
    names_to = "method",
    values_to = "MAE"
  ) |>
  mutate(
    method = recode(
      method,
      benchmark_MAE = "Historical Benchmark",
      persistence_MAE = "Persistence"
    )
  ) |>
  ggplot(
    aes(
      factor(lifecycle_month),
      MAE,
      fill = method
    )
  ) +
  geom_col(position = "dodge") +
  labs(
    title = "Launch Benchmark Validation",
    subtitle = "Leave-one-game-out evaluation",
    x = "Months After Initial Full Month",
    y = "Mean Absolute Retention Error",
    fill = "Method"
  ) +
  theme_simulator()


# ==================================================
# 29. SAVE SIMULATOR TABLES
# ==================================================

simulator_tables <- list(
  launch_game_summary = launch_game_summary,
  launch_benchmark_data = launch_benchmark_data,
  complete_launch_data = complete_launch_data,
  overall_launch_benchmark = overall_launch_benchmark,
  genre_launch_benchmarks = genre_launch_benchmarks,
  launch_backtest = launch_backtest,
  launch_validation = launch_validation,
  matched_launch_backtest = matched_launch_backtest,
  matched_launch_validation = matched_launch_validation,
  hypothetical_game_summary = hypothetical_game$summary,
  hypothetical_game_trajectory = hypothetical_game$trajectory,
  comparable_games = hypothetical_game$comparable_games,
  strategy_predictions = hypothetical_strategy$predictions,
  strategy_summary = hypothetical_strategy$summary,
  financial_example = example_finances,
  financial_scenarios = example_financial_scenarios,
  advertising_sensitivity = example_advertising_sensitivity,
  break_even_analysis = break_even_analysis
)

iwalk(
  simulator_tables,
  function(dataset, filename) {
    write_csv(
      dataset,
      file.path(
        "data/expansion/simulator",
        paste0(filename, ".csv")
      )
    )
  }
)

# ==================================================
# 30. SAVE SIMULATOR CHARTS
# ==================================================

simulator_plots <- list(
  launch_simulation = p_launch_simulation,
  comparable_games = p_comparable_games,
  strategy_simulation = p_strategy_simulation,
  financial_scenarios = p_financial_scenarios,
  advertising_sensitivity = p_advertising_sensitivity,
  break_even = p_break_even,
  launch_validation = p_launch_validation
)

iwalk(
  simulator_plots,
  function(plot, filename) {
    ggsave(
      filename = file.path(
        "data/expansion/simulator",
        paste0(filename, ".png")
      ),
      plot = plot,
      width = 11,
      height = 6,
      dpi = 300,
      bg = "white"
    )
  }
)

# ==================================================
# 31. SAVE REUSABLE SIMULATOR ENGINE
# ==================================================

simulator_engine <- new.env(
  parent = globalenv()
)

simulator_functions <- c(
  "safe_mean",
  "safe_median",
  "safe_quantile",
  "safe_divide",
  "find_comparable_games",
  "simulate_launch_trajectory",
  "simulate_postlaunch_strategy",
  "simulate_game_finances",
  "advertising_sensitivity",
  "financial_scenario_comparison"
)

for (function_name in simulator_functions) {

  fn <- get(function_name)

  environment(fn) <- simulator_engine

  assign(
    function_name,
    fn,
    envir = simulator_engine
  )
}

simulator_engine$games_master <- games_master

simulator_engine$complete_launch_ids <-
  complete_launch_ids

simulator_engine$complete_launch_data <-
  complete_launch_data

simulator_engine$launch_game_summary <-
  launch_game_summary

simulator_engine$forecast_engine <-
  forecast_engine

simulator_engine$model_bundle <- list(
  deployment_models = list(
    linear = model_bundle$deployment_models$linear
  )
)

simulator_bundle <- list(
  engine = simulator_engine,
  genre_options = genre_options,
  launch_game_summary = launch_game_summary,
  overall_launch_benchmark = overall_launch_benchmark,
  genre_launch_benchmarks = genre_launch_benchmarks,
  launch_validation = launch_validation,
  matched_launch_validation = matched_launch_validation,
  complete_launch_games = length(complete_launch_ids),
  financial_defaults = example_financial_inputs,
  created_at = Sys.Date(),
  maximum_horizon = 12
)

saveRDS(
  simulator_bundle,
  "data/expansion/simulator/simulator_bundle.rds"
)

saveRDS(
  simulator_tables,
  "data/expansion/simulator/simulator_tables.rds"
)

# ==================================================
# 32. VALIDATE SIMULATION LOGIC
# ==================================================

stopifnot(
  nrow(hypothetical_game$trajectory) == 13,

  all(
    is.finite(
      hypothetical_game$trajectory$predicted_players
    )
  ),

  all(
    hypothetical_game$trajectory$predicted_players >= 0
  ),

  nrow(hypothetical_strategy$predictions) == 36,

  all(
    is.finite(
      hypothetical_strategy$predictions$predicted_players
    )
  ),

  isTRUE(
    all.equal(
      example_finances$profit,
      example_finances$net_revenue -
        example_finances$total_cost
    )
  ),

  nrow(example_advertising_sensitivity) == 63,

  file.exists(
    "data/expansion/simulator/simulator_bundle.rds"
  )
)

# ==================================================
# 33. FINANCIAL EDGE-CASE TESTS
# ==================================================

zero_ad_test <- simulate_game_finances(
  advertising_budget = 0
)

stopifnot(
  zero_ad_test$advertising_unit_sales == 0,
  is.na(zero_ad_test$acquisition_cost)
)

free_game_test <- simulate_game_finances(
  game_price = 0,
  additional_gross_revenue = 0
)

stopifnot(
  free_game_test$gross_game_revenue == 0,
  is.na(free_game_test$break_even_units)
)

zero_conversion_test <- simulate_game_finances(
  conversion_rate = 0
)

stopifnot(
  zero_conversion_test$advertising_unit_sales == 0,
  zero_conversion_test$advertising_roi == -1
)

# ==================================================
# 34. TEST SAVED SIMULATOR ENGINE
# ==================================================

saved_simulator_bundle <- readRDS(
  "data/expansion/simulator/simulator_bundle.rds"
)

saved_financial_test <- do.call(
  saved_simulator_bundle$engine$simulate_game_finances,
  example_financial_inputs
)

saved_launch_test <-
  saved_simulator_bundle$engine$simulate_launch_trajectory(
    genre = example_genre,
    multiplayer = TRUE,
    is_free = FALSE,
    initial_players = 10000,
    expected_reviews = 5000,
    expected_positive_ratio = 0.85,
    launch_month = as.Date("2027-01-01"),
    horizon = 12,
    top_n = 10
  )

stopifnot(
  isTRUE(
    all.equal(
      saved_financial_test$profit,
      example_finances$profit
    )
  ),

  isTRUE(
    all.equal(
      saved_launch_test$trajectory$predicted_players,
      hypothetical_game$trajectory$predicted_players
    )
  )
)

# Verify the serialized strategy engine as well as launch and financial outputs.
saved_strategy_test <- saved_simulator_bundle$engine$simulate_postlaunch_strategy(
  initial_player_history = c(10000, 8500, 7500),
  start_month = as.Date("2027-01-01"), horizon = 12,
  patches_per_month = 1, general_updates_per_month = 1,
  major_update_every = 3, version_update_every = 0,
  dlc_every = 6, promotion_every = 3
)
stopifnot(isTRUE(all.equal(saved_strategy_test$predictions$predicted_players,
                            hypothetical_strategy$predictions$predicted_players)),
          all(complete_launch_ids %in% games_master$appid),
          all(overall_launch_benchmark$games == length(complete_launch_ids)),
          all(complete_launch_data$month <= as.Date("2026-10-01")))

# ==================================================
# 35. FINAL SIMULATOR SUMMARY
# ==================================================

simulator_summary <- tibble(
  development_games = nrow(games_master),

  valid_launch_games = n_distinct(launch_games$appid),

  complete_launch_games = length(complete_launch_ids),

  launch_benchmark_observations =
    nrow(complete_launch_data),

  available_genres = length(genre_options),

  launch_validation_observations =
    nrow(launch_backtest),

  matched_validation_observations =
    nrow(matched_launch_backtest),

  financial_scenarios =
    nrow(example_financial_scenarios),

  advertising_scenarios =
    nrow(example_advertising_sensitivity),

  charts_created =
    length(simulator_plots),

  tables_created =
    length(simulator_tables),

  saved_engine_verified = TRUE
)

print(simulator_summary, width = Inf)

write_csv(
  simulator_summary,
  "data/expansion/simulator/simulator_summary.csv"
)

cat("\n")
cat("========================================\n")
cat("EXPANDED GAME SIMULATOR COMPLETED\n")
cat("========================================\n")

cat(
  "Complete launch trajectories:",
  length(complete_launch_ids),
  "\n"
)

cat(
  "Launch benchmark observations:",
  nrow(complete_launch_data),
  "\n"
)

cat(
  "Available genres:",
  length(genre_options),
  "\n"
)

cat(
  "Financial sensitivity scenarios:",
  nrow(example_advertising_sensitivity),
  "\n"
)

cat("All simulator validation checks passed.\n")
cat("Simulator engine saved successfully.\n")
cat("========================================\n")

print(launch_validation, width = Inf)
print(matched_launch_validation, width = Inf)
print(hypothetical_game$summary, width = Inf)
cat("Original 68-game simulator files were not overwritten.\n")
