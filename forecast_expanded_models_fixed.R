
library(tidyverse)
library(lubridate)
library(ranger)

set.seed(42)

# ==================================================
# 1. LOAD TRAINED MODELS AND ANALYTICAL DATA
# ==================================================

model_bundle <- readRDS(
  "data/expansion/models/model_bundle.rds"
)

forecast_data <- readRDS(
  "data/expansion/models/forecast_data.rds"
)

master_panel <- readRDS(
  "data/expansion/master_panel.rds"
)

games_master <- readRDS(
  "data/expansion/games_master.rds"
)

dir.create(
  "data/expansion/forecasts",
  recursive = TRUE,
  showWarnings = FALSE
)

# ==================================================
# 2. REUSABLE PREPROCESSING FUNCTION
# ==================================================

apply_preprocessor <- function(data, prep) {

  output <- data |>
    select(all_of(prep$features))

  for (feature in prep$numeric_features) {

    missing <- !is.finite(
      output[[feature]]
    )

    output[[paste0(feature, "_missing")]] <-
      as.numeric(missing)

    output[[feature]][missing] <-
      prep$medians[[feature]]

  }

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

# ==================================================
# 3. REUSABLE MODEL PREDICTION FUNCTION
# ==================================================

predict_forecast_model <- function(
    fitted,
    new_data
) {

  x <- apply_preprocessor(
    new_data,
    fitted$preprocessing
  ) |>
    select(all_of(fitted$active_columns))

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
      data = x,
      num.threads = max(1L, as.integer(getOption("steam.forecast.threads", 1L)))
    )$predictions

  }

  as.numeric(prediction)

}

# ==================================================
# 4. HELPER FUNCTIONS
# ==================================================

safe_mean <- function(x) {

  x <- x[is.finite(x)]

  if (length(x) == 0) {
    return(NA_real_)
  }

  mean(x)

}

lag_value <- function(x, k) {

  if (length(x) <= k) {
    return(NA_real_)
  }

  x[length(x) - k]

}

rolling_value <- function(x, k) {

  if (length(x) < k) {
    return(NA_real_)
  }

  values <- tail(x, k)

  if (any(!is.finite(values))) {
    return(NA_real_)
  }

  mean(values)

}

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

# ==================================================
# 5. UPDATE SCHEDULE VARIABLES
# ==================================================

schedule_columns <- c(
  "patch_count",
  "major_update_count",
  "general_update_count",
  "version_update_count",
  "dlc_count_month",
  "promotion_count"
)

# ==================================================
# 6. CREATE CUSTOM UPDATE SCHEDULE
# ==================================================

create_schedule <- function(
    start_month,
    horizon = 12,
    patches_per_month = 1,
    general_updates_per_month = 1,
    major_update_every = 3,
    version_update_every = 0,
    dlc_every = 6,
    promotion_every = 3
) {

  step <- seq_len(horizon)

  scheduled_event <- function(frequency) {

    if (
      is.na(frequency) ||
      frequency <= 0
    ) {

      return(rep(0, horizon))

    }

    as.numeric(
      step %% frequency == 0
    )

  }

  tibble(

    month = seq(
      from = as.Date(start_month),
      by = "month",
      length.out = horizon
    ),

    patch_count =
      rep(patches_per_month, horizon),

    major_update_count =
      scheduled_event(major_update_every),

    general_update_count =
      rep(general_updates_per_month, horizon),

    version_update_count =
      scheduled_event(version_update_every),

    dlc_count_month =
      scheduled_event(dlc_every),

    promotion_count =
      scheduled_event(promotion_every)

  )

}

# ==================================================
# 7. HISTORICAL-AVERAGE UPDATE SCHEDULE
# ==================================================

historical_schedule <- function(
    history,
    horizon = 12,
    lookback = 12
) {

  recent_history <- history |>
    arrange(month) |>
    tail(lookback)

  averages <- map_dbl(

    schedule_columns,

    function(variable) {

      safe_mean(
        recent_history[[variable]]
      )

    }

  )

  start_month <- max(history$month) %m+%
    months(1)

  schedule <- tibble(

    month = seq(
      start_month,
      by = "month",
      length.out = horizon
    )

  )

  for (i in seq_along(schedule_columns)) {

    schedule[[schedule_columns[i]]] <-
      rep(averages[i], horizon)

  }

  schedule

}

# ==================================================
# 8. CONSTRUCT RECURSIVE MODEL FEATURES
# ==================================================

build_forecast_features <- function(
    history,
    game_info,
    target_month
) {

  history <- history |>
    arrange(month)

  current <- tail(history, 1)

  players <- history$avg_players

  current_players <- tail(players, 1)

  previous_1 <- lag_value(players, 1)

  previous_3 <- lag_value(players, 3)

  previous_6 <- lag_value(players, 6)

  calendar_month <- month(target_month)

  historical_updates <-

    history$patch_count +

    history$major_update_count +

    history$general_update_count +

    history$version_update_count

  get_info <- function(
      name,
      default = NA_real_
  ) {

    if (
      !name %in% names(game_info) ||
      length(game_info[[name]]) == 0
    ) {

      return(default)

    }

    game_info[[name]][1]

  }

  release_date <- as.Date(
    get_info(
      "release_date",
      as.Date(NA)
    )
  )

  release_conflict <- get_info(
    "activity_before_release",
    TRUE
  )

  valid_age <-

    !is.na(release_date) &&

    identical(
      as.logical(release_conflict),
      FALSE
    ) &&

    current$month >= floor_date(
      release_date,
      "month"
    )

  game_age <- if (valid_age) {

    12 * (
      year(current$month) -
        year(release_date)
    ) +

      month(current$month) -
      month(release_date)

  } else {

    NA_real_

  }

  early_review_end <- as.Date(
    get_info(
      "early_review_end",
      as.Date(NA)
    )
  )

  early_review_available <-

    valid_age &&

    !is.na(early_review_end) &&

    current$month > early_review_end &&

    isTRUE(
      get_info(
        "historical_counts_consistent",
        FALSE
      )
    )

  tibble(

    current_log_players =
      log1p(current_players),

    lag_log_players =
      log1p(previous_1),

    rolling_log_players =
      log1p(
        rolling_value(players, 3)
      ),

    log_growth_1 =
      log1p(current_players) -
      log1p(previous_1),

    log_growth_3 =
      log1p(current_players) -
      log1p(previous_3),

    log_growth_6 =
      log1p(current_players) -
      log1p(previous_6),

    season_sin =
      sin(2 * pi * calendar_month / 12),

    season_cos =
      cos(2 * pi * calendar_month / 12),

    patch_count =
      current$patch_count,

    major_update_count =
      current$major_update_count,

    general_update_count =
      current$general_update_count,

    version_update_count =
      current$version_update_count,

    dlc_count_month =
      current$dlc_count_month,

    promotion_count =
      current$promotion_count,

    rolling_updates_3 =
      rolling_value(
        historical_updates,
        3
      ),

    game_age = game_age,

    genre_group = coalesce(

      as.character(
        get_info(
          "primary_genre",
          "Unknown"
        )
      ),

      "Unknown"

    ),

    multiplayer_flag = as.numeric(
      get_info("multiplayer")
    ),

    free_flag = as.numeric(
      get_info("is_free")
    ),

    early_reviews_log = if (
      early_review_available
    ) {

      log1p(
        get_info("early_review_count")
      )

    } else {

      NA_real_

    },

    early_review_ratio = if (
      early_review_available
    ) {

      get_info("early_positive_ratio")

    } else {

      NA_real_

    }

  )

}

# ==================================================
# 9. RECURSIVE FORECASTING ENGINE
# ==================================================

recursive_forecast <- function(
    history,
    game_info,
    fitted_model = NULL,
    schedule = NULL,
    horizon = 12,
    method = "Linear Regression"
) {

  history <- history |>
    select(
      month,
      avg_players,
      all_of(schedule_columns)
    ) |>
    arrange(month)

  stopifnot(

    nrow(history) >= 1,

    horizon >= 1,

    anyDuplicated(history$month) == 0,

    is.finite(
      tail(history$avg_players, 1)
    )

  )

  origin <- max(history$month)

  baseline_players <- tail(
    history$avg_players,
    1
  )

  forecast_months <- seq(

    origin %m+% months(1),

    by = "month",

    length.out = horizon

  )

  if (is.null(schedule)) {

    schedule <- historical_schedule(
      history,
      horizon
    )

  }

  stopifnot(

    nrow(schedule) == horizon,

    all(schedule$month == forecast_months)

  )

  # Estimate recent trend using known history.

  previous <- lag_value(
    history$avg_players,
    3
  )

  initial_trend <- if (
    is.finite(previous)
  ) {

    (
      log1p(baseline_players) -
        log1p(previous)
    ) / 3

  } else {

    0

  }

  results <- vector(
    "list",
    horizon
  )

  # Forecast every future month recursively.

  for (step in seq_len(horizon)) {

    target_month <- forecast_months[step]

    features <- build_forecast_features(

      history,

      game_info,

      target_month

    )

    predicted_growth <- switch(

      method,

      "Persistence" = 0,

      "Damped Trend" =
        initial_trend * 0.8^(step - 1),

      "Linear Regression" =
        predict_forecast_model(
          fitted_model,
          features
        ),

      "Random Forest - Activity" =
        predict_forecast_model(
          fitted_model,
          features
        ),

      "Random Forest - Updates" =
        predict_forecast_model(
          fitted_model,
          features
        ),

      "Random Forest - Reviews" =
        predict_forecast_model(
          fitted_model,
          features
        ),

      stop("Unknown forecasting method")

    )

    if (
      length(predicted_growth) != 1 ||
      !is.finite(predicted_growth)
    ) {

      stop("Non-finite forecast generated")

    }

    current_players <- tail(
      history$avg_players,
      1
    )

    predicted_players <- growth_to_players(

      current_players,

      predicted_growth

    )

    if (!is.finite(predicted_players)) {

      stop("Non-finite player forecast")

    }

    results[[step]] <- tibble(

      origin = origin,

      month = target_month,

      horizon = step,

      predicted_players =
        predicted_players,

      predicted_log_growth =
        predicted_growth,

      retention = if (
        baseline_players > 0
      ) {

        predicted_players /
          baseline_players

      } else {

        NA_real_

      },

      model = method

    )

    # Append predicted activity and scheduled events.
    # Events affect subsequent-month forecasts.

    new_month <- schedule[step, ] |>
      mutate(
        avg_players = predicted_players
      ) |>
      select(
        month,
        avg_players,
        all_of(schedule_columns)
      )

    history <- bind_rows(
      history,
      new_month
    )

  }

  bind_rows(results)

}

# ==================================================
# 10. CONFIGURE ROLLING-ORIGIN VALIDATION
# ==================================================

validation_origins <- seq(

  as.Date("2025-01-01"),

  as.Date("2026-07-01"),

  by = "3 months"

)

validation_horizon <- 12

last_observed_month <- max(

  master_panel$month[
    master_panel$observed
  ]

)

validation_models <- c(

  "Persistence",

  "Damped Trend",

  "Linear Regression",

  "Random Forest - Activity",

  "Random Forest - Updates",

  "Random Forest - Reviews"

)

temporal_model_lookup <- list(

  "Linear Regression" =
    model_bundle$temporal_models$linear,

  "Random Forest - Activity" =
    model_bundle$temporal_models$rf_activity,

  "Random Forest - Updates" =
    model_bundle$temporal_models$rf_updates,

  "Random Forest - Reviews" =
    model_bundle$temporal_models$rf_reviews

)

# ==================================================
# 11. RUN ROLLING-ORIGIN BACKTESTING
# ==================================================

# Expanded backtest: predict all eligible game/origin rows together at each step.
# Same fixed pre-2025 models, origins, maintenance assumptions and recursive features.
# Vectorized predictions avoid repeatedly loading large forests for individual rows.
stopifnot(all(validation_origins >= model_bundle$time_cutoff))
backtest_ids <- unique(as.character(master_panel$appid))
stopifnot(!anyDuplicated(games_master$appid))
panel_groups <- split(master_panel, as.character(master_panel$appid))
case_list <- list()
for (id in backtest_ids) {
  gh <- panel_groups[[id]] |> arrange(month)
  gi <- games_master[match(id, as.character(games_master$appid)), , drop = FALSE]
  if (nrow(gi) != 1L || is.na(gi$appid[1])) next
  for (oi in seq_along(validation_origins)) {
    origin <- validation_origins[oi]
    idx <- match(origin, gh$month)
    if (is.na(idx) || idx < 7L || !isTRUE(gh$observed[idx])) next
    hist <- gh[seq.int(max(1L, idx - 11L), idx), , drop = FALSE]
    if (any(!is.finite(tail(hist$avg_players, 7L))) ||
        any(!is.finite(tail(hist$total_updates, 3L)))) next
    months_ahead <- seq(origin %m+% months(1), by = 'month', length.out = 12L)
    actual <- gh$avg_players[match(months_ahead, gh$month)]
    actual[months_ahead > last_observed_month] <- NA_real_
    if (!any(is.finite(actual))) next
    schedule <- historical_schedule(hist, 12L, lookback = 12L)
    case_list[[length(case_list) + 1L]] <- list(history = hist,
      info = gi, origin = origin, actual = actual, schedule = schedule)
  }
}
stopifnot(length(case_list) > 0L)
cat('Eligible game/origin cases:', length(case_list), '\n')

# Reproduce the single-game engine in matrix form, checked below against it.
# Use the scalar engine's mean implementation, including its rounding
# and missing-value behavior. Forest split decisions can be sensitive to
# even tiny numerical differences in these predictors.
rolling_rows <- function(x, k) {
  vapply(seq_len(nrow(x)), function(i) rolling_value(x[i, ], k), numeric(1))
}

run_batch <- function(cases, method, fitted, exact_features = FALSE) {
  n <- length(cases)
  info <- bind_rows(lapply(cases, `[[`, 'info'))
  origins <- as.Date(vapply(cases, function(z) as.numeric(z$origin), numeric(1)), origin='1970-01-01')
  p <- t(vapply(cases, function(z) tail(z$history$avg_players, 7L), numeric(7)))
  initial <- p[, 7L]
  trend <- (log1p(initial) - log1p(p[,4L])) / 3
  events <- setNames(lapply(schedule_columns, function(nm)
    t(vapply(cases, function(z) tail(z$history[[nm]], 3L), numeric(3)))), schedule_columns)
  future <- setNames(lapply(schedule_columns, function(nm)
    t(vapply(cases, function(z) as.numeric(z$schedule[[nm]]), numeric(12)))), schedule_columns)
  actual <- t(vapply(cases, `[[`, numeric(12), 'actual'))
  results <- vector('list',12L)
  # Fallback uses the same history and feature function as recursive_forecast.
  # Predictions still run in batches, not one forest call per game/month.
  if (exact_features) {
    histories <- lapply(cases, function(z) {
      z$history |> select(month, avg_players, all_of(schedule_columns)) |> arrange(month)
    })
  }
  for (step in seq_len(12L)) {
    current <- p[,ncol(p)]
    current_month <- origins %m+% months(step-1L)
    target_month <- origins %m+% months(step)
    season <- month(target_month)
    valid_age <- !is.na(info$release_date) & !is.na(info$activity_before_release) &
      !info$activity_before_release & current_month >= floor_date(info$release_date,'month')
    valid_age[is.na(valid_age)] <- FALSE
    age <- 12*(year(current_month)-year(info$release_date)) + month(current_month)-month(info$release_date)
    age[!valid_age] <- NA_real_
    review_ok <- valid_age & !is.na(info$early_review_end) &
      current_month > info$early_review_end & !is.na(info$historical_counts_consistent) &
      info$historical_counts_consistent
    review_ok[is.na(review_ok)] <- FALSE
    review_log <- log1p(info$early_review_count)
    review_ratio <- info$early_positive_ratio
    review_log[!review_ok] <- NA_real_
    review_ratio[!review_ok] <- NA_real_
    last_event <- function(nm) events[[nm]][,ncol(events[[nm]])]
    recent_events <- events$patch_count + events$major_update_count +
      events$general_update_count + events$version_update_count
    features <- tibble(
      current_log_players = log1p(current),
      lag_log_players = log1p(p[,ncol(p)-1L]),
      rolling_log_players = log1p(rolling_rows(p, 3L)),
      log_growth_1 = log1p(current)-log1p(p[,ncol(p)-1L]),
      log_growth_3 = log1p(current)-log1p(p[,ncol(p)-3L]),
      log_growth_6 = log1p(current)-log1p(p[,ncol(p)-6L]),
      season_sin = sin(2*pi*season/12), season_cos = cos(2*pi*season/12),
      patch_count = last_event('patch_count'),
      major_update_count = last_event('major_update_count'),
      general_update_count = last_event('general_update_count'),
      version_update_count = last_event('version_update_count'),
      dlc_count_month = last_event('dlc_count_month'),
      promotion_count = last_event('promotion_count'),
      rolling_updates_3 = rolling_rows(recent_events, 3L),
      game_age = as.numeric(age), genre_group = coalesce(as.character(info$primary_genre),'Unknown'),
      multiplayer_flag = as.numeric(info$multiplayer), free_flag = as.numeric(info$is_free),
      early_reviews_log = review_log, early_review_ratio = review_ratio
    )
    if (exact_features && !method %in% c('Persistence', 'Damped Trend')) {
      features <- bind_rows(lapply(seq_len(n), function(i) {
        build_forecast_features(histories[[i]], cases[[i]]$info, target_month[i])
      }))
    }
    growth <- switch(method,
      'Persistence' = rep(0,n),
      'Damped Trend' = trend * 0.8^(step-1L),
      predict_forecast_model(fitted,features))
    stopifnot(length(growth)==n, all(is.finite(growth)))
    predicted <- growth_to_players(current,growth)
    stopifnot(all(is.finite(predicted)))
    results[[step]] <- tibble(case_index=seq_len(n), origin=origins, month=target_month,
      horizon=step, predicted_players=predicted, predicted_log_growth=growth,
      retention=ifelse(initial>0,predicted/initial,NA_real_), model=method,
      actual_players=actual[,step], appid=as.character(info$appid),
      steam_name=info$steam_name, origin_players=initial)
    p <- cbind(p,predicted)
    for (nm in schedule_columns) events[[nm]] <- cbind(events[[nm]],future[[nm]][,step])
    if (exact_features && !method %in% c('Persistence', 'Damped Trend')) {
      for (i in seq_len(n)) {
        new_month <- cases[[i]]$schedule[step, ] |>
          mutate(avg_players = predicted[i]) |>
          select(month, avg_players, all_of(schedule_columns))
        histories[[i]] <- bind_rows(histories[[i]], new_month)
      }
    }
  }
  bind_rows(results)
}

# Verify both the original three cases and additional evenly spaced cases.
check_indices <- sort(unique(c(
  round(seq(1, length(case_list), length.out = min(3L, length(case_list)))),
  round(seq(1, length(case_list), length.out = min(12L, length(case_list))))
)))
check_cases <- case_list[check_indices]

check_equivalence <- function(method, fitted, exact_features = FALSE) {
  fast <- run_batch(check_cases, method, fitted, exact_features = exact_features)
  for (i in seq_along(check_cases)) {
    z <- check_cases[[i]]
    slow <- recursive_forecast(z$history, z$info, fitted, z$schedule, 12L, method)
    f <- fast[fast$case_index == i, , drop = FALSE]
    same <- isTRUE(all.equal(f$predicted_players, slow$predicted_players, tolerance = 1e-8)) &&
      isTRUE(all.equal(f$predicted_log_growth, slow$predicted_log_growth, tolerance = 1e-8))
    if (!same) {
      diff <- abs(f$predicted_players - slow$predicted_players)
      first <- which(abs(f$predicted_log_growth - slow$predicted_log_growth) > 1e-8)
      cat('Equivalence mismatch:', method, '| AppID:', as.character(z$info$appid[1]),
          '| Origin:', as.character(z$origin), '| Max player difference:', max(diff),
          '| First differing growth horizon:', if (length(first)) first[1] else 'none', '\n')
      return(FALSE)
    }
  }
  TRUE
}

# If vectorized feature construction still disagrees, reuse the original
# feature builder for that method. Never waive the equivalence check.
exact_modes <- setNames(rep(FALSE, length(validation_models)), validation_models)
for (method in validation_models) {
  fitted <- temporal_model_lookup[[method]]
  if (!check_equivalence(method, fitted)) {
    cat('Retrying with original feature builder:', method, '\n')
    exact_modes[[method]] <- TRUE
    if (!check_equivalence(method, fitted, exact_features = TRUE)) {
      stop('Batch equivalence check still failed for ', method,
           '. See mismatch details above. No backtest results were accepted.')
    }
  }
  cat('Equivalence passed:', method,
      if (exact_modes[[method]]) '(original features)' else '(optimized features)', '\n')
}
cat('Batch engine equivalence check passed for all six methods.\n')

# Evaluate all eligible origins. Fail explicitly if a model cannot predict;
# do not silently drop a poorly performing method.
backtest_results <- lapply(validation_models, function(method) {
  cat('Backtesting:', method, '\n')
  run_batch(case_list, method, temporal_model_lookup[[method]],
            exact_features = exact_modes[[method]]) |> select(-case_index)
})
backtest_predictions <- bind_rows(backtest_results)
backtest_errors <- tibble(appid=character(),origin=as.Date(character()),model=character(),error=character())
if (nrow(backtest_predictions)==0L) stop('No valid multi-horizon forecasts')

# ==================================================
# 12. CONSTRUCT COMPARABLE EVALUATION SAMPLE
# ==================================================

backtest_predictions <- backtest_predictions |>
  filter(

    is.finite(actual_players),

    is.finite(predicted_players)

  ) |>
  group_by(

    appid,

    origin,

    month,

    horizon

  ) |>
  filter(

    n_distinct(model) ==
      length(validation_models)

  ) |>
  ungroup() |>
  mutate(

    log_error =

      log1p(actual_players) -

      log1p(predicted_players),

    absolute_log_error =
      abs(log_error),

    absolute_player_error =

      abs(
        actual_players -
          predicted_players
      )

  )

if (nrow(backtest_predictions) == 0) {

  print(backtest_errors, n = 20)

  stop("No comparable multi-horizon forecasts")

}

# ==================================================
# 13. PERFORMANCE BY FORECAST HORIZON
# ==================================================

horizon_performance <- backtest_predictions |>
  group_by(model, horizon) |>
  summarise(

    observations = n(),

    games = n_distinct(appid),

    MAE_log = mean(
      absolute_log_error
    ),

    RMSE_log = sqrt(
      mean(log_error^2)
    ),

    MAE_players = mean(
      absolute_player_error
    ),

    median_percentage_error =

      median(

        absolute_player_error /
          pmax(actual_players, 1)

      ) * 100,

    .groups = "drop"

  )

baseline_horizons <- horizon_performance |>
  filter(model == "Persistence") |>
  select(

    horizon,

    baseline_MAE = MAE_log

  )

horizon_performance <- horizon_performance |>
  left_join(

    baseline_horizons,

    by = "horizon"

  ) |>
  mutate(

    improvement_percent = if_else(

      baseline_MAE > 0,

      100 * (
        1 - MAE_log / baseline_MAE
      ),

      NA_real_

    )

  )

key_horizon_results <- horizon_performance |>
  filter(

    horizon %in% c(1, 3, 6, 12)

  ) |>
  arrange(horizon, MAE_log)

print(

  key_horizon_results,

  n = Inf,

  width = Inf

)

# ==================================================
# 14. EQUAL-GAME-WEIGHT EVALUATION
# ==================================================

macro_horizon_performance <- backtest_predictions |>
  group_by(

    model,

    horizon,

    appid

  ) |>
  summarise(

    game_MAE = mean(
      absolute_log_error
    ),

    .groups = "drop"

  ) |>
  group_by(model, horizon) |>
  summarise(

    games = n(),

    macro_MAE_log = mean(
      game_MAE
    ),

    .groups = "drop"

  )

# ==================================================
# 15. SELECT MULTI-HORIZON FORECAST MODEL
# ==================================================

multi_horizon_selection <- key_horizon_results |>
  group_by(model) |>
  summarise(

    horizons_evaluated =
      n_distinct(horizon),

    average_log_MAE =
      mean(MAE_log),

    average_baseline_improvement =
      mean(
        improvement_percent,
        na.rm = TRUE
      ),

    .groups = "drop"

  ) |>
  filter(

    horizons_evaluated == 4,

    is.finite(average_log_MAE)

  ) |>
  arrange(average_log_MAE)

stopifnot(

  nrow(multi_horizon_selection) > 0

)

best_multi_horizon_model <-
  multi_horizon_selection$model[1]

print(

  multi_horizon_selection,

  width = Inf

)

cat(

  "\nBest multi-horizon model:",

  best_multi_horizon_model,

  "\n"

)

# ==================================================
# 16. ESTIMATE EMPIRICAL FORECAST ERROR RANGES
# ==================================================

forecast_error_ranges <- backtest_predictions |>
  group_by(model, horizon) |>
  summarise(

    observations = n(),

    lower_80 = quantile(
      log_error,
      0.10
    ),

    upper_80 = quantile(
      log_error,
      0.90
    ),

    lower_95 = quantile(
      log_error,
      0.025
    ),

    upper_95 = quantile(
      log_error,
      0.975
    ),

    .groups = "drop"

  )

add_forecast_ranges <- function(
    predictions,
    error_ranges
) {

  predictions |>
    left_join(

      error_ranges,

      by = c("model", "horizon")

    ) |>
    mutate(

      lower_players_80 = pmax(

        0,

        expm1(

          log1p(predicted_players) +

            lower_80

        )

      ),

      upper_players_80 = pmax(

        0,

        expm1(

          log1p(predicted_players) +

            upper_80

        )

      ),

      lower_players_95 = pmax(

        0,

        expm1(

          log1p(predicted_players) +

            lower_95

        )

      ),

      upper_players_95 = pmax(

        0,

        expm1(

          log1p(predicted_players) +

            upper_95

        )

      )

    )

}

# ==================================================
# 17. LONGEVITY AND RETENTION STATISTICS
# ==================================================

summarize_forecast <- function(
    predictions,
    baseline_players
) {

  predictions <- predictions |>
    arrange(horizon)

  half_life_candidates <- predictions |>
    filter(

      is.finite(retention),

      retention <= 0.5

    )

  tibble(

    baseline_players =
      baseline_players,

    forecast_horizon =
      max(predictions$horizon),

    final_predicted_players =
      last(
        predictions$predicted_players
      ),

    final_retention = if (
      baseline_players > 0
    ) {

      last(
        predictions$predicted_players
      ) / baseline_players

    } else {

      NA_real_

    },

    average_forecast_players =
      mean(
        predictions$predicted_players
      ),

    minimum_forecast_players =
      min(
        predictions$predicted_players
      ),

    maximum_forecast_players =
      max(
        predictions$predicted_players
      ),

    half_life_within_horizon =
      nrow(half_life_candidates) > 0,

    predicted_half_life = if (

      nrow(half_life_candidates) > 0

    ) {

      min(
        half_life_candidates$horizon
      )

    } else {

      NA_integer_

    }

  )

}

# ==================================================
# 18. TEST EXISTING-GAME FORECAST
# ==================================================

example_id <- if (

  "730" %in% games_master$appid

) {

  "730"

} else {

  games_master$appid[1]

}

example_info <- games_master |>
  filter(appid == example_id) |>
  slice_head(n = 1)

example_history <- master_panel |>
  filter(appid == example_id) |>
  arrange(month)

example_origin <- max(

  example_history$month[
    example_history$observed
  ]

)

example_history <- example_history |>
  filter(month <= example_origin)

example_baseline <- tail(

  example_history$avg_players,

  1

)

deployment_lookup <- list(

  "Linear Regression" =
    model_bundle$deployment_models$linear,

  "Random Forest - Activity" =
    model_bundle$deployment_models$rf_activity,

  "Random Forest - Updates" =
    model_bundle$deployment_models$rf_updates,

  "Random Forest - Reviews" =
    model_bundle$deployment_models$rf_reviews

)

example_schedule <- historical_schedule(

  example_history,

  horizon = 12

)

example_forecast <- recursive_forecast(

  history = example_history,

  game_info = example_info,

  fitted_model =
    deployment_lookup[[best_multi_horizon_model]],

  schedule = example_schedule,

  horizon = 12,

  method = best_multi_horizon_model

) |>
  add_forecast_ranges(
    forecast_error_ranges
  )

example_longevity <- summarize_forecast(

  example_forecast,

  example_baseline

)

print(

  example_longevity,

  width = Inf

)

# ==================================================
# 19. COMPARE HYPOTHETICAL UPDATE SCHEDULES
# ==================================================

scenario_start <- example_origin %m+%
  months(1)

scenario_schedules <- list(

  "No Future Updates" = create_schedule(

    start_month = scenario_start,

    horizon = 12,

    patches_per_month = 0,

    general_updates_per_month = 0,

    major_update_every = 0,

    version_update_every = 0,

    dlc_every = 0,

    promotion_every = 0

  ),

  "Regular Maintenance" = create_schedule(

    start_month = scenario_start,

    horizon = 12,

    patches_per_month = 1,

    general_updates_per_month = 1,

    major_update_every = 3,

    version_update_every = 0,

    dlc_every = 6,

    promotion_every = 3

  ),

  "Frequent Content" = create_schedule(

    start_month = scenario_start,

    horizon = 12,

    patches_per_month = 2,

    general_updates_per_month = 2,

    major_update_every = 2,

    version_update_every = 3,

    dlc_every = 4,

    promotion_every = 2

  )

)

# Use linear regression for schedule sensitivity.
# This is distinct from the selected forecasting model.

scenario_predictions <- imap_dfr(

  scenario_schedules,

  function(schedule, scenario_name) {

    recursive_forecast(

      history = example_history,

      game_info = example_info,

      fitted_model =
        model_bundle$deployment_models$linear,

      schedule = schedule,

      horizon = 12,

      method = "Linear Regression"

    ) |>
      mutate(

        scenario = scenario_name

      )

  }

)

scenario_summary <- scenario_predictions |>
  group_by(scenario) |>
  group_modify(

    ~ summarize_forecast(

      .x,

      example_baseline

    )

  ) |>
  ungroup()

print(

  scenario_summary,

  width = Inf

)

# ==================================================
# 20. VISUALIZATION THEME
# ==================================================

theme_forecast <- function() {

  theme_minimal(base_size = 12) +

    theme(

      plot.title = element_text(

        face = "bold",

        size = 16

      ),

      plot.subtitle = element_text(
        color = "gray40"
      ),

      panel.grid.minor =
        element_blank(),

      legend.position = "bottom"

    )

}

# ==================================================
# 21. PLOT FORECAST ACCURACY BY HORIZON
# ==================================================

p_horizon_performance <- ggplot(

  horizon_performance,

  aes(

    horizon,

    MAE_log,

    color = model

  )

) +

  geom_line(
    linewidth = 1
  ) +

  geom_point(
    size = 2
  ) +

  scale_x_continuous(
    breaks = 1:12
  ) +

  labs(

    title =
      "Multi-Horizon Forecast Accuracy",

    subtitle =
      "Rolling-origin historical validation",

    x = "Months Ahead",

    y = "Mean Absolute Log Error",

    color = "Forecasting Method"

  ) +

  theme_forecast()

print(p_horizon_performance)

# ==================================================
# 22. PLOT EXISTING-GAME FORECAST
# ==================================================

recent_example_history <- example_history |>
  filter(

    month >=
      example_origin %m-% months(12)

  )

# Connect the observed history to the forecast.

forecast_plot_line <- bind_rows(

  tibble(

    month = example_origin,

    predicted_players =
      example_baseline

  ),

  example_forecast |>
    select(

      month,

      predicted_players

    )

)

p_existing_forecast <- ggplot() +

  geom_line(

    data = recent_example_history,

    aes(

      month,

      avg_players

    ),

    color = "gray30",

    linewidth = 1

  ) +

  geom_ribbon(

    data = example_forecast,

    aes(

      month,

      ymin = lower_players_80,

      ymax = upper_players_80

    ),

    fill = "#2563EB",

    alpha = 0.15

  ) +

  geom_line(

    data = forecast_plot_line,

    aes(

      month,

      predicted_players

    ),

    color = "#2563EB",

    linewidth = 1.2,

    linetype = "dashed"

  ) +

  geom_vline(

    xintercept = example_origin,

    linetype = "dotted"

  ) +

  geom_hline(

    yintercept = example_baseline * 0.5,

    linetype = "dashed",

    color = "#DC2626"

  ) +

  scale_y_continuous(

    labels = scales::comma

  ) +

  labs(

    title = paste(

      example_info$steam_name,

      "12-Month Forecast"

    ),

    subtitle = paste(

      best_multi_horizon_model,

      "| Empirical 80% error range"

    ),

    x = NULL,

    y = "Average Concurrent Players"

  ) +

  theme_forecast()

print(p_existing_forecast)

# ==================================================
# 23. PLOT HYPOTHETICAL UPDATE STRATEGIES
# ==================================================

p_scenarios <- ggplot(

  scenario_predictions,

  aes(

    horizon,

    retention,

    color = scenario

  )

) +

  geom_line(
    linewidth = 1.2
  ) +

  geom_point(
    size = 2
  ) +

  geom_hline(

    yintercept = 0.5,

    linetype = "dashed",

    color = "#DC2626"

  ) +

  scale_x_continuous(

    breaks = 1:12

  ) +

  scale_y_continuous(

    labels = scales::percent

  ) +

  scale_color_manual(

    values = c(

      "No Future Updates" =
        "#64748B",

      "Regular Maintenance" =
        "#2563EB",

      "Frequent Content" =
        "#059669"

    )

  ) +

  labs(

    title =
      "Hypothetical Update Strategies",

    subtitle =
      "Exploratory associations, not causal effects",

    x = "Months Ahead",

    y = "Retention Relative to Forecast Origin",

    color = "Update Schedule"

  ) +

  theme_forecast()

print(p_scenarios)

# ==================================================
# 24. FORECAST VALIDATION SUMMARY
# ==================================================

forecast_validation_summary <- tibble(

  games_backtested = n_distinct(

    backtest_predictions$appid

  ),

  forecast_origins = n_distinct(

    backtest_predictions$origin

  ),

  forecast_methods = n_distinct(

    backtest_predictions$model

  ),

  forecast_observations =
    nrow(backtest_predictions),

  failed_forecasts =
    nrow(backtest_errors),

  maximum_horizon = max(

    backtest_predictions$horizon

  ),

  selected_forecast_model =
    best_multi_horizon_model

)

print(

  forecast_validation_summary,

  width = Inf

)

if (nrow(backtest_errors) > 0) {

  print(

    backtest_errors |>
      count(model, error, sort = TRUE),

    n = 20,

    width = Inf

  )

}

# ==================================================
# 25. SAVE FORECASTING TABLES
# ==================================================

forecast_tables <- list(

  horizon_performance =
    horizon_performance,

  key_horizon_results =
    key_horizon_results,

  macro_horizon_performance =
    macro_horizon_performance,

  multi_horizon_selection =
    multi_horizon_selection,

  forecast_error_ranges =
    forecast_error_ranges,

  backtest_predictions =
    backtest_predictions,

  backtest_errors =
    backtest_errors,

  forecast_validation_summary =
    forecast_validation_summary,

  example_forecast =
    example_forecast,

  example_longevity =
    example_longevity,

  scenario_predictions =
    scenario_predictions,

  scenario_summary =
    scenario_summary

)

iwalk(

  forecast_tables,

  function(dataset, filename) {

    write_csv(

      dataset,

      file.path(

        "data/expansion/forecasts",

        paste0(filename, ".csv")

      )

    )

  }

)

# ==================================================
# 26. SAVE FORECASTING FIGURES
# ==================================================

forecast_plots <- list(

  horizon_performance =
    p_horizon_performance,

  existing_game_forecast =
    p_existing_forecast,

  schedule_comparison =
    p_scenarios

)

iwalk(

  forecast_plots,

  function(plot, filename) {

    ggsave(

      filename = file.path(

        "data/expansion/forecasts",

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
# 27. SAVE REUSABLE FORECASTING ENGINE
# ==================================================

forecast_engine <- new.env(

  parent = globalenv()

)

engine_functions <- c(

  "apply_preprocessor",

  "predict_forecast_model",

  "safe_mean",

  "lag_value",

  "rolling_value",

  "growth_to_players",

  "create_schedule",

  "historical_schedule",

  "build_forecast_features",

  "recursive_forecast",

  "add_forecast_ranges",

  "summarize_forecast"

)

for (function_name in engine_functions) {

  fn <- get(function_name)

  environment(fn) <- forecast_engine

  assign(

    function_name,

    fn,

    envir = forecast_engine

  )

}

forecast_engine$schedule_columns <-
  schedule_columns

forecast_bundle <- list(

  engine = forecast_engine,

  selected_model =
    best_multi_horizon_model,

  deployment_models =
    deployment_lookup,

  horizon_performance =
    horizon_performance,

  macro_horizon_performance =
    macro_horizon_performance,

  model_selection =
    multi_horizon_selection,

  error_ranges =
    forecast_error_ranges,

  validation_summary =
    forecast_validation_summary,

  maximum_validated_horizon =
    max(backtest_predictions$horizon),

  scenario_model =
    "Linear Regression",

  training_games =
    n_distinct(forecast_data$appid),

  created_at =
    Sys.Date()

)

saveRDS(

  forecast_bundle,

  "data/expansion/forecasts/forecast_bundle.rds"

)

saveRDS(

  backtest_predictions,

  "data/expansion/forecasts/backtest_predictions.rds"

)

saveRDS(

  horizon_performance,

  "data/expansion/forecasts/horizon_performance.rds"

)

# ==================================================
# 28. FINAL VALIDATION
# ==================================================

stopifnot(

  nrow(example_forecast) == 12,

  all(
    is.finite(
      example_forecast$predicted_players
    )
  ),

  all(
    example_forecast$predicted_players >= 0
  ),

  nrow(scenario_predictions) == 36,

  all(
    is.finite(
      scenario_predictions$predicted_players
    )
  ),

  anyDuplicated(

    backtest_predictions[
      c(
        "appid",
        "origin",
        "horizon",
        "model"
      )
    ]

  ) == 0,

  file.exists(

    "data/expansion/forecasts/forecast_bundle.rds"

  )

)

# Test the saved forecasting engine independently.

saved_forecast_bundle <- readRDS(

  "data/expansion/forecasts/forecast_bundle.rds"

)

test_saved_forecast <-
  saved_forecast_bundle$engine$recursive_forecast(

    history = example_history,

    game_info = example_info,

    fitted_model =
      saved_forecast_bundle$deployment_models[[
        saved_forecast_bundle$selected_model
      ]],

    schedule = example_schedule,

    horizon = 12,

    method =
      saved_forecast_bundle$selected_model

  )

stopifnot(

  isTRUE(

    all.equal(

      test_saved_forecast$predicted_players,

      example_forecast$predicted_players

    )

  )

)

cat("\n")
cat("========================================\n")
cat("EXPANDED MULTI-HORIZON FORECASTING COMPLETED\n")
cat("========================================\n")

cat(

  "Games backtested:",

  n_distinct(backtest_predictions$appid),

  "\n"

)

cat(

  "Forecast observations:",

  nrow(backtest_predictions),

  "\n"

)

cat(

  "Failed forecasts:",

  nrow(backtest_errors),

  "\n"

)

cat(

  "Selected forecasting model:",

  best_multi_horizon_model,

  "\n"

)

cat(

  "Maximum validated horizon:",

  max(backtest_predictions$horizon),

  "months\n"

)

cat(

  "Forecast engine saved and verified successfully.\n"

)

cat("========================================\n")

cat("\nForecast selection table (1, 3, 6 and 12 months):\n")
print(multi_horizon_selection, n=Inf, width=Inf)
cat("\nExpanded forecast validation summary:\n")
print(forecast_validation_summary, width=Inf)
cat("\nOriginal 68-game forecast files were not overwritten.\n")
