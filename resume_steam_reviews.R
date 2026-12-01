# Step 26: expanded historical Steam review statistics
# source("resume_steam_reviews.R") from the project root.
# Optional: options(steam.reviews.batch_size = 100L)
# Retry invalid/unavailable windows only if explicitly requested:
# options(steam.reviews.retry_failed = TRUE)
# Original 68-game outputs and caches are preserved.
library(tidyverse)
library(lubridate)
library(httr2)
library(jsonlite)

out_dir <- "data/expansion"
cache_dir <- "data/cache/reviews_expanded"
old_cache_dir <- "data/cache/reviews_v2"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
game_metadata <- readRDS(file.path(out_dir, "game_metadata.rds")) |>
  mutate(appid = as.character(appid), release_date = as.Date(release_date))
review_ids <- unique(game_metadata$appid)
stopifnot(length(review_ids) > 0L, !anyNA(review_ids),
          !anyDuplicated(game_metadata$appid), all(grepl("^[0-9]+$", review_ids)))
review_batch_size <- as.integer(getOption("steam.reviews.batch_size", 100L))
stopifnot(length(review_batch_size) == 1L, !is.na(review_batch_size), review_batch_size > 0L)
retry_failed <- isTRUE(getOption("steam.reviews.retry_failed", FALSE))
review_endpoint <- paste0(
  "https://api.steampowered.com/",
  "IUserReviewsService/GetAppReviews/v1/"
)

review_delay <- 2

review_timeout <- 30


# --------------------------------------------------
# 2. Helper functions
# --------------------------------------------------

review_num <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  }

  suppressWarnings(as.numeric(x[[1]]))
}

review_chr <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  as.character(x[[1]])
}

review_timestamp <- function(x) {

  as.numeric(
    as.POSIXct(
      as.character(as.Date(x)),
      tz = "UTC"
    )
  )
}

# --------------------------------------------------
# 3. Steam review API request
# --------------------------------------------------

get_steam_reviews <- function(
    id,
    start_date = NULL,
    end_date = NULL
) {

  parameters <- list(
    appid = as.integer(id),
    filter = 1L,
    languages = list("all"),
    review_type = 0L,
    purchase_type = 1L,
    num_per_page = 1L,
    cursor = "*",
    filter_offtopic_activity = FALSE
  )

  if (!is.null(start_date) &&
      !is.null(end_date)) {

    parameters$date_range_start <-
      review_timestamp(start_date)

    parameters$date_range_end <-
      review_timestamp(end_date + 1) - 1

  }

  input_json <- jsonlite::toJSON(
    parameters,
    auto_unbox = TRUE
  )

  Sys.sleep(review_delay)

  response <- request(review_endpoint) |>
    req_url_query(
      input_json = input_json
    ) |>
    req_headers(
      Accept = "application/json"
    ) |>
    req_user_agent("Mozilla/5.0") |>
    req_timeout(review_timeout) |>
    req_error(
      is_error = function(resp) FALSE
    ) |>
    req_perform()

  status <- resp_status(response)

  if (status %in% c(403, 429)) {
    stop("COLLECTION_PAUSED: HTTP ", status)
  }

  if (status != 200) {
    stop("HTTP error: ", status)
  }

  raw_body <- resp_body_string(response)

  if (!jsonlite::validate(raw_body)) {
    stop("Invalid JSON response")
  }

  result <- jsonlite::fromJSON(
    raw_body,
    simplifyVector = FALSE
  )

  if (!is.null(result$response)) {
    result <- result$response
  }

  if (is.null(result$query_summary)) {
    stop("Review summary unavailable")
  }

  result
}

# --------------------------------------------------
# 4. Extract aggregate review statistics
# --------------------------------------------------

extract_review_summary <- function(
    response,
    id,
    window,
    start_date = as.Date(NA),
    end_date = as.Date(NA)
) {

  s <- response$query_summary

  total <- review_num(s$total_reviews)

  positive <- review_num(s$total_positive)

  negative <- review_num(s$total_negative)

  matching <- review_num(response$total_matching)

  counts_valid <-

    all(is.finite(c(total, positive, negative))) &&

    all(c(total, positive, negative) >= 0) &&

    positive + negative == total

  matching_valid <- 

    is.na(matching) || matching == total

  dates_valid <- NA

  # Validate the dates returned by historical requests

  if (
    !is.na(start_date) &&
    !is.na(end_date) &&
    length(response$reviews) > 0
  ) {

    returned_dates <- map_dbl(
      response$reviews,
      ~ review_num(.x$timestamp_created)
    ) |>
      as.POSIXct(
        origin = "1970-01-01",
        tz = "UTC"
      ) |>
      as.Date()

    dates_valid <- all(
      !is.na(returned_dates) &
        returned_dates >= start_date &
        returned_dates <= end_date
    )

  }

  valid_response <-

    counts_valid &&
    matching_valid &&
    !identical(dates_valid, FALSE)

  tibble(

    appid = as.character(id),

    review_window = window,

    window_start = as.Date(start_date),

    window_end = as.Date(end_date),

    total_reviews = if (valid_response) {
      total
    } else {
      NA_real_
    },

    positive_reviews = if (valid_response) {
      positive
    } else {
      NA_real_
    },

    negative_reviews = if (valid_response) {
      negative
    } else {
      NA_real_
    },

    positive_ratio = if (
      valid_response && total > 0
    ) {
      positive / total
    } else {
      NA_real_
    },

    review_score = review_num(
      s$review_score
    ),

    review_description = review_chr(
      s$review_score_desc
    ),

    total_matching = matching,

    counts_valid = counts_valid,

    matching_valid = matching_valid,

    dates_valid = dates_valid,

    valid_response = valid_response,

    collection_date = Sys.Date(),

    collection_status = if (valid_response) {
      "Collected"
    } else {
      "Validation failed"
    }

  )
}

# --------------------------------------------------
# 5. Define empty result structure
# --------------------------------------------------

empty_review_stats <- tibble(

  appid = character(),

  review_window = character(),

  window_start = as.Date(character()),

  window_end = as.Date(character()),

  total_reviews = double(),

  positive_reviews = double(),

  negative_reviews = double(),

  positive_ratio = double(),

  review_score = double(),

  review_description = character(),

  total_matching = double(),

  counts_valid = logical(),

  matching_valid = logical(),

  dates_valid = logical(),

  valid_response = logical(),

  collection_date = as.Date(character()),

  collection_status = character()

)


# Historical windows must have fully elapsed by the activity cutoff.
# Lifetime counts are snapshots as of collection date, not launch-time inputs.
activity_cutoff <- as.Date("2026-10-31")
expected_review_windows <- game_metadata |>
  select(appid, release_date) |>
  crossing(review_window = c("lifetime", "first_30", "first_90", "first_365")) |>
  mutate(window_days = case_when(review_window == "first_30" ~ 30L,
    review_window == "first_90" ~ 90L, review_window == "first_365" ~ 365L,
    TRUE ~ NA_integer_),
    window_start = if_else(review_window == "lifetime", as.Date(NA), release_date),
    window_end = window_start + window_days - 1L) |>
  filter(review_window == "lifetime" | (!is.na(window_end) &
         window_end <= activity_cutoff & window_end < Sys.Date()))

review_cache_path <- function(id, window, directory = cache_dir) {
  file.path(directory, paste0(id, "_", window, ".rds"))
}
read_cache <- function(path, id, window, start_date, end_date) {
  if (!file.exists(path)) return(NULL)
  row <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.data.frame(row) || nrow(row) != 1L ||
      !all(names(empty_review_stats) %in% names(row))) return(NULL)
  if (!identical(as.character(row$appid), as.character(id)) ||
      !identical(as.character(row$review_window), as.character(window))) return(NULL)
  if (window != "lifetime" &&
      (!isTRUE(as.Date(row$window_start) == start_date) ||
       !isTRUE(as.Date(row$window_end) == end_date))) return(NULL)
  row |> select(all_of(names(empty_review_stats)))
}
get_cached <- function(id, window, start_date, end_date) {
  fresh <- read_cache(review_cache_path(id, window), id, window, start_date, end_date)
  if (!is.null(fresh) && isTRUE(fresh$valid_response)) return(fresh)
  old <- read_cache(review_cache_path(id, window, old_cache_dir), id, window, start_date, end_date)
  if (!is.null(old) && isTRUE(old$valid_response)) return(old)
  fresh
}
read_all_cached <- function() {
  bind_rows(empty_review_stats, pmap_dfr(
    expected_review_windows |> select(appid, review_window, window_start, window_end),
    function(appid, review_window, window_start, window_end) {
      get_cached(appid, review_window, window_start, window_end)
    }))
}
write_cache <- function(row, path) {
  tmp <- tempfile(pattern = "reviews_", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(row, tmp)
  if (!file.rename(tmp, path)) stop("Unable to save review cache: ", path)
}

cached_before <- read_all_cached()
queue <- expected_review_windows |>
  left_join(cached_before |> select(appid, review_window, valid_response, collection_status),
            by = c("appid", "review_window")) |>
  filter(is.na(collection_status) | (retry_failed & !coalesce(valid_response, FALSE)))
# New games first, then optional retry attempts.
queue <- queue |> arrange(!is.na(collection_status), appid, match(review_window,
  c("lifetime", "first_30", "first_90", "first_365")))
batch_ids <- head(unique(queue$appid), review_batch_size)
batch <- queue |> filter(appid %in% batch_ids)
cat("Eligible games:", length(review_ids), "\nCached valid windows:",
    sum(cached_before$valid_response), "\nPending windows:", nrow(queue),
    "\nCurrent batch games:", length(batch_ids), "\nCurrent batch windows:", nrow(batch), "\n")

successes <- 0L
failures <- 0L
consecutive_failures <- 0L
pause_reason <- "None"
for (i in seq_len(nrow(batch))) {
  job <- batch[i, ]
  id <- job$appid
  window <- job$review_window
  message("Window ", i, "/", nrow(batch), " | AppID ", id, " | ", window)
  result <- tryCatch({
    response <- if (window == "lifetime") get_steam_reviews(id) else
      get_steam_reviews(id, job$window_start, job$window_end)
    extract_review_summary(response, id, window, job$window_start, job$window_end)
  }, error = function(e) e)
  if (inherits(result, "error")) {
    reason <- conditionMessage(result)
    if (grepl("COLLECTION_PAUSED", reason, fixed = TRUE)) {
      pause_reason <- reason
      message(reason, " — stop and resume later.")
      break
    }
    result <- bind_rows(empty_review_stats, tibble(appid = id, review_window = window,
      window_start = job$window_start, window_end = job$window_end,
      valid_response = FALSE, collection_date = Sys.Date(),
      collection_status = paste("Attempted -", reason)))
  }
  write_cache(result, review_cache_path(id, window))
  if (isTRUE(result$valid_response)) {
    successes <- successes + 1L
    consecutive_failures <- 0L
  } else {
    failures <- failures + 1L
    consecutive_failures <- consecutive_failures + 1L
    message(result$collection_status)
    if (consecutive_failures >= 5L) {
      pause_reason <- "Five consecutive invalid or failed windows"
      message(pause_reason, " — collection paused.")
      break
    }
  }
}
review_statistics_long <- read_all_cached()
review_wide <- review_statistics_long |>
  filter(valid_response) |>
  select(

    appid,

    review_window,

    total_reviews,

    positive_reviews,

    negative_reviews,

    positive_ratio

  ) |>
  mutate(

    review_window = factor(

      review_window,

      levels = c(
        "lifetime",
        "first_30",
        "first_90",
        "first_365"
      )

    )

  ) |>
  pivot_wider(

    names_from = review_window,

    values_from = c(

      total_reviews,

      positive_reviews,

      negative_reviews,

      positive_ratio

    ),

    names_glue = "{review_window}_{.value}",

    names_expand = TRUE

  )

game_reviews <- game_metadata |>
  select(

    appid,

    steam_name,

    release_date

  ) |>
  left_join(
    review_wide,
    by = "appid"
  )

# --------------------------------------------------
# 14. Create consistent model feature names
# --------------------------------------------------

game_reviews <- game_reviews |>
  mutate(

    lifetime_reviews =
      lifetime_total_reviews,

    lifetime_positive =
      lifetime_positive_reviews,

    lifetime_negative =
      lifetime_negative_reviews,

    early_review_count =
      first_90_total_reviews,

    early_positive =
      first_90_positive_reviews,

    early_negative =
      first_90_negative_reviews,

    early_positive_ratio =
      first_90_positive_ratio,

    early_window_covered =
      !is.na(first_90_total_reviews),

    early_review_end =
      release_date + 89,

    first_30_review_count =
      first_30_total_reviews,

    first_365_review_count =
      first_365_total_reviews

  )

# --------------------------------------------------
# 15. Validate historical review consistency
# --------------------------------------------------

game_reviews <- game_reviews |>
  mutate(

    historical_counts_consistent = case_when(

      !is.na(first_30_total_reviews) &
        !is.na(first_90_total_reviews) &
        first_30_total_reviews >
          first_90_total_reviews ~ FALSE,

      !is.na(first_90_total_reviews) &
        !is.na(first_365_total_reviews) &
        first_90_total_reviews >
          first_365_total_reviews ~ FALSE,

      !is.na(first_365_total_reviews) &
        !is.na(lifetime_reviews) &
        first_365_total_reviews >
          lifetime_reviews ~ FALSE,

      TRUE ~ TRUE

    )

  )

review_validation_issues <- game_reviews |>
  filter(!historical_counts_consistent)


review_coverage <- expected_review_windows |>
  left_join(review_statistics_long |> select(appid, review_window, valid_response, collection_status),
            by = c("appid", "review_window")) |>
  mutate(collection_status = coalesce(collection_status, "Not attempted"),
         valid_response = coalesce(valid_response, FALSE))
review_window_summary <- review_coverage |> group_by(review_window) |>
  summarise(expected_games = n(), collected_games = sum(valid_response),
    missing_games = sum(!valid_response),
    not_attempted = sum(collection_status == "Not attempted"),
    coverage_percent = round(100 * mean(valid_response), 2), .groups = "drop")
review_collection_summary <- tibble(
  eligible_games = length(review_ids),
  games_with_lifetime_reviews = sum(!is.na(game_reviews$lifetime_reviews)),
  games_with_first_30_reviews = sum(!is.na(game_reviews$first_30_total_reviews)),
  games_with_first_90_reviews = sum(!is.na(game_reviews$first_90_total_reviews)),
  games_with_first_365_reviews = sum(!is.na(game_reviews$first_365_total_reviews)),
  expected_review_windows = nrow(review_coverage),
  valid_review_windows = sum(review_coverage$valid_response),
  not_attempted_windows = sum(review_coverage$collection_status == "Not attempted"),
  attempted_unavailable_windows = sum(!review_coverage$valid_response &
                                        review_coverage$collection_status != "Not attempted"),
  unattempted_games = n_distinct(review_coverage$appid[review_coverage$collection_status == "Not attempted"]),
  inconsistent_game_histories = nrow(review_validation_issues),
  successful_this_batch = successes, failed_this_batch = failures,
  pause_reason = pause_reason)
stopifnot(nrow(game_reviews) == length(review_ids), !anyDuplicated(game_reviews$appid),
  !anyDuplicated(review_statistics_long[c("appid", "review_window")]))
outputs <- list(game_reviews = game_reviews, review_statistics_long = review_statistics_long,
  review_coverage = review_coverage, review_window_summary = review_window_summary,
  review_collection_summary = review_collection_summary, review_validation_issues = review_validation_issues)
for (nm in names(outputs)) write_csv(outputs[[nm]], file.path(out_dir, paste0(nm, ".csv")))
saveRDS(game_reviews, file.path(out_dir, "game_reviews.rds"))
saveRDS(review_statistics_long, file.path(out_dir, "review_statistics_long.rds"))
cat("\n========================================\nEXPANDED REVIEW COLLECTION SUMMARY\n========================================\n")
print(review_collection_summary, width = Inf)
print(review_window_summary, width = Inf)
cat("Unattempted windows remaining:", review_collection_summary$not_attempted_windows,
    "\nUnattempted games remaining:", review_collection_summary$unattempted_games,
    "\nOutputs saved in", out_dir, "\n")
