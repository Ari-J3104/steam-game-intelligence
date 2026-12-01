# Steam Game Intelligence — Step 23: resume supplemental activity collection
# Run from steam_final_project using source("resume_steam_activity.R").
# Uses existing cache and CSVs; does not rebuild or retrain the dashboard.
# Optional: options(steam.activity.batch_size = 100L) before source().
# A complete game has all 13 months; partial games remain separately flagged.
# Re-run after reviewing the printed summary; do not retry immediately on 403/429.

library(httr2)
library(rvest)
library(tidyverse)
library(lubridate)

# --------------------------------------------------
# 1. Configure collection
# --------------------------------------------------

dir.create(
  "data/cache/activity",
  recursive = TRUE,
  showWarnings = FALSE
)

start_missing <- as.Date("2025-10-01")

end_missing <- as.Date("2026-10-01")

batch_size <- as.integer(getOption("steam.activity.batch_size", 100L))
stopifnot(length(batch_size) == 1L, !is.na(batch_size), batch_size > 0L)

request_delay <- 3

request_timeout <- 30

# Reload the cohort from disk, so this script works in a fresh R session.
stopifnot(file.exists("data/top_2020_games.csv"))
selected_titles <- read_csv(
  "data/top_2020_games.csv",
  col_types = cols(appid = col_character()),
  show_col_types = FALSE
)
all_ids <- unique(selected_titles$appid)
stopifnot(length(all_ids) == 1000L, !anyNA(all_ids), all(nzchar(all_ids)))

expected_months <- length(
  seq(start_missing, end_missing, by = "month")
)

# --------------------------------------------------
# 2. Define cache location
# --------------------------------------------------

get_cache_path <- function(id) {
  
  file.path(
    "data/cache/activity",
    paste0(id, "_", end_missing, ".rds")
  )
  
}

# --------------------------------------------------
# 3. Identify previously collected games
# --------------------------------------------------

# Recover previously exported valid observations if their cache is missing.
# Existing caches are not overwritten. The exported CSV is also merged below.
prior_activity <- tibble(
  appid = character(), month = as.Date(character()),
  avg_players = double(), peak_players = double(), gain = double(),
  gain_percent = double(), source = character()
)
if (file.exists("data/supplemental_activity.csv")) {
  prior_activity <- read_csv(
    "data/supplemental_activity.csv",
    col_types = cols(appid = col_character(), month = col_date()),
    show_col_types = FALSE
  ) |>
    filter(appid %in% all_ids, month >= start_missing,
           month <= end_missing, !is.na(avg_players),
           !is.na(peak_players), avg_players >= 0,
           peak_players >= avg_players) |>
    distinct(appid, month, .keep_all = TRUE)
  for (id in unique(prior_activity$appid)) {
    if (!file.exists(get_cache_path(id))) {
      saveRDS(filter(prior_activity, appid == id), get_cache_path(id))
    }
  }
}

# Prefer never-attempted IDs; failed requests rotate to the back of the queue.
# Partial caches are retained and reported separately, not called complete.
attempt_log <- "data/cache/activity/attempts_2026-10-01.txt"
attempt_history <- if (file.exists(attempt_log)) {
  readLines(attempt_log, warn = FALSE)
} else character()

cached_ids <- all_ids[
  file.exists(
    vapply(all_ids, get_cache_path, character(1))
  )
]

pending_ids <- setdiff(all_ids, cached_ids)

last_attempt_order <- unique(attempt_history, fromLast = TRUE)
pending_ids <- c(setdiff(pending_ids, last_attempt_order),
                 intersect(last_attempt_order, pending_ids))
collection_ids <- head(pending_ids, batch_size)

cat("\n")
cat("Total selected games:", length(all_ids), "\n")
cat("Previously cached:", length(cached_ids), "\n")
cat("Remaining games:", length(pending_ids), "\n")
cat("Current batch:", length(collection_ids), "\n")
cat("\n")

# --------------------------------------------------
# 4. Define SteamCharts collection function
# --------------------------------------------------

fetch_activity <- function(id) {

  cache_path <- get_cache_path(id)

  # Return cached data when available

  if (file.exists(cache_path)) {
    return(readRDS(cache_path))
  }

  result <- tryCatch({

    # Reduce request frequency

    Sys.sleep(request_delay)

    response <- request(
      paste0("https://steamcharts.com/app/", id)
    ) |>
      req_user_agent("Mozilla/5.0") |>
      req_timeout(request_timeout) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform()

    status <- resp_status(response)

    # Pause if access is blocked or rate limited

    if (status %in% c(403, 429)) {

      stop(
        "COLLECTION_PAUSED: HTTP ",
        status
      )

    }

    if (status != 200) {
      stop("HTTP error: ", status)
    }

    # Extract HTML tables

    tables <- response |>
      resp_body_string() |>
      read_html() |>
      html_elements("table") |>
      html_table(fill = TRUE)

    valid_tables <- keep(
      tables,
      ~ all(c(
        "Month",
        "Avg. Players",
        "Gain",
        "% Gain",
        "Peak Players"
      ) %in% names(.x))
    )

    if (length(valid_tables) == 0) {
      stop("Historical activity table unavailable")
    }

    tab <- valid_tables[[1]]

    # Clean monthly historical activity

    cleaned <- tab |>
      filter(Month != "Last 30 Days") |>
      mutate(
        parsed_month = as.Date(
          paste("01", Month),
          format = "%d %B %Y"
        )
      ) |>
      filter(
        !is.na(parsed_month),
        parsed_month >= start_missing,
        parsed_month <= end_missing
      ) |>
      transmute(
        appid = as.character(id),

        month = parsed_month,

        avg_players = parse_number(
          as.character(`Avg. Players`),
          na = c("", "-", "—", "NA", "N/A")
        ),

        peak_players = parse_number(
          as.character(`Peak Players`),
          na = c("", "-", "—", "NA", "N/A")
        ),

        gain = parse_number(
          as.character(Gain),
          na = c("", "-", "—", "NA", "N/A")
        ),

        gain_percent = parse_number(
          as.character(`% Gain`),
          na = c("", "-", "—", "NA", "N/A")
        ) / 100,

        source = "SteamCharts supplemental"
      ) |>
      filter(
        !is.na(avg_players),
        !is.na(peak_players),
        avg_players >= 0,
        peak_players >= avg_players
      ) |>
      distinct(appid, month, .keep_all = TRUE) |>
      arrange(month)

    if (nrow(cleaned) == 0) {
      stop("No valid supplemental monthly records")
    }

    # Save successful results immediately

    temp_cache <- paste0(cache_path, ".tmp")
    saveRDS(cleaned, temp_cache)
    if (!file.rename(temp_cache, cache_path)) {
      stop("Could not finalize cache: ", cache_path)
    }

    cleaned

  }, error = function(e) {

    if (grepl(
      "COLLECTION_PAUSED",
      conditionMessage(e),
      fixed = TRUE
    )) {

      stop(conditionMessage(e))

    }

    message(
      "Failed AppID ",
      id,
      ": ",
      conditionMessage(e)
    )

    NULL

  })

  return(result)

}

# --------------------------------------------------
# 5. Collect current batch
# --------------------------------------------------

failed_ids <- character(0)

successful_ids <- character(0)

consecutive_failures <- 0

total_failures <- 0

if (length(collection_ids) > 0) {

  for (i in seq_along(collection_ids)) {

    current_id <- collection_ids[i]

    message(
      "\nBatch game ",
      i,
      " of ",
      length(collection_ids),
      " | AppID: ",
      current_id,
      " | Overall collected: ",
      length(cached_ids) + length(successful_ids),
      "/",
      length(all_ids)
    )

    result <- tryCatch(
      fetch_activity(current_id),
      error = function(e) e
    )

    # Stop if the website blocks collection

    if (inherits(result, "error")) {

      message(conditionMessage(result))

      message(
        "Collection paused. All cached data is preserved."
      )

      break

    }

    # Record actual attempts so one repeatedly unavailable title cannot
    # block later titles. A rate-limit response stops the run immediately.
    cat(current_id, "\n", file = attempt_log, append = TRUE, sep = "")

    # Track successful and unsuccessful requests

    if (is.null(result)) {

      failed_ids <- c(failed_ids, current_id)

      consecutive_failures <- consecutive_failures + 1

      total_failures <- total_failures + 1

    } else {

      successful_ids <- c(successful_ids, current_id)

      consecutive_failures <- 0

      message(
        "Success: ",
        nrow(result),
        " monthly observations collected"
      )

    }

    # Pause after repeated failures

    if (
      consecutive_failures >= 5 ||
      total_failures >= 10
    ) {

      message(
        "Repeated connection failures detected. ",
        "Collection paused."
      )

      break

    }

  }

} else {

  message("All selected games already have cached records.")

}

# --------------------------------------------------
# 6. Load ALL previously cached activity
# --------------------------------------------------

expected_cache_files <- vapply(
  all_ids,
  get_cache_path,
  character(1)
)

cache_files <- expected_cache_files[
  file.exists(expected_cache_files)
]

supplemental_activity <- bind_rows(

  tibble(
    appid = character(),
    month = as.Date(character()),
    avg_players = double(),
    peak_players = double(),
    gain = double(),
    gain_percent = double(),
    source = character()
  ),

  map_dfr(cache_files, readRDS),
  prior_activity

) |>
  filter(
    appid %in% all_ids,
    month >= start_missing,
    month <= end_missing,
    !is.na(avg_players),
    !is.na(peak_players),
    avg_players >= 0,
    peak_players >= avg_players
  ) |>
  distinct(appid, month, .keep_all = TRUE) |>
  arrange(appid, month)

# --------------------------------------------------
# 7. Calculate individual game coverage
# --------------------------------------------------

supplemental_coverage <- tibble(
  appid = all_ids
) |>
  left_join(

    supplemental_activity |>
      group_by(appid) |>
      summarise(
        months_collected = n_distinct(month),
        first_month = min(month),
        last_month = max(month),
        .groups = "drop"
      ),

    by = "appid"

  ) |>
  mutate(

    months_collected = replace_na(
      months_collected,
      0L
    ),

    expected_months = expected_months,

    missing_months = expected_months -
      months_collected,

    coverage_percent = round(
      months_collected / expected_months * 100,
      2
    ),

    collection_status = case_when(
      months_collected == expected_months ~ "Complete",
      months_collected == 0 ~ "Not collected",
      TRUE ~ "Partial"
    )

  )

# --------------------------------------------------
# 8. Identify remaining and incomplete games
# --------------------------------------------------

remaining_ids <- supplemental_coverage |>
  filter(collection_status == "Not collected") |>
  pull(appid)

incomplete_ids <- supplemental_coverage |>
  filter(collection_status == "Partial") |>
  pull(appid)

# --------------------------------------------------
# 9. Calculate overall collection statistics
# --------------------------------------------------

collection_summary <- tibble(

  total_selected_games = length(all_ids),

  games_collected = n_distinct(
    supplemental_activity$appid
  ),

  games_complete = sum(
    supplemental_coverage$collection_status == "Complete"
  ),

  games_partial = length(incomplete_ids),

  games_not_collected = length(remaining_ids),

  total_observations = nrow(
    supplemental_activity
  ),

  expected_observations = length(all_ids) *
    expected_months,

  missing_avg = sum(
    is.na(supplemental_activity$avg_players)
  ),

  missing_peak = sum(
    is.na(supplemental_activity$peak_players)
  ),

  successful_this_batch = length(successful_ids),

  failed_this_batch = length(failed_ids)

) |>
  mutate(

    game_collection_percent = round(
      games_collected / total_selected_games * 100,
      2
    ),

    observation_coverage_percent = round(
      total_observations / expected_observations * 100,
      2
    )

  )

# --------------------------------------------------
# 10. Save cumulative results
# --------------------------------------------------

write_csv(
  supplemental_activity,
  "data/supplemental_activity.csv"
)

write_csv(
  supplemental_coverage,
  "data/supplemental_coverage.csv"
)

write_csv(
  collection_summary,
  "data/supplemental_collection_summary.csv"
)

write_csv(
  tibble(appid = remaining_ids),
  "data/remaining_activity_ids.csv"
)

write_csv(
  tibble(appid = incomplete_ids),
  "data/incomplete_activity_ids.csv"
)

write_csv(
  tibble(appid = failed_ids),
  "data/failed_activity_requests.csv"
)

# --------------------------------------------------
# 11. Display collection results
# --------------------------------------------------

cat("\n========================================\n")
cat("SUPPLEMENTAL ACTIVITY COLLECTION SUMMARY")
cat("\n========================================\n")

print(
  collection_summary,
  width = Inf
)

supplemental_coverage |>
  count(collection_status) |>
  print()

cat("\nSuccessfully collected this batch:",
    length(successful_ids))

cat("\nFailed this batch:",
    length(failed_ids))

cat("\nGames still remaining:",
    length(remaining_ids))

cat("\nGames with partial coverage:",
    length(incomplete_ids))

cat("\n")
