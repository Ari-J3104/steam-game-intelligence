# Step 24: expand Steam metadata without modifying the existing model datasets.
# Run from the project folder: source("resume_steam_metadata.R")
# Optional: options(steam.metadata.batch_size = 100L)
# Retry previously failed requests only after reviewing coverage:
# options(steam.metadata.retry_failed = TRUE)

library(tidyverse)
library(lubridate)
library(httr2)
library(jsonlite)

cache_dir <- "data/cache/metadata"
out_dir <- "data/expansion"
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

selected <- read_csv("data/top_2020_games.csv",
  col_types = cols(appid = col_character()), show_col_types = FALSE)
metadata_ids <- unique(selected$appid)
stopifnot(length(metadata_ids) == 1000L, !anyNA(metadata_ids),
          all(grepl("^[0-9]+$", metadata_ids)))
batch_size <- as.integer(getOption("steam.metadata.batch_size", 100L))
stopifnot(length(batch_size) == 1L, !is.na(batch_size), batch_size > 0L)
request_delay <- 3
retry_failed <- isTRUE(getOption("steam.metadata.retry_failed", FALSE))
attempt_path <- file.path(out_dir, "metadata_attempts.txt")
attempted <- if (file.exists(attempt_path)) unique(readLines(attempt_path, warn = FALSE)) else character()

# Reuse existing one-row RDS caches. If a cache is missing, recover the
# typed row from the previous analytical game metadata RDS when possible.
cache_path_for <- function(id) file.path(cache_dir, paste0(id, ".rds"))
if (file.exists("data/game_metadata.rds")) {
  old_metadata <- readRDS("data/game_metadata.rds") |> mutate(appid = as.character(appid))
  for (id in intersect(metadata_ids, old_metadata$appid)) {
    p <- cache_path_for(id)
    if (!file.exists(p)) {
      row <- old_metadata |> filter(appid == id) |> slice_head(n = 1)
      if (nrow(row) == 1L) saveRDS(row, p)
    }
  }
}

scalar_chr <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  as.character(x[[1]])
}

scalar_num <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  }

  suppressWarnings(as.numeric(x[[1]]))
}

scalar_logical <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA)
  }

  as.logical(x[[1]])
}

collapse_values <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  paste(
    unique(unlist(x, use.names = FALSE)),
    collapse = " | "
  )
}

extract_descriptions <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(character())
  }

  map_chr(x, ~ scalar_chr(.x$description)) |>
    na.omit() |>
    as.character()
}

# --------------------------------------------------
# 3. Define metadata collection function
# --------------------------------------------------

fetch_metadata <- function(id) {

  cache_path <- file.path(
    "data/cache/metadata",
    paste0(id, ".rds")
  )

  # Reuse previously collected records

  if (file.exists(cache_path)) {
    return(readRDS(cache_path))
  }

  result <- tryCatch({

    Sys.sleep(request_delay)

    response <- request(
      "https://store.steampowered.com/api/appdetails"
    ) |>
      req_url_query(
        appids = id,
        cc = "us",
        l = "english"
      ) |>
      req_user_agent("Mozilla/5.0") |>
      req_timeout(30) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform()

    status <- resp_status(response)

    if (status %in% c(403, 429, 503)) {
      stop("COLLECTION_PAUSED: HTTP ", status)
    }

    if (status != 200) {
      stop("HTTP error: ", status)
    }

    json <- resp_body_json(
      response,
      simplifyVector = FALSE
    )

    app <- json[[id]]

    if (is.null(app) || !isTRUE(app$success) || is.null(app$data)) {
      stop("Steam metadata unavailable")
    }

    d <- app$data

    # Extract genres and categories

    genres <- extract_descriptions(d$genres)

    categories <- extract_descriptions(d$categories)

    categories_lower <- str_to_lower(categories)

    genres_lower <- str_to_lower(genres)

    category_available <- length(categories) > 0

    genre_available <- length(genres) > 0

    # Extract release date

    release_date_raw <- scalar_chr(
      d$release_date$date
    )

    release_date <- as.Date(
      parse_date_time(
        release_date_raw,
        orders = c("b d Y", "d b Y", "B d Y",
                   "d B Y", "Ymd"),
        locale = "C",
        quiet = TRUE
      )
    )

    # Pricing information

    is_free <- scalar_logical(d$is_free)

    initial_price <- if (isTRUE(is_free)) {
      0
    } else {
      scalar_num(d$price_overview$initial) / 100
    }

    current_price <- if (isTRUE(is_free)) {
      0
    } else {
      scalar_num(d$price_overview$final) / 100
    }

    # Construct one row per application

    cleaned <- tibble(

      appid = as.character(id),

      steam_name = scalar_chr(d$name),

      app_type = scalar_chr(d$type),

      release_date = release_date,

      release_date_raw = release_date_raw,

      coming_soon = scalar_logical(
        d$release_date$coming_soon
      ),

      developer = collapse_values(d$developers),

      publisher = collapse_values(d$publishers),

      genre = collapse_values(genres),

      primary_genre = if (genre_available) {
        genres[1]
      } else {
        NA_character_
      },

      categories = collapse_values(categories),

      is_free = is_free,

      initial_price = initial_price,

      current_price = current_price,

      currency = if (isTRUE(is_free)) {
        "USD"
      } else {
        scalar_chr(d$price_overview$currency)
      },

      discount_percent = scalar_num(
        d$price_overview$discount_percent
      ),

      multiplayer = if (category_available) {
        any(str_detect(
          categories_lower,
          "multi-player|multiplayer|pvp|co-op"
        ))
      } else {
        NA
      },

      singleplayer = if (category_available) {
        any(str_detect(
          categories_lower,
          "single-player"
        ))
      } else {
        NA
      },

      cooperative = if (category_available) {
        any(str_detect(
          categories_lower,
          "co-op|cooperative"
        ))
      } else {
        NA
      },

      pvp = if (category_available) {
        any(str_detect(categories_lower, "pvp"))
      } else {
        NA
      },

      early_access = if (genre_available) {
        any(str_detect(
          genres_lower,
          "early access"
        ))
      } else {
        NA
      },

      dlc_count = length(d$dlc),

      dlc_appids = collapse_values(d$dlc),

      metacritic_score = scalar_num(
        d$metacritic$score
      ),

      achievements = scalar_num(
        d$achievements$total
      ),

      recommendations = scalar_num(
        d$recommendations$total
      ),

      windows = scalar_logical(
        d$platforms$windows
      ),

      mac = scalar_logical(
        d$platforms$mac
      ),

      linux = scalar_logical(
        d$platforms$linux
      ),

      required_age = scalar_num(d$required_age),

      header_image = scalar_chr(d$header_image),

      short_description = scalar_chr(
        d$short_description
      ),

      steam_url = paste0(
        "https://store.steampowered.com/app/",
        id
      ),

      metadata_collected_at = Sys.Date()

    )

    # Cache successful downloads

    saveRDS(cleaned, cache_path)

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
      "Failed metadata request for AppID ",
      id, ": ", conditionMessage(e)
    )

    NULL
  })

  result
}


# Run one batch, preferring IDs that have not been attempted in this stage.
cached_ids <- function() metadata_ids[file.exists(vapply(metadata_ids, cache_path_for, character(1))) ]
previously_cached <- cached_ids()
pending <- setdiff(metadata_ids, previously_cached)
new_ids <- setdiff(pending, attempted)
queue <- if (retry_failed) c(new_ids, intersect(pending, attempted)) else new_ids
batch <- head(queue, batch_size)
cat("Selected titles:", length(metadata_ids), "\nPreviously cached:", length(previously_cached),
    "\nUnattempted:", length(new_ids), "\nCurrent batch:", length(batch), "\n")

successes <- 0L
failures <- 0L
consecutive_failures <- 0L
pause_reason <- "None"
for (i in seq_along(batch)) {
  id <- batch[i]
  message("Metadata ", i, "/", length(batch), " | AppID ", id)
  result <- tryCatch(fetch_metadata(id), error = function(e) e)
  if (inherits(result, "error")) {
    pause_reason <- conditionMessage(result)
    message(pause_reason, " — stop and resume later.")
    break
  }
  cat(id, "\n", file = attempt_path, append = TRUE, sep = "")
  if (is.null(result)) {
    failures <- failures + 1L
    consecutive_failures <- consecutive_failures + 1L
  } else {
    successes <- successes + 1L
    consecutive_failures <- 0L
    message("Success: ", result$steam_name)
  }
  if (consecutive_failures >= 5L) {
    pause_reason <- "Five consecutive failed requests"
    message(pause_reason, " — collection paused.")
    break
  }
}

# Assemble all cached rows, not just the current batch. Stage the outputs
# separately so the working dashboard's original 68-game data remain intact.
all_cached <- cached_ids()
stopifnot(length(all_cached) > 0L)
metadata <- map_dfr(vapply(all_cached, cache_path_for, character(1)), readRDS) |>
  mutate(appid = as.character(appid)) |>
  filter(appid %in% metadata_ids) |>
  distinct(appid, .keep_all = TRUE)
stopifnot(setequal(metadata$appid, all_cached))

software_pattern <- paste(c("Animation & Modeling", "Design & Illustration",
  "Photo Editing", "Utilities", "Video Production", "Audio Production",
  "Web Publishing", "Software Training"), collapse = "|")
metadata <- metadata |> mutate(eligibility = case_when(
  !is.na(app_type) & app_type != "game" ~ "Non-game app type",
  appid == "431960" | str_detect(coalesce(genre, ""), regex(software_pattern, ignore_case = TRUE)) ~ "Software exclusion (heuristic)",
  app_type == "game" ~ "Eligible game",
  TRUE ~ "Unknown app type"))
game_metadata <- metadata |> filter(eligibility == "Eligible game") |> select(-eligibility)

attempted <- if (file.exists(attempt_path)) unique(readLines(attempt_path, warn = FALSE)) else character()
coverage <- selected |> select(appid) |> distinct() |>
  left_join(metadata |> select(appid, steam_name, app_type, genre, eligibility), by = "appid") |>
  mutate(collection_status = case_when(
    appid %in% metadata$appid ~ "Collected",
    appid %in% attempted ~ "Attempted - unavailable",
    TRUE ~ "Not attempted"))

metadata_summary <- tibble(
  selected_titles = length(metadata_ids),
  metadata_collected = nrow(metadata),
  eligible_games = nrow(game_metadata),
  non_game_app_type = sum(metadata$eligibility == "Non-game app type"),
  software_excluded = sum(metadata$eligibility == "Software exclusion (heuristic)"),
  unknown_app_type = sum(metadata$eligibility == "Unknown app type"),
  not_attempted = sum(coverage$collection_status == "Not attempted"),
  attempted_unavailable = sum(coverage$collection_status == "Attempted - unavailable"),
  missing_release_date = sum(is.na(game_metadata$release_date)),
  missing_genre = sum(is.na(game_metadata$genre)),
  successful_this_batch = successes,
  failed_this_batch = failures,
  pause_reason = pause_reason)

write_csv(metadata, file.path(out_dir, "steam_metadata.csv"))
write_csv(game_metadata, file.path(out_dir, "game_metadata.csv"))
saveRDS(game_metadata, file.path(out_dir, "game_metadata.rds"))
write_csv(tibble(appid = game_metadata$appid), file.path(out_dir, "valid_game_ids.csv"))
write_csv(metadata |> filter(eligibility != "Eligible game"), file.path(out_dir, "excluded_or_unknown_apps.csv"))
write_csv(coverage, file.path(out_dir, "metadata_coverage.csv"))
write_csv(metadata_summary, file.path(out_dir, "metadata_summary.csv"))
cat("\n========================================\nEXPANDED METADATA COLLECTION SUMMARY\n========================================\n")
print(metadata_summary, width = Inf)
print(count(coverage, collection_status))
cat("Unattempted titles remaining:", metadata_summary$not_attempted, "\n")
cat("Outputs saved in", out_dir, "\n")
