# Step 25: expanded historical Steam news collection.
# Run from the project directory: source("resume_steam_news.R")
# Optional: options(steam.news.batch_size = 100L)
# To retry incomplete attempts after reviewing coverage:
# options(steam.news.retry_partial = TRUE)
# Original analytical datasets are not overwritten.
library(tidyverse)
library(lubridate)
library(httr2)
library(jsonlite)

out_dir <- "data/expansion"
cache_dir <- "data/cache/news"
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
game_metadata <- readRDS(file.path(out_dir, "game_metadata.rds")) |>
  mutate(appid = as.character(appid))
news_ids <- unique(game_metadata$appid)
stopifnot(length(news_ids) > 0L, !anyNA(news_ids),
          !anyDuplicated(game_metadata$appid), all(grepl("^[0-9]+$", news_ids)))
news_start <- as.Date("2020-01-01")
news_end <- as.Date("2026-10-31")
news_page_size <- 100L
max_news_pages <- 100L
news_delay <- 1.5
news_batch_size <- as.integer(getOption("steam.news.batch_size", 50L))
stopifnot(length(news_batch_size) == 1L, !is.na(news_batch_size), news_batch_size > 0L)
retry_partial <- isTRUE(getOption("steam.news.retry_partial", FALSE))
news_cache_path <- function(id) file.path(cache_dir, paste0(id, "_", news_start, "_", news_end, ".rds"))
save_cache <- function(x, path) {
  tmp <- tempfile(pattern = "news_", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(x, tmp)
  if (!file.rename(tmp, path)) stop("Could not save cache: ", path)
}
get_text <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  as.character(x[[1]])
}

get_number <- function(x) {

  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  }

  suppressWarnings(as.numeric(x[[1]]))
}

empty_news <- tibble(
  appid = character(),
  news_id = character(),
  timestamp = double(),
  event_date = as.Date(character()),
  title = character(),
  contents = character(),
  url = character(),
  author = character(),
  feedname = character(),
  feedlabel = character(),
  feed_type = double(),
  is_external_url = logical()
)

# --------------------------------------------------
# 4. Collect historical news for one game
# --------------------------------------------------

fetch_game_news <- function(id) {

  cache_path <- news_cache_path(id)

  if (file.exists(cache_path)) {

    cached <- readRDS(cache_path)

    if (isTRUE(cached$complete)) {
      return(cached)
    }

  } else {

    cached <- NULL

  }

  # Initialize backward pagination

  end_timestamp <- as.numeric(
    as.POSIXct(news_end + 1, tz = "UTC")
  )

  start_timestamp <- as.numeric(
    as.POSIXct(news_start, tz = "UTC")
  )

  if (!is.null(cached)) {

    records <- cached$records
    end_timestamp <- cached$next_cursor

  } else {

    records <- empty_news

  }

  complete <- FALSE

  collection_status <- "Page limit reached"

  pages_collected <- 0L

  for (page in seq_len(max_news_pages)) {

    Sys.sleep(news_delay)

    message(
      "  AppID: ", id,
      " | Page: ", page,
      " | Records: ", nrow(records)
    )

    response <- tryCatch({

      request(
        paste0(
          "https://api.steampowered.com/",
          "ISteamNews/GetNewsForApp/v2/"
        )
      ) |>
        req_url_query(
          appid = id,
          count = news_page_size,
          maxlength = 1000,
          enddate = format(
            end_timestamp,
            scientific = FALSE,
            trim = TRUE
          )
        ) |>
        req_timeout(30) |>
        req_error(
          is_error = function(resp) FALSE
        ) |>
        req_perform()

    }, error = function(e) {

      message(conditionMessage(e))
      NULL

    })

    if (is.null(response)) {

      collection_status <- "Connection failure"
      break

    }

    status <- resp_status(response)

    if (status %in% c(403, 429)) {

      collection_status <- paste(
        "Collection paused: HTTP", status
      )

      break

    }

    if (status != 200) {

      collection_status <- paste(
        "HTTP error", status
      )

      break

    }

    json <- tryCatch(
      resp_body_json(
        response,
        simplifyVector = FALSE
      ),
      error = function(e) NULL
    )

    if (is.null(json$appnews) || !is.list(json$appnews) ||
        !"newsitems" %in% names(json$appnews)) {

      collection_status <- "Invalid response"
      break

    }

    items <- json$appnews$newsitems

    # End of available API history

    if (length(items) == 0) {

      complete <- TRUE

      collection_status <- "API history exhausted"

      break

    }

    # Convert JSON items to a tidy table

    page_data <- map_dfr(
      items,
      function(item) {

        timestamp <- get_number(item$date)

        tibble(

          appid = as.character(id),

          news_id = get_text(item$gid),

          timestamp = timestamp,

          event_date = as.Date(
            as.POSIXct(
              timestamp,
              origin = "1970-01-01",
              tz = "UTC"
            )
          ),

          title = get_text(item$title),

          contents = get_text(item$contents),

          url = get_text(item$url),

          author = get_text(item$author),

          feedname = get_text(item$feedname),

          feedlabel = get_text(item$feedlabel),

          feed_type = get_number(
            item$feed_type
          ),

          is_external_url = if (
            is.null(item$is_external_url)
          ) {
            NA
          } else {
            as.logical(
              item$is_external_url
            )
          }

        )

      }
    )

    page_data <- page_data |>
      filter(!is.na(timestamp))

    if (nrow(page_data) == 0) {

      collection_status <- "Invalid timestamps"
      break

    }

    # Append new records

    records <- bind_rows(
      records,
      page_data
    ) |>
      distinct(appid, news_id, .keep_all = TRUE)

    pages_collected <- pages_collected + 1L

    oldest_timestamp <- min(
      page_data$timestamp
    )

    # Stop once the start date is reached

    if (oldest_timestamp < start_timestamp) {

      complete <- TRUE

      collection_status <- "Start date reached"

      break

    }

    # Update pagination cursor

    next_timestamp <- oldest_timestamp

    if (next_timestamp >= end_timestamp) {

      collection_status <- "Pagination stalled"

      break

    }

    end_timestamp <- next_timestamp

    # Save progress after every successful page

    save_cache(

      list(
        appid = id,
        records = records,
        next_cursor = end_timestamp,
        complete = FALSE,
        status = "Collection in progress"
      ),

      cache_path

    )

  }

  # Save completed or partial collection

  result <- list(

    appid = id,

    records = records,

    next_cursor = end_timestamp,

    complete = complete,

    status = collection_status,

    pages_collected = pages_collected

  )

  save_cache(result, cache_path)

  return(result)

}


# Inspect cached attempts without holding every announcement in memory.
get_coverage <- function() {
  map_dfr(news_ids, function(id) {
    path <- news_cache_path(id)
    x <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) stop("Unreadable news cache: ", path)) else NULL
    if (is.null(x)) return(tibble(appid = id, records_collected = 0L,
      collection_complete = FALSE, collection_status = "Not attempted",
      earliest_news = as.Date(NA), latest_news = as.Date(NA)))
    dates <- x$records$event_date
    dates <- dates[!is.na(dates)]
    tibble(appid = id, records_collected = nrow(x$records),
      collection_complete = isTRUE(x$complete), collection_status = as.character(x$status),
      earliest_news = if (length(dates)) min(dates) else as.Date(NA),
      latest_news = if (length(dates)) max(dates) else as.Date(NA))
  })
}
coverage_before <- get_coverage()
# Interrupted or paused attempts are resumable; other incomplete attempts
# are recorded rather than endlessly retried. New titles get priority.
new_ids <- coverage_before |> filter(collection_status == "Not attempted") |> pull(appid)
resume_ids <- coverage_before |> filter(!collection_complete,
  str_detect(collection_status, "Collection in progress|Collection paused|Connection failure|Page limit reached")) |> pull(appid)
other_partial <- coverage_before |> filter(!collection_complete, collection_status != "Not attempted") |> pull(appid)
queue <- unique(c(resume_ids, new_ids, if (retry_partial) other_partial else character()))
batch <- head(queue, news_batch_size)
cat("Eligible games:", length(news_ids), "\nPreviously complete:", sum(coverage_before$collection_complete),
    "\nNot attempted:", length(new_ids), "\nCurrent batch:", length(batch), "\n")
pause_reason <- "None"
completed_this_batch <- 0L
attempted_this_batch <- 0L
consecutive_failures <- 0L
for (i in seq_along(batch)) {
  id <- batch[i]
  message("\nNews game ", i, "/", length(batch), " | ", id, " | ", game_metadata$steam_name[match(id, game_metadata$appid)])
  result <- fetch_game_news(id)
  attempted_this_batch <- attempted_this_batch + 1L
  completed_this_batch <- completed_this_batch + as.integer(isTRUE(result$complete))
  message("Status: ", result$status, " | Records: ", nrow(result$records))
  if (str_detect(result$status, "Collection paused|Connection failure")) {
    pause_reason <- result$status
    break
  }
  if (str_detect(result$status, "HTTP error|Invalid response|Invalid timestamps")) {
    consecutive_failures <- consecutive_failures + 1L
  } else consecutive_failures <- 0L
  if (consecutive_failures >= 5L) {
    pause_reason <- "Five consecutive failed requests"
    break
  }
}
news_coverage <- get_coverage()
news_summary <- tibble(eligible_games = length(news_ids),
  games_complete = sum(news_coverage$collection_complete),
  not_attempted = sum(news_coverage$collection_status == "Not attempted"),
  incomplete_attempts = sum(!news_coverage$collection_complete & news_coverage$collection_status != "Not attempted"),
  resumable_attempts = sum(!news_coverage$collection_complete & str_detect(news_coverage$collection_status, "Collection in progress|Collection paused|Connection failure|Page limit reached")),
  cached_raw_records = sum(news_coverage$records_collected),
  attempted_this_batch = attempted_this_batch, completed_this_batch = completed_this_batch,
  pause_reason = pause_reason)
write_csv(news_coverage, file.path(out_dir, "news_coverage.csv"))
write_csv(news_summary, file.path(out_dir, "news_summary.csv"))
cat("\n========================================\nEXPANDED NEWS COLLECTION SUMMARY\n========================================\n")
print(news_summary, width = Inf)
print(count(news_coverage, collection_status, sort = TRUE), n = Inf)
cat("Unattempted titles remaining:", news_summary$not_attempted, "\n")
cat("Resumable attempts remaining:", news_summary$resumable_attempts, "\n")
# Export and classify only after collection finishes (or explicitly requested).
# A completed API history is coverage of returned announcements, not proof of all actual updates.
if (isTRUE(getOption("steam.news.export", FALSE)) ||
    (news_summary$not_attempted == 0L && news_summary$resumable_attempts == 0L)) {
  message("Assembling and classifying all cached news...")
  raw_news <- bind_rows(empty_news, map_dfr(news_ids, function(id) {
    path <- news_cache_path(id)
    if (!file.exists(path)) return(empty_news)
    readRDS(path)$records |> filter(event_date >= news_start, event_date <= news_end)
  })) |> distinct(appid, news_id, .keep_all = TRUE)
patch_pattern <- paste(
  c(
    "\\bpatch(es)?\\b",
    "\\bhotfix(es)?\\b",
    "bug.?fix",
    "maintenance",
    "stability fix",
    "balance changes",
    "technical update"
  ),
  collapse = "|"
)

major_pattern <- paste(
  c(
    "major update",
    "content update",
    "new season",
    "season [0-9]+",
    "new chapter",
    "new content",
    "new map",
    "new campaign",
    "major release",
    "anniversary update",
    "overhaul",
    "large update"
  ),
  collapse = "|"
)

dlc_pattern <- paste(
  c(
    "\\bdlc\\b",
    "\\bexpansion(s)?\\b",
    "downloadable content",
    "expansion pack",
    "content pack",
    "story pack"
  ),
  collapse = "|"
)

version_pattern <- paste(
  c(
    "\\bversion\\s*[0-9]+",
    "\\bv[0-9]+\\.[0-9]+",
    "\\b[0-9]+\\.[0-9]+\\.[0-9]+\\b",
    "build\\s*[0-9]+"
  ),
  collapse = "|"
)

general_pattern <- paste(
  c(
    "\\bupdate(s)?\\b",
    "changelog",
    "change log",
    "release notes",
    "game improvements"
  ),
  collapse = "|"
)

promotion_pattern <- paste(
  c(
    "\\bsale\\b",
    "discount",
    "free weekend",
    "promotion",
    "special offer",
    "free to play weekend"
  ),
  collapse = "|"
)

roadmap_pattern <- paste(
  c(
    "roadmap",
    "coming soon",
    "upcoming",
    "development plans",
    "developer diary",
    "dev diary",
    "development roadmap",
    "preview",
    "sneak peek"
  ),
  collapse = "|"
)

# --------------------------------------------------
# 3. Identify official Steam announcements
# --------------------------------------------------

official_news <- raw_news |>
  filter(
    feed_type == 1 |
      str_detect(
        coalesce(feedname, ""),
        regex(
          "steam_community_announcements|steam_updates",
          ignore_case = TRUE
        )
      )
  ) |>
  mutate(

    clean_title = str_to_lower(
      coalesce(title, "")
    ),

    clean_contents = coalesce(contents, "") |>
      str_remove_all("<[^>]+>") |>
      str_remove_all("\\[[^\\]]+\\]") |>
      str_to_lower() |>
      str_squish(),

    clean_feed = str_to_lower(
      coalesce(feedname, "")
    ),

    month = floor_date(
      event_date,
      "month"
    )

  )

# --------------------------------------------------
# 4. Identify evidence for event classifications
# --------------------------------------------------

news_events <- official_news |>
  mutate(

    patch_title = str_detect(
      clean_title,
      patch_pattern
    ),

    major_title = str_detect(
      clean_title,
      major_pattern
    ),

    dlc_title = str_detect(
      clean_title,
      dlc_pattern
    ),

    version_title = str_detect(
      clean_title,
      version_pattern
    ),

    general_title = str_detect(
      clean_title,
      general_pattern
    ),

    promotion_title = str_detect(
      clean_title,
      promotion_pattern
    ),

    roadmap_title = str_detect(
      clean_title,
      roadmap_pattern
    ),

    patch_body = str_detect(
      clean_contents,
      "patch notes|hotfix notes|bugs fixed|bug fixes"
    ),

    major_body = str_detect(
      clean_contents,
      "major update|major content update|new content update"
    ),

    dlc_body = str_detect(
      clean_contents,
      dlc_pattern
    ),

    release_evidence = str_detect(
      clean_contents,
      paste(
        c(
          "now available",
          "available now",
          "has been released",
          "is now live",
          "out now",
          "launches today",
          "released today"
        ),
        collapse = "|"
      )
    ),

    update_feed = str_detect(
      clean_feed,
      "steam_updates"
    )

  )

# --------------------------------------------------
# 5. Assign primary event type
# --------------------------------------------------

news_events <- news_events |>
  mutate(

    event_type = case_when(

      promotion_title ~
        "Promotion",

      roadmap_title ~
        "Roadmap",

      dlc_title & !patch_title ~
        "DLC / Expansion",

      major_title & !patch_title ~
        "Major Update",

      patch_title ~
        "Patch / Hotfix",

      version_title ~
        "Version Update",

      dlc_body & release_evidence & !patch_body ~
        "DLC / Expansion",

      major_body & release_evidence ~
        "Major Update",

      patch_body ~
        "Patch / Hotfix",

      general_title | update_feed ~
        "General Update",

      TRUE ~
        "Other Announcement"

    ),

    classification_confidence = case_when(

      event_type == "Other Announcement" ~
        "Unclassified",

      promotion_title |
        roadmap_title |
        dlc_title |
        major_title |
        patch_title |
        version_title |
        general_title ~
        "Title evidence",

      TRUE ~
        "Content or feed evidence"

    ),

    release_status = case_when(

      event_type == "Roadmap" ~
        "Planned",

      str_detect(
        clean_title,
        "coming soon|upcoming|announcement|preview"
      ) ~
        "Announced",

      release_evidence |
        str_detect(
          clean_title,
          "now live|out now|available now|released"
        ) ~
        "Reported released",

      TRUE ~
        "Unspecified"

    ),

    update_related = event_type %in% c(
      "Patch / Hotfix",
      "Major Update",
      "General Update",
      "Version Update",
      "DLC / Expansion"
    )

  ) |>
  left_join(
    game_metadata |>
      select(appid, steam_name),
    by = "appid"
  ) |>
  arrange(appid, event_date)

# --------------------------------------------------
# 6. Aggregate monthly events
# --------------------------------------------------

monthly_news <- news_events |>
  group_by(appid, month) |>
  summarise(

    total_announcements = n(),

    patch_count = sum(
      event_type == "Patch / Hotfix"
    ),

    major_update_count = sum(
      event_type == "Major Update"
    ),

    general_update_count = sum(
      event_type == "General Update"
    ),

    version_update_count = sum(
      event_type == "Version Update"
    ),

    dlc_count_month = sum(
      event_type == "DLC / Expansion"
    ),

    reported_dlc_releases = sum(
      event_type == "DLC / Expansion" &
        release_status == "Reported released"
    ),

    promotion_count = sum(
      event_type == "Promotion"
    ),

    roadmap_count = sum(
      event_type == "Roadmap"
    ),

    total_updates = sum(
      update_related
    ),

    .groups = "drop"

  )


  write_csv(raw_news, file.path(out_dir, "raw_steam_news.csv"))
  write_csv(news_events, file.path(out_dir, "news_events.csv"))
  saveRDS(news_events, file.path(out_dir, "news_events.rds"))
  write_csv(monthly_news, file.path(out_dir, "monthly_news.csv"))
  saveRDS(monthly_news, file.path(out_dir, "monthly_news.rds"))
  write_csv(count(news_events, event_type, sort = TRUE), file.path(out_dir, "event_classification_summary.csv"))
  print(count(news_events, event_type, sort = TRUE), n = Inf)
  cat("Expanded news datasets exported to", out_dir, "\n")
} else {
  cat("Progress saved. Full event export will run when collection ends.\n")
}
