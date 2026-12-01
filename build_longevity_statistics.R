# Optional Steam Game Intelligence research extension.
# Run from the project root; no API calls, no changes to existing models.
input <- "data/expansion/master_panel.rds"
out <- "data/expansion/longevity_factors"
W <- 24L
H <- 12L
cutoff <- as.Date("2026-10-01")
revival_threshold <- .20
if (!file.exists(input)) stop("Missing ", input, ". Run from your project folder.")
panel <- as.data.frame(readRDS(input))
stopifnot(all(c("appid", "month", "avg_players") %in% names(panel)))
panel$appid <- as.character(panel$appid)
panel$month <- as.Date(panel$month)
panel$avg_players <- as.numeric(panel$avg_players)
stopifnot(!anyNA(panel$appid), !anyNA(panel$month), !anyDuplicated(panel[c("appid", "month")]))
if ("observed" %in% names(panel)) panel$avg_players[is.na(panel$observed) | !panel$observed] <- NA_real_
stopifnot(!any(panel$avg_players < 0, na.rm = TRUE), all(format(panel$month, "%d") == "01"))
panel <- panel[panel$month <= cutoff, , drop = FALSE]
calendar <- seq.Date(min(panel$month), cutoff, by = "month")
stopifnot(length(calendar) >= W + H)
name_col <- intersect(c("steam_name", "name"), names(panel))

longest_run <- function(x) {
  x[is.na(x)] <- FALSE
  r <- rle(x)
  if (any(r$values)) max(r$lengths[r$values]) else 0
}
mean_valid <- function(x) {
  x <- x[is.finite(x)]
  if (length(x)) mean(x) else NA_real_
}

# Revival = completed consecutive upward run, >=20% gain from a positive trough.
# Exclude unconfirmed peaks at the end of the history. Durability needs 2 later months.
revival_metrics <- function(p) {
  r <- rle(diff(p) > 0)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  eligible <- which(r$values & ends < length(p) - 1L)
  trough <- starts[eligible]; peak <- ends[eligible] + 1L
  ok <- p[trough] > 0
  trough <- trough[ok]; peak <- peak[ok]
  mag <- (p[peak] - p[trough]) / p[trough]
  ok <- mag >= revival_threshold
  trough <- trough[ok]; peak <- peak[ok]; mag <- mag[ok]
  d <- which(peak + 2L <= length(p))
  dur <- (p[peak[d] + 2L] - p[trough[d]]) / (p[peak[d]] - p[trough[d]])
  dur <- pmin(1, pmax(0, dur))
  c(revival_frequency = length(peak) / length(p),
    mean_revival_magnitude = mean_valid(mag), revival_durability = mean_valid(dur),
    revival_count = length(peak), revival_durability_count = length(d))
}

calculate_statistics <- function(p) {
  n <- length(p)
  stopifnot(n >= 4, all(is.finite(p)), all(p >= 0), p[1] > 0)
  retention <- p / p[1]
  prev <- head(p, -1L); change <- diff(p)
  growth <- rep(NA_real_, n - 1L)
  growth[prev > 0] <- change[prev > 0] / prev[prev > 0]
  lg <- diff(log1p(p))
  below <- retention < .5
  cross <- which(head(below, -1L) & tail(below, -1L))
  half <- if (length(cross)) cross[1] - 1L else NA_real_
  idx <- seq.int(floor(n / 2) + 1L, n)
  slope <- unname(coef(lm(log1p(p[idx]) ~ idx))[2])
  reversals <- head(lg, -1L) * tail(lg, -1L) < 0
  prior_min <- head(cummin(ifelse(p > 0, p, Inf)), -1L)
  drawups <- tail(p, -1L) / prior_min - 1
  rv <- revival_metrics(p)
  c(initial_retention = retention[3], mean_persistence = mean(retention),
    half_life_months = half, late_life_slope = slope,
    positive_growth_pct = mean(change > 0), mean_monthly_growth = mean_valid(growth),
    growth_volatility = sd(lg),
    maximum_monthly_decline = if (any(is.finite(growth))) max(0, -min(growth, na.rm = TRUE)) else NA_real_,
    direction_reversal_rate = mean(reversals), longest_stable_period = longest_run(abs(growth) <= .10),
    revival_frequency = unname(rv["revival_frequency"]),
    mean_revival_magnitude = unname(rv["mean_revival_magnitude"]),
    maximum_drawup = max(0, drawups[is.finite(drawups)]),
    revival_durability = unname(rv["revival_durability"]),
    longest_growth_streak = longest_run(change > 0),
    half_life_observed = as.integer(length(cross) > 0),
    revival_count = unname(rv["revival_count"]),
    revival_durability_count = unname(rv["revival_durability_count"]),
    valid_pct_growth_months = sum(is.finite(growth)))
}

# Synthetic checks (not actual data).
a <- calculate_statistics(rep(100, 24))
stopifnot(a["initial_retention"] == 1, a["mean_persistence"] == 1,
          is.na(a["half_life_months"]), a["longest_stable_period"] == 23,
          a["growth_volatility"] == 0, a["revival_count"] == 0, a["maximum_drawup"] == 0)
b <- calculate_statistics(c(100, 45, 40, rep(40, 21)))
stopifnot(b["half_life_months"] == 1, b["half_life_observed"] == 1)
z <- calculate_statistics(c(100, 80, 100, 120, 110, 100, rep(100, 18)))
stopifnot(z["revival_count"] == 1, abs(z["mean_revival_magnitude"] - .5) < 1e-9,
          abs(z["revival_durability"] - .5) < 1e-9)
cat("Summary-statistic checks passed.\n")
features <- names(a)[1:15]
origins <- seq.int(W, length(calendar))
extended_calendar <- seq.Date(calendar[1], by = "month", length.out = length(calendar) + H)
groups <- split(panel, panel$appid)
results <- coverage <- vector("list", length(groups))
for (j in seq_along(groups)) {
  g <- groups[[j]]
  p <- rep(NA_real_, length(calendar))
  p[match(g$month, calendar)] <- g$avg_players
  title <- if (length(name_col)) as.character(g[[name_col[1]]]) else g$appid
  title <- title[!is.na(title) & nzchar(title)]
  title <- if (length(title)) title[1] else g$appid[1]
  vals <- matrix(NA_real_, length(origins), length(a), dimnames = list(NULL, names(a)))
  keep <- rep(FALSE, length(origins))
  for (i in seq_along(origins)) {
    o <- origins[i]
    history <- p[seq.int(o - W + 1L, o)]
    # Never interpolate missing months or mistake missing activity for zero players.
    if (!all(is.finite(history)) || history[1] <= 0) next
    vals[i, ] <- calculate_statistics(history)
    keep[i] <- TRUE
  }
  os <- origins[keep]
  future_idx <- os + H
  future <- rep(NA_real_, length(os))
  within <- future_idx <= length(calendar)
  future[within] <- p[future_idx[within]]
  origin_players <- p[os]
  valid_target <- is.finite(future) & origin_players > 0
  target <- rep(NA_real_, length(os))
  target[valid_target] <- future[valid_target] / origin_players[valid_target]
  results[[j]] <- data.frame(appid = rep(g$appid[1], length(os)), steam_name = rep(title, length(os)),
    window_start = calendar[os - W + 1L], forecast_origin = calendar[os], origin_players = origin_players,
    target_month = extended_calendar[future_idx], target_players_12m = future,
    target_retention_12m = target, target_log_growth_12m = log1p(future) - log1p(origin_players),
    as.data.frame(vals[keep, , drop = FALSE]), check.names = FALSE)
  coverage[[j]] <- data.frame(appid = g$appid[1], steam_name = title,
    complete_windows = sum(keep), latest_window_available = tail(keep, 1),
    labeled_retention_windows = sum(valid_target))
  if (j %% 100L == 0L) cat("Processed", j, "of", length(groups), "games\n")
}
snapshots <- do.call(rbind, results)
coverage <- do.call(rbind, coverage)
stopifnot(nrow(snapshots) > 0, !anyDuplicated(snapshots[c("appid", "forecast_origin")]))
latest <- snapshots[snapshots$forecast_origin == cutoff,
  c("appid", "steam_name", "window_start", "forecast_origin", "origin_players", names(a)), drop = FALSE]
labeled <- snapshots[is.finite(snapshots$target_retention_12m), , drop = FALSE]
stopifnot(!anyDuplicated(latest$appid), all(labeled$target_month <= cutoff),
          all(snapshots$forecast_origin < snapshots$target_month))
feature_coverage <- data.frame(category = rep(c("Persistence", "Stability / Volatility", "Revival"), c(6,4,5)),
  feature = features,
  nonmissing_latest = vapply(latest[features], function(x) sum(is.finite(x)), numeric(1)),
  availability_percent = vapply(latest[features], function(x) if (length(x)) 100 * mean(is.finite(x)) else NA_real_, numeric(1)),
  distinct_latest = vapply(latest[features], function(x) length(unique(x[is.finite(x)])), integer(1)))
summary_table <- data.frame(eligible_games = length(groups), latest_snapshot_games = nrow(latest),
  games_with_any_complete_window = length(unique(snapshots$appid)), summary_statistics = length(features),
  observation_window_months = W, historical_game_origin_rows = nrow(snapshots),
  labeled_12m_rows = nrow(labeled), labeled_games = length(unique(labeled$appid)),
  latest_test_origin_games = sum(labeled$forecast_origin == as.Date("2025-10-01")),
  latest_half_life_observed = sum(latest$half_life_observed == 1),
  latest_games_with_revival = sum(latest$revival_count > 0),
  latest_games_with_durability = sum(latest$revival_durability_count > 0))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(latest, file.path(out, "game_summary_statistics.csv"), row.names = FALSE, na = "")
write.csv(snapshots, file.path(out, "historical_factor_snapshots.csv"), row.names = FALSE, na = "")
write.csv(coverage, file.path(out, "game_window_coverage.csv"), row.names = FALSE, na = "")
write.csv(feature_coverage, file.path(out, "feature_availability.csv"), row.names = FALSE, na = "")
write.csv(summary_table, file.path(out, "longevity_statistics_summary.csv"), row.names = FALSE, na = "")
saveRDS(list(latest = latest, snapshots = snapshots, labeled = labeled, coverage = coverage,
  feature_names = features, feature_coverage = feature_coverage, window_months = W, forecast_horizon = H,
  revival_threshold = revival_threshold, cutoff = cutoff), file.path(out, "longevity_statistics_bundle.rds"))
cat("\n========================================\nLONGEVITY SUMMARY STATISTICS COMPLETED\n========================================\n")
print(summary_table, row.names = FALSE)
cat("\nFeature availability (latest window):\n")
print(feature_coverage, row.names = FALSE)
cat("\nSaved to:", out, "\nExisting models and dashboard were not modified.\n")
