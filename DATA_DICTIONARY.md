# Data dictionary

All paths below are relative to the project root. `docs/data_schema.csv` lists the actual column names from the local final CSV files. This guide explains key fields and recurring column families rather than repeating thousands of monthly columns.

## Main exports (`data/expansion/`)

| File | Grain | Verified snapshot |
|---|---|---|
| `all_1000_games_joined.csv` | One row per selected AppID, including excluded/unknown titles | 1,000 rows; 1,785 columns |
| `games_wide.csv` | One row per eligible game, with monthly feature columns | 966 rows; 1,610 columns |
| `games_master.csv` | Game-level metadata, reviews and lifecycle summaries | 966 games |
| `master_panel.csv` | One row per eligible game per calendar month | 81,144 rows |
| `model_data.csv` | Eligible game-month forecasting observations | 75,613 rows |
| `quarterly_activity.csv` | Game-quarter activity and event summaries | See local export |
| `news_events.csv` | Classified official-announcement records | See local export |
| `game_reviews.csv` | Aggregated review windows per eligible AppID | See local export |

## Identification and coverage

| Field | Meaning |
|---|---|
| `appid` | Steam application identifier; treat as character key |
| `name`, `steam_name` | Historical display name and store metadata name |
| `rank` | Position in 2020 ranking by mean monthly average concurrent players |
| `month` | First day of calendar month (YYYY-MM-DD) |
| `eligible_game`, `eligibility` | Eligibility classification in all-title export |
| `metadata_collection_status`, `supplemental_collection_status` | Collection outcome indicators |
| `observed` | Whether a valid activity observation exists |
| `future_or_incomplete` | Month beyond the verified October 2026 cutoff |
| `news_month_covered` | Whether the available news history supports treating missing event counts as zero |
| `release_date` | Store-reported release date; can reflect relaunch/early-access changes |

## Activity and lifecycle

| Field | Meaning / units |
|---|---|
| `avg_players` | Monthly average concurrent players, not unique users |
| `peak_players` | Maximum concurrent players in the month |
| `gain` | Current minus prior consecutive month's average players |
| `gain_percent`, `monthly_growth` | Fractional change from prior consecutive month (0.10 = 10%) |
| `players_lag_1`, `players_lag_3`, etc. | Player activity at the indicated monthly lag |
| `rolling_players_3`, `rolling_players_6`, etc. | Mean of consecutive monthly observations in the indicated window |
| `benchmark_players`, `benchmark_retention` | January 2020 baseline and current players divided by that baseline |
| `baseline_month`, `launch_baseline_players` | First full month after recorded release (or release month if on its first day) and its activity |
| `launch_baseline_valid` | Positive observed baseline with no earlier recorded activity contradicting release timing |
| `launch_retention` | Current activity divided by valid launch baseline; 1 = 100% |
| `half_life_observed`, `half_life_months` | Whether and when observed activity first crossed at or below half of launch baseline; missing duration is not zero |
| `followup_months` | Observed follow-up duration since the launch baseline |
| `next_month_players`, `target_log_players` | Next-month outcome and its log1p transformation; targets, not predictors |

## Metadata and reviews

`primary_genre` is the first listed genre; `genre` can contain multiple genres. `is_free`, `multiplayer`, `singleplayer`, `cooperative`, `pvp`, and `early_access` are store-derived flags. `initial_price` is the undiscounted price at collection, not verified launch price; `current_price` is the snapshot price, with `currency` giving units. `dlc_count` reflects the store catalog snapshot.

Review columns use prefixes `lifetime_`, `first_30_`, `first_90_`, `first_365_` with suffixes `total_reviews`, `positive_reviews`, `negative_reviews`, and `positive_ratio`. Ratios are fractions from zero to one. `early_review_count` and `early_positive_ratio` refer to the first 90-day window. `model_early_review_count` and `model_early_positive_ratio` gate that information by forecast-date availability. Missing review counts and undefined ratios are not equivalent to zero reviews or zero positivity.

## News and update features

| Field | Meaning |
|---|---|
| `patch_count`, `major_update_count`, `general_update_count`, `version_update_count` | Monthly classified announcement counts for each update type |
| `dlc_count_month` | Monthly classified DLC/expansion announcements |
| `reported_dlc_releases` | Subset classified as reported releases |
| `promotion_count`, `roadmap_count`, `planned_update_count` | Monthly promotion, roadmap and planned-update counts |
| `total_updates` | Sum of patch, major, general and version update counts (excludes DLC) |
| `total_announcements` | Monthly classified announcement volume |
| `rolling_updates_3` | Rolling update activity over three months |
| `update_growth_difference` | Observed next-month growth contrast between update and no-update months; association only |

## Wide columns, missingness and evaluation

Columns ending in `_YYYY_MM` identify the relevant calendar month, for example `avg_players_2020_01`. Empty CSV fields or `NA` represent unavailable/not applicable values, not zero. Explicit zero activity or covered zero event counts remain zero. The monthly panel retains calendar rows even when activity is unavailable. Model errors are log-scale MAE/RMSE for activity forecasts and absolute retention-ratio MAE for launch benchmarks; these are different units and should not be compared directly. Financial quantities are scenario inputs/outputs in USD, with fractions for rates in the underlying simulator.
