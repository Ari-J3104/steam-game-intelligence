# Steam Game Intelligence

**Predicting Commercial Success and Optimizing Post-Launch Strategy**

An R and Quarto/Shiny research project exploring Steam concurrent-player activity, game longevity, update patterns and assumption-based commercial scenarios. The final dashboard is an interactive local application, not a static GitHub Pages site.

## Research scope and results

The cohort is the top 1,000 Steam titles ranked by observed mean monthly concurrent players in 2020 (at least three observed months). Of these, 966 games passed the metadata/software eligibility rules; 29 software titles were excluded and five titles had unavailable metadata. Historical archive observations run through September 2025; supplemental collection extends to October 2026. The analytical calendar runs January 2020–December 2026, with later or unavailable observations marked missing.

| Final snapshot | Count |
|---|---:|
| Selected titles | 1,000 |
| Eligible games | 966 |
| Observed player-months | 78,751 |
| Modeling rows | 75,613 |
| Raw news records | 150,195 |
| Valid review windows | 3,810 of 3,840 |
| Complete first-year launch trajectories | 382 |
| Historical forecast evaluations | 378,546 |

The one-month temporal winner was Random Forest – Reviews (9.16% MAE improvement over persistence). Random Forest – Updates won the combined holdout (5.78%) and the multi-horizon selection (10.0% average improvement over persistence at 1, 3, 6 and 12 months; mean log MAE 0.203). The matched launch benchmark achieved retention MAE 0.687 at six months and 0.788 at twelve months, compared with 0.972 and 1.07 for persistence. These are evaluation results, not guarantees.

## Methods

- Join monthly activity, metadata, historical news and review windows by Steam AppID; preserve missing coverage.
- Engineer log growth, lags, rolling means, seasonality, update counts and available early review features.
- Compare persistence, recent/damped trend, ordinary least squares and 500-tree random forests using activity, update and review feature sets.
- Train on earlier outcomes and evaluate temporal, game and combined holdouts. Recursively forecast 1–12 months and compare against historical outcomes. Empirical error bands summarize backtest residuals; they are not guaranteed prediction intervals.
- Estimate launch retention using median normalized trajectories of comparable games and leave-one-game-out validation.
- Explore financial scenarios with user-supplied sales, price, advertising conversion, cost and fee assumptions; concurrent players are not directly converted to sales.

## Quick start: run the verified snapshot

Install [R](https://cran.r-project.org/) and [Quarto](https://quarto.org/). In R, from the repository root:

```r
install.packages(c("tidyverse", "lubridate", "httr2", "rvest", "jsonlite", "ranger", "fixest", "shiny", "plotly", "DT", "rmarkdown", "knitr"))
```

The code repository does **not** contain the large datasets, cached API responses or trained RDS bundles. Obtain an authorized copy of the original `data/expansion/` snapshot from the project author, retaining its folder structure. At minimum the dashboard loads:

```text
data/expansion/
  master_panel.rds
  games_master.rds
  quarterly_activity.rds
  eda/eda_bundle.rds
  models/model_bundle.rds
  forecasts/forecast_bundle.rds
  simulator/simulator_bundle.rds
  all_1000_games_joined.csv
  games_wide.csv
  master_panel.csv
```

The CSV files support dashboard downloads. From a terminal in the repository root:

```bash
quarto preview steam_dashboard_expanded.qmd
```

Or in RStudio: `system("quarto preview steam_dashboard_expanded.qmd")`.

## Rebuild workflow

The following is the intended order for a fresh collection. The original R Markdown records the development process (including superseded experiments); do not knit it end-to-end as the production build. The separate archive-preparation script extracts its original cleaning/cohort selection stages. Download the original `steamcharts.csv` from the Kaggle archive into `data/` first. A newly downloaded archive or live API responses may differ from the verified snapshot.

```r
source("prepare_historical_archive.R")
# Repeat each collector until its reported unattempted count is zero,
# or stop when the service pauses or unavailable records remain.
source("resume_steam_activity.R")
source("resume_steam_metadata.R")
source("resume_steam_news.R")
source("resume_steam_reviews.R")
# After collection is finished:
source("build_expanded_dataset.R")
source("train_expanded_models.R")
source("forecast_expanded_models_fixed.R")
source("build_expanded_simulator.R")
```

Collectors use local caches and should be run sequentially, respecting server limits. The verified expanded snapshot uses fixed October 2026 cutoff and cohort-specific validation assertions. A fresh rebuild from changed sources may require updating assertions after independently checking cohort membership, coverage and results. The fresh-clone workflow has not been independently tested; exact reproducibility requires the original inputs and environment. See `docs/package_versions.csv` for the local recorded package versions (not a lockfile).

## Data sources

- [Steam monthly average players archive (Kaggle)](https://www.kaggle.com/datasets/lunthu/steam-monthly-average-players)
- [SteamCharts](https://steamcharts.com/) — supplemental activity
- [Steam Store](https://store.steampowered.com/) — application metadata
- [Steam Web API](https://api.steampowered.com/) — news and reviews

Raw third-party data are not redistributed in this repository. Obtain data from the original providers subject to their terms and permissions. See [the data dictionary](DATA_DICTIONARY.md) and the locally generated schema inventory in `docs/data_schema.csv`.

## Limitations

The 2020 popularity-selected cohort is not representative of all Steam releases and may have selection/survivorship effects. Metadata and review snapshots can reflect later changes; historical timing controls do not eliminate every potential leakage source. News classifications are announcement proxies rather than independently verified release events, and update associations are not causal estimates. Some game/month records are unavailable, half-life can be right-censored, and launch benchmarks require valid observed initial-month data. The financial module is a scenario calculator, not a trained revenue or profit prediction model. The dashboard runs locally and requires a Shiny-capable R environment.

## Final Research Extension: Longevity Factors

The final dashboard contains ten interactive pages.

- 1,000 selected Steam titles
- 966 eligible games
- 75,613 modeling observations
- 378,546 historical forecast evaluations
- 382 complete launch trajectories
- 15 longevity summary statistics
- Three PCA-based longevity factors
- 3.04% improvement in direct 12-month forecasting MAE

The dashboard also includes interactive historical
predicted-versus-actual retention comparisons.

See [Longevity Factors](docs/longevity_factors.md)
for methodology and validation results.
