# Longevity Factors and PCA

The final research extension investigates whether historical
game behavior improves 12-month player retention predictions.

## Methodology

- Calculated 15 game-level summary statistics.
- Used 24-month historical observation windows.
- Selected 12 fully available statistics for PCA.
- Applied Spearman correlation and hierarchical clustering.
- Extracted the first principal component from each cluster.
- Fitted preprocessing and PCA using training-period data.

## General Factors

| Factor | Variance Explained |
|---|---:|
| Player Persistence | 52.67% |
| Growth Momentum | 75.89% |
| Volatility and Revival | 63.12% |

## Predictive Results

| Model | Log MAE |
|---|---:|
| Random Forest Updates + PCA | 0.25046 |
| Random Forest Updates (direct 12m) | 0.25831 |
| Persistence | 0.27483 |
| Random Forest PCA Only | 0.28073 |

Adding PCA factors reduced log MAE by 3.04%.
The paired game-block bootstrap 95% interval was 2.09%-3.95%.
Volatility and Revival had the highest permutation importance.

Evaluation used 9,538 held-out observations across 956 games.
Results demonstrate predictive usefulness, not causation.
The bootstrap interval is conditional on the tested calendar months.

## Reproduction

Run the following scripts in order from the project root:

1. build_longevity_statistics.R
2. cluster_longevity_factors.R
3. test_longevity_predictors.R

Outputs are saved in data/expansion/longevity_factors/.
The results are available in the Longevity Factors dashboard tab.
