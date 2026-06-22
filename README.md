# Next-Day Temperature Prediction: PCA & Principal Component Regression

Predicts next-day maximum temperature from weather features using dimensionality reduction and Principal Component Regression — a university data science project.

## Pipeline
1. **EDA** — Pearson correlation matrix, scatterplots of each predictor vs next-day max temp
2. **PCA**
   - Kaiser's rule scree plot to select number of components
   - Permutation test for statistical significance of components
   - Bootstrap confidence interval (1000 resamples) for variance explained by PC1
   - Biplots for PC1/PC2 and PC2/PC3
3. **Principal Component Regression (PCR)** — fitted with 3 components (chosen via PCA diagnostics)
4. **Benchmark: OLS** — full multiple linear regression on raw features
5. **Sensitivity Analysis** — RMSE comparison across 2, 3, and 4 components
6. **Group-wise Error Analysis** — RMSE by temperature decile (coldest to hottest)

## Key Finding
PCR with 3 components outperforms OLS on the held-out test set (chronological 80/20 split), demonstrating the value of dimensionality reduction for correlated weather features.

## Tech Stack
- R
- `pls` · `boot` · `corrplot` · `ggplot2` · `patchwork` · `tidyverse`

## Data
Weather dataset with daily meteorological features — not included. Place your CSV in the working directory and update the filename in the script.
