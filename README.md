# Bias, Persistence, and Efficiency in IMF Growth Forecasts for Small Open Economies

Evidence from Mexico, Norway, and Poland, 1990–2022.

## Overview

The IMF's *World Economic Outlook* (WEO) is one of the most widely referenced forecasts in global economics, but small open economies are structurally more exposed to the consequences of getting it wrong. This project tests three properties of a well-behaved forecast — bias, serial correlation, and efficiency — against WEO current-year and one-year-ahead GDP growth projections for three structurally different small open economies:

- **Mexico**: large developing economy, tightly linked to a dominant trading partner
- **Norway**: resource-rich but import-dependent on capital and technology
- **Poland**: post-transition economy with substantial outward financial investment

## Key Findings

- One-year-ahead forecasts are broadly **unbiased** for all three countries, and forecast errors show **no serial correlation** at either horizon.
- Accuracy **deteriorates sharply at the two-year horizon** across the board — the two-year Mincer–Zarnowitz relationship is much weaker and more dispersed than the one-year relationship.
- **Mexico is the only case with an efficiency failure**: its one-year-ahead errors are significantly correlated with the IMF's own contemporaneous world growth forecast, meaning the IMF didn't fully use information it already had. Norway and Poland show no such pattern.
- The specific way forecasts fail (bias vs. instability vs. inefficiency) differs by country — there isn't one uniform "small open economy" forecast problem.

## Files

- `IMF WEO Growth Forecasts for Small Open Economies.pdf` the full write-up
- `IMF_WEO_Forecast_Analysis.R` the analysis: data loading, all regressions (bias, serial correlation, efficiency), and all figures

## Data

This repo doesn't include the raw source files. The script pulls from:

- IMF WEO historical forecast database
- World Bank real GDP, constant LCU (`NY.GDP.MKTP.KN`)

## Tools Used

R (readxl, dplyr, xts, forecast, ggplot2, sandwich, lmtest) for data processing, regression, and plotting; LaTeX for the write-up.
