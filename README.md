# PlayStation-Game-Genre-Market-
# PlayStation Game Genre Market Analysis

**University of Colorado Boulder · Leeds School of Business · Fall 2025**

![R](https://img.shields.io/badge/Language-R-blue) ![ANOVA](https://img.shields.io/badge/Method-ANOVA-green) ![Regression](https://img.shields.io/badge/Method-Regression-orange)

## Overview
A comprehensive market analysis of Sony PlayStation game genres to inform
investment, pricing, and publishing strategy — examining genre popularity,
pricing structures, and distribution trends using statistical modeling in R.

## Research Questions
1. Which genres are most popular and highest rated on the PlayStation platform?
2. Can genre alone justify a game's price tag?
3. How have genre release distributions shifted over time?

## Methodology & Key Findings

### Question 1 — Genre Popularity (ANOVA)
- Defined popularity as number of games released per genre combined with
  player ratings
- Cleaned and split 200+ multi-genre combinations into individual components
  for accurate genre-level counting
- ANOVA with PlayStation score as dependent variable and genre as independent
  variable across top 10 genres

| | Df | F-Value | P-Value |
|--|--|--|--|
| Genre | 10 | 13.67 | < 2e-16 *** |
| Residuals | 3,917 | — | — |

- **Action and Adventure** are the highest-rated and most released genres,
  confirming Sony's strongest investment opportunity

### Question 2 — Pricing Structures (Regression)
Log transformation applied to highest_price due to right-skewed distribution.

| Model | Adjusted R² | Verdict |
|-------|-------------|---------|
| Simple linear (genre only) | 0.10 | Genre weakly predicts price |
| Backward stepwise (all variables) | ~1.00 | Overfitted — not viable |
| 4-predictor (genre, year, publisher, platform) | 0.59 | Better but insufficient |
| Bagging (genre only) | 55% accuracy | Biased toward low-price predictions |

**Conclusion:** Genre alone cannot justify pricing. Sony must incorporate
publisher, platform, release year, and additional variables for reliable
price modeling.

### Question 3 — Distribution Trends (Time Series)
- Visualized release counts per genre across years using line graphs
- Train/test split: 2007–2021 (training) | 2022–2025 (testing)

| Genre | Trend | Insight |
|-------|-------|---------|
| Action | Steady growth | Strong ongoing investment opportunity |
| Adventure | Steady growth | Strong ongoing investment opportunity |
| RPG | Slow, stable growth | High development cost genre |
| Racing | Slow, stable growth | High development cost genre |
| Horror | Cyclical / inconsistent | Risk of market saturation |
| Unique | Cyclical / inconsistent | Risk of market saturation |

## Data Cleaning Steps
- Replaced blank cells with NA
- Removed erroneous 1970 release date entries
- Extracted year into standalone `only_year` column
- Log-transformed `highest_price` to normalize distribution
- Split multi-genre strings into individual rows for popularity analysis
- Created `price_category` (Low / High) for classification modeling
- 80/20 train/test split by year

## Data
- Source: `games_details.csv` from Kaggle
- Scope: Sony PlayStation games across multiple years
- Original records: 3,500+ | Post-cleaning: ~500 complete cases

## Strategic Recommendations for Sony
1. Continue prioritizing Action and Adventure investment for long-term
   brand loyalty and profitability
2. Use multiple predictors (publisher, platform, release year, ratings)
   when building pricing models
3. Manage saturation in Horror and Unique genres by focusing on
   exclusivity over volume

## Tech Stack
`R` `Linear Regression` `ANOVA` `Backward Stepwise Selection` `Bagging` `ggplot2`
