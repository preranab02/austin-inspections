# Austin Restaurant Health Inspection Scores (2025)

An R Shiny app with two parts:

1. **Explore the data** - pick one or two variables, filter by score, ZIP code and season, and see the graph and summary statistics update (Project 1).
2. **Predict low scores** - a predictive model that estimates whether an inspection scores below 90, using ZIP code, season and inspection type (Project 2).

Data: [Food Establishment Inspection Scores](https://data.austintexas.gov/Health-and-Community-Services/Food-Establishment-Inspection-Scores/ecmv-9xxi/data_preview), Austin Public Health, City of Austin Open Data Portal (downloaded Dec 17, 2026).

## Files

| File | What it does |
|---|---|
| `app.R` | The Shiny app (both tabs) |
| `austin_model.R` | Builds and evaluates the models, writes `model_results.rds` |
| `model_results.rds` | Saved results the app reads (re-create by running `austin_model.R`) |
| `Food_Establishment_Inspection_Scores_20261217.csv` | Raw data |
| `www/` | Put `austin_food.jpg` here (the photo used on the Explore tab) |

## Run it

```r
install.packages(c("shiny", "bslib", "tidyverse", "lubridate", "ranger"))

source("austin_model.R")   # optional: re-train; takes under a minute
shiny::runApp()            # start the app
```

## The model

- **Outcome:** inspection score below 90 (anything that is not Green). About 34% of 2025 inspections.
- **Predictors:** ZIP code, season (from the inspection month), inspection type. ZIP codes and types under 1% of inspections are pooled into "Other".
- **Baseline:** predicts the overall low-score rate for every inspection.
- **Models:** baseline, logistic regression, random forest.
- **Validation:** 10-fold cross-validation, with folds assigned by restaurant so a restaurant never appears in both training and validation data. 20% of restaurants are held out as a final test set that is used once.

### Results

| Model | CV AUC | Test AUC |
|---|---|---|
| Baseline | 0.500 | 0.500 |
| Logistic regression | 0.604 | 0.563 |
| Random forest | 0.599 | 0.551 |

Both models beat the baseline on AUC, but only modestly, and accuracy (about 66%) is no better than always guessing "not low". ZIP code carries most of the signal (for example, 78702 and 78745 have the highest odds of a low score).

### Limitations

- Almost all 2025 inspections (99.4%) are routine, so inspection type adds very little.
- Only one year of data, and no restaurant history (such as a previous score), which is likely the strongest predictor.
- The model describes patterns across inspections. It says nothing about any individual restaurant.
