# Big Picture

An R Shiny project on PCA-based image retrieval and monthly parcel demand in Seoul.

- **PCA:** shoe image search and evaluation
- **Data 1:** parcel demand exploration and forecast model comparison
- **Data 2:** night-light imagery, PCA and forecast evaluation
- **Staff Allocation:** monthly deployment recommendations and historical backtesting
- **Data & Methods:** data sources and preprocessing

## Run

Keep the original datasets and precomputed RDS files in `data/`. In RStudio, open the project folder and run:

```r
shiny::runApp()
```

Install any missing packages required by the modules first. Forecasts and evaluations are loaded from saved results; the dashboard does not retrain the models. The January 2024 plan is an archived forecast, not a live prediction.
