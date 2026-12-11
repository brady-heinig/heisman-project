# Heisman Watch Project

Heisman Watch forecasts weekly Heisman Trophy vote shares using college football box scores, team context, historical voting results, and betting odds. The Shiny dashboard lets users explore candidate rankings, compare forecasts with and without odds, and follow the race across weeks.

## Models

The project compares four approaches, each fit with stats only and with stats plus betting odds.

- **Position-aware generalized additive model** uses natural splines and ridge regularization to model nonlinear effects and position-specific production.
- **XGBoost ranker** learns to rank candidates within each season-week and calibrates its scores to projected vote shares.
- **Bayesian hierarchical softmax** uses partially pooled position effects and a Laplace approximation to estimate vote shares.
- **Ensemble** averages the vote-share forecasts from the generalized additive model and the XGBoost ranker.

Each historical season is held out in turn for evaluation. The modeling notebook reports winner accuracy, top-four recall, cross-entropy, and vote-share error.

Link to Presentation: https://www.loom.com/share/43283c9dae1946be911fc9fa51c2fbfb


## Project files

| Path | Contents |
|---|---|
| `heisman_collect.qmd` | Collects game stats, schedules, polls, odds, and voting data. |
| `heisman_watch.qmd` | Builds weekly features, fits and evaluates the models, and exports projections. |
| `heisman_app_data.qmd` | Converts modeling outputs into the Parquet tables used by Shiny. |
| `data/heisman_collection.rds` | Collected input snapshot for rerunning the analysis without another data pull. |
| `data/heisman_dashboard_inputs.rds`, `data/heisman_vote_projections.parquet` | Intermediate outputs for rebuilding the app tables. |
| `heisman_voting_results.xlsx`, `heisman_odds_long_new.csv` | Historical voting results and the odds input named in the collection notebook. |
| `app/app.R` | Shiny dashboard code. |
| `app/data/` | `app_games.parquet` for player stats, `app_vote_shares.parquet` for forecasts, and `app_team_games.parquet` for team records. |

## Run the dashboard

From the project root, install any missing packages and launch the app. The included Parquet files are ready to use.

```r
install.packages(c("shiny", "bslib", "dplyr", "arrow", "reactable", "plotly", "htmltools"))
shiny::runApp("app")
```

To reproduce the analysis from the saved snapshot, render `heisman_watch.qmd` followed by `heisman_app_data.qmd`.
