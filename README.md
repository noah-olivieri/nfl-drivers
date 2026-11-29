# NFL Game Drivers

Which pre-game variables actually predict who wins an NFL game, and by how much?

This project rates every NFL team and quarterback each week from play-by-play data, turns every
game from 2010 to 2026 into a row of pre-game features, and fits regression models for point
margin and win/loss. Every model is tested the way it would be used: each season is predicted
by a model trained only on earlier seasons.

The results are written up in a Quarto report (`report.qmd`). The ratings and features also
feed my [Forecast Lab](https://github.com/noah-olivieri/forecast-lab), which scores live
predictions against prediction-market prices.

## What's in it

- Opponent-adjusted team ratings. Each week, one ridge regression on every run and pass
  play gives each team four ratings: pass offense, rush offense, pass defense and rush defense.
  Since every play has an offense and a defense, the ratings already account for who each team
  played. Older plays count less, and garbage-time plays count at a quarter weight.
- Quarterback ratings. A second regression on every dropback rates QBs individually, so a
  backup start shows up as a weaker passing game. QBs with few dropbacks are pulled toward the
  typical QB at their experience level.
- Pre-game features. Rest days, byes, short weeks, travel distance, time zones, divisional
  and primetime games, QB changes, roof, turf, temperature and wind.
- Walk-forward validation. Scored on margin RMSE, log loss, win accuracy and calibration,
  and compared with the closing spread.
- Rules fixed before results. The test for whether QB ratings earn a place in the model was
  written down before any results came in.
- Leakage tests. The tests focus on leakage: no rating, scaling step or model may use
  information from the game being predicted or anything after it.

The tuning settings for both rating systems were chosen on 2010 to 2017 only.

## Run it

Requires R 4.5.2 and [Quarto](https://quarto.org). Package versions are pinned with renv.

```bash
Rscript -e 'renv::restore()'   # once, on a fresh checkout
Rscript run.R                  # download data, fit everything -> data/cache/results.rds
quarto render report.qmd       # build report.html from those results
```

The first run downloads 21 seasons of play-by-play (about 270 MB, cached in `data/cache/`) and
tunes the rating settings, which takes a while. Later runs reuse the cache and only re-download
the current season, so rerunning weekly picks up new games.

## Tests

```bash
Rscript -e 'testthat::test_dir("tests/testthat")'
```

## Layout

| File | Job |
|---|---|
| `R/load_data.R` | Download and cache nflverse data; clean schedules and plays |
| `R/venues.R` | Travel distance, time zones, each team's home stadium |
| `R/team_strength.R` | Weekly ridge ratings, rolling baseline, rating tuning |
| `R/qb_strength.R` | Weekly QB ratings (ridge and rolling), team QB mix, QB tuning |
| `R/qb_eval.R` | QB-change subset scoring and the QB-ratings decision rule |
| `R/features.R` | One pre-game feature row per game |
| `R/models.R` | Margin and win/loss regressions |
| `R/validate.R` | Walk-forward validation, scoring, spread benchmark, calibration |
| `R/importance.R` | Ablation importance and coefficient tables |
| `R/bootstrap.R` | Paired week-block bootstrap for comparing models |
| `R/pipeline.R` | Runs everything and saves the results |
| `data/stadiums.csv` | Venue coordinates and time zones |
| `report.qmd` | The report |
| `docs/superpowers/` | Design spec and implementation plan |

## Using it from the Forecast Lab

`source("R/team_strength.R")` and `source("R/features.R")` (plus `R/load_data.R` and
`R/venues.R`, which they use) give you `compute_ridge_ratings()` and `build_features()` with no
other setup. For QB-adjusted features, also source `R/qb_strength.R` and pass
`qb = list(ratings = compute_qb_ratings(...), mix = team_qb_mix(...))` to `build_features()`.

`build_features()` also returns the forecast week's unplayed games with `margin` and `win` set to
`NA`. `fit_models()` skips them; filter on `!is.na(margin)` before fitting anything else.
`jsonlite` is listed for forecast-lab's `jobs/export_drivers.R`, which runs inside this project.
