# Model diagnosis, 2026-11 (sections 1 and 2)

Branch `analysis/diagnosis-2026-11`, created from `9aa3b11` (master). forecast-lab was used read-only.
Every number below comes from a script in `analysis/` and its CSV in `analysis/output/`. Reproduce all of them with `FL_DIR=<forecast-lab checkout at be84e38> bash analysis/run_all.sh` (about 2 minutes).

## Main diagnosis

The model's main weakness is a steady gap to the closing line: on 2,227 walk-forward games from 2018 to 2025, `full_qb` scores a Brier of 0.2200 against 0.2101 for the devigged closing moneyline (gap +0.0099, 95% CI +0.0065 to +0.0133), and the gap shows up whether or not a QB changed. QB ratings help the non-market model (`full` → `full_qb` −0.0019, CI −0.0034 to −0.0004, better in all 8 seasons) but add nothing once the closing spread is in (`market` → `market_qb` +0.0001, CI −0.0003 to +0.0005), and because the backtest uses actual starters, that gain is an upper bound. Two calibration faults were knowable before kickoff: the model overrates home teams (+1.8 points pooled, +6.4 in 2020) and favorites (−2.1 points), and the overconfidence sits in QB-change games, where it docks backups harder than the market does. Your early-November live figures reproduce for Elo (0.233) and Kalshi (0.218) on 57 games, but Polymarket's 0.208 covered only 53 of them (it has no Rams quotes), and on those 53 Kalshi and Polymarket are tied at 0.209 and 0.208. At 96 matched games Elo trails the market by +0.015, the same size as its historical gap to the closing line (+0.014), with a CI that still includes zero.

## How predictions are made, timed and scored

- Variants, as implemented (`R/models.R:7-14`, `R/features.R:5-13`):
  - `base`: home flag only.
  - `full`: 22 features. These are 4 opponent-adjusted rating differences; 10 situational features (home, rest, byes, short weeks, travel, time zones, division, primetime); 4 QB flags (starter changed or backup started, per side); and 4 environment features (dome, temperature, wind, turf).
  - `full_qb`: `full` plus `qb_adj_diff`, the starter's rating minus the team's QB mix, home minus away.
  - `market`: `full` plus the closing spread.
  - `market_qb`: `full_qb` plus the closing spread.
  - Also run: `full_rolling`, `full_qb_rolling`, and `spread_only` (spread as the margin, with `win ~ spread` fit on prior seasons; `R/validate.R:17-27`).
  - Each variant is a linear model for margin and a quasibinomial GLM for the win, with ties as 0.5 (`R/models.R:31-45`).
- Held-out game: walk-forward by season. Season Y is predicted by a model fit on 2010 to Y−1 (`R/validate.R:4-13`). Test seasons are 2018-2026 (`R/pipeline.R:10`), and the QB verdict uses 2018-2025, with 2026 as a live check (`R/pipeline.R:11`). Coefficients are frozen for the whole test season, but the ratings update weekly.
- Cutoff: team and QB ratings for a week use plays dated strictly before that week's earliest game (`R/team_strength.R:9-14,42`). Backtest predictions carry no timestamp. The reconstructed cutoff is that date, on average 2.5 days before kickoff (`analysis/output/misses_staleness.csv`). Rating parameters were tuned on 2010-2017 (`R/pipeline.R:29,39`).
- Inputs that are only known at or after kickoff: the closing spread (`spread_line`), the actual starters (`home_qb_id` and `away_qb_id` on completed games), and the recorded game-day weather.
- Scoring (`R/validate.R:29-44`): ties count as y = 0.5 in Brier and log loss and are left out of accuracy. Probabilities are clipped to [1e-6, 1−1e-6] for log loss. The 2018-2025 sample has 8 ties.
- Regular season and playoffs are pooled in training and scoring. There are only 100 playoff games in 2018-2025, too few to separate (`analysis/output/tableA_by_gametype.csv`). On them `full_qb` scores 0.218 and the closing moneyline 0.213. In the regular season it is 0.220 against 0.210.
- Input file: `data/cache/results.rds`, created 2026-10-20 11:30 at `9aa3b11` with a clean tree. It holds all of 2018-2025 plus 2026 weeks 1-6. I did not rerun `run.R`, because the backtest doesn't need it.

## Table A: historical walk-forward (nfl-drivers), 2018-2025

`Rscript analysis/01_backtest_tables.R` → `analysis/output/tableA_2018_2025.csv`. Every game is held out and every model is scored on the same 2,227 games, so nothing is dropped. The closing moneyline and spread come from nflverse's schedule file, which doesn't record the time or the book. Treat them as closing prices: a separate benchmark, not a pre-game snapshot.

| Model | Games | Margin MAE | Brier | Log loss | Cutoff / information used |
|---|---|---|---|---|---|
| closing moneyline (devigged) | 2,227 | 9.84* | 0.2101 | 0.6095 | closing price (time and book not recorded) |
| closing spread (`spread_only`) | 2,227 | 9.83 | 0.2100 | 0.6091 | closing spread; logistic fit on prior seasons |
| market | 2,227 | 9.89 | 0.2114 | 0.6119 | full + closing spread |
| market_qb | 2,227 | 9.90 | 0.2115 | 0.6121 | full_qb + closing spread |
| full_qb | 2,227 | 10.20 | 0.2200 | 0.6318 | ratings before the week's first game; actual starter; recorded weather |
| full | 2,227 | 10.25 | 0.2219 | 0.6360 | same, without the QB gap |
| full_qb_rolling | 2,227 | 10.24 | 0.2210 | 0.6339 | rolling QB ratings |
| full_rolling | 2,227 | 10.30 | 0.2248 | 0.6413 | 8-game rolling EPA |
| base | 2,227 | 11.02 | 0.2481 | 0.6911 | home flag; fit on prior seasons |
| prior-games baseline | 2,227 | 11.02 | 0.2476 | 0.6902 | home-win rate and mean home margin over all 2010+ games before the game date |

The market's implied win probability carries the same information as the spread: closing moneyline minus closing spread is −0.0001 Brier (CI −0.0009 to +0.0007). The spread has to be turned into a probability (here, a logistic fit on prior seasons), while the moneyline already is one after devigging. A moneyline gives no margin directly. \*The 9.84 in Table A is the margin it implies when that same prior-season logistic is inverted, so it is derived, not quoted; the closing spread's 9.83 is the directly quoted margin. In this sample the conversion costs nothing either way.

Elo and QB-001 have comparable historical predictions only for 2006-2023, from forecast-lab's run `qb001-backup-flag-v1/games.jsonl`. forecast-lab's 2024-2025 holdout is unopened and I didn't replay it. Before using the file, I checked that it reproduces the QB-001 report's 2015-2023 Brier (0.223733 and 0.222079). Common sample, 2018-2023: 1,657 of 1,657 games, none dropped (`tableA_common_2018_2023.csv`).

| Model, 2018-2023 | Brier | Log loss |
|---|---|---|
| closing moneyline | 0.2116 | 0.6132 |
| market_qb | 0.2129 | 0.6158 |
| full_qb | 0.2211 | 0.6344 |
| full | 0.2229 | 0.6385 |
| QB-001 | 0.2236 | 0.6407 |
| Elo | 0.2256 | 0.6454 |
| base | 0.2473 | 0.6899 |

Elo and QB-001 also use the actual starter (QB-001's flag), so they are starter-known too.

### Paired comparisons

Paired season-week block bootstrap, 2,000 draws, seed 1. It uses the same draw matrix as `R/bootstrap.R`, extended to Brier and MAE, and reproduces the repo's saved `full_ridge`→`full_qb_ridge` RMSE interval exactly. Differences are B minus A, so negative means B is better (`paired_overall.csv`, `paired_by_season.csv`, `paired_by_weekband.csv`, `paired_by_qbchange.csv`).

| A → B | Games | Δ Brier (95% CI) | Δ log loss (95% CI) | Δ MAE (95% CI) |
|---|---|---|---|---|
| full → full_qb | 2,227 | −0.0019 (−0.0034, −0.0004) | −0.0042 (−0.0077, −0.0008) | −0.050 (−0.098, +0.002) |
| market → market_qb | 2,227 | +0.0001 (−0.0003, +0.0005) | +0.0002 (−0.0008, +0.0011) | +0.011 (−0.004, +0.028) |
| Elo → QB-001 (2018-23) | 1,657 | −0.0020 (−0.0037, −0.0004) | −0.0047 (−0.0086, −0.0008) | n/a |
| QB-001 → full_qb (2018-23) | 1,657 | −0.0025 (−0.0063, +0.0015) | −0.0062 (−0.0151, +0.0030) | n/a |
| closing moneyline → full_qb | 2,227 | +0.0099 (+0.0065, +0.0133) | +0.0223 (+0.0144, +0.0299) | +0.361 (+0.254, +0.471)* |
| closing moneyline → QB-001 (2018-23) | 1,657 | +0.0120 (+0.0081, +0.0158) | +0.0274 (+0.0186, +0.0363) | n/a |
| closing spread → market | 2,227 | +0.0014 (−0.0002, +0.0029) | +0.0028 (−0.0007, +0.0063) | +0.063 (+0.008, +0.113) |
| base → full | 2,227 | −0.0262 (−0.0328, −0.0197) | −0.0551 (−0.0696, −0.0408) | −0.778 (−0.985, −0.582) |
| prior-games → base | 2,227 | +0.0005 (−0.0005, +0.0014) | +0.0009 (−0.0010, +0.0029) | +0.002 (−0.024, +0.028) |

- full vs full_qb: `full_qb` has lower Brier in 8 of 8 seasons and lower log loss in 8 of 8, but lower MAE in only 5 of 8. Only 2019 has a single-season CI that excludes zero. The gain comes from QB-change games: −0.0037 (CI −0.0072, −0.0004) on 950 games, against −0.0006 (CI −0.0017, +0.0005) on 1,277 others. By part of the season it is largest in weeks 14-18 (−0.0044, CI −0.0075, −0.0011) and roughly zero in weeks 5-9 (+0.0001). Confidence: the pooled effect is real but small, about a sixth of `full`'s 0.0118 gap to the moneyline (0.2219 against 0.2101). It is also measured with actual starters, so in live use it can only be smaller or the same.
- market vs market_qb: no effect. `market_qb` is worse on Brier in 7 of 8 seasons by tiny amounts, and no subset (QB-change, backup start, any part of the season) has a CI away from zero. The closing spread already prices the starter.
- Elo vs QB-001 shows the same pattern: the gain is all in QB-change games (−0.0050) and none in the others (+0.0001). It is better in 5 of 6 seasons.
- Gap to the market by QB situation (closing moneyline → full_qb, same games): +0.0124 (CI +0.0072, +0.0176) in QB-change games and +0.0080 (CI +0.0035, +0.0123) in the rest. For `full` the gaps are +0.0161 and +0.0086. QB ratings cut the QB-change gap from 0.0161 to 0.0124 (by 23%). The model still trails by 0.008 when both usual starters play.
- Error overlap: `full_qb`'s margin errors correlate 0.973 with the closing spread's. The mean squared error is 171.8 for the model and 162.6 for the spread, and the mean squared model-minus-spread disagreement is 9.2 (`error_decomposition.csv`). Most of the error is game noise that the market can't predict either. The model's extra error is in its disagreements with the market.

## Calibration

`Rscript analysis/02_calibration.R` → `calibration_bins_home.csv`, `calibration_bins_favourite.csv`, `calibration_slopes.csv`, `home_bias_by_season.csv`, `scores_by_qb_subset.csv`. CIs come from a season-week block bootstrap (1,000 draws).

Favorite-folded bins, `full_qb`, 2018-2025. "Gap" is the favorite's actual win rate minus its predicted rate:

| P(favorite) | full_qb games | Predicted | Actual | Gap | Closing moneyline: games, gap |
|---|---|---|---|---|---|
| 0.5-0.6 | 774 | 0.549 | 0.525 | −0.024 | 703, −0.005 |
| 0.6-0.7 | 695 | 0.649 | 0.637 | −0.012 | 730, −0.025 |
| 0.7-0.8 | 499 | 0.745 | 0.720 | −0.025 | 571, +0.023 |
| 0.8-0.9 | 228 | 0.838 | 0.811 | −0.027 | 207, +0.006 |
| 0.9-1.0 | 31 | 0.917 | 0.903 | −0.014 | 16, +0.024 |

One standard error per bin is about 0.02 (0.07 in the top bin), so no single bin is conclusive. The pattern across bins is: all five negative for `full_qb`, mixed for the market.

| Model | Favorite gap (95% CI) | Slope (95% CI) | Slope, QB-change games | Mean P(home) − actual home-win rate |
|---|---|---|---|---|
| closing moneyline | −0.003 (−0.022, +0.015) | 1.06 (0.94, 1.18) | 1.05 | +0.009 |
| market_qb | −0.014 (−0.031, +0.005) | 0.95 (0.84, 1.06) | 0.91 | +0.003 |
| full_qb | −0.021 (−0.040, −0.0005) | 0.90 (0.79, 1.03) | 0.82 (0.68, 0.98) | +0.018 |
| full | −0.026 (−0.045, −0.007) | 0.90 (0.79, 1.03) | 0.79 (0.65, 0.95) | +0.018 |
| QB-001 (2018-23) | −0.030 (−0.049, −0.010) | 0.87 (0.74, 1.01) | 0.82 | +0.040 |
| Elo (2018-23) | −0.035 (−0.056, −0.013) | 0.88 (0.74, 1.03) | 0.83 | +0.042 |

- Favorites: the overconfidence is persistent for `full`/`full_qb` (every `full_qb` bin is negative) and for Elo and QB-001. The market shows none.
- It sits in QB-change games: `full_qb`'s slope is 0.82 there (CI excludes 1) and 1.00 in the other games.
- Home bias: `full_qb` predicts a 56.2% home-win rate against an actual 54.4%. The bias was worst in 2020, the season without fans: +6.4 points, while `market_qb` was +3.2. Coefficients are fit on prior seasons and frozen within the season, so a shift in home advantage can't show up until the next season. Elo and QB-001 overrate home teams by 4 points pooled over 2018-2023: in 5 of 6 seasons, by up to +8 in 2020, and by −1 in 2018. That suggests the default 538 home-field value is too large for this period. The home bias and the favorite gap overlap, since home favorites are common. I didn't separate them.
- Backup starts (`calibration_slopes.csv`, `scores_by_qb_subset.csv`): when the favorite's QB is a backup (237-313 games, depending on which side each model favors), every model, the market included, is overconfident: the favorite gap is −0.06 to −0.08 for the market-based series and −0.05 to −0.12 for the others, with slopes of 0.3-0.7 and wide CIs. That bias is shared, not model-specific, and the sample is too small for more. When the underdog's QB is a backup, `full_qb` scores 0.202 against the moneyline's 0.182. That is the largest subset gap, but the subsets are defined by each model's own favorite, so they aren't the same games. The paired QB-change comparison above is the clean version.

## Table B: live Forecast Lab (forecast-lab `main` at be84e38, 2026-11-29T16:17Z)

`FL_DIR=… Rscript analysis/03_live.R` → `tableB_*.csv`, `live_*.csv`. Settled results come from `results/2026/*.csv`. These are live forecasts, kept separate from the backtest, and well short of the 1,000-game bar.

What was logged:
- forecast-lab logs `elo`, `home_rate` and Kalshi and Polymarket mids at T-24h (`forecasts/`).
- QB-001 has no live forecasts. It's a backtest-only variant on the `research-foundation` branch, so it can't appear in Table B.
- nfl-drivers `full_qb_ridge` *was* logged before kickoff, in `drivers_snapshots/` (T-3h "main" snapshots with same-moment Kalshi and Polymarket quotes). I applied the existing counting rule unchanged (forecast-lab DECISIONS.md 2026-10-19; week 6 same-day). Where a game had more than one qualifying snapshot, the earliest counts, per the base spec. For "on main before kickoff" I used the commit time of the commit that added the file. GitHub's push receipt time isn't in the repo, so this is a lower bound. 81 games have a counting snapshot and 75 are settled. No t24 or t48 drivers timing records exist at this commit.
- Eligible settled games: 103. Every one has an Elo forecast, so 0 were MISSED.

T-24h, matched games (Elo, Kalshi and Polymarket all present): 96 games, 1 tie.

| Series | Games | Brier | Log loss | Logged timing |
|---|---|---|---|---|
| Kalshi mid | 96 | 0.2004 | 0.5913 | same snapshot as the forecast; median 24.0h before kickoff; quote at most 2.7 min old |
| Polymarket mid | 96 | 0.2000 | 0.5907 | same |
| Elo | 96 | 0.2157 | 0.6196 | created_ts in [K−24h, K−21h) |
| home rate | 96 | 0.2514 | 0.7011 | same |

Elo minus Kalshi: +0.0153 (CI −0.0036, +0.0323). Elo minus Polymarket: +0.0156 (CI −0.0030, +0.0327). These use an NFL-week block bootstrap with 5,000 draws. Seven settled games have no Polymarket T-24h row, and all seven are Rams (LA) games: `2026_05_BUF_LA`, `2026_06_ARI_LA`, `2026_07_LA_LV`, `2026_08_LAC_LA`, `2026_09_LA_WAS`, `2026_10_LA_ARI`, `2026_12_GB_LA`. That looks like a market-mapping gap in the T-24h job. The drivers snapshots do have Polymarket quotes for LA games.

T-3h, nfl-drivers (matched): 75 games, 0 ties.

| Series | Games | Brier | Log loss | Logged timing |
|---|---|---|---|---|
| Kalshi mid | 75 | 0.1837 | 0.5490 | same snapshot; median 1.7h before kickoff |
| Polymarket mid | 75 | 0.1839 | 0.5497 | same |
| nfl-drivers full_qb | 75 | 0.1989 | 0.5835 | snapshot created_ts, commit before kickoff |

nfl-drivers minus Kalshi: +0.0152 (CI −0.0102, +0.0361). On the 70 games in both samples (`tableB_overlap.csv`), Elo at T-24h (0.2062) and nfl-drivers at T-3h (0.2068) are tied, and the market sharpens from 0.192 at T-24h to 0.189 at T-3h. The backtest sees the same gap at closing: +0.0099 for `full_qb` and +0.014 for Elo.

Checking the early-November figures (`live_verify_57.csv`). Taking the first 57 settled games by kickoff (through `2026_09_JAX_BAL`, Thursday 2026-11-05):

| Sample | Elo | Kalshi | Polymarket |
|---|---|---|---|
| Each series on its own games | 0.2327 (57 games) | 0.2183 (57) | 0.2080 (53) |
| The 53 games with a Polymarket quote | 0.2281 | 0.2088 | 0.2080 |

Elo 0.233 and Kalshi 0.218 reproduce. Polymarket's 0.208 is on 4 fewer games (the LA games), so "Polymarket beat Kalshi" was a sample difference. On the same games they're tied. On matched games, the Elo-minus-Kalshi gap has moved between +0.015 and +0.024 since then (`live_settled_by_date_scan.csv`, and 96 games now).

## Section 2: the biggest misses

`Rscript analysis/04_misses.R` → `misses_margin_top10.csv`, `misses_confident_wrong.csv`, `misses_pbp_breakdown.csv`, `misses_staleness.csv`. The model is `full_qb`, 2018-2025. Backtest forecasts have no logged timestamp, so "cutoff" is the reconstructed rating cutoff. "Market" is nflverse's closing line, with no time recorded.

### Top 10 absolute margin errors

| Game | Kickoff (ET) | Cutoff | Starters (away @ home; B = flagged backup) | Model margin / P(home) | Spread / ML P(home) | Result | Margin while decided* |
|---|---|---|---|---|---|---|---|
| 2020_13_NE_LAC | 12-06 16:25 | 12-06 | Newton @ Herbert | +5.3 / 0.70 | +2.5 / 0.55 | −45 | −17 |
| 2019_01_BAL_MIA | 09-08 13:00 | 09-05 | Jackson @ Fitzpatrick (B) | −4.0 / 0.36 | −7.0 / 0.27 | −49 | −21 |
| 2021_01_GB_NO | 09-12 16:25 | 09-09 | Rodgers @ Winston (B) | −7.8 / 0.22 | −4.0 / 0.37 | +35 | +21 |
| 2023_03_DEN_MIA | 09-24 13:00 | 09-21 | Wilson @ Tagovailoa | +8.1 / 0.79 | +6.0 / 0.69 | +50 | +26 |
| 2023_15_LAC_LV | 12-14 20:15 | 12-14 | Stick (B) @ O'Connell | +0.9 / 0.53 | +3.0 / 0.59 | +42 | +21 |
| 2018_01_NYJ_DET | 09-10 19:10 | 09-06 | Darnold (B) @ Stafford | +10.1 / 0.76 | +7.0 / 0.75 | −31 | −10 |
| 2022_11_DAL_MIN | 11-20 16:25 | 11-17 | Prescott (B) @ Cousins | +3.3 / 0.60 | −1.5 / 0.45 | −37 | −10 |
| 2022_16_DEN_LA | 12-25 16:30 | 12-22 | Wilson @ Mayfield (B) | −2.4 / 0.42 | −3.0 / 0.38 | +37 | +16 |
| 2021_08_PHI_DET | 10-31 13:00 | 10-28 | Hurts @ Goff | +1.1 / 0.54 | −3.0 / 0.39 | −38 | −21 |
| 2018_10_BUF_NYJ | 11-11 13:00 | 11-08 | Barkley (B) @ McCown (B) | +8.0 / 0.73 | +6.5 / 0.71 | −31 | −7 |

\* Home-minus-away points scored while the game was already decided (win probability below 5% or above 95% before the play).

These are blowouts that the market missed by nearly as much. The mean absolute spread error on these 10 games is 39.8 points, against 42.0 for the model, and the model's mean disagreement with the spread is 2.8 points, about its normal 2.4. In 7 of the 10, the "backup" flag fired. Three are week 1 starters (Fitzpatrick, Winston, Darnold) who hadn't started any of the team's previous 8 games, so the 8-game rule labels them backups, the same weakness QB-001's report describes. In two more the flagged starter had started fewer of the previous 8 games than someone else: Prescott 3 against Cooper Rush's 5 for DAL, and Mayfield 2 against Stafford's 3 for LA.

### Most confident wrong win forecasts

| Game | Starters (B = backup) | full_qb P(home) | ML P(home) | QB-001 | Spread | Result | QB gap |
|---|---|---|---|---|---|---|---|
| 2025_09_MIN_DET | McCarthy (B) @ Goff | 0.939 | 0.812 | n/a | +9.5 | −3 | +0.265 |
| 2018_03_BUF_MIN | Allen (B) @ Cousins (B) | 0.905 | 0.893 | 0.788 | +16.5 | −21 | +0.087 |
| 2023_06_SF_CLE | Purdy @ P. Walker (B) | 0.098 | 0.209 | 0.253 | −9.5 | +2 | −0.152 |
| 2025_09_CAR_GB | Young @ Love | 0.889 | 0.872 | n/a | +12.5 | −3 | +0.009 |
| 2024_08_BAL_CLE | Jackson @ Winston (B) | 0.112 | 0.240 | n/a | −7.5 | +5 | +0.041 |
| 2019_05_IND_KC | Brissett @ Mahomes | 0.886 | 0.809 | 0.757 | +10.5 | −6 | +0.031 |
| 2020_15_NYJ_LA | Darnold @ Goff | 0.882 | 0.909 | 0.920 | +17.5 | −3 | −0.005 |
| 2019_13_WAS_CAR | Haskins (B) @ K. Allen | 0.876 | 0.803 | 0.832 | +10.5 | −8 | +0.162 |

Here the model *did* disagree with the market. Its mean |model margin − spread| is 4.7 points, twice the normal 2.4. In four of the games (MIN_DET, SF_CLE, BAL_CLE, WAS_CAR) the underdog started a backup and the model docked them much more than the market did. MIN_DET is the clearest case: Wentz had started 5 of MIN's previous 8 games and McCarthy 2, so McCarthy was flagged a backup, and a QB gap of +0.265 pushed DET to 93.9% against the market's 81.2%. Two (BUF_MIN, NYJ_LA) were upsets where the market was as confident as the model.

### Play-by-play for the representative misses

Each scrimmage play goes into exactly one bucket, so nothing counts twice: turnover, then sack, then early-down dropback, then early-down run, then 3rd/4th down. A strip-sack therefore counts as a turnover, not also a sack. Special teams is its own bucket. EPA is nflverse's, from the home team's view (`misses_pbp_breakdown.csv`):

- 2020_13_NE_LAC (LAC −45): special teams −23.4 EPA: a 70-yard NE punt-return touchdown, a 61-yard return, a blocked 58-yard LAC field goal and a missed 46-yarder (`misses_special_teams_plays.csv`); turnovers −7.2 (LAC 2, NE 0); and LAC's average drive started at its own 18 against NE's 41. 17 of the 45 points came after the game was decided. Only explainable after the game.
- 2023_15_LAC_LV (LV +42): turnovers +33.0 EPA (LAC 4, LV 1), and LAC started drives at its own 24 against LV's 38. The game was 42-0 at halftime. After the game. The Easton Stick start was a backup flag the market had also priced (spread LV −3).
- 2022_11_DAL_MIN (MIN −37): MIN was sacked 6 times (−10.1 EPA) and lost −21.6 EPA on 3rd and 4th down. Its early-down dropback EPA was 0.16 per play against DAL's 0.40. The model had MIN by 3.3 while the market had DAL by 1.5. Prescott was flagged a backup (3 of DAL's previous 8 starts, against Rush's 5). Partly knowable before kickoff (the market had it right); the rest was after-the-game variance.
- 2025_09_MIN_DET (confident wrong, DET lost by 3): an ordinary close game. Turnovers were even (1 each), sacks were 5 each, and MIN's early-down dropbacks were slightly better (0.19 against −0.02 EPA per play). The miss is the 0.94 forecast, not the game. Knowable before kickoff: the model over-penalized McCarthy relative to the market.

### Look-ahead, stale inputs and data revisions

Mutation checks in a temporary copy (`Rscript analysis/05_lookahead_mutation.R` → `lookahead_mutation.csv`, `lookahead_weather_probe.csv`). Each filter was broken in a temporary copy, its existing test was run (it must fail), and then the filter was restored (the test must pass again). Tracked files weren't touched. The full suite `Rscript -e 'testthat::test_dir("tests/testthat")'` passes on the unmodified code (11 files, 128 tests, 0 failures); its only extra output is a glmnet deprecation warning.

| Check | Result |
|---|---|
| Team ratings use only plays before the week cutoff | Verified; mutation caught by `test-team_strength.R` |
| Walk-forward trains only on earlier seasons | Verified; caught by `test-validate.R` |
| QB ratings and team QB mix use only earlier plays | Verified; caught by `test-qb_strength.R` (3 and 2 failures) |
| Rating tuning only on 2010-2017 | Verified; caught by `test-rolling_tuning.R` |
| Scaling fit on training rows only | Correct in code (`R/models.R:35,48`), but no test would catch a leak in `predict_models`; the mutation passed `test-models.R` |
| Calibration | No separate calibration step; the win GLM is fit on prior seasons only |
| Weather fill | Uses later games: missing temperature and wind are filled from the stadium-season median over every played game in the season, later games included. Probe: g2's filled temperature goes from 65 to 75 when only a January game's temperature changes. In practice it doesn't matter: dropping the whole environment group changes RMSE by +0.0014 (CI −0.026, +0.031) (`results.rds$ablation_groups_boot`). Imputation share of outdoor games: 46% in 2022, 21% in 2023, 0-5% in the other seasons. |
| Starters | The backtest uses actual starters. nflverse overwrites projected starters with actual ones on completed games, so no historical as-of starter can be verified. Live, the logged projected starter was wrong in 5 of 150 team-games (projected→actual): Jalon Daniels→Baker Mayfield (`2026_07_TB_CAR`), Hurts→McKee, Murray→Wentz, Willis→McCord, Huntley→Brissett. I can't tell from the repo which were late changes and which were bad projections in nflverse. On those 5 games nfl-drivers scored 0.232 against Kalshi's 0.173, which is 0.0039 of its 0.0152 live gap (`live_gap_by_qb_projection.csv`). |
| Closing vs pregame prices | `market`/`market_qb` use nflverse's closing spread, which can't be had before the close, so those variants are closing-line benchmarks, not pre-game forecasts. There are no historical timestamped pre-game prices; Kalshi and Polymarket exist only in the live log. |
| Stale ratings | By design: the cutoff is the week's first game, 2.5 days before kickoff on average (3.0 for the confident-wrong games). Week 1 ratings run entirely on last season with no offseason decay (tuned `offseason_weeks = 0`); 4 of the top 10 misses are in weeks 1-4, against 23% of all games. |
| Data revisions | nflverse EPA and WP are model outputs that get refit, and the 2009-2025 play-by-play cache was downloaded on 2026-10-14, so historical ratings can't be shown as-of any earlier date. nfl-drivers doesn't store input hashes; forecast-lab's drivers snapshots do (`meta.json` sha256), from week 6 on. |

### Recurring patterns

| Pattern | Evidence | Classification |
|---|---|---|
| Blowouts driven by turnovers, special-teams scores and sacks, with many points added after the game was decided | Top 10: spread error 39.8 against model 42.0; NE_LAC, LAC_LV, NYJ_DET (DET 5 turnovers) | Only explainable after the game. Inflates margin MAE and RMSE; barely touches win probability |
| Over-penalizing backup or new starters relative to the market, which makes the model overconfident | Slope 0.82 in QB-change games; 4 of 8 confident-wrong games; MIN_DET | Knowable before kickoff (the market priced it). The QB gap's size and the 8-game backup rule are the model-side causes |
| The 8-game "usual starter" rule labels week 1 offseason starters and returning starters as backups | BAL_MIA, GB_NO, NYJ_DET, DAL_MIN | Data/rule issue, knowable before kickoff |
| Home advantage set from prior seasons and frozen in-season | +1.8 points pooled, +6.4 in 2020; Elo and QB-001 +4 points pooled | Knowable before kickoff (the market adjusted within 2020) |
| Wrong projected starter at forecast time (live) | 5 of 150 team-games; 0.0039 of the live gap | Data issue (projection input); historically unverifiable |
| Polymarket missing Rams games in the T-24h log | 7 of 103 settled games | Data issue (market mapping); made the early-November venue comparison unequal |

## What's missing, and what could still be verified

- QB-001 live forecasts: none exist; only backtest predictions (2006-2023) could be used.
- Elo and QB-001 for 2024-2025: not available, because forecast-lab's holdout is unopened. Table A's common sample is 2018-2023.
- Historical pre-game market snapshots with timestamps: none. The only historical market is nflverse's closing line (time and book not recorded). The live venues start in October 2026.
- Historical projected starters: not in the data, so the size of the actual-starter look-ahead in the backtest can't be measured. Live it's 3% of team-games.
- Push receipt time for the drivers snapshots: I used the commit time as a lower bound.
- How Kalshi and Polymarket settle ties: not checked. The one live tie at T-24h is scored y = 0.5, as the protocol says.
- 2026 walk-forward rows in `results.rds` (weeks 1-6, 93 games): not logged before kickoff, so they're shown only in `walkforward_2026_wk1_6.csv` and not counted as live.
- `run.R` was not rerun: the saved results already cover the backtest, and live 2026 numbers come from the logged forecasts.
- Sample size: at 96 live games the Brier CI is about ±0.018 wide. At the 1,000-game bar it would be roughly ±0.006 (scaling by √n, an approximation): enough to detect the ~0.01-0.015 gap to the market, but not a 0.002 gain like `full`→`full_qb`. That gain can only be judged from the backtest.

## Reproduce

```bash
git switch analysis/diagnosis-2026-11
git clone https://github.com/noah-olivieri/forecast-lab.git /tmp/fl && git -C /tmp/fl checkout be84e38
FL_DIR=/tmp/fl bash analysis/run_all.sh          # ~2 min, writes analysis/output/
# QB-001 input defaults to ~/Documents/forecast-lab/data/research/runs/qb001-backup-flag-v1/games.jsonl
# (override with QB001_GAMES=...). The numbers above used that local file (4,861 games).
```
