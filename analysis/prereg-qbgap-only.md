# Pre-registration: full_qb without the binary QB flags (`full_qbgap`)

Drafted 2026-11-29 on branch `analysis/diagnosis-2026-11`, before any code or results for this test exist. The design takes effect when the commit that adds this file is pushed to `origin`, and it must be pushed before the first held-out kickoff (section 6). After that, nothing above "Changes" is edited. Any change is a new dated section under "Changes".

Evidence cited here comes from `analysis/diagnosis-2026-11.md` and `analysis/output/`, plus the repo's saved ablations in `data/cache/results.rds` (`ablation_qb_vars_boot`, `coefs_qb`).

## 1. Candidates and the pick

Ranked by how much of the measured problem each one can plausibly fix:

1. **Backup-QB handling (picked).** This is where the model's *excess* gap to the market is.
   - Against the closing moneyline, `full_qb` trails by +0.0124 Brier in QB-change games and +0.0080 in the rest (same games, paired).
   - Its calibration slope is 0.82 (CI 0.68 to 0.98) in QB-change games and 1.00 otherwise.
   - 4 of the 8 most confident wrong forecasts docked a backup QB much harder than the market did.
   - The 8-game usual-starter rule mislabels week 1 starters and returning starters, but that rule only feeds the four binary flags (`home/away_qb_changed`, `home/away_qb_backup`). The repo's own ablations say those flags carry no measurable signal. Dropping each one from `full_qb` changes 2018-2026 RMSE by +0.008 (CI −0.007, +0.023), +0.0001 (−0.023, +0.024), −0.005 (−0.021, +0.011) and −0.004 (−0.011, +0.003). Dropping `qb_adj_diff` costs +0.068 (CI +0.011, +0.128).
   - The flags also stack on top of the rating gap: a flagged backup costs about 1.3-1.4 points of margin (coefficients −1.40 home, +1.31 away) before `qb_adj_diff` is applied.
   - So the evidence points to removing the flags, not to re-engineering the rule. Removing them deletes the mislabelled feature and the flag part of the backup penalty, with no new parameter to tune on data we've already seen.
2. **Walk-forward recalibration and in-season home field.** The faults are real, but the possible gain is small and the in-season part is noisy.
   - Removing `full_qb`'s pooled home bias (+0.0184) would improve Brier by exactly bias² ≈ 0.0003 in-sample. That's an upper bound for the intercept fix.
   - The slope is 0.90 overall with a CI that includes 1, and it is 1.00 outside QB-change games. A global recalibration would shrink forecasts that are already calibrated. The QB-change overconfidence is better attacked at its source (candidate 1).
   - Home bias by season ranges from −2.1 to +6.4 points. A home-field estimate from half a season (about 128 games, with margin SD about 14) has a standard error of roughly 1.2 points of margin, comparable to the bias. Only a 2020-size shock would be caught in time.
   - Worth revisiting after candidate 1, using prior-season recalibration only.
3. **Data hygiene: not an experiment.**
   - The weather fill does use later games, but the whole environment group is worth +0.0014 RMSE (CI −0.026, +0.031).
   - The scaler gap is a missing test, not a leak (the code is correct).
   - The missing Polymarket Rams quotes live in forecast-lab, which I treat as read-only. That fix is yours to make there.
   - These should be done as maintenance with a regression check, not pre-registered.

Pushback on all three: none of them touches the +0.0080 gap in games where both usual starters play, which is most of the gap to the market. That gap is information the market has and the model doesn't. Closing it means new inputs, which you asked to hold until the diagnosis was done.

## 2. Hypothesis

`full_qb`'s four binary QB flags add noise and double-count the backup penalty already carried by `qb_adj_diff`. A model that uses `qb_adj_diff` as its only QB input will forecast at least as well overall, and no worse in QB-change games.

## 3. Exactly what changes

- **Challenger `full_qbgap`:** `MODEL_SPECS$full_qb` minus `c("home_qb_changed", "away_qb_changed", "home_qb_backup", "away_qb_backup")`. That leaves 19 variables: the 18 non-QB features of `full`, plus `qb_adj_diff`.
- **Unchanged:** team ratings, QB ratings, team QB mix, `qb_adj_diff` itself, every other feature, the training-rows-only scaler, the margin linear model and quasibinomial win GLM (`fit_models()` / `predict_models()`), training seasons, and ties as 0.5.
- No tuned parameter is added. The `qb_adj_diff` coefficient is re-estimated by the same regression, and that re-estimation is the only "shrinkage" of the backup penalty.
- The 8-game rule (`qb_flags()`) stays in the code. It still feeds `full`, `market` and `market_qb`, and it defines the subgroup in section 7.
- Nothing in `R/` changes unless this test ends in "keep" (section 8). Until then, the challenger is a spec defined in an `analysis/` script.

## 4. Baseline

`full_qb` as it stands: `MODEL_SPECS$full_qb` at nfl-drivers `9aa3b11` (unchanged in `R/` since). This is the live `full_qb_ridge` that forecast-lab's drivers snapshots log.

## 5. Stage 1: development gate (already-seen data, can only reject)

- Walk-forward on 2018-2025 with `walk_forward(features_ridge, spec, 2018:2025)` for both models, using `data/cache/results.rds` (created 2026-10-20 at `9aa3b11`). Paired season-week block bootstrap as in `analysis/R/helpers.R` (2,000 draws, seed 1).
- **Gate:** the overall Brier difference (challenger − baseline) ≤ +0.0005 *and* the QB-change-games difference ≤ 0, both as point estimates. If the gate fails, the test stops with "reject" and no forward run.
- These seasons were inspected in the diagnosis, and Stage 1 inherits the actual-starter look-ahead. So Stage 1 can only reject. Passing it is not evidence for keeping.

## 6. Stage 2: forward test (the final comparison)

- **Held-out games:** every 2026 game, regular season and postseason, that meets all of these:
  - it kicks off at or after **2026-12-04T01:15Z** (`2026_13_KC_LA`, the first week 13 game) and after the push of the freeze commit, whichever is later;
  - it has a counting nfl-drivers snapshot under forecast-lab's existing rule (DECISIONS.md 2026-10-19; the earliest qualifying main t3 snapshot), applied unchanged;
  - its row is present in that snapshot's archived `inputs/features.csv`;
  - it is settled in forecast-lab `results/2026/`.

  `config/kickoffs.json` at `be84e38` lists 93 regular-season games from week 13. With about 13 postseason games, the expected size is about 106 if no snapshot is missed.
- **Same games, same inputs:** both models predict from the same archived `features.csv` row, which forecast-lab's bot commits to `main` before kickoff. That row uses the projected starters as of the snapshot, as in live use. Games excluded by any condition above are dropped for both models, and counted and listed.
- **Frozen coefficients, weekly-updating inputs:** before the first held-out kickoff, both models' regression coefficients (margin linear model, win GLM) and their training-rows scalers are fit once on all completed 2010-2025 games in `features_ridge` from `data/cache/results.rds`, the same training seasons the live 2026 run uses. The fits are saved under `analysis/forward_qbgap/` with the sha256 of `results.rds` and committed in the freeze commit. Only these coefficients and scalers are frozen. Team ratings, QB ratings, the team QB mix and every other feature keep updating weekly from new games exactly as the live `full_qb` does, because both models read the feature row that each live run computes and archives (`inputs/features.csv`). The challenger reads the same row minus four columns, so both models follow the same weekly update rules by construction. This matches live behavior: the live 2026 walk-forward also trains only on 2010-2025, so its coefficients don't change from week to week unless historical data are revised. Freezing them removes that possible drift for both models alike, and the integrity check below measures it. No coefficient refit, tuning or code change happens during the window.
- **Integrity check:** the recomputed baseline probability is compared with the logged `p_home` in each snapshot's `predictions.csv`, and the agreement is reported (max and median absolute difference). Both arms are scored from the recomputed values, so the two arms share one pipeline. If the median difference exceeds 0.005, that's reported as a live-pipeline drift, but the rule in section 8 is still applied to the recomputed values.
- **No interim looks:** the challenger isn't scored until the last held-out game settles (Super Bowl LXI, February 2027).
- **Minimum size:** if fewer than 80 held-out games qualify, the window continues into 2027. Both arms are refit on 2010-2026 and frozen again before 2027 week 1, and games are added in kickoff order until 80 qualify.

Why this avoids reusing what the diagnosis saw: every held-out game kicks off after the design and the fits are frozen. Its inputs are archived by a separate system before kickoff. The only decision made with 2018-2025 data is which four columns to drop, and that is fixed here.

## 7. Metrics

- **Primary:** Brier score (ties y = 0.5). Paired difference D = Brier(challenger) − Brier(baseline) on all held-out games, with an NFL-week block bootstrap 95% CI (10,000 draws, seed 20261204).
- **Targeted subgroup:** QB-change games, meaning held-out games where any of the four flags is 1 in the archived `features.csv` (the flags as the baseline saw them at forecast time). In 2018-2025 these were 43% of games (950 of 2,227), so expect about 45. Same paired difference and CI.
- **Secondary, report only:** log loss, margin MAE, and the same metrics on games where the logged projected starter turned out wrong. No calibration estimate (too few games).

## 8. Keep / reject rule (same games for both)

**Keep** (`full_qbgap` replaces `full_qb` as the nfl-drivers candidate, and the four flags come out of `MODEL_SPECS$full_qb` in `R/`) only if all of these hold:

1. Stage 1 passed.
2. At least 80 held-out games (section 6).
3. Overall D ≤ 0 (point estimate).
4. QB-change-games D ≤ 0 (point estimate), when that subgroup has at least 20 games. With fewer than 20, condition 4 is not applied, and the report says so.

Otherwise **reject**: `full_qb` stays as it is. Ties go to the baseline. A "keep" means no sign of harm in fresh games for a simpler model. It isn't a claim that the challenger is better, unless the overall CI is entirely below 0. Nothing here is a claim of an edge over the market (that bar stays at 1,000 games).

## 9. What this test can and can't show

- Using the diagnosis's `full` → `full_qb` paired result as a stand-in for per-game variability (SE 0.00077 on 2,227 games), the per-game SD of the difference is about 0.036, so the SE at about 106 games is roughly 0.0035. That gives a CI of about ±0.007, and only differences of about 0.010 or more would be detected with 80% power. Detecting a 0.002 difference with 80% power would take about 2,500 games, roughly 9 seasons. These are approximations.
- So the forward test mainly guards against clear harm under real conditions (projected starters, live inputs) and breaks ties toward the status quo. A truly neutral change has about even odds of being rejected. That's the price of not moving the live candidate on noise.
- The week 1 part of the mislabel problem can't occur in weeks 13-18. The forward window tests returning starters and in-season backups only. Week 1 behavior is covered only by Stage 1, on seen data.

## 10. Expectations (written before any results)


## 11. What this does not touch

Live forecasts, forecast-lab (code, snapshots, counting rule), `R/` and `main`. The challenger is computed offline from forecast-lab's archived snapshot inputs.

## Changes

(none)
