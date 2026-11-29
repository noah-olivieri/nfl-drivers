# Pre-registration: shrinking full_qb's QB-flag effect (`full_qb_shrink`)

Drafted 2026-11-29 on branch `analysis/prereg-backup-shrink` (from master `02febb9`). No code for this test exists yet and nothing has been run. The design takes effect when the commit that adds this file is pushed to `origin`. After that, nothing above "Changes" is edited. Any change is a new dated section under "Changes", written before the step it affects.

Sources read to write this (read only, nothing recomputed):

- `analysis/prereg-qbgap-only.md` and `analysis/diagnosis-2026-11.md` on `analysis/diagnosis-2026-11` at `53499f9`.
- `analysis/stage1_qbgap.R` and `analysis/stage1-qbgap-result.md` on `analysis/stage1-qbgap` at `9d34662`.
- `R/models.R`, `R/validate.R`, `R/features.R` and `R/pipeline.R` at `02febb9`. None of the first three has changed since `9aa3b11`, the code that built `data/cache/results.rds`.

## 1. Background

- `full_qb` is two regressions on the same 23 variables (`R/models.R`):
  - a linear model for point margin (`lm`), used only for margin MAE;
  - a quasibinomial logistic model for the win probability (`glm`, ties as y = 0.5). Brier and log loss come from this one.
- Numeric features are standardized with training-rows-only means and SDs. The four binary QB flags (`home_qb_changed`, `away_qb_changed`, `home_qb_backup`, `away_qb_backup`) stay 0/1 and enter both models additively: in points in the margin model and in log-odds in the win model.
- Stage 1 of `prereg-qbgap-only.md` dropped all four flags (`full_qbgap`, 19 variables). Results on 2018-2025, `full_qbgap` minus `full_qb`:
  - overall Brier +0.00041 (CI −0.00066, +0.00143), which passed the +0.0005 gate;
  - QB-change games (950 of 2,227) +0.00109 (CI −0.00117, +0.00344), which failed the ≤ 0 gate.
  
  The test stopped with "reject".
- Reading of that result: removing the flags entirely costs something in QB-change games, so the flags carry some signal. The diagnosis also found `full_qb` overconfident in those games: calibration slope 0.82 (CI 0.68, 0.98) against 1.00 elsewhere. Together these suggest the flags' effect is too large rather than useless. This test asks whether a smaller flag effect, sized on training data only, does at least as well.
- This hypothesis was formed after seeing Stage 1 results on 2018-2025. Those seasons cannot confirm it (section 9).

## 2. Hypothesis

Scaling `full_qb`'s fitted QB-flag effect by a factor k in [0, 1], with k chosen inside each walk-forward fold on training data only and the other coefficients re-estimated around it, forecasts at least as well as `full_qb` overall and no worse in QB-change games.

## 3. Exactly what changes

### 3.1 Notation

- `QB_FLAGS = c("home_qb_changed", "away_qb_changed", "home_qb_backup", "away_qb_backup")`.
- `VARS_QB = MODEL_SPECS$full_qb` (23 variables).
- `VARS_NOFLAG = setdiff(VARS_QB, QB_FLAGS)` (19 variables; the same set as Stage 1's `full_qbgap`).
- For a set of training rows T, `F(T) = fit_models(T, VARS_QB)`: the unmodified `full_qb` fit.
- From `F(T)`, for each model m in {margin, win}, let β̂ₘ,ᵢ be model m's coefficient on flag i. A flag removed by `fit_models()`'s no-variation filter, or with an `NA` coefficient, gets β̂ₘ,ᵢ = 0.
- The flag effect of model m on any row r is f̂ₘ(r) = Σᵢ β̂ₘ,ᵢ · flagᵢ(r).

### 3.2 The offset is model-specific

- **Win model:** f̂_win uses the win model's own four flag coefficients. It is on the log-odds scale.
- **Margin model:** f̂_margin uses the margin model's own four flag coefficients. It is in points.
- Neither model ever uses the other model's coefficients. The same k multiplies both offsets.

### 3.3 The shrunk fit `S(T, k, F)`

Given training rows T, a factor k and a `full_qb` fit F (which supplies the β̂ₘ,ᵢ):

1. Keep rows of T with non-missing margin. Drop variables with no variation in those rows. This is the same filter `fit_models()` uses.
2. Fit the scaler on those rows for `VARS_NOFLAG` (`fit_scaler()`), and apply it to the training rows and later to the prediction rows (`apply_scaler()`). The flags are never scaled, so k does not touch the scaler.
3. Margin model: `lm(margin ~ VARS_NOFLAG + offset(k · f̂_margin))`.
4. Win model: `glm(win ~ VARS_NOFLAG + offset(k · f̂_win), family = quasibinomial())`.
5. Prediction for a row r:
   - `pred_margin` = the margin model's linear predictor at r + k · f̂_margin(r);
   - `pred_win` = plogis(the win model's linear predictor at r + k · f̂_win(r)).
   
   Here f̂ₘ(r) uses the same β̂ₘ,ᵢ from F and the flags of row r.

Endpoints:

- At k = 1, `S` returns the `full_qb` estimates. For `lm` this is exact. For the GLM it holds up to convergence tolerance, because fixing the flag coefficients at their own estimates leaves the other estimates where they were.
- At k = 0 there is no offset, so `S` is Stage 1's `full_qbgap` exactly.

### 3.4 Unchanged

Team ratings, QB ratings, team QB mix, `qb_adj_diff`, every other feature, the 8-game usual-starter rule (`qb_flags()`), the training-rows-only scaler, training seasons (2010 onward), ties as 0.5, and `R/`. Nothing in `R/` changes unless this test ends in KEEP (section 8).

## 4. Baseline

`full_qb` as it stands: `walk_forward(features_ridge, MODEL_SPECS$full_qb, 2018:2025)` with `fit_models()` / `predict_models()` at `02febb9`. This is the live `full_qb_ridge`.

## 5. Stage 1: development gate (already-seen data, can only reject)

### 5.1 Data

- `data/cache/results.rds` from the main checkout, read only. sha256 `775a32c6e681a88b3f585c140affc46985081caa13dbcadf094a65206f6cbcf0`; created 2026-10-20 at `9aa3b11`; the same file Stage 1 used. The script stops if the hash differs.
- Table: `features_ridge`. All 2026 rows are dropped right after the file is read, before anything else touches them. The script asserts the latest season is 2025 and that no margin is missing.

### 5.2 Folds and choosing k

Test seasons Y = 2018, …, 2025. For each Y:

1. **k search (training data only):**
   - Inner training rows I = seasons 2010 to Y−2. Validation rows V = season Y−1.
   - Fit `F_I = F(I)`. This gives the search flag effects f̂ₘ from `full_qb` fit on seasons ≤ Y−2.
   - For each k in {0, 0.05, 0.10, …, 1.00} (21 values), fit `S(I, k, F_I)` and predict V with offsets k · f̂ₘ(r) from `F_I`'s coefficients.
   - Compute the Brier score of `pred_win` on V (ties y = 0.5).
   - k*_Y = the k with the lowest validation Brier. Ties (equal to 1e-12) go to the larger k, which is closer to the baseline.
2. **Final fit:**
   - Outer training rows O = seasons 2010 to Y−1.
   - Fit `F_O = F(O)`. The final flag effects f̂ₘ are recomputed from `full_qb` fit on seasons ≤ Y−1. They are not carried over from step 1.
   - Fit `S(O, k*_Y, F_O)` and predict season Y with offsets k*_Y · f̂ₘ(r) from `F_O`'s coefficients.

For Y = 2018 the k search fits on 2010-2016 and validates on 2017. No test-season row enters any fit, scaler or k choice for that season.

### 5.3 Order of operations and checks

1. **Baseline reproduction first:**
   - Run `walk_forward(feat, MODEL_SPECS$full_qb, 2018:2025)`.
   - It must give exactly 2,227 games, no missing `pred_win`, and Brier within 1e-9 of 0.220005 (diagnosis Table A, `analysis/output/tableA_2018_2025.csv` at `53499f9`).
   - If it doesn't, stop. Nothing else is run.
2. **Identity checks on predictions only.** No outcome is read and no score is computed:
   - (a) `S` at fixed k = 1 in every outer fold must match the baseline's `pred_win` and `pred_margin`;
   - (b) `S` at fixed k = 0 in every outer fold must match `walk_forward(feat, VARS_NOFLAG, 2018:2025)`.
   
   Both must agree within max absolute difference 1e-6. If either fails, it is an implementation bug. It is fixed and recorded in a dated "Changes" entry before the variant is scored.
3. **Variant:** run section 5.2 and score it.

### 5.4 What is forbidden

- Scoring any 2018-2025 test-season game at any k other than that season's own k*_Y.
- Computing a pooled 2018-2025 Brier-by-k curve.
- Changing the grid, the tie rule, the validation season, the offset definition or any gate after this file is pushed.
- Running a second variant (another grid, another subset of flags, per-flag k, a different validation scheme) on 2018-2025 under this pre-registration.

Note on the inner curves: for fold Y, the validation curve on season Y−1 comes from the same training rows and the same `full_qb` fit as fold Y−1's test predictions. So it *is* season Y−1's test-season Brier-by-k curve (for 2017-2024). That is how a one-season walk-forward validation works, and season Y−1 is before Y. These curves are saved to a CSV for audit. They are used only by the argmin rule in step 1 of 5.2. They are not reported as results and feed no other decision.

### 5.5 Gate (point estimates, as in Stage 1)

Differences are `full_qb_shrink` minus `full_qb` (negative = variant better), on the same games.

- **G1:** overall Brier change ≤ +0.0005.
- **G2:** QB-change-games Brier change ≤ 0. QB-change games are `qb_change_game == 1` in `features_ridge`, meaning any of the four flags is 1. The script asserts this equals "any flag is 1".
- **G3:** k*_Y < 1 in at least one of the 8 folds. If k*_Y = 1 in all 8 folds, the variant is the baseline. The result is NO CHANGE, which counts as FAIL.

**Stage 1 PASS** only if G1, G2 and G3 all hold. Otherwise **Stage 1 FAIL**.

CIs are reported but don't gate. They use the paired season-week block bootstrap `paired_block_boot()` from `analysis/R/helpers.R` at `53499f9` (blob `eba97275ee3313bc8434270a68ce11690eb39067`, copied unchanged), with 2,000 draws and seed 1.

### 5.6 Implementation

- A script `analysis/stage1_backup_shrink.R` on a new branch `analysis/stage1-backup-shrink`, created from the commit that adds this file.
- It writes `analysis/stage1-backup-shrink-result.md` and the audit CSV of inner curves, and nothing else.
- It is run once.
- If it errors before the variant is scored (sections 5.3.1 and 5.3.2), it may be fixed and rerun, with the fix recorded under "Changes". After the variant is scored, it is not rerun.

## 6. Stage 2: forward check (only after a Stage 1 PASS)

### 6.1 Freeze

The freeze is done only after a Stage 1 PASS, before the first held-out kickoff it is meant to cover.

- **Data:** the same `results.rds` (same sha256). Training rows are all completed 2010-2025 games in `features_ridge`, with 2026 rows dropped. These are the training seasons the live 2026 run uses.
- **Baseline frozen fit:** `F(2010-2025)`.
- **Variant frozen fit:**
  1. k search: fit `F(2010-2024)`. This gives search f̂ₘ from `full_qb` fit on seasons ≤ 2024. For each k on the section 5.2 grid, fit `S(2010-2024, k, ·)` with those coefficients and score Brier on 2025. k_F = the argmin, with ties to the larger k.
  2. Final fit: fit `F(2010-2025)`. This gives final f̂ₘ recomputed from `full_qb` fit on seasons ≤ 2025. Then fit `S(2010-2025, k_F, ·)` with those coefficients.
- **If k_F = 1**, the forward variant would be the baseline. The forward check is not run. The outcome is NO CHANGE, treated as FAIL (section 8).
- **Saved under `analysis/forward_backup_shrink/`:**
  - `freeze.R`;
  - `fits.rds`, holding both arms' scalers and coefficients, the variant's frozen flag coefficients β̂ₘ,ᵢ for each model, and k_F;
  - `coefficients.csv`;
  - the k-search curve on 2025;
  - `manifest.json`, recording the `results.rds` sha256, both variable lists, the grid, the tie rule, k_F and the code commit.
  
  All of these go in one freeze commit, pushed to `origin` before the window starts.

### 6.2 Held-out games

Every 2026 game, regular season and postseason, that meets all of these:

- it kicks off at or after **2026-12-04T01:15Z** (`2026_13_KC_LA`, the first week 13 game) and after the push of the freeze commit, whichever is later;
- it has a counting nfl-drivers snapshot under forecast-lab's existing rule (DECISIONS.md 2026-10-19: the earliest qualifying main t3 snapshot), applied unchanged;
- its row is present in that snapshot's archived `inputs/features.csv`;
- it is settled in forecast-lab `results/2026/`.

Games failing any condition are dropped from both arms and are counted and listed. forecast-lab is used read-only. `config/kickoffs.json` at `be84e38` lists 93 regular-season games from week 13. With about 13 postseason games, that is about 106 if the freeze is in place by 2026-12-04T01:15Z and no snapshot is missed.

### 6.3 How each arm predicts

- Both arms predict from the same archived `features.csv` row. That row was written before kickoff with the projected starters, and it carries the four flags and all `VARS_QB` columns.
- **Baseline:** the frozen `F(2010-2025)` applied to the row.
- **Variant:** the frozen scaler on `VARS_NOFLAG`, the frozen `S` coefficients, plus k_F · f̂ₘ(row). f̂ₘ(row) is the frozen β̂ₘ,ᵢ times the row's flags: the win model's own coefficients for `pred_win` and the margin model's own for `pred_margin`.
- Only coefficients, scalers, the flag coefficients and k_F are frozen. Ratings and every feature keep updating weekly, because both arms read the row each live run computes. No refit, no re-picking of k, no tuning and no code change happens during the window.

### 6.4 Integrity check

- The recomputed baseline `pred_win` is compared with the logged `p_home` in each snapshot's `predictions.csv`. The max and median absolute difference are reported.
- A median above 0.005 is reported as live-pipeline drift.
- Both arms are scored from recomputed values regardless.

### 6.5 No interim looks

The variant is not scored until the last held-out game settles (Super Bowl LXI, February 2027).

### 6.6 Minimum size

If fewer than 80 held-out games qualify, the window continues into 2027:

- Both arms are refit on 2010-2026 from a fresh `results.rds`, whose sha256 goes in a new manifest.
- k is re-picked by the same procedure: k searched on 2026 with search f̂ₘ from `full_qb` fit on ≤ 2025, then final f̂ₘ recomputed from `full_qb` fit on ≤ 2026.
- The refits are frozen and pushed before 2027 week 1.
- Games are added in kickoff order until 80 qualify. 2027 games count even if the re-picked k is 1, in which case their differences are 0.

## 7. Metrics

### 7.1 Stage 1

**Gating:** see section 5.5.

**Reported, not gating:**

- k*_Y for each of the 8 folds.
- Log loss and margin MAE, overall and in QB-change games, with paired bootstrap CIs (same method as 5.5).
- Per-season Brier for both arms, with the per-season change and CI.
- Calibration slope in QB-change games for both arms:
  - logistic recalibration `glm(win ~ qlogis(pred_win clipped to [1e-6, 1 − 1e-6]), quasibinomial)`, as in `analysis/02_calibration.R` at `53499f9` (blob `d220206df436a7685e95e38d3e253ca4a3f945c0`);
  - season-week block bootstrap CI, 1,000 draws, seed 1.

### 7.2 Stage 2

- **Primary:** Brier score (ties y = 0.5). Paired difference D = Brier(variant) − Brier(baseline) on all held-out games, with an NFL-week block bootstrap 95% CI (10,000 draws, seed 20261204).
- **Targeted subgroup:** QB-change games, meaning held-out games where any of the four flags is 1 in the archived `features.csv` row, as the models saw them at forecast time. Same paired D and CI.
- **Reported, not gating:**
  - k_F;
  - log loss and margin MAE;
  - the same metrics on games where the logged projected starter turned out wrong;
  - the integrity-check numbers.
  
  No calibration estimate (too few games).

## 8. Decision rule

Every branch below ends in exactly one of these outcomes:

- **KEEP:** `full_qb_shrink` replaces `full_qb` as the nfl-drivers candidate.
- **FAIL:** stop and keep `full_qb` unchanged.

| Step | What happens | Next |
|---|---|---|
| Baseline reproduction (5.3.1) fails | No result. Nothing else is run. The cause is found and recorded under "Changes" before any rerun. | Rerun from 5.3.1 |
| Identity check (5.3.2) fails | Implementation bug. Fixed and recorded under "Changes". The variant is not scored until both checks pass. | Rerun from 5.3.1 |
| Stage 1 FAIL (G1, G2 or G3 fails; includes k*_Y = 1 in all 8 folds) | **Stop.** Keep `full_qb` unchanged. No freeze, no forward check. No further flag-shrinkage or flag-removal variants are tested on 2018-2025. | **Move to the v2 project.** |
| Stage 1 PASS | Freeze (6.1). This is not evidence for keeping: these seasons were already seen and use actual starters. | Freeze |
| Freeze gives k_F = 1 | NO CHANGE: the forward variant equals the baseline. Treated as FAIL. Keep `full_qb`. | **Move to the v2 project.** |
| Freeze gives k_F < 1 | Run the forward check (section 6) with coefficients, scalers, flag coefficients and k_F frozen. No further changes. | Forward check |
| Forward check: KEEP | All of: Stage 1 passed; ≥ 80 held-out games; overall D ≤ 0 (point estimate); QB-change D ≤ 0 (point estimate) when that subgroup has ≥ 20 games. With fewer than 20 QB-change games, the last condition is not applied and the report says so. | `full_qb_shrink` becomes the candidate (below) |
| Forward check: anything else | REJECT. Ties go to the baseline. Keep `full_qb` unchanged. | **Move to the v2 project.** |

On KEEP:

- `full_qb_shrink` is implemented in `R/` as a separate, reviewed change. It uses exactly the procedure in section 3 and the k rule in 5.2: each season, k is searched on the last training season with f̂ₘ from the fit that excludes it, and the final f̂ₘ comes from the fit on all training seasons.
- That change must reproduce the frozen forward predictions on the held-out games within 1e-6, as a regression test.

A KEEP means no sign of harm in fresh games. It is not a claim that the variant is better, unless the overall CI lies entirely below 0. Nothing here is a claim of an edge over the market; that bar stays at 1,000 games.

## 9. Leakage and seen-data controls

- **Test-season data never touches k, the flag coefficients, a scaler or any fit for that season.** Every one of them is computed from seasons ≤ Y−1 (≤ Y−2 for the k search). The script asserts the season ranges of every fit.
- **The hypothesis is data-driven.** It came from Stage 1 and the diagnosis on 2018-2025, so Stage 1 here can only reject. Only Stage 2, on games that kick off after the freeze, can support KEEP.
- **No result-driven tuning.** The grid, tie rule, validation scheme, offset definition and gates are fixed here. Section 5.4 forbids scoring test seasons at other k, a pooled k curve and any second variant. The k = 0 and k = 1 checks compare predictions only.
- **Degenerate pass blocked.** G3, together with the k_F = 1 rule, stops a variant identical to the baseline from passing on a zero difference.
- **Inherited look-aheads, shared by every k and both arms, not fixed here:**
  - training features use actual starters;
  - the weather fill uses later games;
  - rating hyperparameters were tuned on 2010-2017 (`R/pipeline.R`), which overlaps the 2018 fold's validation season (2017) and inner training rows.
  
  Stage 2 avoids the starter look-ahead because it uses projected starters from archived rows.

## 10. What this test can and can't show

- **Stage 1** can only reject. A PASS means "not ruled out on seen data".
- **k per fold is chosen on one season** (about 267-285 games), so expect it to be noisy across folds. That noise is part of the procedure being tested, because it is the same noise the live procedure would have.
- **Stage 2 power.** Stage 1's overall CI for full removal (k = 0), half-width about 0.00105 on 2,227 games, implies a per-game SD of the Brier difference of roughly 0.025. At about 106 games that gives SE ≈ 0.0024 and a 95% CI of about ±0.005. A variant with k_F between 0 and 1 moves forecasts less, so its differences will be smaller still. The forward check therefore detects only clear harm and otherwise breaks ties toward the status quo. A truly neutral change has about even odds of REJECT. These figures are approximations.
- **Week 1 behavior** (where the 8-game rule mislabels starters most) can't occur in weeks 13-18. It is covered only by Stage 1, on seen data.

## 11. Expectations (written before any results)

- **Chosen k:** I expect k*_Y to vary widely across folds, mostly between 0.3 and 0.9, with a median around 0.6. k = 1 in a few folds would not be surprising. k = 1 in all 8 (G3 failing) seems unlikely but possible.
- **Overall Brier change:** within ±0.0003 of zero. Stage 1's full removal was only +0.0004, and partial shrinkage should land between that and 0.
- **QB-change change:** close to zero with an uncertain sign. Full removal cost +0.0011 there, and k chosen on a single season may not reliably beat k = 1. I'd put the chance of G2 holding at about 40-50%, and of Stage 1 PASS overall at about 40%.
- **QB-change calibration slope:** I expect the variant's slope to move toward 1 relative to `full_qb`'s, which is the mechanism this test targets. It is reported only.
- **Forward check:** conditional on reaching it, about a 50% chance of KEEP, because the window can't separate small effects (section 10).

## 12. What this does not touch

Live forecasts, forecast-lab (code, snapshots, counting rule), `R/`, `master`, and the frozen branches `analysis/diagnosis-2026-11` and `analysis/stage1-qbgap`. The variant is computed offline: in Stage 1 from `results.rds`, and in Stage 2 from forecast-lab's archived snapshot inputs.

## Changes

### 2026-11-29: clarifications before any Stage 1 code is written or run
1. Baseline check (5.3.1): 0.220005 is a rounded figure. The check compares the reproduced overall full_qb Brier with the full-precision value in analysis/output/tableA_2018_2025.csv at 53499f9 (0.22000474003091722), within 1e-9.
2. Section 5.4, first forbidden item: the k search necessarily scores seasons 2017-2024 at every k as the validation season for the next fold (see the note in 5.4). That is the only allowed scoring at other k. The audit CSV of inner curves is used only to verify each fold's argmin. It is never summed, averaged or plotted across seasons, and no pooled Brier-by-k figure is computed from it.
3. Section 8 ties: an exactly zero difference counts as a tie and goes to the baseline. The forward-check KEEP needs overall D < 0, and QB-change D < 0 when that subgroup has at least 20 games. Stage 1 gates G1-G3 are unchanged.
4. Section 11: the expectations were drafted by Claude Code on 2026-11-29, before any results. Noah reviewed them and left them unchanged.
