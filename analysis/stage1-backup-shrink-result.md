# Stage 1 result: full_qb_shrink vs full_qb (development gate)

Pre-registration: `analysis/prereg-backup-shrink.md`, section 5 and the 2026-11-29 Changes entry, run once as written. Script: `analysis/stage1_backup_shrink.R` at commit `9f84c90626faaab269c94f5337871d6b69b12560` (clean for the script and `R/`).

## Setup

- Data: `data/cache/results.rds` from the main checkout, read-only. Created 2026-10-20 18:30:39 UTC, code `9aa3b11`. sha256 `775a32c6e681a88b3f585c140affc46985081caa13dbcadf094a65206f6cbcf0` (matches the prereg).
- 2026 rows were dropped right after the file was read; no 2026 game was used.
- Baseline `full_qb`: 23 variables. Variant `full_qb_shrink`: `full_qb` minus the four QB flags (19 variables), refit with offsets k * f-hat_m, model-specific (win: log-odds, margin: points).
- Each test season Y: k searched on season Y-1 over {0, 0.05, ..., 1} with f-hat from `full_qb` fit on seasons <= Y-2; final f-hat recomputed from `full_qb` fit on <= Y-1. Ties within 1e-12 go to the larger k.
- QB-change games: `qb_change_game == 1` (any of the four flags is 1).
- Paired season-week block bootstrap (`paired_block_boot()`, copied unchanged from `analysis/R/helpers.R` at `53499f9`), 2,000 draws, seed 1. Differences are variant minus baseline (negative = variant better). Ties are y = 0.5.

## Checks (run before the variant)

- 5.3.1 baseline: 2,227 games (expected 2,227), 0 missing `pred_win`, Brier 0.22000474003091722 vs 0.22000474003091719 (Table A at `53499f9`), difference +2.776e-17 (tolerance 1e-9). PASS.
- 5.3.2 (a) k = 1 vs `full_qb`: max |diff| `pred_win` 3.553e-15, `pred_margin` 1.421e-14. PASS.
- 5.3.2 (b) k = 0 vs `walk_forward(feat, VARS_NOFLAG, 2018:2025)`: max |diff| `pred_win` 2.220e-16, `pred_margin` 0.000e+00. PASS.

## Chosen k per fold

| Test season | k search: fit on | validated on | k*_Y |
|---|---|---|---|
| 2018 | 2010-2016 | 2017 | 1.00 |
| 2019 | 2010-2017 | 2018 | 0.10 |
| 2020 | 2010-2018 | 2019 | 1.00 |
| 2021 | 2010-2019 | 2020 | 1.00 |
| 2022 | 2010-2020 | 2021 | 1.00 |
| 2023 | 2010-2021 | 2022 | 1.00 |
| 2024 | 2010-2022 | 2023 | 0.00 |
| 2025 | 2010-2023 | 2024 | 0.75 |

The audit CSV of inner curves is `analysis/stage1-backup-shrink-kcurves.csv`. Per the prereg it is used only to verify each fold's argmin (verified) and is not reported as a result.

## Result

| Games | n | Brier full_qb | Brier full_qb_shrink | Change (95% CI) |
|---|---|---|---|---|
| All | 2,227 | 0.2200 | 0.2202 | +0.00021 (-0.00030, +0.00073) |
| QB-change | 950 | 0.2181 | 0.2185 | +0.00048 (-0.00067, +0.00160) |

Secondary, report only (not part of the gate):

| Games | Log loss full_qb | Log loss full_qb_shrink | Change (95% CI) | MAE full_qb | MAE full_qb_shrink | Change (95% CI) |
|---|---|---|---|---|---|---|
| All | 0.6318 | 0.6323 | +0.00048 (-0.00072, +0.00163) | 10.196 | 10.203 | +0.007 (-0.011, +0.024) |
| QB-change | 0.6301 | 0.6312 | +0.00110 (-0.00148, +0.00375) | 10.409 | 10.423 | +0.013 (-0.025, +0.053) |

Calibration slope in QB-change games (logistic recalibration as in `analysis/02_calibration.R` at `53499f9`; season-week block bootstrap, 1,000 draws, seed 1):

| Model | n | Slope (95% CI) |
|---|---|---|
| full_qb | 950 | 0.819 (0.677, 0.984) |
| full_qb_shrink | 950 | 0.824 (0.685, 0.987) |

### Per season (all games)

| Season | k*_Y | n | Brier full_qb | Brier full_qb_shrink | Change (95% CI) |
|---|---|---|---|---|---|
| 2018 | 1.00 | 267 | 0.2168 | 0.2168 | +0.00000 (-0.00000, +0.00000) |
| 2019 | 0.10 | 267 | 0.2228 | 0.2241 | +0.00135 (-0.00092, +0.00364) |
| 2020 | 1.00 | 269 | 0.2107 | 0.2107 | -0.00000 (-0.00000, +0.00000) |
| 2021 | 1.00 | 285 | 0.2292 | 0.2292 | +0.00000 (+0.00000, +0.00000) |
| 2022 | 1.00 | 284 | 0.2135 | 0.2135 | -0.00000 (-0.00000, +0.00000) |
| 2023 | 1.00 | 285 | 0.2328 | 0.2328 | +0.00000 (+0.00000, +0.00000) |
| 2024 | 0.00 | 285 | 0.2147 | 0.2150 | +0.00026 (-0.00316, +0.00353) |
| 2025 | 0.75 | 285 | 0.2189 | 0.2191 | +0.00015 (-0.00051, +0.00082) |

## Gate

| Criterion | Threshold | Actual | Result |
|---|---|---|---|
| G1 overall Brier change (point estimate) | <= +0.0005 | +0.000215 | PASS |
| G2 QB-change Brier change (point estimate) | <= 0 | +0.000477 | FAIL |
| G3 k*_Y < 1 in at least one fold | >= 1 of 8 | 3 of 8 | PASS |

**STAGE 1 FAIL.**

Per the prereg (section 8): stop, keep `full_qb` unchanged, no freeze or forward check, no further flag-shrinkage or flag-removal variants on 2018-2025; move to the v2 project.
