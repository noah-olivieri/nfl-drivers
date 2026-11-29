# Stage 1 result: full_qbgap vs full_qb (development gate)

Pre-registration: `analysis/prereg-qbgap-only.md`, section 5, run once as written. Script: `analysis/stage1_qbgap.R`, run from commit `53499f9` on branch `analysis/stage1-qbgap` (frozen commit `53499f9`).

## Setup

- Data: `data/cache/results.rds` from the main checkout, read-only. Created 2026-10-20 18:30:39 UTC, code `9aa3b11`. sha256 `775a32c6e681a88b3f585c140affc46985081caa13dbcadf094a65206f6cbcf0` matches `analysis/forward_qbgap/manifest.json`.
- Walk-forward: `walk_forward(features_ridge, spec, 2018:2025)` for both models. Each season Y is fit on 2010 to Y-1. 2026 rows were dropped right after the file was read; no 2026 game was used.
- Baseline `full_qb`: 23 variables. Challenger `full_qbgap`: 19 variables (`full_qb` minus `home_qb_changed`, `away_qb_changed`, `home_qb_backup`, `away_qb_backup`).
- QB-change games: `qb_change_game == 1` in `features_ridge` (any of the four flags is 1), the diagnosis definition.
- Paired season-week block bootstrap from `analysis/R/helpers.R`, 2,000 draws, seed 1. Differences are challenger minus baseline (negative = challenger better). Ties are y = 0.5.

## Sanity check

Baseline `full_qb` reproduces the diagnosis: 2,227 games (expected 2,227) and Brier 0.220005 (diagnosis Table A: 0.220005). The challenger was run only after this check passed.

## Result

| Games | n | Brier full_qb | Brier full_qbgap | Change (95% CI) |
|---|---|---|---|---|
| All | 2,227 | 0.2200 | 0.2204 | +0.00041 (-0.00066, +0.00143) |
| QB-change | 950 | 0.2181 | 0.2191 | +0.00109 (-0.00117, +0.00344) |

Secondary, report only (not part of the gate):

| Games | Log loss full_qb | Log loss full_qbgap | Change (95% CI) | MAE full_qb | MAE full_qbgap | Change (95% CI) |
|---|---|---|---|---|---|---|
| All | 0.6318 | 0.6325 | +0.00074 (-0.00166, +0.00300) | 10.196 | 10.197 | +0.000 (-0.034, +0.035) |
| QB-change | 0.6301 | 0.6321 | +0.00201 (-0.00301, +0.00720) | 10.409 | 10.406 | -0.003 (-0.079, +0.072) |

### Per season (all games)

| Season | n | Brier full_qb | Brier full_qbgap | Change (95% CI) |
|---|---|---|---|---|
| 2018 | 267 | 0.2168 | 0.2163 | -0.00052 (-0.00405, +0.00275) |
| 2019 | 267 | 0.2228 | 0.2243 | +0.00156 (-0.00096, +0.00408) |
| 2020 | 269 | 0.2107 | 0.2116 | +0.00096 (-0.00242, +0.00395) |
| 2021 | 285 | 0.2292 | 0.2302 | +0.00105 (-0.00146, +0.00337) |
| 2022 | 284 | 0.2135 | 0.2143 | +0.00079 (-0.00233, +0.00395) |
| 2023 | 285 | 0.2328 | 0.2311 | -0.00176 (-0.00471, +0.00099) |
| 2024 | 285 | 0.2147 | 0.2150 | +0.00026 (-0.00316, +0.00353) |
| 2025 | 285 | 0.2189 | 0.2199 | +0.00100 (-0.00163, +0.00360) |

The challenger has lower Brier in 2 of 8 seasons.

## Gate

| Criterion | Threshold | Actual | Result |
|---|---|---|---|
| Overall Brier change (point estimate) | <= +0.0005 | +0.000413 | PASS |
| QB-change Brier change (point estimate) | <= 0 | +0.001093 | FAIL |

**STAGE 1 FAIL.**

Per the prereg, a failed gate ends the test with "reject": no Stage 2, and `full_qb` stays as it is.
