# Stage 1 of analysis/prereg-qbgap-only.md (section 5): development gate, run once.
#   Walk-forward 2018-2025 with walk_forward(features_ridge, spec, 2018:2025) for the
#   baseline full_qb and the challenger full_qbgap, on data/cache/results.rds
#   (created 2026-10-20 at 9aa3b11). Paired season-week block bootstrap as in
#   analysis/R/helpers.R (2,000 draws, seed 1).
#   Gate: overall Brier difference (challenger - baseline) <= +0.0005 AND
#         QB-change-games difference <= 0, both point estimates.
#
# Run from the repo (worktree) root. results.rds is gitignored, so it is read, read-only,
# from the main checkout:
#   RESULTS_PATH=~/Documents/nfl-drivers/data/cache/results.rds Rscript analysis/stage1_qbgap.R
# Writes analysis/stage1-qbgap-result.md and nothing else. No 2026 game is used: 2026 rows
# are dropped immediately after reading results.rds, before anything else touches them.

suppressPackageStartupMessages(library(dplyr))
source("R/features.R")     # FEATURE_GROUPS, BINARY_FEATURES, add_qb_change_game()
source("R/models.R")       # MODEL_SPECS, fit_models(), predict_models()
source("R/validate.R")     # walk_forward()
source("analysis/R/helpers.R")   # add_losses(), summarise_scores(), paired_block_boot()

RESULTS_PATH <- path.expand(Sys.getenv("RESULTS_PATH", "~/Documents/nfl-drivers/data/cache/results.rds"))
OUT_MD <- "analysis/stage1-qbgap-result.md"
DIAG_N <- 2227L
DIAG_BRIER <- read.csv("analysis/output/tableA_2018_2025.csv")   # diagnosis Table A (2018-2025 only)
DIAG_BRIER <- DIAG_BRIER$brier[DIAG_BRIER$model == "full_qb"]
GATE_OVERALL <- 0.0005
GATE_QBCHANGE <- 0

sha256 <- function(path) sub(" .*", "", system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
manifest <- jsonlite::fromJSON("analysis/forward_qbgap/manifest.json")   # read-only
results_sha <- sha256(RESULTS_PATH)
stopifnot(identical(results_sha, manifest$results_rds$sha256))

# --- load; drop 2026 at once ----------------------------------------------------
res <- readRDS(RESULTS_PATH)
results_created <- format(res$created, tz = "UTC", usetz = TRUE)
results_code <- res$code_sha
feat <- res$features_ridge
feat <- feat[feat$season <= 2025, ]
rm(res)
stopifnot(max(feat$season) == 2025, !anyNA(feat$margin))

# --- specs (must equal the frozen manifest) ---------------------------------------
QB_FLAGS <- c("home_qb_changed", "away_qb_changed", "home_qb_backup", "away_qb_backup")
specs <- list(full_qb = MODEL_SPECS$full_qb,
              full_qbgap = setdiff(MODEL_SPECS$full_qb, QB_FLAGS))
stopifnot(identical(specs$full_qb, manifest$models$full_qb),
          identical(specs$full_qbgap, manifest$models$full_qbgap))
# QB-change definition used by the diagnosis: qb_change_game == 1, i.e. any flag is 1.
stopifnot(all(feat$qb_change_game == as.numeric(rowSums(feat[QB_FLAGS] == 1) > 0)))

# --- baseline first; sanity check against the diagnosis before the challenger ------
base <- walk_forward(feat, specs$full_qb, 2018:2025) |> add_losses()
base_n <- nrow(base)
base_brier <- mean(base$brier)
if (base_n != DIAG_N || anyNA(base$pred_win) || abs(base_brier - DIAG_BRIER) > 1e-9) {
  stop(sprintf("Baseline does not reproduce the diagnosis: n = %d (expected %d), Brier = %.8f (expected %.8f). Challenger not run.",
               base_n, DIAG_N, base_brier, DIAG_BRIER), call. = FALSE)
}

# --- challenger -------------------------------------------------------------------
chal <- walk_forward(feat, specs$full_qbgap, 2018:2025) |> add_losses()
stopifnot(nrow(chal) == base_n, setequal(chal$game_id, base$game_id), !anyNA(chal$pred_win))

chg_ids <- feat$game_id[feat$qb_change_game == 1]
overall <- paired_block_boot(base, chal)
qbchange <- paired_block_boot(filter(base, game_id %in% chg_ids), filter(chal, game_id %in% chg_ids))
seasons <- bind_rows(lapply(2018:2025, function(s) {
  b <- filter(base, season == s); c <- filter(chal, season == s)
  bind_cols(tibble(season = s, brier_base = mean(b$brier), brier_chal = mean(c$brier)),
            paired_block_boot(b, c))
}))
sc <- function(d) summarise_scores(d)
s_base <- sc(base); s_chal <- sc(chal)
s_base_q <- sc(filter(base, game_id %in% chg_ids)); s_chal_q <- sc(filter(chal, game_id %in% chg_ids))

pass_overall <- overall$d_brier <= GATE_OVERALL
pass_qbchange <- qbchange$d_brier <= GATE_QBCHANGE
stage1_pass <- pass_overall && pass_qbchange

# --- write result -----------------------------------------------------------------
f <- function(x, d = 4) formatC(x, format = "f", digits = d)
sg <- function(x, d = 5) sprintf(paste0("%+.", d, "f"), x)
ci <- function(lo, hi, d = 5) sprintf("(%s, %s)", sg(lo, d), sg(hi, d))
pf <- function(ok) if (ok) "PASS" else "FAIL"
head_rev <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)

lines <- c(
  "# Stage 1 result: full_qbgap vs full_qb (development gate)",
  "",
  sprintf("Pre-registration: `analysis/prereg-qbgap-only.md`, section 5, run once as written. Script: `analysis/stage1_qbgap.R`, run from commit `%s` on branch `analysis/stage1-qbgap` (frozen commit `53499f9`).", head_rev),
  "",
  "## Setup",
  "",
  sprintf("- Data: `data/cache/results.rds` from the main checkout, read-only. Created %s, code `%s`. sha256 `%s` matches `analysis/forward_qbgap/manifest.json`.", results_created, substr(results_code, 1, 7), results_sha),
  "- Walk-forward: `walk_forward(features_ridge, spec, 2018:2025)` for both models. Each season Y is fit on 2010 to Y-1. 2026 rows were dropped right after the file was read; no 2026 game was used.",
  sprintf("- Baseline `full_qb`: %d variables. Challenger `full_qbgap`: %d variables (`full_qb` minus `%s`).", length(specs$full_qb), length(specs$full_qbgap), paste(QB_FLAGS, collapse = "`, `")),
  "- QB-change games: `qb_change_game == 1` in `features_ridge` (any of the four flags is 1), the diagnosis definition.",
  "- Paired season-week block bootstrap from `analysis/R/helpers.R`, 2,000 draws, seed 1. Differences are challenger minus baseline (negative = challenger better). Ties are y = 0.5.",
  "",
  "## Sanity check",
  "",
  sprintf("Baseline `full_qb` reproduces the diagnosis: %s games (expected %s) and Brier %s (diagnosis Table A: %s). The challenger was run only after this check passed.",
          format(base_n, big.mark = ","), format(DIAG_N, big.mark = ","), f(base_brier, 6), f(DIAG_BRIER, 6)),
  "",
  "## Result",
  "",
  "| Games | n | Brier full_qb | Brier full_qbgap | Change (95% CI) |",
  "|---|---|---|---|---|",
  sprintf("| All | %s | %s | %s | %s %s |", format(overall$n_games, big.mark = ","), f(s_base$brier), f(s_chal$brier), sg(overall$d_brier), ci(overall$d_brier_lo, overall$d_brier_hi)),
  sprintf("| QB-change | %s | %s | %s | %s %s |", format(qbchange$n_games, big.mark = ","), f(s_base_q$brier), f(s_chal_q$brier), sg(qbchange$d_brier), ci(qbchange$d_brier_lo, qbchange$d_brier_hi)),
  "",
  "Secondary, report only (not part of the gate):",
  "",
  "| Games | Log loss full_qb | Log loss full_qbgap | Change (95% CI) | MAE full_qb | MAE full_qbgap | Change (95% CI) |",
  "|---|---|---|---|---|---|---|",
  sprintf("| All | %s | %s | %s %s | %s | %s | %s %s |", f(s_base$log_loss), f(s_chal$log_loss), sg(overall$d_ll), ci(overall$d_ll_lo, overall$d_ll_hi),
          f(s_base$mae, 3), f(s_chal$mae, 3), sg(overall$d_ae, 3), ci(overall$d_ae_lo, overall$d_ae_hi, 3)),
  sprintf("| QB-change | %s | %s | %s %s | %s | %s | %s %s |", f(s_base_q$log_loss), f(s_chal_q$log_loss), sg(qbchange$d_ll), ci(qbchange$d_ll_lo, qbchange$d_ll_hi),
          f(s_base_q$mae, 3), f(s_chal_q$mae, 3), sg(qbchange$d_ae, 3), ci(qbchange$d_ae_lo, qbchange$d_ae_hi, 3)),
  "",
  "### Per season (all games)",
  "",
  "| Season | n | Brier full_qb | Brier full_qbgap | Change (95% CI) |",
  "|---|---|---|---|---|",
  sprintf("| %d | %d | %s | %s | %s %s |", seasons$season, seasons$n_games, f(seasons$brier_base), f(seasons$brier_chal),
          sg(seasons$d_brier), ci(seasons$d_brier_lo, seasons$d_brier_hi)),
  "",
  sprintf("The challenger has lower Brier in %d of 8 seasons.", sum(seasons$d_brier < 0)),
  "",
  "## Gate",
  "",
  "| Criterion | Threshold | Actual | Result |",
  "|---|---|---|---|",
  sprintf("| Overall Brier change (point estimate) | <= %s | %s | %s |", sg(GATE_OVERALL, 4), sg(overall$d_brier, 6), pf(pass_overall)),
  sprintf("| QB-change Brier change (point estimate) | <= %s | %s | %s |", f(GATE_QBCHANGE, 0), sg(qbchange$d_brier, 6), pf(pass_qbchange)),
  "",
  sprintf("**STAGE 1 %s.**", pf(stage1_pass)),
  "",
  if (stage1_pass) {
    "Per the prereg, a pass only allows Stage 2 (the forward test) to go ahead. These seasons were already inspected in the diagnosis and the backtest uses actual starters, so a pass is not evidence for keeping `full_qbgap`."
  } else {
    "Per the prereg, a failed gate ends the test with \"reject\": no Stage 2, and `full_qb` stays as it is."
  }
)
writeLines(lines, OUT_MD)
cat(sprintf("Baseline check OK (n=%d, Brier=%.6f). Overall change %+.6f, QB-change change %+.6f. STAGE 1 %s. Wrote %s\n",
            base_n, base_brier, overall$d_brier, qbchange$d_brier, pf(stage1_pass), OUT_MD))
