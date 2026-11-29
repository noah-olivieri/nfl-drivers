# Freeze step for analysis/prereg-qbgap-only.md (section 6). Run from the repo root:
#   FL_DIR=<forecast-lab checkout> Rscript analysis/forward_qbgap/freeze.R
# Fits the baseline (full_qb) and challenger (full_qbgap) coefficients once on all
# completed 2010-2025 games in features_ridge from data/cache/results.rds, and saves
# them with a manifest. Integrity checks use the BASELINE only; the challenger makes
# no predictions here, so no held-out (or any other) game is scored.

suppressPackageStartupMessages(library(dplyr))
source("R/features.R")   # FEATURE_GROUPS, BINARY_FEATURES
source("R/models.R")     # MODEL_SPECS, fit_models(), predict_models()

out_dir <- "analysis/forward_qbgap"
results_path <- "data/cache/results.rds"
FL_DIR <- Sys.getenv("FL_DIR", path.expand("~/Documents/forecast-lab"))
sha256 <- function(path) sub(" .*", "", system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
git <- function(...) system2("git", c(...), stdout = TRUE)

res <- readRDS(results_path)
QB_FLAGS <- c("home_qb_changed", "away_qb_changed", "home_qb_backup", "away_qb_backup")
specs <- list(
  full_qb = MODEL_SPECS$full_qb,                        # baseline, as it stands
  full_qbgap = setdiff(MODEL_SPECS$full_qb, QB_FLAGS)   # challenger
)
stopifnot(length(specs$full_qb) == 23, length(specs$full_qbgap) == 19,
          all(QB_FLAGS %in% specs$full_qb), "qb_adj_diff" %in% specs$full_qbgap)

train <- res$features_ridge[res$features_ridge$season %in% 2010:2025 & !is.na(res$features_ridge$margin), ]
fits <- lapply(specs, function(v) fit_models(train, v))
# fit_models() silently drops a variable with no variation; none may be dropped here.
stopifnot(identical(fits$full_qb$vars, specs$full_qb), identical(fits$full_qbgap$vars, specs$full_qbgap))

# Check A: the frozen baseline reproduces the live run's saved 2026 walk-forward
# predictions (results.rds, which also trains on 2010-2025 only).
p26 <- res$preds$full_qb_ridge[res$preds$full_qb_ridge$season == 2026, ]
f26 <- res$features_ridge[match(p26$game_id, res$features_ridge$game_id), ]
a <- predict_models(fits$full_qb, f26)
check_a <- c(n = nrow(p26), max_abs_diff_p = max(abs(a$pred_win - p26$pred_win)),
             max_abs_diff_margin = max(abs(a$pred_margin - p26$pred_margin)))

# Check B: the frozen baseline against the latest archived live snapshot (logged p_home),
# using that snapshot's own archived features.csv.
snaps <- sort(list.files(file.path(FL_DIR, "drivers_snapshots"), "^predictions\\.csv$",
                         recursive = TRUE, full.names = TRUE), decreasing = TRUE)
snap_dir <- dirname(snaps[1])
logged <- read.csv(file.path(snap_dir, "predictions.csv"))
feats <- read.csv(file.path(snap_dir, "inputs", "features.csv"))
b <- predict_models(fits$full_qb, feats)
bj <- inner_join(b, select(logged, game_id, p_home, logged_margin = pred_margin), by = "game_id")
check_b <- c(n = nrow(bj), max_abs_diff_p = max(abs(bj$pred_win - bj$p_home)),
             max_abs_diff_margin = max(abs(bj$pred_margin - bj$logged_margin)))

saveRDS(fits, file.path(out_dir, "fits.rds"))

coef_rows <- function(name) {
  f <- fits[[name]]
  bind_rows(
    tibble::tibble(model = name, part = "margin", term = names(coef(f$margin)), value = unname(coef(f$margin))),
    tibble::tibble(model = name, part = "win", term = names(coef(f$win)), value = unname(coef(f$win))),
    tibble::tibble(model = name, part = "scaler_mean", term = names(f$scaler$mean), value = unname(f$scaler$mean)),
    tibble::tibble(model = name, part = "scaler_sd", term = names(f$scaler$sd), value = unname(f$scaler$sd)))
}
coefs <- bind_rows(coef_rows("full_qb"), coef_rows("full_qbgap"))
readr::write_csv(coefs, file.path(out_dir, "coefficients.csv"))

pkg <- function(p) as.character(utils::packageVersion(p))
manifest <- list(
  prereg = "analysis/prereg-qbgap-only.md",
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  nfl_drivers_head = git("rev-parse", "HEAD"),
  r_dir_unchanged_since_9aa3b11 = length(git("diff", "--name-only", "9aa3b11", "HEAD", "--", "R")) == 0,
  results_rds = list(path = results_path, sha256 = sha256(results_path),
                     created = format(res$created, tz = "UTC", usetz = TRUE), code_sha = res$code_sha,
                     code_dirty = res$code_dirty),
  training = list(seasons = "2010-2025", completed_games = nrow(train),
                  games_by_season = as.list(table(train$season))),
  models = list(full_qb = specs$full_qb, full_qbgap = specs$full_qbgap, dropped_from_challenger = QB_FLAGS),
  frozen = "regression coefficients (margin lm, win quasibinomial glm) and training-rows scalers only; features come from each live run's archived inputs/features.csv",
  fits_rds_sha256 = sha256(file.path(out_dir, "fits.rds")),
  coefficients_csv_sha256 = sha256(file.path(out_dir, "coefficients.csv")),
  check_a_vs_results_2026_wk1_6 = as.list(check_a),
  check_b_vs_latest_snapshot = c(list(snapshot = sub(paste0(FL_DIR, "/"), "", snap_dir),
                                      forecast_lab_head = git("-C", FL_DIR, "rev-parse", "HEAD")),
                                 as.list(check_b)),
  r_version = R.version.string,
  packages = list(dplyr = pkg("dplyr"), stats = pkg("stats"), jsonlite = pkg("jsonlite"))
)
jsonlite::write_json(manifest, file.path(out_dir, "manifest.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)

cat("Training games:", nrow(train), "\n")
cat("Check A (2026 wk1-6 vs results.rds):", format(check_a, digits = 3), "\n")
cat("Check B (latest snapshot", basename(snap_dir), "):", format(check_b, digits = 3), "\n")
cat("fits.rds sha256:", manifest$fits_rds_sha256, "\n")
