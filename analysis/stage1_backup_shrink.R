# Stage 1 of analysis/prereg-backup-shrink.md (sections 3, 5 and 7.1, plus the
# 2026-11-29 Changes entry): development gate for full_qb_shrink, run once.
#
# Switch:
#   RUN_VARIANT <- FALSE  runs only 5.3.1 (baseline reproduction) and 5.3.2 (the k = 0
#                         and k = 1 identity checks, predictions only), prints the
#                         numbers and stops. No k search, no validation Brier, no
#                         variant score, and no file is written.
#   RUN_VARIANT <- TRUE   additionally runs 5.2 and 5.5 and writes
#                         analysis/stage1-backup-shrink-result.md and
#                         analysis/stage1-backup-shrink-kcurves.csv (the audit CSV of
#                         inner curves), and nothing else. Refuses to run if the result
#                         file already exists or if this script or R/ differ from HEAD.
#
# Run from the repo root of the main checkout so its renv library is used. results.rds is
# gitignored and read, read-only, from the main checkout:
#   Rscript analysis/stage1_backup_shrink.R
#   (or RESULTS_PATH=~/Documents/nfl-drivers/data/cache/results.rds Rscript ...)

RUN_VARIANT <- FALSE

suppressPackageStartupMessages(library(dplyr))
source("R/features.R")     # FEATURE_GROUPS, BINARY_FEATURES
source("R/models.R")       # MODEL_SPECS, fit_scaler(), apply_scaler(), fit_models(), predict_models()
source("R/validate.R")     # walk_forward()

RESULTS_PATH <- path.expand(Sys.getenv("RESULTS_PATH", "~/Documents/nfl-drivers/data/cache/results.rds"))
RESULTS_SHA256 <- "775a32c6e681a88b3f585c140affc46985081caa13dbcadf094a65206f6cbcf0"
DIAG_COMMIT <- "53499f9"
DIAG_BRIER_EXACT <- 0.22000474003091722   # Changes 2026-11-29 item 1
DIAG_N <- 2227L
BRIER_TOL <- 1e-9
IDENTITY_TOL <- 1e-6
TEST_SEASONS <- 2018:2025
TRAIN_START <- 2010L
K_GRID <- round(seq(0, 1, by = 0.05), 2)
K_TIE_TOL <- 1e-12
GATE_OVERALL <- 0.0005
GATE_QBCHANGE <- 0
OUT_MD <- "analysis/stage1-backup-shrink-result.md"
OUT_CSV <- "analysis/stage1-backup-shrink-kcurves.csv"
stopifnot(length(K_GRID) == 21, K_GRID[1] == 0, K_GRID[21] == 1)

git <- function(...) system2("git", c(...), stdout = TRUE)
sha256 <- function(path) sub(" .*", "", system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))

# --- copied helpers, verified against their frozen sources ---------------------------
# Copied unchanged from analysis/R/helpers.R at 53499f9
# (blob eba97275ee3313bc8434270a68ce11690eb39067).

# Per-game losses. Ties are y = 0.5 throughout (repo and forecast-lab convention).
add_losses <- function(d) {
  d |>
    mutate(p = pmin(pmax(pred_win, 1e-6), 1 - 1e-6),
           brier = (win - pred_win)^2,
           ll = -(win * log(p) + (1 - win) * log(1 - p)),
           ae = abs(margin - pred_margin),
           sq = (margin - pred_margin)^2)
}

summarise_scores <- function(d) {
  d |>
    summarise(n_games = n(),
              n_ties = sum(win == 0.5),
              mae = mean(ae), rmse = sqrt(mean(sq)),
              brier = mean(brier), log_loss = mean(ll),
              accuracy = mean(((pred_win > 0.5) == (win == 1))[win != 0.5]),
              .groups = "drop")
}

# Paired season-week block bootstrap, the same resampling as R/bootstrap.R's
# paired_bootstrap() (same seed, same draw matrix), extended to Brier and MAE.
# a, b: data frames with game_id, season, week and the add_losses() columns.
# Differences are b minus a (positive = b worse).
paired_block_boot <- function(a, b, n_boot = 2000, seed = 1) {
  j <- inner_join(select(a, game_id, season, week, brier, ll, ae, sq),
                  select(b, game_id, season, week, brier, ll, ae, sq),
                  by = c("game_id", "season", "week"), suffix = c("_a", "_b"))
  j <- j[stats::complete.cases(j[c("brier_a", "brier_b", "ll_a", "ll_b")]), ]
  # Win-only models (Elo, QB-001, moneyline) have no margin: margin diffs are NA then.
  has_margin <- !anyNA(j[c("ae_a", "ae_b")])
  if (!has_margin) j[c("ae_a", "ae_b", "sq_a", "sq_b")] <- 0
  wk <- j |>
    group_by(season, week) |>
    summarise(n = n(), across(c(brier_a, brier_b, ll_a, ll_b, ae_a, ae_b, sq_a, sq_b), sum),
              .groups = "drop")
  sums <- as.matrix(wk[c("n", "brier_a", "brier_b", "ll_a", "ll_b", "ae_a", "ae_b", "sq_a", "sq_b")])
  k <- nrow(wk)
  counts <- withr::with_seed(seed, apply(
    matrix(sample.int(k, k * n_boot, replace = TRUE), nrow = k), 2, tabulate, nbins = k))
  draws <- crossprod(matrix(counts, nrow = k), sums)
  total <- matrix(colSums(sums), nrow = 1, dimnames = list(NULL, colnames(sums)))
  dm <- function(s, m) unname((s[, paste0(m, "_b")] - s[, paste0(m, "_a")]) / s[, "n"])
  drmse <- function(s) unname(sqrt(s[, "sq_b"] / s[, "n"]) - sqrt(s[, "sq_a"] / s[, "n"]))
  ci <- function(x) unname(stats::quantile(x, c(0.025, 0.975), na.rm = TRUE))
  out <- tibble(n_games = as.integer(total[, "n"]), n_weeks = k)
  for (m in c("brier", "ll", "ae")) {
    bt <- dm(draws, m)
    out[[paste0("d_", m)]] <- dm(total, m)
    out[[paste0("d_", m, "_lo")]] <- ci(bt)[1]
    out[[paste0("d_", m, "_hi")]] <- ci(bt)[2]
    out[[paste0("p_b_worse_", m)]] <- mean(bt > 0)
  }
  bt <- drmse(draws)
  out$d_rmse <- drmse(total); out$d_rmse_lo <- ci(bt)[1]; out$d_rmse_hi <- ci(bt)[2]
  if (!has_margin) {
    out <- mutate(out, across(c(starts_with("d_ae"), starts_with("d_rmse"), p_b_worse_ae),
                              ~ NA_real_))
  }
  out
}

# Copied unchanged from analysis/02_calibration.R at 53499f9
# (blob d220206df436a7685e95e38d3e253ca4a3f945c0).
recal <- function(x) {
  f <- suppressWarnings(stats::glm(win ~ qlogis(pmin(pmax(pred_win, 1e-6), 1 - 1e-6)),
                                   data = x, family = stats::quasibinomial()))
  c(intercept = unname(coef(f)[1]), slope = unname(coef(f)[2]),
    fav_gap = mean(x$y_fav - x$p_fav), sharpness = mean(abs(x$pred_win - 0.5)))
}
boot_recal <- function(x, n_boot = 1000, seed = 1) {
  x$blk <- paste(x$season, x$week)
  blks <- split(seq_len(nrow(x)), x$blk)
  est <- recal(x)
  draws <- withr::with_seed(seed, t(replicate(n_boot, {
    idx <- unlist(blks[sample.int(length(blks), length(blks), replace = TRUE)], use.names = FALSE)
    recal(x[idx, ])
  })))
  q <- apply(draws, 2, stats::quantile, c(0.025, 0.975))
  tibble(n = nrow(x),
         slope = est[["slope"]], slope_lo = q[1, "slope"], slope_hi = q[2, "slope"],
         intercept = est[["intercept"]], int_lo = q[1, "intercept"], int_hi = q[2, "intercept"],
         fav_gap = est[["fav_gap"]], fav_gap_lo = q[1, "fav_gap"], fav_gap_hi = q[2, "fav_gap"],
         sharpness = est[["sharpness"]])
}

# Verify: the source files' blobs at 53499f9 are the pinned ones, and each copied
# function is token-for-token the same code as the definition in that blob.
frozen_fun <- function(path, name) {
  exprs <- parse(text = git("show", paste0(DIAG_COMMIT, ":", path)), keep.source = FALSE)
  for (e in exprs) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name))) {
      return(eval(e[[3]], baseenv()))
    }
  }
  stop("No definition of ", name, " in ", path, " at ", DIAG_COMMIT, call. = FALSE)
}
same_code <- function(f, g) identical(deparse(f), deparse(g))
FROZEN <- list(
  list(path = "analysis/R/helpers.R", blob = "eba97275ee3313bc8434270a68ce11690eb39067",
       funs = c("add_losses", "summarise_scores", "paired_block_boot")),
  list(path = "analysis/02_calibration.R", blob = "d220206df436a7685e95e38d3e253ca4a3f945c0",
       funs = c("recal", "boot_recal")))
for (src in FROZEN) {
  blob <- git("rev-parse", paste0(DIAG_COMMIT, ":", src$path))
  if (!identical(blob, src$blob)) stop(src$path, " blob is ", blob, ", expected ", src$blob, call. = FALSE)
  for (fn in src$funs) {
    if (!same_code(get(fn), frozen_fun(src$path, fn))) {
      stop(fn, " differs from ", src$path, " at ", DIAG_COMMIT, call. = FALSE)
    }
  }
}
cat(sprintf("Copied helpers match: analysis/R/helpers.R blob %s; analysis/02_calibration.R blob %s.\n",
            FROZEN[[1]]$blob, FROZEN[[2]]$blob))

# Full-precision diagnosis Brier (Changes item 1), read from Table A at 53499f9.
tableA <- utils::read.csv(text = git("show", paste0(DIAG_COMMIT, ":analysis/output/tableA_2018_2025.csv")))
diag_brier <- tableA$brier[tableA$model == "full_qb"]
stopifnot(length(diag_brier) == 1, tableA$n_games[tableA$model == "full_qb"] == DIAG_N,
          diag_brier == DIAG_BRIER_EXACT)

# --- code state ---------------------------------------------------------------------
head_sha <- git("rev-parse", "HEAD")
dirty <- git("status", "--porcelain", "--", "analysis/stage1_backup_shrink.R", "R/")
if (RUN_VARIANT) {
  if (file.exists(OUT_MD)) stop(OUT_MD, " already exists: Stage 1 is run once (prereg 5.6).", call. = FALSE)
  if (length(dirty) > 0) stop("This script or R/ differs from HEAD; commit before the variant run.", call. = FALSE)
}

# --- 5.1 data: hash, then drop 2026 at once -------------------------------------------
results_sha <- sha256(RESULTS_PATH)
if (!identical(results_sha, RESULTS_SHA256)) {
  stop("results.rds sha256 is ", results_sha, ", expected ", RESULTS_SHA256, call. = FALSE)
}
res <- readRDS(RESULTS_PATH)
results_created <- format(res$created, tz = "UTC", usetz = TRUE)
results_code <- res$code_sha
feat <- res$features_ridge
feat <- feat[feat$season <= 2025, ]
rm(res)
stopifnot(max(feat$season) == 2025, !anyNA(feat$margin))

# --- 3.1 notation ---------------------------------------------------------------------
QB_FLAGS <- c("home_qb_changed", "away_qb_changed", "home_qb_backup", "away_qb_backup")
VARS_QB <- MODEL_SPECS$full_qb
VARS_NOFLAG <- setdiff(VARS_QB, QB_FLAGS)
stopifnot(length(VARS_QB) == 23, length(VARS_NOFLAG) == 19, all(QB_FLAGS %in% VARS_QB),
          all(QB_FLAGS %in% BINARY_FEATURES))
flag_mat <- as.matrix(feat[QB_FLAGS])
stopifnot(!anyNA(flag_mat), all(flag_mat %in% c(0, 1)))
# G2's QB-change definition: qb_change_game == 1 is the same as "any flag is 1".
stopifnot(all(feat$qb_change_game == as.numeric(rowSums(flag_mat == 1) > 0)))

seasons_of <- function(lo, hi) feat[feat$season >= lo & feat$season <= hi, ]
assert_seasons <- function(rows, lo, hi) {
  s <- sort(unique(rows$season))
  if (!identical(as.integer(s), as.integer(lo:hi))) {
    stop(sprintf("Fit rows cover seasons %s, expected %d-%d", paste(s, collapse = ","), lo, hi), call. = FALSE)
  }
}
# Prediction rows without outcome columns, so no prediction step can read an outcome.
predictors_only <- function(rows) rows[, setdiff(names(rows), c("margin", "win")), drop = FALSE]

# F(T): the unmodified full_qb fit, tagged with the seasons it was fit on.
fit_full <- function(lo, hi) {
  rows <- seasons_of(lo, hi)
  assert_seasons(rows, lo, hi)
  f <- fit_models(rows, VARS_QB)
  f$seasons <- lo:hi
  f
}

# beta-hat_{m,i}: model m's own coefficient on flag i; 0 if the flag was dropped by the
# no-variation filter or its coefficient is NA (3.1).
flag_coefs <- function(full_fit, model) {
  cf <- stats::coef(full_fit[[model]])
  b <- stats::setNames(rep(0, length(QB_FLAGS)), QB_FLAGS)
  present <- intersect(QB_FLAGS, names(cf))
  b[present] <- cf[present]
  b[is.na(b)] <- 0
  b
}
# f-hat_m(r) = sum_i beta-hat_{m,i} * flag_i(r), from the raw (unscaled) 0/1 flags.
flag_effect <- function(rows, b) as.vector(as.matrix(rows[QB_FLAGS]) %*% b[QB_FLAGS])

# S(T, k, F) (3.3). The offsets are model-specific (3.2): the margin model uses the
# margin model's flag coefficients (points), the win model the win model's (log-odds).
fit_shrunk <- function(lo, hi, k, full_fit) {
  stopifnot(identical(full_fit$seasons, lo:hi), k >= 0, k <= 1)
  rows <- seasons_of(lo, hi)
  assert_seasons(rows, lo, hi)
  train <- rows[!is.na(rows$margin), ]
  vars <- VARS_NOFLAG[vapply(VARS_NOFLAG, function(v) length(unique(train[[v]])) > 1, logical(1))]
  scaler <- fit_scaler(train, vars)
  d <- apply_scaler(train, scaler)
  b <- list(margin = flag_coefs(full_fit, "margin"), win = flag_coefs(full_fit, "win"))
  d$.off_margin <- k * flag_effect(train, b$margin)
  d$.off_win <- k * flag_effect(train, b$win)
  list(seasons = lo:hi, k = k, vars = vars, scaler = scaler, b = b,
       margin = stats::lm(stats::reformulate(c(vars, "offset(.off_margin)"), response = "margin"), data = d),
       win = stats::glm(stats::reformulate(c(vars, "offset(.off_win)"), response = "win"), data = d,
                        family = stats::quasibinomial()))
}

predict_shrunk <- function(fit, rows, season) {
  stopifnot(all(rows$season == season), max(fit$seasons) < season,
            !any(c("margin", "win") %in% names(rows)))
  d <- apply_scaler(rows, fit$scaler)
  d$.off_margin <- fit$k * flag_effect(rows, fit$b$margin)
  d$.off_win <- fit$k * flag_effect(rows, fit$b$win)
  # predict() includes the formula's offset term, evaluated on d.
  tibble(game_id = rows$game_id, season = rows$season, week = rows$week,
         pred_margin = unname(stats::predict(fit$margin, newdata = d)),
         pred_win = stats::plogis(unname(stats::predict(fit$win, newdata = d, type = "link"))))
}

# --- 5.3.1 baseline reproduction --------------------------------------------------------
fit_log <- new.env()
fit_log$ranges <- list()
logged_fit <- function(train, vars) {
  fit_log$ranges[[length(fit_log$ranges) + 1]] <- range(train$season)
  fit_models(train, vars)
}
base <- walk_forward(feat, VARS_QB, TEST_SEASONS, train_start = TRAIN_START, fit_fn = logged_fit) |>
  add_losses()
stopifnot(identical(lapply(fit_log$ranges, as.integer),
                    lapply(TEST_SEASONS - 1L, function(h) c(TRAIN_START, h))))
base_n <- nrow(base)
base_na <- sum(is.na(base$pred_win))
base_brier <- mean(base$brier)
base_diff <- base_brier - diag_brier
cat(sprintf("5.3.1 baseline: n = %d (expected %d), missing pred_win = %d, Brier = %.17f, expected %.17f, diff = %+.3e (tol %.0e)\n",
            base_n, DIAG_N, base_na, base_brier, diag_brier, base_diff, BRIER_TOL))
if (base_n != DIAG_N || base_na != 0 || !is.finite(base_diff) || abs(base_diff) > BRIER_TOL) {
  stop("5.3.1 FAILED: baseline does not reproduce the diagnosis. Nothing else is run.", call. = FALSE)
}
cat("5.3.1 PASS\n")

# --- 5.3.2 identity checks (predictions only; no outcome is read, no score computed) ----
ref_k1 <- select(base, game_id, pred_margin, pred_win)
ref_k0 <- walk_forward(feat, VARS_NOFLAG, TEST_SEASONS, train_start = TRAIN_START) |>
  select(game_id, pred_margin, pred_win)
id_preds <- bind_rows(lapply(TEST_SEASONS, function(y) {
  f_o <- fit_full(TRAIN_START, y - 1)
  x <- predictors_only(feat[feat$season == y, ])
  bind_rows(mutate(predict_shrunk(fit_shrunk(TRAIN_START, y - 1, 1, f_o), x, y), k = 1),
            mutate(predict_shrunk(fit_shrunk(TRAIN_START, y - 1, 0, f_o), x, y), k = 0))
}))
max_diff <- function(p, ref) {
  j <- inner_join(p, ref, by = "game_id", suffix = c("", "_ref"))
  stopifnot(nrow(j) == nrow(ref), nrow(p) == nrow(ref), !anyNA(j))
  c(pred_win = max(abs(j$pred_win - j$pred_win_ref)),
    pred_margin = max(abs(j$pred_margin - j$pred_margin_ref)))
}
chk_a <- max_diff(filter(id_preds, k == 1), ref_k1)
chk_b <- max_diff(filter(id_preds, k == 0), ref_k0)
cat(sprintf("5.3.2 (a) k = 1 vs full_qb:            max |diff| pred_win = %.3e, pred_margin = %.3e (tol %.0e)\n",
            chk_a[["pred_win"]], chk_a[["pred_margin"]], IDENTITY_TOL))
cat(sprintf("5.3.2 (b) k = 0 vs walk_forward(19 vars): max |diff| pred_win = %.3e, pred_margin = %.3e (tol %.0e)\n",
            chk_b[["pred_win"]], chk_b[["pred_margin"]], IDENTITY_TOL))
if (any(c(chk_a, chk_b) > IDENTITY_TOL)) {
  stop("5.3.2 FAILED: implementation bug. Fix and record under Changes before the variant is scored.", call. = FALSE)
}
cat("5.3.2 PASS\n")

if (!RUN_VARIANT) {
  cat("RUN_VARIANT is FALSE: stopping after 5.3.1 and 5.3.2. No k search, no validation Brier, no variant score, no files written.\n")
  quit(save = "no", status = 0)
}

# ======================================================================================
# Everything below runs only with RUN_VARIANT <- TRUE.
# ======================================================================================

# --- 5.2 folds: k search on season Y-1 (fits on <= Y-2), final fit on <= Y-1 ----------
# Tie rule: lowest validation Brier; values within 1e-12 of it go to the larger k.
pick_k <- function(k, brier) max(k[brier <= min(brier) + K_TIE_TOL])

curves <- list()
k_star <- numeric(0)
variant <- bind_rows(lapply(TEST_SEASONS, function(y) {
  # 1. k search, training data only.
  f_i <- fit_full(TRAIN_START, y - 2)                   # search f-hat from full_qb on <= Y-2
  v <- feat[feat$season == y - 1, ]
  v_x <- predictors_only(v)
  curve <- bind_rows(lapply(K_GRID, function(k) {
    p <- predict_shrunk(fit_shrunk(TRAIN_START, y - 2, k, f_i), v_x, y - 1)
    j <- inner_join(p, select(v, game_id, win), by = "game_id")
    stopifnot(nrow(j) == nrow(v), !anyNA(j$pred_win))
    tibble(fold = y, validation_season = y - 1L, k = k, validation_brier = mean((j$win - j$pred_win)^2))
  }))
  ks <- pick_k(curve$k, curve$validation_brier)
  curves[[as.character(y)]] <<- mutate(curve, chosen = k == ks)
  k_star[[as.character(y)]] <<- ks
  # 2. Final fit: f-hat recomputed from full_qb on <= Y-1, not carried over.
  f_o <- fit_full(TRAIN_START, y - 1)
  predict_shrunk(fit_shrunk(TRAIN_START, y - 1, ks, f_o), predictors_only(feat[feat$season == y, ]), y)
}))
k_star <- unlist(k_star)

# Audit CSV of inner curves (5.4, Changes item 2): written, then re-read only to verify
# each fold's argmin. Never summed, averaged or plotted across seasons.
curves_df <- bind_rows(curves)
utils::write.csv(curves_df, OUT_CSV, row.names = FALSE)
audit <- utils::read.csv(OUT_CSV)
for (y in TEST_SEASONS) {
  a <- audit[audit$fold == y, ]
  stopifnot(nrow(a) == length(K_GRID), all(a$validation_season == y - 1),
            isTRUE(all.equal(sort(a$k), K_GRID)),
            pick_k(a$k, a$validation_brier) == k_star[[as.character(y)]],
            sum(a$chosen) == 1, a$k[a$chosen] == k_star[[as.character(y)]])
}

# --- score the variant (each season at its own k*_Y only) -----------------------------
variant <- variant |>
  inner_join(select(feat, game_id, margin, win), by = "game_id") |>
  add_losses()
stopifnot(nrow(variant) == base_n, setequal(variant$game_id, base$game_id), !anyNA(variant$pred_win))

chg_ids <- feat$game_id[feat$qb_change_game == 1]
overall <- paired_block_boot(base, variant)
qbchange <- paired_block_boot(filter(base, game_id %in% chg_ids), filter(variant, game_id %in% chg_ids))
seasons <- bind_rows(lapply(TEST_SEASONS, function(s) {
  b <- filter(base, season == s); v <- filter(variant, season == s)
  bind_cols(tibble(season = s, k = k_star[[as.character(s)]], brier_base = mean(b$brier),
                   brier_var = mean(v$brier)),
            paired_block_boot(b, v))
}))
s_base <- summarise_scores(base); s_var <- summarise_scores(variant)
s_base_q <- summarise_scores(filter(base, game_id %in% chg_ids))
s_var_q <- summarise_scores(filter(variant, game_id %in% chg_ids))

# Calibration slope in QB-change games (7.1), with the columns recal() expects, built as
# in analysis/02_calibration.R.
calib_input <- function(d) {
  filter(d, game_id %in% chg_ids) |>
    mutate(fav_home = pred_win >= 0.5,
           p_fav = ifelse(fav_home, pred_win, 1 - pred_win),
           y_fav = ifelse(fav_home, win, 1 - win))
}
cal_base <- boot_recal(calib_input(base))
cal_var <- boot_recal(calib_input(variant))

# --- 5.5 gate (point estimates) -------------------------------------------------------
pass_g1 <- overall$d_brier <= GATE_OVERALL
pass_g2 <- qbchange$d_brier <= GATE_QBCHANGE
pass_g3 <- any(k_star < 1)
stage1_pass <- pass_g1 && pass_g2 && pass_g3

# --- write result ---------------------------------------------------------------------
f <- function(x, d = 4) formatC(x, format = "f", digits = d)
sg <- function(x, d = 5) sprintf(paste0("%+.", d, "f"), x)
ci <- function(lo, hi, d = 5) sprintf("(%s, %s)", sg(lo, d), sg(hi, d))
pf <- function(ok) if (ok) "PASS" else "FAIL"
n_fmt <- function(x) format(x, big.mark = ",")

lines <- c(
  "# Stage 1 result: full_qb_shrink vs full_qb (development gate)",
  "",
  sprintf("Pre-registration: `analysis/prereg-backup-shrink.md`, section 5 and the 2026-11-29 Changes entry, run once as written. Script: `analysis/stage1_backup_shrink.R` at commit `%s` (clean for the script and `R/`).", head_sha),
  "",
  "## Setup",
  "",
  sprintf("- Data: `data/cache/results.rds` from the main checkout, read-only. Created %s, code `%s`. sha256 `%s` (matches the prereg).", results_created, substr(results_code, 1, 7), results_sha),
  "- 2026 rows were dropped right after the file was read; no 2026 game was used.",
  sprintf("- Baseline `full_qb`: %d variables. Variant `full_qb_shrink`: `full_qb` minus the four QB flags (%d variables), refit with offsets k * f-hat_m, model-specific (win: log-odds, margin: points).", length(VARS_QB), length(VARS_NOFLAG)),
  "- Each test season Y: k searched on season Y-1 over {0, 0.05, ..., 1} with f-hat from `full_qb` fit on seasons <= Y-2; final f-hat recomputed from `full_qb` fit on <= Y-1. Ties within 1e-12 go to the larger k.",
  "- QB-change games: `qb_change_game == 1` (any of the four flags is 1).",
  "- Paired season-week block bootstrap (`paired_block_boot()`, copied unchanged from `analysis/R/helpers.R` at `53499f9`), 2,000 draws, seed 1. Differences are variant minus baseline (negative = variant better). Ties are y = 0.5.",
  "",
  "## Checks (run before the variant)",
  "",
  sprintf("- 5.3.1 baseline: %s games (expected %s), %d missing `pred_win`, Brier %.17f vs %.17f (Table A at `53499f9`), difference %+.3e (tolerance 1e-9). PASS.",
          n_fmt(base_n), n_fmt(DIAG_N), base_na, base_brier, diag_brier, base_diff),
  sprintf("- 5.3.2 (a) k = 1 vs `full_qb`: max |diff| `pred_win` %.3e, `pred_margin` %.3e. PASS.", chk_a[["pred_win"]], chk_a[["pred_margin"]]),
  sprintf("- 5.3.2 (b) k = 0 vs `walk_forward(feat, VARS_NOFLAG, 2018:2025)`: max |diff| `pred_win` %.3e, `pred_margin` %.3e. PASS.", chk_b[["pred_win"]], chk_b[["pred_margin"]]),
  "",
  "## Chosen k per fold",
  "",
  "| Test season | k search: fit on | validated on | k*_Y |",
  "|---|---|---|---|",
  sprintf("| %d | 2010-%d | %d | %s |", TEST_SEASONS, TEST_SEASONS - 2L, TEST_SEASONS - 1L, f(k_star, 2)),
  "",
  sprintf("The audit CSV of inner curves is `%s`. Per the prereg it is used only to verify each fold's argmin (verified) and is not reported as a result.", OUT_CSV),
  "",
  "## Result",
  "",
  "| Games | n | Brier full_qb | Brier full_qb_shrink | Change (95% CI) |",
  "|---|---|---|---|---|",
  sprintf("| All | %s | %s | %s | %s %s |", n_fmt(overall$n_games), f(s_base$brier), f(s_var$brier), sg(overall$d_brier), ci(overall$d_brier_lo, overall$d_brier_hi)),
  sprintf("| QB-change | %s | %s | %s | %s %s |", n_fmt(qbchange$n_games), f(s_base_q$brier), f(s_var_q$brier), sg(qbchange$d_brier), ci(qbchange$d_brier_lo, qbchange$d_brier_hi)),
  "",
  "Secondary, report only (not part of the gate):",
  "",
  "| Games | Log loss full_qb | Log loss full_qb_shrink | Change (95% CI) | MAE full_qb | MAE full_qb_shrink | Change (95% CI) |",
  "|---|---|---|---|---|---|---|",
  sprintf("| All | %s | %s | %s %s | %s | %s | %s %s |", f(s_base$log_loss), f(s_var$log_loss), sg(overall$d_ll), ci(overall$d_ll_lo, overall$d_ll_hi),
          f(s_base$mae, 3), f(s_var$mae, 3), sg(overall$d_ae, 3), ci(overall$d_ae_lo, overall$d_ae_hi, 3)),
  sprintf("| QB-change | %s | %s | %s %s | %s | %s | %s %s |", f(s_base_q$log_loss), f(s_var_q$log_loss), sg(qbchange$d_ll), ci(qbchange$d_ll_lo, qbchange$d_ll_hi),
          f(s_base_q$mae, 3), f(s_var_q$mae, 3), sg(qbchange$d_ae, 3), ci(qbchange$d_ae_lo, qbchange$d_ae_hi, 3)),
  "",
  "Calibration slope in QB-change games (logistic recalibration as in `analysis/02_calibration.R` at `53499f9`; season-week block bootstrap, 1,000 draws, seed 1):",
  "",
  "| Model | n | Slope (95% CI) |",
  "|---|---|---|",
  sprintf("| full_qb | %s | %s (%s, %s) |", n_fmt(cal_base$n), f(cal_base$slope, 3), f(cal_base$slope_lo, 3), f(cal_base$slope_hi, 3)),
  sprintf("| full_qb_shrink | %s | %s (%s, %s) |", n_fmt(cal_var$n), f(cal_var$slope, 3), f(cal_var$slope_lo, 3), f(cal_var$slope_hi, 3)),
  "",
  "### Per season (all games)",
  "",
  "| Season | k*_Y | n | Brier full_qb | Brier full_qb_shrink | Change (95% CI) |",
  "|---|---|---|---|---|---|",
  sprintf("| %d | %s | %d | %s | %s | %s %s |", seasons$season, f(seasons$k, 2), seasons$n_games, f(seasons$brier_base), f(seasons$brier_var),
          sg(seasons$d_brier), ci(seasons$d_brier_lo, seasons$d_brier_hi)),
  "",
  "## Gate",
  "",
  "| Criterion | Threshold | Actual | Result |",
  "|---|---|---|---|",
  sprintf("| G1 overall Brier change (point estimate) | <= %s | %s | %s |", sg(GATE_OVERALL, 4), sg(overall$d_brier, 6), pf(pass_g1)),
  sprintf("| G2 QB-change Brier change (point estimate) | <= %s | %s | %s |", f(GATE_QBCHANGE, 0), sg(qbchange$d_brier, 6), pf(pass_g2)),
  sprintf("| G3 k*_Y < 1 in at least one fold | >= 1 of 8 | %d of 8 | %s |", sum(k_star < 1), pf(pass_g3)),
  "",
  sprintf("**STAGE 1 %s.**", pf(stage1_pass)),
  "",
  if (stage1_pass) {
    "Per the prereg (section 8), a pass only allows the freeze (6.1) and, if k_F < 1, the forward check. These seasons were already seen and use actual starters, so a pass is not evidence for keeping `full_qb_shrink`."
  } else if (!pass_g3) {
    "k*_Y = 1 in all 8 folds: the variant is the baseline. NO CHANGE, which counts as FAIL. Per the prereg (section 8): stop, keep `full_qb` unchanged, no freeze or forward check, no further flag variants on 2018-2025; move to the v2 project."
  } else {
    "Per the prereg (section 8): stop, keep `full_qb` unchanged, no freeze or forward check, no further flag-shrinkage or flag-removal variants on 2018-2025; move to the v2 project."
  }
)
writeLines(lines, OUT_MD)
cat(sprintf("k*_Y: %s. Overall change %+.6f, QB-change change %+.6f. STAGE 1 %s. Wrote %s and %s\n",
            paste(f(k_star, 2), collapse = " "), overall$d_brier, qbchange$d_brier, pf(stage1_pass), OUT_MD, OUT_CSV))
