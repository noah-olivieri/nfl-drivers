# Shared helpers for the 2026-11 diagnosis. Read-only: nothing here writes outside
# analysis/output/. Run every script from the nfl-drivers repo root.
#
# Inputs (see analysis/diagnosis-2026-11.md, "Inputs"):
#   data/cache/results.rds          saved by `Rscript run.R` (2026-10-20, code 9aa3b11, clean)
#   data/cache/schedules_<yr>.rds   nflverse schedule cache (game_type, closing moneylines)
#   data/cache/pbp_<yr>.rds         nflverse play-by-play cache (miss audit only)
#   QB001_GAMES   forecast-lab local run output qb001-backup-flag-v1/games.jsonl (gitignored there)
#   FL_DIR        a forecast-lab checkout (main at be84e38 for the numbers in the report)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
})

OUT_DIR <- "analysis/output"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

QB001_GAMES <- Sys.getenv(
  "QB001_GAMES",
  path.expand("~/Documents/forecast-lab/data/research/runs/qb001-backup-flag-v1/games.jsonl"))
FL_DIR <- Sys.getenv("FL_DIR", path.expand("~/Documents/forecast-lab"))

BACKTEST_SEASONS <- 2018:2025   # 2026 is the live season; weeks 1-6 of it sit in results.rds

load_results <- function(path = "data/cache/results.rds") readRDS(path)

# Schedule columns the repo's features drop: game type, kickoff time, closing
# moneylines and the starter names. Raw nflverse game_ids are kept, as in features.
load_sched_info <- function(seasons = 2009:2026, cache_dir = "data/cache") {
  map_dfr(seasons, function(y) {
    s <- readRDS(file.path(cache_dir, sprintf("schedules_%d.rds", y)))
    s |>
      transmute(game_id, season, game_type, week, gameday, gametime, weekday,
                home_team = nflreadr::clean_team_abbrs(home_team, current_location = TRUE),
                away_team = nflreadr::clean_team_abbrs(away_team, current_location = TRUE),
                home_score, away_score, location, spread_line,
                home_moneyline, away_moneyline, home_qb_id, away_qb_id,
                home_qb_name, away_qb_name, temp_raw = temp, wind_raw = wind, roof)
  })
}

# American odds -> implied probability; two-way devig by normalising.
american_to_prob <- function(o) ifelse(o < 0, -o / (-o + 100), 100 / (o + 100))
devig_home <- function(home_ml, away_ml) {
  ph <- american_to_prob(home_ml); pa <- american_to_prob(away_ml)
  ph / (ph + pa)
}

# QB-001 run output: frozen Elo (p_elo) and Elo+flag at the chosen penalty. The chosen
# penalty (2 points) is index 3 of `p` (penalties 0..8); this is checked against the
# QB-001 report's 2015-2023 Brier in 01_backtest_tables.R.
load_qb001 <- function(path = QB001_GAMES, penalty_index = 3L) {
  if (!file.exists(path)) stop("QB-001 games.jsonl not found at ", path, call. = FALSE)
  lines <- readLines(path)
  rows <- lapply(lines, jsonlite::fromJSON)
  tibble(
    game_id = vapply(rows, `[[`, "", "game_id"),
    season = vapply(rows, function(r) as.integer(r$season), 1L),
    game_type = vapply(rows, `[[`, "", "game_type"),
    kickoff_utc = vapply(rows, `[[`, "", "kickoff"),
    y_qb001 = vapply(rows, function(r) as.numeric(r$y), 1),
    p_elo = vapply(rows, function(r) as.numeric(r$p_elo), 1),
    p_qb001 = vapply(rows, function(r) as.numeric(r$p[[penalty_index]]), 1),
    home_flag = vapply(rows, function(r) isTRUE(r$home_flag), TRUE),
    away_flag = vapply(rows, function(r) isTRUE(r$away_flag), TRUE)
  )
}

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

week_band <- function(week, game_type) {
  case_when(game_type != "REG" ~ "playoffs",
            week <= 4 ~ "wk 1-4",
            week <= 9 ~ "wk 5-9",
            week <= 13 ~ "wk 10-13",
            TRUE ~ "wk 14-18")
}

fmt <- function(x, d = 4) formatC(x, format = "f", digits = d)
write_out <- function(df, name) {
  readr::write_csv(df, file.path(OUT_DIR, name))
  invisible(df)
}
