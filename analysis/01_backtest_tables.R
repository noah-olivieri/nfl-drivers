# Table A: historical walk-forward comparison, paired comparisons, season / week /
# game-type splits. Run from the repo root:
#   Rscript analysis/01_backtest_tables.R
# Reads data/cache/results.rds, data/cache/schedules_*.rds and QB-001's games.jsonl.
# Writes analysis/output/*.csv and analysis/output/backtest_preds.rds.

source("analysis/R/helpers.R")
source("R/bootstrap.R")   # repo's paired_bootstrap(), used only as a reproduction check

res <- load_results()
info <- load_sched_info()
cat("results.rds created", format(res$created), "code", res$code_sha,
    "dirty", res$code_dirty, "\n")

feat <- res$features_ridge
stopifnot(all(feat$game_id %in% info$game_id))
gi <- select(info, game_id, game_type, gameday, gametime, home_team, away_team,
             home_moneyline, away_moneyline)

# --- model predictions, one long table --------------------------------------
repo_models <- c(base = "base", full = "full_ridge", full_qb = "full_qb_ridge",
                 market = "market", market_qb = "market_qb", closing_spread = "spread_only",
                 full_rolling = "full_rolling", full_qb_rolling = "full_qb_rolling")
preds <- imap_dfr(repo_models, function(src, name) {
  mutate(res$preds[[src]], model = name, .before = 1)
})

# Prior-games baseline: every completed game (2010 on) dated strictly before this one.
# Win prob = prior home-win rate (ties 0.5); margin = prior mean home margin.
done <- info |>
  filter(season >= 2010, !is.na(home_score), !is.na(away_score)) |>
  mutate(gameday = as.Date(gameday), margin = home_score - away_score,
         win = case_when(margin > 0 ~ 1, margin < 0 ~ 0, TRUE ~ 0.5))
by_day <- done |>
  group_by(gameday) |>
  summarise(n = n(), w = sum(win), m = sum(margin), .groups = "drop") |>
  arrange(gameday) |>
  mutate(cn = cumsum(n) - n, cw = cumsum(w) - w, cm = cumsum(m) - m)
prior <- feat |>
  mutate(gameday = as.Date(gameday)) |>
  left_join(select(by_day, gameday, cn, cw, cm), by = "gameday") |>
  transmute(model = "prior_games", game_id, season, week, margin, win,
            pred_margin = cm / cn, pred_win = cw / cn)

# Closing moneyline (nflverse; book and exact time not recorded, treated as closing),
# devigged by normalisation. Win probability only.
# Its margin is implied by inverting the same win ~ spread logistic that the repo's
# spread benchmark fits on prior seasons (R/validate.R spread_benchmark()), refit per
# test season on 2010..Y-1.
implied_margin <- function(p, season) {
  out <- rep(NA_real_, length(p))
  for (y in unique(season)) {
    tr <- feat[feat$season >= 2010 & feat$season < y & !is.na(feat$spread) & !is.na(feat$win), ]
    if (nrow(tr) == 0) next
    b <- coef(suppressWarnings(stats::glm(win ~ spread, data = tr, family = stats::quasibinomial())))
    i <- season == y
    out[i] <- (qlogis(p[i]) - b[[1]]) / b[[2]]
  }
  out
}
ml <- feat |>
  left_join(gi, by = "game_id") |>
  transmute(model = "closing_moneyline", game_id, season, week, margin, win,
            pred_win = devig_home(home_moneyline, away_moneyline)) |>
  mutate(pred_margin = implied_margin(pred_win, season), .before = pred_win)

# Elo and QB-001 (forecast-lab research run; 2006-2023 only, 2024-25 is its holdout).
qb1 <- load_qb001()
elo <- feat |>
  inner_join(select(qb1, game_id, y_qb001, p_elo, p_qb001), by = "game_id")
stopifnot(all(elo$y_qb001 == elo$win))
elo_long <- bind_rows(
  transmute(elo, model = "elo", game_id, season, week, margin, win,
            pred_margin = NA_real_, pred_win = p_elo),
  transmute(elo, model = "qb001", game_id, season, week, margin, win,
            pred_margin = NA_real_, pred_win = p_qb001))

# Check: QB-001's own 2015-2023 Brier (report: Elo 0.223733, Elo+flag 0.222079).
chk <- qb1 |> filter(season %in% 2015:2023) |>
  summarise(elo = mean((y_qb001 - p_elo)^2), qb001 = mean((y_qb001 - p_qb001)^2), n = n())
cat("QB-001 reproduction 2015-2023:", fmt(chk$elo, 6), fmt(chk$qb001, 6), "n =", chk$n, "\n")
stopifnot(abs(chk$elo - 0.223733) < 1e-6, abs(chk$qb001 - 0.222079) < 1e-6)

all_preds <- bind_rows(preds, prior, ml, elo_long) |>
  left_join(select(gi, game_id, game_type), by = "game_id") |>
  mutate(band = week_band(week, game_type)) |>
  add_losses()
saveRDS(all_preds, file.path(OUT_DIR, "backtest_preds.rds"))

bt <- filter(all_preds, season %in% BACKTEST_SEASONS)

# --- reproduction check vs the repo's saved comparison -----------------------
rep_ref <- res$model_comparisons |> filter(model_a == "full_ridge", model_b == "full_qb_ridge")
mine <- paired_block_boot(filter(all_preds, model == "full"), filter(all_preds, model == "full_qb"))
cat("Repo d_rmse full->full_qb (2018-2026wk6):", fmt(rep_ref$d_rmse), "[", fmt(rep_ref$d_rmse_low),
    fmt(rep_ref$d_rmse_high), "]  mine:", fmt(mine$d_rmse), "[", fmt(mine$d_rmse_lo),
    fmt(mine$d_rmse_hi), "]\n")
stopifnot(abs(rep_ref$d_rmse - mine$d_rmse) < 1e-9, abs(rep_ref$d_rmse_low - mine$d_rmse_lo) < 1e-9)

# --- Table A -----------------------------------------------------------------
cutoffs <- tribble(
  ~model, ~inputs_and_cutoff,
  "base", "home flag only; coefficients fit on seasons < test season",
  "full", "team ratings from plays before the week's first gameday; actual starters' QB flags; recorded game-day weather; fit on prior seasons",
  "full_qb", "full + QB rating gap (starter rating minus team QB mix), actual starter",
  "market", "full + closing spread",
  "market_qb", "full_qb + closing spread",
  "closing_spread", "closing spread as margin; logistic(spread) fit on prior seasons for win prob",
  "closing_moneyline", "nflverse closing moneyline, devigged; time and book not recorded; margin implied via prior-season logistic(spread)",
  "prior_games", "home-win rate and mean home margin over all 2010+ games dated before this game",
  "full_rolling", "full with 8-game rolling EPA instead of ridge ratings",
  "full_qb_rolling", "full_qb with rolling QB ratings",
  "elo", "forecast-lab frozen 538 Elo, pre-game rating after all prior games",
  "qb001", "Elo minus 50 Elo for a non-usual (actual) starter; penalty tuned on 2006-2014")

order <- c("closing_moneyline", "closing_spread", "market", "market_qb", "full_qb", "full",
           "full_qb_rolling", "full_rolling", "qb001", "elo", "base", "prior_games")
tableA <- bt |>
  filter(!model %in% c("elo", "qb001")) |>
  group_by(model) |> summarise_scores() |>
  left_join(cutoffs, by = "model") |>
  arrange(match(model, order))
write_out(tableA, "tableA_2018_2025.csv")

# Common sample with Elo / QB-001: 2018-2023 games present in every model.
common_ids <- bt |>
  filter(season <= 2023, !is.na(pred_win)) |>
  count(game_id) |>
  filter(n == n_distinct(bt$model[bt$season <= 2023])) |>
  pull(game_id)
n_2018_23 <- n_distinct(bt$game_id[bt$season <= 2023])
tableA_common <- bt |>
  filter(game_id %in% common_ids) |>
  group_by(model) |> summarise_scores() |>
  left_join(cutoffs, by = "model") |>
  arrange(match(model, order))
attr(tableA_common, "n_dropped") <- n_2018_23 - length(common_ids)
write_out(tableA_common, "tableA_common_2018_2023.csv")
cat("Common 2018-2023 sample:", length(common_ids), "of", n_2018_23, "games\n")

# Which game drops out of the common sample, and why.
miss <- bt |> filter(season <= 2023) |> group_by(game_id) |>
  summarise(missing = paste(sort(model[is.na(pred_win)]), collapse = ";"),
            n_models = n(), .groups = "drop") |>
  filter(missing != "" | n_models < n_distinct(bt$model[bt$season <= 2023]))
write_out(miss, "common_sample_drops.csv")

# Regular season vs playoffs, and by season.
by_type <- bt |> filter(!model %in% c("elo", "qb001")) |>
  mutate(type = ifelse(game_type == "REG", "regular", "playoffs")) |>
  group_by(model, type) |> summarise_scores()
write_out(by_type, "tableA_by_gametype.csv")
by_season <- bt |> group_by(model, season) |> summarise_scores()
write_out(by_season, "tableA_by_season.csv")

# --- paired comparisons ---------------------------------------------------------
pairs <- list(c("full", "full_qb"), c("market", "market_qb"), c("closing_spread", "market"),
              c("closing_spread", "market_qb"), c("closing_moneyline", "closing_spread"),
              c("closing_moneyline", "full_qb"), c("base", "full"), c("prior_games", "base"),
              c("full_qb", "market_qb"))
pairs_elo <- list(c("elo", "qb001"), c("qb001", "full_qb"), c("closing_moneyline", "qb001"),
                  c("elo", "full"))
run_pair <- function(d, pair, ...) {
  bind_cols(tibble(model_a = pair[1], model_b = pair[2], ...),
            paired_block_boot(filter(d, model == pair[1]), filter(d, model == pair[2])))
}
paired <- bind_rows(
  map_dfr(pairs, ~ run_pair(bt, .x, sample = "2018-2025")),
  map_dfr(pairs_elo, ~ run_pair(filter(bt, game_id %in% common_ids), .x, sample = "2018-2023 common")))
write_out(paired, "paired_overall.csv")

key_pairs <- list(c("full", "full_qb"), c("market", "market_qb"), c("elo", "qb001"))
paired_season <- map_dfr(key_pairs, function(pr) {
  map_dfr(sort(unique(bt$season)), function(s) {
    d <- filter(bt, season == s)
    if (!all(pr %in% d$model)) return(NULL)
    run_pair(d, pr, sample = as.character(s))
  })
})
write_out(paired_season, "paired_by_season.csv")
paired_band <- map_dfr(key_pairs, function(pr) {
  d0 <- if ("elo" %in% pr) filter(bt, game_id %in% common_ids) else bt
  map_dfr(c("wk 1-4", "wk 5-9", "wk 10-13", "wk 14-18", "playoffs"), function(b) {
    run_pair(filter(d0, band == b), pr, sample = b)
  })
})
write_out(paired_band, "paired_by_weekband.csv")

# QB-change games (either starter changed or a backup started, actual starters).
chg <- select(feat, game_id, qb_change_game, home_qb_backup, away_qb_backup)
bt_q <- left_join(bt, chg, by = "game_id")
paired_qb <- bind_rows(
  map_dfr(key_pairs[1:2], function(pr) bind_rows(
    run_pair(filter(bt_q, qb_change_game == 1), pr, sample = "QB-change games"),
    run_pair(filter(bt_q, qb_change_game == 0), pr, sample = "other games"),
    run_pair(filter(bt_q, home_qb_backup == 1 | away_qb_backup == 1), pr, sample = "backup start"))),
  # Model vs closing moneyline on the same games, split by QB situation.
  map_dfr(list(c("closing_moneyline", "full_qb"), c("closing_moneyline", "full")), function(pr) bind_rows(
    run_pair(filter(bt_q, qb_change_game == 1), pr, sample = "QB-change games"),
    run_pair(filter(bt_q, qb_change_game == 0), pr, sample = "other games"),
    run_pair(filter(bt_q, home_qb_backup == 1 | away_qb_backup == 1), pr, sample = "backup start"))),
  bind_rows(
    run_pair(filter(bt_q, game_id %in% common_ids, qb_change_game == 1), key_pairs[[3]], sample = "QB-change games"),
    run_pair(filter(bt_q, game_id %in% common_ids, qb_change_game == 0), key_pairs[[3]], sample = "other games")))
write_out(paired_qb, "paired_by_qbchange.csv")

# Live-season walk-forward rows in results.rds (2026 weeks 1-6): not logged before
# kickoff, shown only for completeness.
wf2026 <- all_preds |> filter(season == 2026) |> group_by(model) |> summarise_scores()
write_out(wf2026, "walkforward_2026_wk1_6.csv")

options(width = 220, pillar.width = 220)
cat("\nTable A (2018-2025)\n"); print(select(tableA, -inputs_and_cutoff), n = 50)
cat("\nTable A common 2018-2023\n"); print(select(tableA_common, -inputs_and_cutoff), n = 50)
cat("\nBy game type\n"); print(by_type, n = 50)
cat("\nPaired\n"); print(select(paired, model_a, model_b, sample, n_games, d_brier, d_brier_lo, d_brier_hi,
                                d_ll, d_ll_lo, d_ll_hi, d_ae, d_ae_lo, d_ae_hi, d_rmse, d_rmse_lo, d_rmse_hi), n = 50)
cat("\nBy season\n"); print(select(paired_season, model_a, model_b, sample, n_games, d_brier, d_brier_lo,
                                   d_brier_hi, d_ll, d_ae, d_ae_lo, d_ae_hi), n = 50)
cat("\nBy week band\n"); print(select(paired_band, model_a, model_b, sample, n_games, d_brier, d_brier_lo,
                                      d_brier_hi, d_ll, d_ae, d_ae_lo, d_ae_hi), n = 50)
cat("\nBy QB change\n"); print(select(paired_qb, model_a, model_b, sample, n_games, d_brier, d_brier_lo,
                                      d_brier_hi, d_ll, d_ll_lo, d_ll_hi, d_ae, d_ae_lo, d_ae_hi), n = 50)
cat("\n2026 wk1-6 walk-forward\n"); print(wf2026, n = 50)
