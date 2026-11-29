# Calibration with counts per bin, favourite-folded calibration, calibration slope,
# and QB-change / backup-start breakdowns. Needs analysis/output/backtest_preds.rds
# from 01_backtest_tables.R.
#   Rscript analysis/02_calibration.R

source("analysis/R/helpers.R")
res <- load_results()
ap <- readRDS(file.path(OUT_DIR, "backtest_preds.rds"))
feat <- select(res$features_ridge, game_id, qb_change_game, home_qb_backup, away_qb_backup,
               home_qb_changed, away_qb_changed)

models <- c("closing_moneyline", "closing_spread", "market", "market_qb", "full_qb", "full",
            "qb001", "elo")
d <- ap |>
  filter(season %in% BACKTEST_SEASONS, model %in% models) |>
  left_join(feat, by = "game_id") |>
  mutate(sample = ifelse(model %in% c("elo", "qb001"), "2018-2023", "2018-2025"),
         fav_home = pred_win >= 0.5,
         p_fav = ifelse(fav_home, pred_win, 1 - pred_win),
         y_fav = ifelse(fav_home, win, 1 - win),
         fav_backup = ifelse(fav_home, home_qb_backup, away_qb_backup),
         dog_backup = ifelse(fav_home, away_qb_backup, home_qb_backup))

# 1. Ten equal-width bins on P(home win).
bins10 <- d |>
  mutate(bin = cut(pred_win, seq(0, 1, 0.1), include.lowest = TRUE)) |>
  group_by(model, sample, bin) |>
  summarise(n = n(), mean_pred = mean(pred_win), actual = mean(win), .groups = "drop") |>
  mutate(gap = actual - mean_pred, se = sqrt(pmax(mean_pred * (1 - mean_pred), 1e-9) / n))
write_out(bins10, "calibration_bins_home.csv")

# 2. Favourite-folded bins: P(favourite wins) vs how often the favourite won.
fav_bins <- d |>
  mutate(bin = cut(p_fav, c(0.5, 0.6, 0.7, 0.8, 0.9, 1), include.lowest = TRUE, right = FALSE)) |>
  group_by(model, sample, bin) |>
  summarise(n = n(), mean_pred = mean(p_fav), actual = mean(y_fav), .groups = "drop") |>
  mutate(gap = actual - mean_pred, se = sqrt(mean_pred * (1 - mean_pred) / n),
         z = gap / se)
write_out(fav_bins, "calibration_bins_favourite.csv")

# 3. Calibration slope / intercept (logistic recalibration on logit p) and favourite
#    gap, with season-week block bootstrap CIs (1,000 draws, seed 1).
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
groups <- list(
  all = function(x) x,
  qb_change = function(x) filter(x, qb_change_game == 1),
  no_qb_change = function(x) filter(x, qb_change_game == 0),
  fav_backup = function(x) filter(x, fav_backup == 1),
  dog_backup = function(x) filter(x, dog_backup == 1))
slopes <- map_dfr(models, function(m) {
  x <- filter(d, model == m)
  imap_dfr(groups, function(g, gname) {
    bind_cols(tibble(model = m, sample = x$sample[1], subset = gname), boot_recal(g(x)))
  })
})
write_out(slopes, "calibration_slopes.csv")

# 4. Persistence: favourite gap and slope by season for the main models.
by_season <- d |>
  filter(model %in% c("full", "full_qb", "market_qb", "closing_moneyline", "qb001")) |>
  group_by(model, season) |>
  group_modify(~ as_tibble(as.list(recal(.x)))) |>
  ungroup()
write_out(by_season, "calibration_by_season.csv")

# 5. Brier by subset (counts make clear what the sample can support).
subset_scores <- d |>
  mutate(subset = case_when(fav_backup == 1 & dog_backup == 1 ~ "both backups",
                            fav_backup == 1 ~ "favourite's QB is a backup",
                            dog_backup == 1 ~ "underdog's QB is a backup",
                            qb_change_game == 1 ~ "starter changed, not backup",
                            TRUE ~ "usual starters")) |>
  group_by(model, sample, subset) |>
  summarise(n = n(), brier = mean(brier), log_loss = mean(ll),
            fav_gap = mean(y_fav - p_fav), .groups = "drop")
write_out(subset_scores, "scores_by_qb_subset.csv")

options(width = 220, pillar.width = 220)
cat("\nFavourite bins\n"); print(fav_bins, n = 60)
cat("\nSlopes\n"); print(slopes, n = 60)
cat("\nBy season\n"); print(by_season, n = 60)
cat("\nQB subsets\n"); print(arrange(subset_scores, subset, model), n = 60)
cat("\nHome-prob bins (full_qb, market_qb, closing_moneyline)\n")
print(filter(bins10, model %in% c("full_qb", "market_qb", "closing_moneyline")), n = 40)

# 6. Calibration-in-the-large: mean P(home win) vs actual home-win rate, by season.
home_bias <- ap |>
  filter(season %in% BACKTEST_SEASONS,
         model %in% c("full", "full_qb", "market_qb", "closing_moneyline", "elo", "qb001", "prior_games")) |>
  group_by(model, season) |>
  summarise(n = n(), mean_pred = mean(pred_win), actual = mean(win),
            mean_pred_margin = mean(pred_margin), actual_margin = mean(margin), .groups = "drop") |>
  mutate(bias = mean_pred - actual)
write_out(home_bias, "home_bias_by_season.csv")
cat("\nHome bias (pooled)\n")
print(home_bias |> group_by(model) |>
        summarise(mean_pred_pooled = weighted.mean(mean_pred, n), actual_pooled = weighted.mean(actual, n),
                  worst_season = season[which.max(abs(bias))], worst_bias = bias[which.max(abs(bias))],
                  n = sum(n)) |>
        mutate(bias_pooled = mean_pred_pooled - actual_pooled))
