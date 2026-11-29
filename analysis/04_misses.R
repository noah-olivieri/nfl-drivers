# Audit of the biggest backtest misses for full_qb (the live candidate), 2018-2025.
# Needs analysis/output/backtest_preds.rds (01_backtest_tables.R).
#   Rscript analysis/04_misses.R
# Writes misses_margin_top10.csv, misses_confident_wrong.csv, misses_pbp_breakdown.csv,
# misses_staleness.csv.

source("analysis/R/helpers.R")
source("R/team_strength.R")   # week_cutoffs()
res <- load_results()
info <- load_sched_info()
ap <- readRDS(file.path(OUT_DIR, "backtest_preds.rds")) |> filter(season %in% BACKTEST_SEASONS)
feat <- res$features_ridge

wide <- ap |>
  filter(model %in% c("full_qb", "market_qb", "closing_spread", "closing_moneyline", "full", "qb001")) |>
  select(game_id, model, pred_margin, pred_win) |>
  pivot_wider(names_from = model, values_from = c(pred_margin, pred_win))
cutoffs <- week_cutoffs(filter(info, !is.na(home_score))) |> rename(rating_cutoff = cutoff_date)

# Current-season games each team had played before the rating cutoff (early-season
# ratings lean on last season).
team_games <- bind_rows(transmute(info, season, gameday = as.Date(gameday), team = home_team),
                        transmute(info, season, gameday = as.Date(gameday), team = away_team))
n_before <- function(s, tm, cut) sum(team_games$season == s & team_games$team == tm & team_games$gameday < cut)

base <- ap |> filter(model == "full_qb") |>
  select(game_id, season, week, margin, win, game_type) |>
  left_join(wide, by = "game_id") |>
  left_join(select(info, game_id, gameday, gametime, weekday, home_team, away_team,
                   home_qb_name, away_qb_name, home_score, away_score), by = "game_id") |>
  left_join(select(feat, game_id, pass_off_diff, rush_off_diff, pass_def_diff, rush_def_diff,
                   qb_adj_diff, home_qb_adj, away_qb_adj, home_qb_changed, away_qb_changed,
                   home_qb_backup, away_qb_backup, rest_diff, weather_imputed, spread), by = "game_id") |>
  left_join(cutoffs, by = c("season", "week")) |>
  mutate(kickoff_et = paste(gameday, gametime, "ET"),
         days_cutoff_to_kickoff = as.numeric(as.Date(gameday) - rating_cutoff),
         err = margin - pred_margin_full_qb,
         model_minus_spread = pred_margin_full_qb - spread,
         p_fav = pmax(pred_win_full_qb, 1 - pred_win_full_qb),
         wrong = (pred_win_full_qb >= 0.5 & win == 0) | (pred_win_full_qb < 0.5 & win == 1))
base$home_games_before <- mapply(n_before, base$season, base$home_team, base$rating_cutoff)
base$away_games_before <- mapply(n_before, base$season, base$away_team, base$rating_cutoff)

top10 <- base |> arrange(desc(abs(err))) |> slice_head(n = 10)
conf_wrong <- base |> filter(wrong) |> arrange(desc(p_fav)) |> slice_head(n = 8)

audit_cols <- c("game_id", "game_type", "kickoff_et", "rating_cutoff", "days_cutoff_to_kickoff",
                "home_games_before", "away_games_before", "away_team", "home_team",
                "away_qb_name", "home_qb_name", "away_qb_backup", "home_qb_backup",
                "away_qb_changed", "home_qb_changed", "qb_adj_diff",
                "pred_margin_full_qb", "pred_win_full_qb", "spread", "pred_win_closing_moneyline",
                "pred_margin_market_qb", "pred_win_qb001", "margin", "err", "model_minus_spread",
                "pass_off_diff", "pass_def_diff", "rush_off_diff", "rush_def_diff", "rest_diff",
                "weather_imputed")
write_out(select(top10, all_of(audit_cols)), "misses_margin_top10.csv")
write_out(select(conf_wrong, all_of(audit_cols), p_fav), "misses_confident_wrong.csv")

# How do misses compare with all games on staleness and model-vs-market gap?
stale <- base |>
  mutate(group = case_when(game_id %in% top10$game_id ~ "top-10 margin misses",
                           game_id %in% conf_wrong$game_id ~ "confident wrong",
                           TRUE ~ "all other games")) |>
  group_by(group) |>
  summarise(n = n(),
            mean_abs_model_minus_spread = mean(abs(model_minus_spread)),
            share_backup_start = mean(home_qb_backup == 1 | away_qb_backup == 1),
            share_wk1_4 = mean(week <= 4 & game_type == "REG"),
            mean_days_cutoff_to_kickoff = mean(days_cutoff_to_kickoff),
            spread_abs_err = mean(abs(margin - spread)),
            model_abs_err = mean(abs(err)), .groups = "drop")
write_out(stale, "misses_staleness.csv")

# Error decomposition, all 2018-2025 games: how much of full_qb's error the closing
# spread shares (squared error = spread's error + model's extra).
decomp <- base |>
  summarise(n = n(), mse_model = mean(err^2), mse_spread = mean((margin - spread)^2),
            mse_model_vs_spread = mean((pred_margin_full_qb - spread)^2),
            corr_err_model_spread = cor(err, margin - spread))
write_out(decomp, "error_decomposition.csv")

# --- play-by-play for the audited games -------------------------------------
# Each scrimmage play is assigned to exactly ONE bucket, in this priority, so no play
# counts twice (a strip-sack is a turnover, not also a sack):
#   turnover (INT or fumble lost) > sack > early-down dropback > early-down run >
#   late-down (3rd/4th) play.  Special teams (kicks, punts, returns) is its own bucket.
# EPA is nflverse's (model-based; exploratory under forecast-lab's rules).
audit_ids <- unique(c(top10$game_id, conf_wrong$game_id))
seasons <- unique(as.integer(substr(audit_ids, 1, 4)))
pbp <- map_dfr(seasons, function(y) {
  readRDS(sprintf("data/cache/pbp_%d.rds", y)) |>
    filter(game_id %in% audit_ids) |>
    select(game_id, play_id, posteam, defteam, home_team, away_team, qtr, down, play_type,
           pass, rush, sack, interception, fumble_lost, qb_dropback, special_teams_play,
           epa, wp, fixed_drive, yardline_100, total_home_score, total_away_score, desc)
})
bucketed <- pbp |>
  filter(!is.na(epa), !is.na(posteam), play_type != "no_play" | is.na(play_type)) |>
  mutate(bucket = case_when(
    coalesce(interception, 0) == 1 | coalesce(fumble_lost, 0) == 1 ~ "turnover",
    coalesce(sack, 0) == 1 ~ "sack",
    coalesce(special_teams_play, 0) == 1 |
      play_type %in% c("kickoff", "punt", "field_goal", "extra_point") ~ "special_teams",
    down %in% 1:2 & coalesce(qb_dropback, 0) == 1 ~ "early_down_dropback",
    down %in% 1:2 & play_type == "run" ~ "early_down_run",
    down %in% 3:4 ~ "late_down",
    TRUE ~ "other"),
    side = ifelse(posteam == home_team, "home", "away"))
stopifnot(!anyDuplicated(bucketed[c("game_id", "play_id")]))
# EPA from the home team's view: home offense plays count +, away offense plays count -.
epa_tab <- bucketed |>
  mutate(home_epa = ifelse(side == "home", epa, -epa)) |>
  group_by(game_id, bucket) |>
  summarise(home_net_epa = sum(home_epa), plays = n(), .groups = "drop") |>
  pivot_wider(names_from = bucket, values_from = c(home_net_epa, plays), values_fill = 0)
counts <- bucketed |>
  group_by(game_id, side) |>
  summarise(turnovers = sum(bucket == "turnover"), sacks = sum(bucket == "sack"),
            ed_db = sum(bucket == "early_down_dropback"),
            ed_db_epa = mean(epa[bucket == "early_down_dropback"]),
            ed_db_success = mean(epa[bucket == "early_down_dropback"] > 0), .groups = "drop") |>
  pivot_wider(names_from = side, values_from = c(turnovers, sacks, ed_db, ed_db_epa, ed_db_success))
# Starting field position: own yard line at each offensive drive's first scrimmage play.
fp <- pbp |>
  filter(!is.na(fixed_drive), !is.na(posteam), !is.na(yardline_100),
         play_type %in% c("pass", "run")) |>
  group_by(game_id, fixed_drive) |> slice_min(play_id, n = 1) |> ungroup() |>
  mutate(side = ifelse(posteam == home_team, "home", "away"), start_own = 100 - yardline_100) |>
  group_by(game_id, side) |> summarise(drives = n(), start_own = mean(start_own), .groups = "drop") |>
  pivot_wider(names_from = side, values_from = c(drives, start_own))
# Score context: halftime score and points scored while the game was already decided
# (home WP < 5% or > 95% before the play).
score_ctx <- pbp |>
  arrange(game_id, play_id) |>
  group_by(game_id) |>
  mutate(h = coalesce(total_home_score, 0), a = coalesce(total_away_score, 0),
         dh = h - lag(h, default = 0), da = a - lag(a, default = 0),
         decided = coalesce(lag(wp) < 0.05 | lag(wp) > 0.95, FALSE)) |>
  summarise(half_home = max(h[qtr <= 2]), half_away = max(a[qtr <= 2]),
            final_home = max(h), final_away = max(a),
            margin_while_decided = sum((dh - da)[decided]), .groups = "drop")

pbp_tab <- tibble(game_id = audit_ids) |>
  left_join(select(base, game_id, pred_margin_full_qb, spread, margin, pred_win_full_qb,
                   home_qb_name, away_qb_name), by = "game_id") |>
  left_join(score_ctx, by = "game_id") |>
  left_join(epa_tab, by = "game_id") |>
  left_join(counts, by = "game_id") |>
  left_join(fp, by = "game_id")
write_out(pbp_tab, "misses_pbp_breakdown.csv")

options(width = 250, pillar.width = 250)
cat("\nTop-10 margin misses\n")
print(select(top10, game_id, kickoff_et, away_qb_name, home_qb_name, away_qb_backup, home_qb_backup,
             pred_margin_full_qb, spread, pred_margin_market_qb, margin, err, model_minus_spread,
             home_games_before, away_games_before), n = 20)
cat("\nConfident wrong\n")
print(select(conf_wrong, game_id, kickoff_et, away_qb_name, home_qb_name, away_qb_backup, home_qb_backup,
             qb_adj_diff, pred_win_full_qb, pred_win_closing_moneyline, pred_win_qb001, spread, margin,
             model_minus_spread), n = 20)
cat("\nStaleness / gap\n"); print(stale)
cat("\nError decomposition\n"); print(decomp)
cat("\nPBP breakdown (home view)\n")
print(select(pbp_tab, game_id, half_home, half_away, final_home, final_away, margin_while_decided,
             starts_with("home_net_epa"), turnovers_home, turnovers_away, sacks_home, sacks_away,
             ed_db_epa_home, ed_db_epa_away, start_own_home, start_own_away), n = 20)

# Starter history behind each backup flag in the audited games: starts by QB in the
# team's previous 8 games (the rule in R/features.R qb_flags(), lookback = 8).
starter_history <- map_dfr(audit_ids, function(gid) {
  g <- info |> filter(game_id == gid)
  map_dfr(c("home", "away"), function(side) {
    tm <- g[[paste0(side, "_team")]]
    hist <- info |> filter(home_team == tm | away_team == tm, as.Date(gameday) < as.Date(g$gameday),
                           !is.na(home_score)) |>
      arrange(desc(as.Date(gameday))) |> slice_head(n = 8) |>
      mutate(qb = ifelse(home_team == tm, home_qb_name, away_qb_name))
    tibble(game_id = gid, side = side, team = tm, starter = g[[paste0(side, "_qb_name")]],
           prev8_starts = paste(names(sort(table(hist$qb), decreasing = TRUE)),
                                sort(table(hist$qb), decreasing = TRUE), sep = " ", collapse = "; "))
  })
})
write_out(starter_history, "misses_starter_history.csv")

# Big special-teams plays (|EPA| > 2) in the audited games.
st_plays <- bucketed |> filter(bucket == "special_teams", abs(epa) > 2) |>
  transmute(game_id, qtr, posteam, epa, desc = substr(desc, 1, 140))
write_out(st_plays, "misses_special_teams_plays.csv")
cat("\nStarter history\n"); print(starter_history, n = 40)
cat("\nBig special-teams plays\n"); print(st_plays, n = 40)
