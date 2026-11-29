# Table B: live Forecast Lab sample, scored from forecast-lab's committed files only
# (read-only). Point FL_DIR at a forecast-lab checkout; the report used main at
# be84e38 (2026-11-29T16:17Z):
#   git clone https://github.com/noah-olivieri/forecast-lab.git <dir> && git -C <dir> checkout be84e38
#   FL_DIR=<dir> Rscript analysis/03_live.R
#
# Sources:
#   forecasts/**/*.csv         T-24h forecasts: elo, home_rate, market_mid per venue
#   drivers_snapshots/**/predictions.csv  nfl-drivers full_qb_ridge (t3 main snapshots)
#   results/<season>/*.csv     settled outcomes (y = 1 / 0 / 0.5)
#   config/kickoffs.json       eligible games (MISSED count)

source("analysis/R/helpers.R")
stopifnot(dir.exists(file.path(FL_DIR, "forecasts")))
fl_sha <- system2("git", c("-C", FL_DIR, "rev-parse", "HEAD"), stdout = TRUE)
cat("forecast-lab checkout:", FL_DIR, "at", fl_sha, "\n")

read_all <- function(files) {
  map_dfr(files, ~ readr::read_csv(.x, col_types = readr::cols(.default = "c"), progress = FALSE) |>
            mutate(file = sub(paste0(FL_DIR, "/"), "", .x, fixed = TRUE)))
}
ts <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

results <- read_all(list.files(file.path(FL_DIR, "results"), "\\.csv$", recursive = TRUE, full.names = TRUE)) |>
  transmute(game_id, home_team, away_team, home_score = as.numeric(home_score),
            away_score = as.numeric(away_score), y = as.numeric(y), fetched_at_utc)
stopifnot(!anyDuplicated(results$game_id))

# --- T-24h forecasts (Elo, home rate, market mids) -----------------------------
fc <- read_all(list.files(file.path(FL_DIR, "forecasts"), "\\.csv$", recursive = TRUE, full.names = TRUE)) |>
  mutate(p_yes = as.numeric(p_yes), bid = as.numeric(market_yes_bid), ask = as.numeric(market_yes_ask),
         created = ts(created_ts), kickoff = ts(kickoff_ts), snapshot = ts(snapshot_ts),
         horizon_h = as.numeric(difftime(kickoff, created, units = "hours")),
         snap_age_min = as.numeric(difftime(created, snapshot, units = "mins"))) |>
  left_join(select(results, game_id, home_team, y), by = "game_id")
# yes_team must be the home team for p_yes to be P(home win); check, then orient.
cat("yes_team == home_team for settled rows:", mean(fc$yes_team[!is.na(fc$home_team)] ==
                                                      fc$home_team[!is.na(fc$home_team)]), "\n")
fc <- mutate(fc, p_home = ifelse(yes_team == home_team | is.na(home_team), p_yes, 1 - p_yes))
stopifnot(all(fc$created < fc$kickoff))

# One forecast per model per game (venue rows repeat Elo / home rate). If a game has
# more than one forecast file, keep the earliest (first successful run counts).
first_file <- fc |> group_by(game_id) |> summarise(first = min(created), n_files = n_distinct(file))
cat("Games with >1 forecast file:", sum(first_file$n_files > 1), "\n")
fc <- fc |> semi_join(first_file, by = c("game_id", "created" = "first"))
live_models <- bind_rows(
  fc |> filter(model == "elo") |> distinct(game_id, .keep_all = TRUE) |> mutate(series = "elo"),
  fc |> filter(model == "home_rate") |> distinct(game_id, .keep_all = TRUE) |> mutate(series = "home_rate"),
  fc |> filter(model == "market_mid", venue == "kalshi") |> mutate(series = "kalshi_mid_t24"),
  fc |> filter(model == "market_mid", venue == "polymarket_us") |> mutate(series = "polymarket_mid_t24"))
stopifnot(!anyDuplicated(live_models[c("series", "game_id")]))
# Elo identical across venue rows?
elo_check <- fc |> filter(model == "elo") |> group_by(game_id) |> summarise(r = diff(range(p_yes)))
stopifnot(all(elo_check$r == 0))

# MISSED: eligible games (kickoff >= GO_LIVE + 24h, plus the TB@DAL pilot) that were
# settled but have no T-24h forecast.
ko <- jsonlite::fromJSON(file.path(FL_DIR, "config/kickoffs.json")) |>
  mutate(kickoff = ts(kickoff_utc))
go_live <- as.POSIXct("2026-10-09 00:15:00", tz = "UTC")
eligible <- ko |> filter(kickoff >= go_live + 24 * 3600 | game_id == "2026_05_TB_DAL")
settled_eligible <- inner_join(eligible, results, by = "game_id")
missed <- anti_join(settled_eligible, filter(live_models, series == "elo"), by = "game_id")
cat("Eligible settled games:", nrow(settled_eligible), " with Elo forecast:",
    nrow(settled_eligible) - nrow(missed), " MISSED:", nrow(missed), "\n")

score_live <- function(d) {
  d |> filter(!is.na(y)) |>
    mutate(p = pmin(pmax(p_home, 1e-6), 1 - 1e-6)) |>
    summarise(n_games = n(), n_ties = sum(y == 0.5),
              brier = mean((y - p_home)^2), log_loss = mean(-(y * log(p) + (1 - y) * log(1 - p))),
              first_kickoff = min(kickoff), last_kickoff = max(kickoff),
              median_horizon_h = median(horizon_h), max_snapshot_age_min = max(snap_age_min),
              .groups = "drop")
}

# Matched set: settled games with Elo, Kalshi and Polymarket all present at T-24h.
wide24 <- live_models |> filter(!is.na(y)) |>
  select(game_id, series, p_home) |> pivot_wider(names_from = series, values_from = p_home)
matched24 <- wide24 |> filter(!is.na(elo), !is.na(kalshi_mid_t24), !is.na(polymarket_mid_t24)) |> pull(game_id)
tableB_t24 <- live_models |> filter(game_id %in% matched24) |> group_by(series) |> score_live()
cat("\nT-24h settled games per series (unmatched):\n"); print(live_models |> filter(!is.na(y)) |> count(series))

# --- Verify the early-November figure (57 games; Elo .233, Kalshi .218, Poly .208) ---
# For each settled-game count, the cumulative Brier by kickoff order.
cum <- live_models |> filter(!is.na(y)) |>
  group_by(series) |> arrange(kickoff, game_id, .by_group = TRUE) |>
  mutate(k = row_number(), cum_brier = cumsum((y - p_home)^2) / k) |> ungroup()
at57 <- cum |> filter(k == 57) |> select(series, k, kickoff, game_id, cum_brier)
cum_matched <- live_models |> filter(game_id %in% matched24) |>
  group_by(series) |> arrange(kickoff, game_id, .by_group = TRUE) |>
  mutate(k = row_number(), cum_brier = cumsum((y - p_home)^2) / k) |> ungroup()
at57m <- cum_matched |> filter(k == 57) |> select(series, k, kickoff, game_id, cum_brier)
# The 57-game cut (kickoff <= 2026_09_JAX_BAL), per series on whatever games it has,
# and on the games all three have. Polymarket has no T-24h row for LA home/away games.
cut57 <- cum |> filter(series == "elo", k == 57) |> pull(kickoff)
x57 <- live_models |> filter(!is.na(y), kickoff <= cut57)
poly57 <- x57$game_id[x57$series == "polymarket_mid_t24"]
verify57 <- bind_rows(
  x57 |> group_by(series) |> summarise(n = n(), brier = mean((y - p_home)^2)) |> mutate(set = "each series' own games"),
  x57 |> filter(game_id %in% poly57) |> group_by(series) |> summarise(n = n(), brier = mean((y - p_home)^2)) |>
    mutate(set = "games with a Polymarket quote"))
poly_gaps <- setdiff(unique(live_models$game_id[!is.na(live_models$y)]),
                     live_models$game_id[live_models$series == "polymarket_mid_t24"])
cat("Settled games with no Polymarket T-24h row:", paste(poly_gaps, collapse = " "), "\n")
write_out(verify57, "live_verify_57.csv")

# Settled-as-of cut: games whose result file was fetched by a given date.
cut_scan <- map_dfr(seq(as.Date("2026-10-27"), as.Date("2026-11-12"), by = "day"), function(dd) {
  ids <- results$game_id[as.Date(substr(results$fetched_at_utc, 1, 10)) <= dd]
  live_models |> filter(game_id %in% ids, game_id %in% matched24) |>
    group_by(series) |> summarise(n = n(), brier = mean((y - p_home)^2), .groups = "drop") |>
    mutate(settled_by = dd)
})

# --- nfl-drivers live (t3 main snapshots) --------------------------------------
snap_files <- list.files(file.path(FL_DIR, "drivers_snapshots"), "^predictions\\.csv$",
                         recursive = TRUE, full.names = TRUE)
dv <- read_all(snap_files) |>
  mutate(p_home = as.numeric(p_home), pred_margin = as.numeric(pred_margin),
         created = ts(created_ts), kickoff = ts(kickoff_ts),
         minutes_to_kickoff = as.numeric(minutes_to_kickoff),
         kal_mid = (as.numeric(kalshi_yes_bid) + as.numeric(kalshi_yes_ask)) / 2,
         poly_mid = (as.numeric(poly_yes_bid) + as.numeric(poly_yes_ask)) / 2,
         kal_quote = ts(kalshi_quote_ts), poly_quote = ts(poly_quote_ts))
# Commit time of the commit that added each snapshot (a lower bound for when origin/main
# received it; GitHub's push receipt time is not in the repo).
commit_time <- function(f) {
  out <- system2("git", c("-C", FL_DIR, "log", "--diff-filter=A", "--format=%cI", "--", f), stdout = TRUE)
  if (length(out) == 0) NA_character_ else tail(out, 1)
}
ct <- vapply(unique(dv$file), commit_time, "")   # ISO 8601 with offset
dv$added_at <- lubridate::ymd_hms(ct, tz = "UTC")[match(dv$file, unique(dv$file))]
# Kalshi/Polymarket quotes in snapshots are for the home team (status ok rows); check orientation:
cat("drivers snapshots: rows", nrow(dv), " status:", paste(names(table(dv$status)), table(dv$status), collapse = ", "), "\n")

# Counting rule (forecast-lab DECISIONS.md 2026-10-19): week 6 same-day rule; from
# week 7, main snapshot, created within 3h before kickoff, on main before kickoff.
# Among qualifying snapshots the earliest counts (base spec: reruns never replace the first).
dv <- dv |>
  mutate(week = as.integer(week),
         # The week 6 file predates the purpose/timing columns (NA there).
         rule_ok = ifelse(week <= 6, same_day == "True",
                          coalesce(purpose == "main" & timing == "t3", FALSE) & minutes_to_kickoff <= 180),
         qualifies = status == "ok" & created < kickoff & added_at < kickoff & rule_ok)
dv_count <- dv |> filter(qualifies) |> group_by(game_id) |> slice_min(created, n = 1, with_ties = FALSE) |>
  ungroup() |> left_join(select(results, game_id, y), by = "game_id")
cat("drivers: games with a counting snapshot:", nrow(dv_count), " settled:", sum(!is.na(dv_count$y)), "\n")
dv_long <- bind_rows(
  transmute(dv_count, game_id, kickoff, created, y, p_home, series = "nfl_drivers_full_qb_t3",
            horizon_h = minutes_to_kickoff / 60, snap_age_min = 0),
  transmute(dv_count, game_id, kickoff, created, y, p_home = kal_mid, series = "kalshi_mid_t3",
            horizon_h = minutes_to_kickoff / 60,
            snap_age_min = as.numeric(difftime(created, kal_quote, units = "mins"))),
  transmute(dv_count, game_id, kickoff, created, y, p_home = poly_mid, series = "polymarket_mid_t3",
            horizon_h = minutes_to_kickoff / 60,
            snap_age_min = as.numeric(difftime(created, poly_quote, units = "mins"))))
matched3 <- dv_long |> filter(!is.na(y), !is.na(p_home)) |> count(game_id) |> filter(n == 3) |> pull(game_id)
tableB_t3 <- dv_long |> filter(game_id %in% matched3) |> group_by(series) |> score_live()

# Games in both samples: Elo (T-24h) next to nfl-drivers (T-3h), each with its own quotes.
both <- intersect(matched24, matched3)
tableB_both <- bind_rows(
  live_models |> filter(game_id %in% both) |> group_by(series) |> score_live(),
  dv_long |> filter(game_id %in% both) |> group_by(series) |> score_live())

# Paired differences vs each venue with a week-block bootstrap (blocks = NFL week).
live_pair <- function(d, a, b, n_boot = 5000, seed = 1) {
  w <- d |> filter(series %in% c(a, b), !is.na(y)) |>
    mutate(wk = substr(game_id, 1, 7), loss = (y - p_home)^2) |>
    select(game_id, wk, series, loss) |> pivot_wider(names_from = series, values_from = loss)
  w <- w[stats::complete.cases(w), ]
  diff <- w[[b]] - w[[a]]
  blk <- split(diff, w$wk)
  bt <- withr::with_seed(seed, replicate(n_boot, {
    s <- blk[sample.int(length(blk), length(blk), replace = TRUE)]
    sum(unlist(s)) / length(unlist(s))
  }))
  tibble(a = a, b = b, n = length(diff), d_brier = mean(diff),
         lo = unname(stats::quantile(bt, 0.025)), hi = unname(stats::quantile(bt, 0.975)))
}
pairs_live <- bind_rows(
  live_pair(filter(live_models, game_id %in% matched24), "kalshi_mid_t24", "elo"),
  live_pair(filter(live_models, game_id %in% matched24), "polymarket_mid_t24", "elo"),
  live_pair(filter(live_models, game_id %in% matched24), "kalshi_mid_t24", "home_rate"),
  live_pair(filter(dv_long, game_id %in% matched3), "kalshi_mid_t3", "nfl_drivers_full_qb_t3"),
  live_pair(filter(dv_long, game_id %in% matched3), "polymarket_mid_t3", "nfl_drivers_full_qb_t3"))

# Projected (logged) vs actual starter for drivers games: the actual starter comes
# from the latest snapshot's archived schedules_2026.rds (completed games).
latest_sched <- sort(list.files(file.path(FL_DIR, "drivers_snapshots"), "^schedules_2026\\.rds$",
                                recursive = TRUE, full.names = TRUE), decreasing = TRUE)[1]
s26 <- readRDS(latest_sched)
qb_check <- dv_count |>
  left_join(select(s26, game_id, act_home = home_qb_name, act_away = away_qb_name, home_score), by = "game_id") |>
  filter(!is.na(home_score)) |>
  mutate(home_ok = home_qb_projected == act_home, away_ok = away_qb_projected == act_away) |>
  select(game_id, created, home_qb_projected, act_home, away_qb_projected, act_away, home_ok, away_ok)
cat("Projected-vs-actual starter mismatches (team-games):",
    sum(!qb_check$home_ok, na.rm = TRUE) + sum(!qb_check$away_ok, na.rm = TRUE), "of", 2 * nrow(qb_check),
    " (actual from", sub(paste0(FL_DIR, "/"), "", latest_sched), ")\n")

write_out(tableB_t24, "tableB_t24_elo_markets.csv")
write_out(tableB_t3, "tableB_t3_drivers_markets.csv")
write_out(tableB_both, "tableB_overlap.csv")
write_out(pairs_live, "tableB_paired.csv")
write_out(at57, "live_at_57_unmatched.csv")
write_out(at57m, "live_at_57_matched.csv")
write_out(cut_scan, "live_settled_by_date_scan.csv")
write_out(missed, "live_missed_games.csv")
write_out(qb_check, "live_projected_vs_actual_qb.csv")
write_out(select(live_models, series, game_id, venue, market_ticker, p_home, y, created_ts, snapshot_ts,
                 kickoff_ts, horizon_h, snap_age_min, file), "live_t24_rows.csv")
write_out(select(dv_long, series, game_id, p_home, y, created, kickoff, horizon_h, snap_age_min),
          "live_t3_rows.csv")

options(width = 220, pillar.width = 220)
cat("\nTable B, T-24h matched\n"); print(tableB_t24)
cat("\nTable B, T-3h nfl-drivers matched\n"); print(tableB_t3)
cat("\nOverlap\n"); print(tableB_both)
cat("\nPaired\n"); print(pairs_live)
cat("\nAt 57 (unmatched, per series)\n"); print(at57)
cat("\nAt 57 (matched)\n"); print(at57m)
cat("\nSettled-by-date scan (matched T-24h)\n")
print(pivot_wider(select(cut_scan, settled_by, series, n, brier), names_from = series, values_from = c(n, brier)), n = 40)
cat("\nMissed\n"); print(select(missed, game_id, kickoff))
cat("\nQB mismatches\n"); print(filter(qb_check, !home_ok | !away_ok))

# Live gap split by whether the logged projected starters matched the actual starters.
bad_qb <- qb_check$game_id[!qb_check$home_ok | !qb_check$away_ok]
qb_split <- dv_long |> filter(game_id %in% matched3) |>
  mutate(projection = ifelse(game_id %in% bad_qb, "projected starter wrong", "projected starters right")) |>
  group_by(series, projection) |> summarise(n = n(), brier = mean((y - p_home)^2), .groups = "drop")
n_all <- length(matched3)
gap_parts <- qb_split |>
  select(series, projection, n, brier) |>
  pivot_wider(names_from = series, values_from = brier) |>
  mutate(contribution_to_gap_vs_kalshi = n / n_all * (nfl_drivers_full_qb_t3 - kalshi_mid_t3))
write_out(gap_parts, "live_gap_by_qb_projection.csv")
cat("\nLive gap vs Kalshi by projected-starter accuracy\n"); print(gap_parts)
