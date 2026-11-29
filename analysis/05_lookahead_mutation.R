# Look-ahead checks by mutation, in a temporary copy only (tracked files are never
# edited). For each no-lookahead filter: run its test on the untouched copy (must
# pass), break the filter in the copy (the test must fail), restore it (must pass
# again). Then a direct probe of the weather fill, which no repo test covers.
#   Rscript analysis/05_lookahead_mutation.R

suppressPackageStartupMessages(library(dplyr))
OUT_DIR <- "analysis/output"
scratch <- file.path(tempdir(), "nfl-drivers-mutation")
unlink(scratch, recursive = TRUE)
dir.create(file.path(scratch, "data"), recursive = TRUE)
file.copy("R", scratch, recursive = TRUE)
file.copy("tests", scratch, recursive = TRUE)
file.copy("data/stadiums.csv", file.path(scratch, "data"))
cat("Scratch copy:", scratch, "\n")

run_test <- function(test_file) {
  r <- testthat::test_file(file.path(scratch, "tests/testthat", test_file),
                           reporter = testthat::SilentReporter$new(), stop_on_failure = FALSE)
  d <- as.data.frame(r)
  c(tests = nrow(d), failed = sum(d$failed > 0 | d$error))
}

mutations <- list(
  list(name = "team ratings: plays before the week cutoff -> before cutoff + 7 days",
       file = "R/team_strength.R",
       from = "plays$game_date < cutoff_date, ]", to = "plays$game_date <= cutoff_date + 7, ]",
       test = "test-team_strength.R"),
  list(name = "walk-forward: train on seasons < test season -> <=",
       file = "R/validate.R",
       from = "features$season < y, ]", to = "features$season <= y, ]",
       test = "test-validate.R"),
  list(name = "scaler: training rows only -> training + test rows",
       file = "R/models.R",
       from = "d <- apply_scaler(newdata, fit$scaler)",
       to = "d <- apply_scaler(newdata, fit_scaler(newdata, fit$vars))",
       test = "test-models.R"),
  list(name = "QB ratings: dropbacks before the cutoff -> before cutoff + 7 days",
       file = "R/qb_strength.R",
       from = "db$game_date < cutoff_date, ]\n  if (nrow(p) == 0) stop(\"No dropbacks",
       to = "db$game_date < cutoff_date + 7, ]\n  if (nrow(p) == 0) stop(\"No dropbacks",
       test = "test-qb_strength.R"),
  list(name = "team QB mix: plays before the cutoff -> before cutoff + 7 days",
       file = "R/qb_strength.R",
       from = "db$season %in% c(season - 1L, season) & db$game_date < cutoff_date, ]",
       to = "db$season %in% c(season - 1L, season) & db$game_date < cutoff_date + 7, ]",
       test = "test-qb_strength.R"),
  list(name = "rating tuning: ratings for 2010-2017 only -> every season in the schedule",
       file = "R/team_strength.R",
       from = "d <- rating_diffs(games, rating_fn(plays, sched, params, seasons))",
       to = "d <- rating_diffs(games, rating_fn(plays, sched, params, sort(unique(sched$season))))",
       test = "test-rolling_tuning.R")
)

results <- purrr::map_dfr(mutations, function(m) {
  path <- file.path(scratch, m$file)
  original <- readLines(path, warn = FALSE) |> paste(collapse = "\n")
  stopifnot(grepl(m$from, original, fixed = TRUE))   # the filter is where we expect it
  before <- run_test(m$test)
  writeLines(sub(m$from, m$to, original, fixed = TRUE), path)
  broken <- run_test(m$test)
  writeLines(original, path)                          # restore
  restored <- run_test(m$test)
  tibble(mutation = m$name, test_file = m$test,
         failed_untouched = before[["failed"]], failed_broken = broken[["failed"]],
         failed_restored = restored[["failed"]], tests = before[["tests"]],
         caught = before[["failed"]] == 0 & broken[["failed"]] > 0 & restored[["failed"]] == 0)
})

# Weather probe (no repo test covers look-ahead here). Uses the repo's toy fixtures:
# g2 (week 2, KAN00) has no recorded weather and is filled from the stadium-season
# median. Change only the temperature of a LATER game (the January playoff game) and
# see whether g2's filled temperature moves. If it does, the fill uses post-kickoff data.
for (f in list.files(file.path(scratch, "R"), "\\.R$", full.names = TRUE)) source(f)
source(file.path(scratch, "tests/testthat/helper-toy.R"))
probe <- function(playoff_temp) {
  s <- toy_sched()
  s$temp[s$game_id == "playoff_game"] <- playoff_temp
  f <- build_features(s, toy_ratings(), toy_stadiums())
  f$temp[f$game_id == "g2"]
}
w1 <- probe(30); w2 <- probe(90)
weather <- tibble(
  check = "g2 (week 2) filled temp when only the later playoff game's temp changes",
  g2_temp_if_playoff_30F = w1, g2_temp_if_playoff_90F = w2, uses_later_games = w1 != w2)

unlink(scratch, recursive = TRUE)
readr::write_csv(results, file.path(OUT_DIR, "lookahead_mutation.csv"))
readr::write_csv(weather, file.path(OUT_DIR, "lookahead_weather_probe.csv"))
options(width = 200, pillar.width = 200)
print(results); print(weather)
