# Every test mocks the HTTP layer. Bodies are the shapes the soccer tools return.
bodies <- function(env) lapply(env$requests, request_body)

test_that("read_schedule pages, flattens and fixes the columns", {
  g <- function(i) list(game_id = i, date = "2025-08-17", stage = "league", status = "final",
                        home = list(team_id = "h", abbrev = "BAR", name = "Barcelona", score = 2L),
                        away = list(team_id = "a", abbrev = "RMA", name = "Real Madrid", score = 1L), result = "H")
  r1 <- json_response(list(games = list(g(1L), g(2L)), next_offset = 2))
  r2 <- json_response(list(games = list(g(3L)), next_offset = NULL))
  rec <- recording_mock(list(r1, r2))
  httr2::local_mocked_responses(rec$mock)
  out <- soccer_read_schedule("LaLiga", 2025, key = "k")
  expect_equal(names(out), names(.sdhq_schedule_map))
  expect_equal(nrow(out), 3L)
  expect_equal(unique(out$league), "laliga")
  expect_equal(out$home_team[1], "BAR")
  expect_equal(out$away_score[1], 1L)
  expect_true(all(is.na(out$attendance)))
  expect_equal(unique(out$season), 2025L)
  b <- bodies(rec$seen)
  expect_equal(b[[1]]$league, "laliga")
  expect_equal(b[[1]]$season, 2025)
  expect_length(attr(out, "notes"), 0L)
})

test_that("read_schedule says so when max_calls cuts the season", {
  r1 <- json_response(list(games = list(list(game_id = 1L)), next_offset = 1))
  httr2::local_mocked_responses(list(r1))
  expect_warning(out <- soccer_read_schedule("mls", 2025, max_calls = 1, key = "k"), "Stopped after 1 calls")
  expect_match(attr(out, "notes"), "later matches are missing")
})

test_that("an empty schedule still has every column", {
  httr2::local_mocked_responses(function(req) json_response(list(games = list(), next_offset = NULL)))
  out <- soccer_read_schedule("mls", 2025, key = "k")
  expect_equal(nrow(out), 0L)
  expect_equal(names(out), names(.sdhq_schedule_map))
})

test_that("read_team_season_stats keeps missing stats NA and returns the notes", {
  teams <- list(list(team_id = "t1", abbrev = "BAR", display_name = "Barcelona", games = 10L, goals_for = 2.1,
                     possession_pct = NULL, xg_for = 1.8))
  httr2::local_mocked_responses(function(req) json_response(list(season = 2025L, teams = teams,
                                                                  xg_note = "xG is our own model.", method = "Per match averages.")))
  out <- soccer_read_team_season_stats("laliga", 2025, venue = "home", last = 5, key = "k")
  expect_equal(names(out), c("league", "season", "team_id", "team", "name", .sdhq_team_stats_cols))
  expect_equal(out$name, "Barcelona")
  expect_true(is.na(out$possession_pct))
  expect_equal(out$xg_for, 1.8)
  expect_equal(attr(out, "notes"), c("xG is our own model.", "Per match averages."))
  expect_error(soccer_read_team_season_stats("laliga", 2025, venue = "neutral", key = "k"), "venue", class = "sdhq_error")
})

test_that("missing league or season is refused before any request", {
  httr2::local_mocked_responses(function(req) stop("should not be called"))
  expect_error(soccer_read_schedule(NULL, 2025, key = "k"), "league", class = "sdhq_error")
  expect_error(soccer_read_team_season_stats("laliga", NA, key = "k"), "season", class = "sdhq_error")
})

shot <- function(g, e, x = 0.2) list(game_id = g, event_id = e, minute = 10L, team = "BAR", player = "P", outcome = "goal",
                                     x = x, y = 0.5, xg = 0.3, xg_point_in_time = NULL)

test_that("read_shots reads one club per call, dedupes and reports goals-only matches", {
  teams <- json_response(list(teams = list(list(team_id = "t1", abbrev = "BAR"), list(team_id = "t2", abbrev = "RMA"))))
  s1 <- json_response(list(season = 2025L, shots = list(shot("g1", "e1"), shot("g1", "e2")), goals_only = list(matches = 2L)))
  s2 <- json_response(list(season = 2025L, shots = list(shot("g1", "e2"), shot("g2", "e1")), goals_only = list(matches = 1L)))
  rec <- recording_mock(list(teams, s1, s2))
  httr2::local_mocked_responses(rec$mock)
  expect_warning(out <- soccer_read_shots("laliga", 2025, key = "k"), "3 club-matches have goals only")
  expect_equal(nrow(out), 3L)
  expect_equal(names(out), c("league", "season", .sdhq_shot_cols))
  expect_true(all(is.na(out$xg_point_in_time)))
  expect_equal(unique(out$season), 2025L)
  b <- bodies(rec$seen)
  expect_length(b, 3L)
  expect_equal(b[[2]]$team, "t1")
  expect_true(b[[2]]$include_shots)
  expect_match(attr(out, "notes"), "goals only")
})

test_that("read_shots refuses a read over max_calls before any shot request", {
  teams <- json_response(list(teams = lapply(1:20, function(i) list(team_id = paste0("t", i), abbrev = paste0("C", i)))))
  rec <- recording_mock(list(teams))
  httr2::local_mocked_responses(rec$mock)
  expect_error(soccer_read_shots("laliga", 2025, max_calls = 5, key = "k"), "21 calls \\(about 201 credits\\)",
               class = "sdhq_error")
  expect_length(rec$seen$requests, 1L)  # only the club list
})

test_that("read_shots for one club makes one call and flags the shot cap", {
  many <- lapply(seq_len(2000), function(i) list(game_id = "g", event_id = i, xg = 0.1))
  rec <- recording_mock(list(json_response(list(season = 2025L, shots = many))))
  httr2::local_mocked_responses(rec$mock)
  expect_warning(out <- soccer_read_shots("laliga", 2025, team = "BAR", key = "k"), "2000 shot cap")
  expect_length(rec$seen$requests, 1L)
  expect_equal(nrow(out), 2000L)
})

test_that("estimate_shots prices a club and a league", {
  expect_equal(soccer_estimate_shots("laliga", 2025, team = "BAR")$credits, 10)
  httr2::local_mocked_responses(function(req) json_response(list(teams = lapply(1:20, function(i) list(team_id = i)))))
  est <- soccer_estimate_shots("laliga", 2025, key = "k")
  expect_equal(est$calls, 21)
  expect_equal(est$credits, 201)
})

ratings <- function(elo_a) json_response(list(as_of = "2026-12-01", method = "K 20.", ratings = list(
  list(rank = 1L, team_id = "t1", abbrev = "BAR", name = "Barcelona", elo = elo_a, last_game = "2026-11-30"),
  list(rank = 2L, team_id = "t2", abbrev = "RMA", name = "Real Madrid", elo = 1800, last_game = "2026-11-29"))))

test_that("read_elo returns one row per club with fixed columns", {
  rec <- recording_mock(list(ratings(1850)))
  httr2::local_mocked_responses(rec$mock)
  out <- soccer_read_elo("laliga", "2026-12-01", key = "k")
  expect_equal(names(out), .sdhq_elo_columns)
  expect_equal(out$team, c("BAR", "RMA"))
  expect_equal(out$date, c("2026-12-01", "2026-12-01"))
  expect_equal(bodies(rec$seen)[[1]]$date, "2026-12-01")
  expect_equal(bodies(rec$seen)[[1]]$limit, 200)
  expect_equal(attr(out, "notes"), "K 20.")
})

test_that("read_elo_history samples dates, filters the club and checks the budget first", {
  rec <- recording_mock(list(ratings(1850), ratings(1860), ratings(1870)))
  httr2::local_mocked_responses(rec$mock)
  out <- soccer_read_elo_history("laliga", "bar", "2026-10-01", "2026-12-01", step_days = 30, key = "k")
  expect_equal(out$date, c("2026-10-01", "2026-10-31", "2026-11-30", "2026-12-01"))  # last sampled date is the end date
  expect_equal(names(out), .sdhq_elo_columns)
})

test_that("elo history date list always ends on the end date and the cost check runs before a request", {
  expect_equal(.sdhq_elo_days("2026-01-01", "2026-01-10", 4), c("2026-01-01", "2026-01-05", "2026-01-09", "2026-01-10"))
  expect_equal(soccer_estimate_elo_history("2026-01-01", "2026-01-10", 4), list(calls = 4L, credits = 8))
  httr2::local_mocked_responses(function(req) stop("should not be called"))
  expect_error(soccer_read_elo_history("laliga", "BAR", "2018-01-01", "2026-12-01", key = "k"), "more than max_calls=60",
               class = "sdhq_error")
  expect_error(soccer_read_elo_history("laliga", "BAR", "2026-12-01", "2026-01-01", key = "k"), "before", class = "sdhq_error")
  expect_error(soccer_read_elo_history("laliga", "BAR", "2026-01-01", "2026-02-01", step_days = 0, key = "k"), "step_days",
               class = "sdhq_error")
})

test_that("an unknown club in elo history warns and returns an empty table with columns", {
  httr2::local_mocked_responses(function(req) ratings(1800))
  expect_warning(out <- soccer_read_elo_history("laliga", "ZZZ", "2026-12-01", "2026-12-01", key = "k"), "No rating for")
  expect_equal(nrow(out), 0L)
  expect_equal(names(out), .sdhq_elo_columns)
})
