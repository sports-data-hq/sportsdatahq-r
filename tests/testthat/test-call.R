standings <- list(season = 2025, standings = list(
  list(team = "BOS", wins = 60L, home = list(w = 33L, l = 8L)),
  list(team = "NYK", wins = 51L, home = list(w = 30L, l = 11L))),
  count = 2L, note = "ok")

test_that("a brand key posts JSON to the brand host with the key header", {
  rec <- recording_mock(list(json_response(standings)))
  httr2::local_mocked_responses(rec$mock)
  out <- sdhq_call("nba", "get_standings", season = 2025, key = "sk_live_test")
  req <- rec$seen$requests[[1]]
  expect_equal(req$url, "https://mcp.dunkapi.com/v1/get_standings")
  expect_equal(req$method %||% "POST", "POST")
  expect_equal(httr2::req_get_headers(req, redacted = "reveal")[["x-api-key"]], "sk_live_test")
  expect_equal(request_body(req), list(season = 2025))
  expect_s3_class(out, "data.frame")
})

test_that("an sk_sdhq_ key goes to the SportsDataHQ host with the sport in the path", {
  rec <- recording_mock(list(json_response(standings)))
  httr2::local_mocked_responses(rec$mock)
  sdhq_call("nhl", "get_standings", key = "sk_sdhq_test")
  expect_equal(rec$seen$requests[[1]]$url, "https://api.sportsdatahq.com/v1/nhl/get_standings")
})

test_that("each sport maps to its brand host", {
  hosts <- vapply(.sdhq_sports, function(s) s$host, character(1))
  expect_equal(unname(hosts[c("nhl", "nfl", "mlb", "soccer")]),
               paste0("https://mcp.", c("puckapi", "endzoneapi", "fastballapi", "strikerapi"), ".com"))
  expect_length(.sdhq_sports, 9L)
})

test_that("NULL arguments are dropped and an empty call sends an empty object", {
  rec <- recording_mock(list(json_response(list(teams = list()))))
  httr2::local_mocked_responses(rec$mock)
  sdhq_call("nba", "list_teams", season = NULL, league = "wnba", key = "k")
  expect_equal(request_body(rec$seen$requests[[1]]), list(league = "wnba"))
  sdhq_call("nba", "list_teams", key = "k")
  expect_equal(jsonlite::toJSON(request_body(rec$seen$requests[[2]]), auto_unbox = TRUE)[[1]], "{}")
})

test_that("a rows array becomes a flattened data frame and the rest goes to metadata", {
  httr2::local_mocked_responses(list(json_response(standings)))
  out <- sdhq_call("nba", "get_standings", key = "k")
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 2L)
  expect_equal(out$team, c("BOS", "NYK"))
  expect_equal(out$home.w, c(33L, 30L))
  meta <- attr(out, "sdhq_meta")
  expect_equal(meta$season, 2025)
  expect_equal(meta$count, 2L)
})

test_that("rows picks which array to return, and the default is the longest", {
  odds <- list(games = list(list(id = "a"), list(id = "b"), list(id = "c")),
               books = list(list(name = "x"), list(name = "y")), columns = list("a", "b"))
  httr2::local_mocked_responses(function(req) json_response(odds))
  expect_equal(nrow(sdhq_call("nba", "get_odds", key = "k")), 3L)
  expect_equal(nrow(sdhq_call("nba", "get_odds", key = "k", rows = "books")), 2L)
  expect_error(sdhq_call("nba", "get_odds", key = "k", rows = "nope"), class = "sdhq_error")
})

test_that("a response without rows is a list, and simplify = FALSE always returns the list", {
  httr2::local_mocked_responses(function(req) json_response(list(id = "p1", name = "A. Player", stats = list(pts = 20))))
  out <- sdhq_call("nba", "get_player", key = "k")
  expect_type(out, "list")
  expect_equal(out$stats$pts, 20)
  httr2::local_mocked_responses(function(req) json_response(standings))
  raw <- sdhq_call("nba", "get_standings", key = "k", simplify = FALSE)
  expect_type(raw, "list")
  expect_length(raw$standings, 2L)
})

test_that("an empty rows array gives an empty data frame that keeps its metadata", {
  httr2::local_mocked_responses(function(req) json_response(list(games = list(), count = 0L, next_offset = NULL)))
  out <- sdhq_call("nba", "list_games", key = "k", rows = "games")
  expect_equal(nrow(out), 0L)
  expect_equal(attr(out, "sdhq_meta")$count, 0L)
})

test_that("credit headers are recorded for sdhq_credits()", {
  httr2::local_mocked_responses(function(req) {
    json_response(standings, headers = list(`x-credits-used` = "2", `x-credits-remaining` = "498"))
  })
  sdhq_call("nba", "get_standings", key = "k")
  cr <- sdhq_credits()
  expect_equal(cr$used, 2)
  expect_equal(cr$remaining, 498)
  expect_equal(cr$tool, "get_standings")
})

test_that("a response without credit headers gives NA", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(data = list(teams = list(list(id = 1)))))
  })
  sdhq_call("nba", "list_teams", key = "k")
  expect_true(is.na(sdhq_credits()$used))
})

test_that("a missing key fails before any request", {
  httr2::local_mocked_responses(function(req) stop("should not be called"))
  withr::with_envvar(c(SPORTSDATAHQ_API_KEY = ""), {
    expect_error(sdhq_call("nba", "list_teams"), "No API key", class = "sdhq_auth_error")
  })
})

test_that("the key defaults to SPORTSDATAHQ_API_KEY", {
  rec <- recording_mock(list(json_response(standings)))
  httr2::local_mocked_responses(rec$mock)
  withr::with_envvar(c(SPORTSDATAHQ_API_KEY = "sk_live_from_env"), sdhq_call("nba", "get_standings"))
  expect_equal(httr2::req_get_headers(rec$seen$requests[[1]], redacted = "reveal")[["x-api-key"]], "sk_live_from_env")
})

test_that("bad input is rejected", {
  expect_error(sdhq_call("curling", "get_x", key = "k"), "Unknown sport", class = "sdhq_error")
  expect_error(sdhq_call("nba", "Get Standings", key = "k"), "tool name", class = "sdhq_error")
  expect_error(sdhq_call("nba", "get_x", 5, key = "k"), "named", class = "sdhq_error")
})

test_that("HTTP errors map to classed conditions with the server's message", {
  httr2::local_mocked_responses(function(req) {
    json_response(NULL, 401L, raw = list(error = "invalid_api_key", message = "That key is not valid."))
  })
  expect_error(sdhq_call("nba", "list_teams", key = "bad"), "That key is not valid", class = "sdhq_auth_error")

  httr2::local_mocked_responses(function(req) {
    json_response(NULL, 402L, raw = list(error = "insufficient_credits", message = "This call costs 10 credits."))
  })
  err <- expect_error(sdhq_call("nba", "get_plays", key = "k"), "costs 10 credits", class = "sdhq_credits_error")
  expect_equal(err$status, 402L)

  httr2::local_mocked_responses(function(req) {
    json_response(NULL, 400L, raw = list(error = "bad_request", message = "game_id is required"))
  })
  expect_error(sdhq_call("nba", "get_game", key = "k"), "HTTP 400", class = "sdhq_error")
})

test_that("requests carry a retry policy for transient statuses, and a persistent 503 is an error", {
  # httr2 mocks bypass the retry loop, so check the policy on the request itself.
  rec <- recording_mock(list(json_response(NULL, 503L, raw = list(error = "unavailable", message = "Try again."))))
  httr2::local_mocked_responses(rec$mock)
  expect_error(sdhq_call("nba", "get_standings", key = "k"), "HTTP 503", class = "sdhq_error")
  req <- rec$seen$requests[[1]]
  expect_equal(req$policies$retry_max_tries, 3)
  expect_true(req$policies$retry_is_transient(httr2::response(status_code = 429L)))
  expect_false(req$policies$retry_is_transient(httr2::response(status_code = 402L)))
})
