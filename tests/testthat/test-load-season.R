page <- function(ids, next_offset = NULL) {
  rows <- lapply(ids, function(i) list(game_id = i, home = list(score = i * 2L)))
  json_response(list(games = rows, count = length(ids), next_offset = next_offset))
}

test_that("pages are followed by next_offset and bound into one frame", {
  rec <- recording_mock(list(page(1:2, 2), page(3:4, 4), page(5L, NULL)))
  httr2::local_mocked_responses(rec$mock)
  out <- sdhq_load_season("nba", "games", season = 2025, key = "k", quiet = TRUE)
  expect_equal(out$game_id, 1:5)
  expect_equal(out$home.score, (1:5) * 2L)
  expect_true(attr(out, "complete"))
  expect_equal(attr(out, "calls"), 3L)
  expect_equal(attr(out, "credits"), 6)
  bodies <- lapply(rec$seen$requests, request_body)
  expect_equal(vapply(bodies, function(b) b$offset, numeric(1)), c(0, 2, 4))
  expect_equal(bodies[[1]]$limit, 200)
  expect_equal(bodies[[1]]$season, 2025)
  expect_equal(rec$seen$requests[[1]]$url, "https://mcp.dunkapi.com/v1/list_games")
})

test_that("max_calls stops the loop with a warning and a partial result", {
  rec <- recording_mock(list(page(1:2, 2), page(3:4, 4), page(5L, NULL)))
  httr2::local_mocked_responses(rec$mock)
  expect_warning(out <- sdhq_load_season("nba", "list_games", 2025, max_calls = 2, key = "k", quiet = TRUE),
                 "Stopped after 2 calls")
  expect_equal(nrow(out), 4L)
  expect_false(attr(out, "complete"))
  expect_length(rec$seen$requests, 2L)
})

test_that("extra filters are sent on every page and the credit estimate is shown", {
  rec <- recording_mock(list(page(1L, NULL)))
  httr2::local_mocked_responses(rec$mock)
  expect_message(sdhq_load_season("nba", "games", 2025, max_calls = 10, team = "BOS", key = "k"),
                 "at most 10 pages \\(20 credits\\)")
  expect_equal(request_body(rec$seen$requests[[1]])$team, "BOS")
})

test_that("an empty first page is a complete, empty result", {
  httr2::local_mocked_responses(function(req) json_response(list(games = list(), count = 0L, next_offset = NULL)))
  out <- sdhq_load_season("nba", "games", 1850, key = "k", quiet = TRUE)
  expect_equal(nrow(out), 0L)
  expect_true(attr(out, "complete"))
})

test_that("pages with different columns are filled with NA", {
  a <- json_response(list(games = list(list(id = 1L, x = "a")), next_offset = 1))
  b <- json_response(list(games = list(list(id = 2L, y = "b")), next_offset = NULL))
  httr2::local_mocked_responses(list(a, b))
  out <- sdhq_load_season("nba", "games", 2025, key = "k", quiet = TRUE)
  expect_equal(names(out), c("id", "x", "y"))
  expect_true(is.na(out$y[1]) && is.na(out$x[2]))
})

test_that("unknown datasets and sports are rejected before any request", {
  httr2::local_mocked_responses(function(req) stop("should not be called"))
  expect_error(sdhq_load_season("nba", "get_player", 2025, key = "k"), "not a season dataset", class = "sdhq_error")
  expect_error(sdhq_load_season("golf", "events", 2025, key = "k"), class = "sdhq_error")
  expect_error(sdhq_load_season("nba", "games", 2025, max_calls = 0, key = "k"), "max_calls")
})

test_that("the dataset table matches real tools", {
  ds <- sdhq_datasets()
  expect_gt(nrow(ds), 10L)
  expect_true(all(paste(ds$sport, ds$tool, sep = "_") %in% sdhq_tools()$fn))
})
