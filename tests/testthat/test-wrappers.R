test_that("a wrapper sends its tool name and only the arguments given", {
  rec <- recording_mock(list(json_response(list(standings = list(list(team = "BOS"))))))
  httr2::local_mocked_responses(rec$mock)
  out <- nba_get_standings(season = 2025, key = "sk_live_x")
  req <- rec$seen$requests[[1]]
  expect_equal(req$url, "https://mcp.dunkapi.com/v1/get_standings")
  expect_equal(request_body(req), list(season = 2025))
  expect_equal(out$team, "BOS")
})

test_that("required arguments come first and are enforced by R", {
  expect_equal(names(formals(nba_get_player))[1], "player_id")
  httr2::local_mocked_responses(function(req) stop("should not be called"))
  expect_error(nba_get_player(key = "k"), "player_id")
})

test_that("wrappers for other sports route to their own host", {
  rec <- recording_mock(list(json_response(list(teams = list(list(id = 1))))))
  httr2::local_mocked_responses(rec$mock)
  nhl_list_teams(key = "k")
  soccer_list_teams(league = "mls", key = "k")
  expect_equal(rec$seen$requests[[1]]$url, "https://mcp.puckapi.com/v1/list_teams")
  expect_equal(rec$seen$requests[[2]]$url, "https://mcp.strikerapi.com/v1/list_teams")
  expect_equal(request_body(rec$seen$requests[[2]]), list(league = "mls"))
})

test_that("extra arguments pass through ... to the request", {
  rec <- recording_mock(list(json_response(list(teams = list(list(id = 1))))))
  httr2::local_mocked_responses(rec$mock)
  nba_list_teams(new_filter = "x", key = "k")
  expect_equal(request_body(rec$seen$requests[[1]]), list(new_filter = "x"))
})

test_that("every tool in the registry has an exported wrapper", {
  tools <- sdhq_tools()
  expect_gt(nrow(tools), 200L)
  ns <- getNamespaceExports("sportsdatahq")
  expect_true(all(tools$fn %in% ns))
  expect_true(all(tools$credits >= 0))  # the watch tools are free
  expect_equal(sdhq_tools("nba")$credits[sdhq_tools("nba")$tool == "get_standings"], 2)
})

test_that("every wrapper calls its own sport and tool", {
  tools <- sdhq_tools()
  for (i in seq_len(nrow(tools))) {
    body <- paste(deparse(body(get(tools$fn[i], envir = asNamespace("sportsdatahq")))), collapse = " ")
    expect_match(body, sprintf("sport = \"%s\"", tools$sport[i]), fixed = TRUE)
    expect_match(body, sprintf("tool = \"%s\"", tools$tool[i]), fixed = TRUE)
  }
})
