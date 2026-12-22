# Runs packages/contract/cases.json against sdhq_call(). Offline: the HTTP layer is mocked.
# R is a partial participant. It returns data frames, not raw data, and its retry policy is httr2's
# (3 tries on 429/502/503/504 with real waits), so the cases below are the single-answer ones:
# request shape and error mapping. Everything else is listed in `skipped` with the reason.
spec_path <- testthat::test_path("..", "..", "..", "..", "contract", "cases.json")
skip_if_not(file.exists(spec_path), "contract cases not found (installed package)")
spec <- jsonlite::fromJSON(spec_path, simplifyVector = FALSE)
gaps <- jsonlite::fromJSON(file.path(dirname(spec_path), "known-gaps.json"), simplifyVector = FALSE)[["r:sportsdatahq"]]
if (is.null(gaps)) gaps <- list()

retryable <- function(s) is.null(s$status) || s$status == 429L || s$status >= 500L
in_scope <- function(case) {
  length(case$script) == 1L && !isTRUE(case$script[[1]]$network_error) && !retryable(case$script[[1]])
}

kind_of <- function(e) {
  if (inherits(e, "sdhq_auth_error")) "auth"
  else if (inherits(e, "sdhq_credits_error")) "credits"
  else if (inherits(e, "sdhq_rate_limit_error")) "rate_limit"
  else if (inherits(e, "sdhq_error") && identical(e$status, 404L)) "not_found"
  else if (inherits(e, "sdhq_error")) "api"
  else "other"
}

reply <- function(step) {
  headers <- c(list(`content-type` = "application/json"), step$headers)
  body <- if (!is.null(step$text)) charToRaw(step$text) else charToRaw(jsonlite::toJSON(step$body, auto_unbox = TRUE, null = "null"))
  httr2::response(status_code = step$status, headers = headers, body = body)
}

run_case <- function(case) {
  rec <- recording_mock(list(reply(case$script[[1]])))
  httr2::local_mocked_responses(rec$mock)
  args <- case$args
  if (is.null(args)) args <- structure(list(), names = character(0))
  # sdhq_call drops NULL arguments itself; keep them as NULL to prove it.
  call <- c(list("nba", spec$tool), args, list(key = spec$key, base_url = "https://example.test"))
  out <- NULL
  err <- tryCatch({ out <- do.call(sdhq_call, call); NULL }, error = function(e) e)
  list(out = out, err = err, req = rec$seen$requests)
}

check_case <- function(case) {
  e <- case$expect
  r <- run_case(case)
  expect_length(r$req, e$requests)
  req <- r$req[[1]]
  expect_match(req$url, paste0("/v1/", spec$tool, "$"))
  if (!is.null(e$key_header)) expect_equal(httr2::req_get_headers(req, redacted = "reveal")[[e$key_header]], spec$key)
  if (!is.null(e$content_type)) expect_match(httr2::req_get_headers(req)[["content-type"]] %||% "application/json", e$content_type, fixed = TRUE)
  if (!is.null(e$body)) expect_equal(req$body$data, e$body)
  if (!is.null(e$error)) {
    expect_false(is.null(r$err))
    expect_equal(kind_of(r$err), e$error$kind)
    if (!is.null(e$error$status)) expect_equal(r$err$status, e$error$status)
    if (!is.null(e$error$message_contains)) expect_match(conditionMessage(r$err), e$error$message_contains, fixed = TRUE)
  } else {
    expect_null(r$err)
  }
  if (!is.null(e$credits_remaining)) expect_equal(sdhq_credits()$remaining, e$credits_remaining)
  if (!is.null(e$credits_used)) expect_equal(sdhq_credits()$used, e$credits_used)
}

for (case in spec$cases) {
  local({
    case <- case
    if (!in_scope(case)) {
      test_that(paste("contract (skipped: retries or raw-result shape):", case$id), skip("not applicable to R"))
    } else if (!is.null(gaps[[case$id]])) {
      test_that(paste0("contract (skipped, known gap: ", gaps[[case$id]], "): ", case$id), skip("known gap"))
    } else {
      test_that(paste("contract:", case$id), check_case(case))
    }
  })
}
