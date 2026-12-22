# Every test mocks the HTTP layer: nothing here touches the network.
json_response <- function(data, status = 200L, headers = list(), raw = NULL) {
  headers <- utils::modifyList(list(`x-credits-used` = "2", `x-credits-remaining` = "98",
                                    `content-type` = "application/json"), headers)
  body <- if (is.null(raw)) list(data = data) else raw
  # NULL stays JSON null, as the API sends next_offset on the last page.
  httr2::response(status_code = status, headers = headers,
                  body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)))
}

# A mock that records each request it sees in `env$requests`, then answers from `responses` in order.
recording_mock <- function(responses, env = parent.frame()) {
  seen <- new.env()
  seen$requests <- list()
  i <- 0L
  mock <- function(req) {
    seen$requests[[length(seen$requests) + 1L]] <- req
    i <<- min(i + 1L, length(responses))
    responses[[i]]
  }
  list(mock = mock, seen = seen)
}

request_body <- function(req) req$body$data
