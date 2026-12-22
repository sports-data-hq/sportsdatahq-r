# Package state: the credit counters of the most recent response.
.sdhq_state <- new.env(parent = emptyenv())

.sdhq_hub <- "https://api.sportsdatahq.com"
.sdhq_signup <- "https://app.sportsdatahq.com/signup"

#' Call any SportsDataHQ tool
#'
#' Sends one request to a SportsDataHQ sports data API and returns the result.
#' All nine sports share one request shape: a POST of JSON arguments to
#' `/v1/<tool>` with an `x-api-key` header. The generated wrappers such as
#' [nba_get_standings()] call this function; use it directly for a tool by name
#' or for a parameter a wrapper does not list yet.
#'
#' A key that starts with `sk_sdhq_` works for every sport and is sent to the
#' SportsDataHQ host (`/v1/<sport>/<tool>`). Any other key is a brand key and is
#' sent to the host of the brand that serves the sport, for example
#' `mcp.dunkapi.com` for `"nba"`.
#'
#' When the response holds a rows array (for example `games`, `players` or
#' `standings`), it is returned as a data frame with nested objects flattened
#' into columns such as `home.score`. The other fields of the response are kept
#' in `attr(x, "sdhq_meta")`. When the response holds several arrays of
#' objects the longest one is used; pass `rows` to choose. A response with no
#' rows array is returned as a list, and so is every response when
#' `simplify = FALSE`.
#'
#' Calls that fail raise an error of class `sdhq_error` (and, for specific
#' statuses, `sdhq_auth_error`, `sdhq_credits_error` or `sdhq_rate_limit_error`).
#' Rate limited and temporarily unavailable responses are retried up to three
#' times before that.
#'
#' @param sport One of `"nba"`, `"nfl"`, `"nhl"`, `"mlb"`, `"soccer"`,
#'   `"tennis"`, `"golf"`, `"mma"` or `"cricket"`.
#' @param tool The tool name, for example `"get_standings"`. See [sdhq_tools()].
#' @param ... Arguments of the tool, by name, for example `season = 2025`.
#'   `NULL` values are dropped.
#' @param key Your API key. Defaults to the environment variable
#'   `SPORTSDATAHQ_API_KEY`. Get a free key at <https://app.sportsdatahq.com/signup>.
#' @param rows Name of the response element to return as the data frame, for
#'   example `"games"`. The default picks the longest array of objects.
#' @param simplify If `FALSE`, always return the parsed `data` element as a list.
#' @param base_url Override the host (for testing). Defaults to the brand host
#'   for the sport, or the SportsDataHQ host for an `sk_sdhq_` key.
#' @return A data frame when the data has a rows array, otherwise a list. The
#'   credits the call used and the credits left are available from
#'   [sdhq_credits()].
#' @seealso [sdhq_credits()], [sdhq_load_season()], [sdhq_tools()]
#' @export
#' @examples
#' \dontrun{
#' standings <- sdhq_call("nba", "get_standings", season = 2025)
#' head(standings)
#' sdhq_credits()
#' }
sdhq_call <- function(sport, tool, ..., key = Sys.getenv("SPORTSDATAHQ_API_KEY"),
                      rows = NULL, simplify = TRUE, base_url = NULL) {
  sport <- tolower(as.character(sport)[1])
  if (!sport %in% names(.sdhq_sports)) {
    .sdhq_abort(sprintf("Unknown sport %s. Use one of: %s.", sQuote(sport, FALSE),
                        paste(names(.sdhq_sports), collapse = ", ")))
  }
  if (!is.character(tool) || length(tool) != 1L || !grepl("^[a-z][a-z0-9_]*$", tool)) {
    .sdhq_abort("`tool` must be a tool name such as \"get_standings\".")
  }
  key <- .sdhq_key(key)
  hub <- startsWith(key, "sk_sdhq_")
  url <- if (!is.null(base_url)) {
    sprintf("%s/v1/%s", sub("/+$", "", base_url), tool)
  } else if (hub) {
    sprintf("%s/v1/%s/%s", .sdhq_hub, sport, tool)
  } else {
    sprintf("%s/v1/%s", .sdhq_sports[[sport]]$host, tool)
  }
  args <- list(...)
  args <- args[!vapply(args, is.null, logical(1))]
  if (length(args) && (is.null(names(args)) || any(!nzchar(names(args))))) {
    .sdhq_abort("All tool arguments must be named, for example `season = 2025`.")
  }
  if (!length(args)) args <- structure(list(), names = character(0))

  req <- httr2::request(url)
  req <- httr2::req_headers(req, `x-api-key` = key, accept = "application/json")
  req <- httr2::req_user_agent(req, sprintf("sportsdatahq-r/%s", utils::packageVersion("sportsdatahq")))
  req <- httr2::req_body_json(req, args, auto_unbox = TRUE, null = "null")
  req <- httr2::req_timeout(req, 60)
  # Transient statuses count as errors so that httr2 retries them (honouring Retry-After); every other
  # status, including 4xx, comes back as a response and is mapped to a classed error below.
  transient <- c(429L, 502L, 503L, 504L)
  req <- httr2::req_retry(req, max_tries = 3,
                          is_transient = function(resp) httr2::resp_status(resp) %in% transient)
  req <- httr2::req_error(req, is_error = function(resp) httr2::resp_status(resp) %in% transient)

  resp <- tryCatch(httr2::req_perform(req), httr2_http = function(e) e$resp, error = function(e) {
    .sdhq_abort(paste("Could not reach the API:", conditionMessage(e)))
  })
  .sdhq_record_credits(resp, sport, tool)
  status <- httr2::resp_status(resp)
  text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  if (status >= 400L) .sdhq_http_error(status, text)
  .sdhq_parse(text, rows = rows, simplify = simplify)
}

.sdhq_abort <- function(message, class = character(), ...) {
  stop(structure(class = c(class, "sdhq_error", "error", "condition"),
                 list(message = message, call = NULL, ...)))
}

.sdhq_key <- function(key) {
  if (!is.character(key) || length(key) != 1L || is.na(key) || !nzchar(trimws(key))) {
    .sdhq_abort(paste0("No API key. Set the SPORTSDATAHQ_API_KEY environment variable or pass `key`. ",
                       "Get a free key at ", .sdhq_signup, "."), "sdhq_auth_error")
  }
  trimws(key)
}

.sdhq_record_credits <- function(resp, sport, tool) {
  num <- function(name) {
    v <- suppressWarnings(as.numeric(httr2::resp_header(resp, name)))
    if (length(v) == 0L) NA_real_ else v
  }
  .sdhq_state$last <- list(used = num("x-credits-used"), remaining = num("x-credits-remaining"),
                           sport = sport, tool = tool, time = Sys.time())
  invisible(NULL)
}

.sdhq_http_error <- function(status, text) {
  body <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  detail <- if (is.list(body)) {
    msg <- body[["message"]]
    if (is.null(msg)) msg <- body[["error"]]
    if (is.list(msg)) msg <- msg[["message"]]
    if (is.null(msg)) NULL else as.character(msg)[1]
  } else {
    NULL
  }
  if (is.null(detail)) detail <- "no detail returned"
  cls <- switch(as.character(status),
                "401" = "sdhq_auth_error",
                "402" = "sdhq_credits_error",
                "429" = "sdhq_rate_limit_error",
                character())
  hint <- switch(as.character(status),
                 "401" = paste0(" Check SPORTSDATAHQ_API_KEY; keys come from ", .sdhq_signup, "."),
                 "402" = " Not enough credits for this call.",
                 "")
  .sdhq_abort(sprintf("SportsDataHQ API error (HTTP %d): %s.%s", status, sub("\\.$", "", detail), hint),
              cls, status = status, body = body)
}

# Is `x` a non-empty unnamed list whose elements are all named lists (JSON objects)?
.sdhq_is_rows <- function(x) {
  is.list(x) && is.null(names(x)) && length(x) > 0L &&
    all(vapply(x, function(el) is.list(el) && !is.null(names(el)), logical(1)))
}

.sdhq_parse <- function(text, rows = NULL, simplify = TRUE) {
  body <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  data <- body[["data"]]
  if (is.null(data)) data <- body
  if (!simplify) return(data)
  if (is.list(data) && is.null(names(data))) {
    # The data itself is an array.
    if (!.sdhq_is_rows(data)) return(data)
    return(.sdhq_frame(text, NULL, list()))
  }
  if (!is.list(data)) return(data)
  name <- rows
  if (is.null(name)) {
    cands <- names(data)[vapply(data, .sdhq_is_rows, logical(1))]
    if (!length(cands)) return(data)
    name <- cands[which.max(vapply(data[cands], length, integer(1)))]
  } else if (!name %in% names(data)) {
    .sdhq_abort(sprintf("The response has no element %s. It has: %s.", sQuote(name, FALSE),
                        paste(names(data), collapse = ", ")))
  }
  meta <- data[setdiff(names(data), name)]
  if (length(data[[name]]) == 0L) {
    out <- data.frame()
    attr(out, "sdhq_meta") <- meta
    return(out)
  }
  .sdhq_frame(text, name, meta)
}

.sdhq_frame <- function(text, name, meta) {
  full <- jsonlite::fromJSON(text, simplifyVector = TRUE, flatten = TRUE)
  data <- if (is.null(full[["data"]])) full else full[["data"]]
  df <- if (is.null(name)) data else data[[name]]
  if (!is.data.frame(df)) {
    # Rows of mixed shape: fall back to the plain list.
    return(jsonlite::fromJSON(text, simplifyVector = FALSE)[["data"]][[name]])
  }
  attr(df, "sdhq_meta") <- meta
  df
}

#' Credits used and remaining
#'
#' Reports the credit counters from the most recent API call in this R
#' session, taken from the `x-credits-used` and `x-credits-remaining` response
#' headers.
#'
#' @return A list with `used` (credits the last call cost), `remaining`
#'   (credits left on the account), `sport`, `tool` and `time` of that call.
#'   Every element is `NA` before the first call.
#' @seealso [sdhq_tools()] for what each tool costs before you call it.
#' @export
#' @examples
#' \dontrun{
#' nba_list_teams()
#' sdhq_credits()
#' }
sdhq_credits <- function() {
  last <- .sdhq_state$last
  if (is.null(last)) {
    return(list(used = NA_real_, remaining = NA_real_, sport = NA_character_,
                tool = NA_character_, time = as.POSIXct(NA)))
  }
  last
}

#' Tools and their credit costs
#'
#' Lists every tool of every sport with the credits one call costs, so you can
#' price a job before you run it. Free accounts receive credits every month;
#' see <https://sportsdatahq.com> for plans.
#'
#' @param sport Optional sport to filter by, such as `"nhl"`.
#' @return A data frame with columns `sport`, `tool`, `credits` and `fn`, the
#'   name of the wrapper function.
#' @export
#' @examples
#' sdhq_tools("nba")
#' subset(sdhq_tools(), credits >= 25)
sdhq_tools <- function(sport = NULL) {
  out <- .sdhq_tools
  out$fn <- paste0(out$sport, "_", out$tool)
  if (!is.null(sport)) out <- out[out$sport %in% tolower(sport), , drop = FALSE]
  rownames(out) <- NULL
  out
}
