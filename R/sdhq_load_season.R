#' Load every page of a season
#'
#' Pages through a list-style tool for one season and binds the pages into one
#' data frame. It follows the `next_offset` value each page returns, asking for
#' the largest page the tool allows, until the data runs out or `max_calls`
#' requests have been made. Every page costs the tool's full price, so the
#' call is capped and prints the worst-case cost first.
#'
#' Only tools that take a `season`, page with `limit` and `offset`, and return a
#' single rows array can be loaded this way; [sdhq_datasets()] lists them. Pass
#' other filters, such as `team = "TOR"` or `league = "wnba"`, in `...`.
#'
#' @param sport One of the sports in [sdhq_call()].
#' @param dataset The tool to page, as listed by [sdhq_datasets()]. The `get_`
#'   or `list_` prefix may be left off, so `"games"` finds `"list_games"`.
#' @param season The season, in the form the tool takes (see its wrapper docs).
#' @param max_calls The most requests to make. If the data is longer, a warning
#'   says so and the result holds the pages loaded so far.
#' @param ... Further arguments of the tool, by name.
#' @inheritParams sdhq_call
#' @param quiet If `TRUE`, do not message the credit estimate or progress.
#' @return A data frame of all rows, with attributes `complete` (`TRUE` when
#'   the last page was reached), `calls` (requests made) and `credits` (the
#'   credits those requests cost).
#' @seealso [sdhq_datasets()], [sdhq_credits()]
#' @export
#' @examples
#' \dontrun{
#' games <- sdhq_load_season("nba", "games", season = 2025, max_calls = 5)
#' attr(games, "complete")
#' }
sdhq_load_season <- function(sport, dataset, season, max_calls = 100, ...,
                             key = Sys.getenv("SPORTSDATAHQ_API_KEY"), base_url = NULL, quiet = FALSE) {
  sport <- tolower(as.character(sport)[1])
  info <- .sdhq_dataset(sport, dataset)
  if (!is.numeric(max_calls) || length(max_calls) != 1L || is.na(max_calls) || max_calls < 1) {
    .sdhq_abort("`max_calls` must be a positive number.")
  }
  max_calls <- floor(max_calls)
  if (!quiet) {
    message(sprintf("Loading %s %s for season %s: %d credits per page, at most %d pages (%d credits).",
                    sport, info$tool, format(season), info$credits, max_calls, info$credits * max_calls))
  }
  pages <- list()
  offset <- 0
  calls <- 0L
  credits <- 0
  complete <- FALSE
  while (calls < max_calls) {
    page <- sdhq_call(sport, info$tool, season = season, ..., limit = info$max_limit, offset = offset,
                      key = key, rows = info$rows, base_url = base_url)
    calls <- calls + 1L
    used <- sdhq_credits()$used
    if (!is.na(used)) credits <- credits + used
    if (nrow(page) > 0L) pages[[length(pages) + 1L]] <- page
    nxt <- attr(page, "sdhq_meta")[["next_offset"]]
    if (is.null(nxt) || nrow(page) == 0L) {
      complete <- TRUE
      break
    }
    offset <- nxt
    if (!quiet) message(sprintf("  page %d loaded, next offset %s", calls, format(offset)))
  }
  if (!complete) {
    warning(sprintf("Stopped after %d calls with more data left. Raise `max_calls` to load the rest.", max_calls),
            call. = FALSE)
  }
  out <- .sdhq_bind(pages)
  attr(out, "complete") <- complete
  attr(out, "calls") <- calls
  attr(out, "credits") <- credits
  out
}

#' Datasets that sdhq_load_season() can load
#'
#' @return A data frame with `sport`, `tool`, `rows` (the response element
#'   holding the rows), `max_limit` (rows per page) and `credits` (per page).
#' @export
#' @examples
#' sdhq_datasets()
sdhq_datasets <- function() {
  out <- .sdhq_datasets
  rownames(out) <- NULL
  out
}

.sdhq_dataset <- function(sport, dataset) {
  all <- .sdhq_datasets[.sdhq_datasets$sport == sport, , drop = FALSE]
  if (!nrow(all)) {
    .sdhq_abort(sprintf("No season datasets for sport %s. See sdhq_datasets().", sQuote(sport, FALSE)))
  }
  want <- as.character(dataset)[1]
  hit <- all[all$tool == want | all$tool %in% paste0(c("get_", "list_"), want), , drop = FALSE]
  if (nrow(hit) != 1L) {
    .sdhq_abort(sprintf("%s is not a season dataset of %s. Choose one of: %s.", sQuote(want, FALSE), sport,
                        paste(all$tool, collapse = ", ")))
  }
  as.list(hit)
}

# Row-bind data frames whose columns may differ, filling the gaps with NA.
.sdhq_bind <- function(pages) {
  if (!length(pages)) return(data.frame())
  cols <- unique(unlist(lapply(pages, names)))
  pages <- lapply(pages, function(p) {
    p <- as.data.frame(p, stringsAsFactors = FALSE)
    for (m in setdiff(cols, names(p))) p[[m]] <- rep(NA, nrow(p))
    p[cols]
  })
  out <- do.call(rbind, pages)
  rownames(out) <- NULL
  out
}
