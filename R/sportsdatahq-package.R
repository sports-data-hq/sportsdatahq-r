#' sportsdatahq: Sports Data From the SportsDataHQ Web Services
#'
#' Client for the SportsDataHQ sports data web services. One function per tool
#' for NBA, NFL, NHL, MLB, soccer, tennis, golf, MMA and cricket data:
#' schedules, results, box scores, play-by-play, ratings and odds. Every
#' function returns a data frame when the response holds rows, and a list
#' otherwise.
#'
#' Start with [sdhq_call()] and the per-sport wrappers such as
#' [nba_get_standings()]. [sdhq_credits()] reports what a call cost and
#' [sdhq_tools()] lists the price of every tool before you call it.
#' [sdhq_load_season()] pages a whole season.
#'
#' Set your key once per session with
#' `Sys.setenv(SPORTSDATAHQ_API_KEY = "...")`, or keep it in `~/.Renviron`.
#'
#' @keywords internal
"_PACKAGE"
