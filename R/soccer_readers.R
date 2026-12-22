# Soccer readers: one verb per table, fixed column names, over the generated wrappers. Hand written (the generator
# does not touch this file). No server change: every reader calls tools that already exist.

.sdhq_shot_cap <- 2000L
.sdhq_elo_limit <- 200L

.sdhq_schedule_map <- c(
  league = NA, season = "season", game_id = "game_id", date = "date", starts_at = "starts_at", stage = "stage",
  status = "status", home_team_id = "home.team_id", home_team = "home.abbrev", home_name = "home.name",
  home_score = "home.score", away_team_id = "away.team_id", away_team = "away.abbrev", away_name = "away.name",
  away_score = "away.score", result = "result", venue = "venue", city = "city", attendance = "attendance",
  neutral_site = "neutral_site")
.sdhq_team_stats_cols <- c("games", "goals_for", "goals_against", "xg_for", "xg_against", "shots_for", "shots_against",
  "shots_on_target_for", "shots_on_target_against", "possession_pct", "pass_accuracy_pct", "passes", "corners", "fouls",
  "yellow_cards", "red_cards_total", "tackles", "interceptions", "clean_sheets", "failed_to_score")
.sdhq_shot_cols <- c("game_id", "event_id", "date", "period", "minute", "team_id", "team", "player_id", "player", "outcome",
  "body_part", "penalty", "zone", "x", "y", "end_x", "end_y", "distance_m", "xg", "xg_point_in_time")
.sdhq_elo_columns <- c("league", "date", "as_of", "rank", "team_id", "team", "name", "elo", "last_game")

.sdhq_cost <- function(tool) {
  t <- .sdhq_tools
  t$credits[t$sport == "soccer" & t$tool == tool][1]
}

.sdhq_need_league <- function(league) {
  if (!is.character(league) || length(league) != 1L || is.na(league) || !nzchar(trimws(league))) {
    .sdhq_abort("`league` is required, for example \"laliga\" or \"mls\". The Premier League is \"soccer\".")
  }
  tolower(trimws(league))
}

.sdhq_need_season <- function(season) {
  s <- suppressWarnings(as.integer(season))
  if (length(s) != 1L || is.na(s)) {
    .sdhq_abort("`season` is required as a year, for example 2025 (the 2025-26 season in Europe, the 2025 season in MLS).")
  }
  s
}

.sdhq_need_max_calls <- function(max_calls) {
  if (!is.numeric(max_calls) || length(max_calls) != 1L || is.na(max_calls) || max_calls < 1) {
    .sdhq_abort("`max_calls` must be a positive number.")
  }
  floor(max_calls)
}

.sdhq_day <- function(x, label) {
  d <- tryCatch(as.Date(if (inherits(x, "POSIXt")) as.Date(x) else substr(as.character(x), 1, 10)),
                error = function(e) NA)
  if (length(d) != 1L || is.na(d)) .sdhq_abort(sprintf("`%s` must be a date like 2026-01-31, got %s.", label, format(x)[1]))
  d
}

# Pick columns out of `df` into a fixed set; a missing source column is NA. `map` is output name -> source name.
.sdhq_pick <- function(df, map, fixed = list()) {
  n <- nrow(df)
  out <- lapply(seq_along(map), function(i) {
    nm <- names(map)[i]
    if (!is.null(fixed[[nm]])) return(rep(fixed[[nm]], n))
    src <- map[[i]]
    if (!is.na(src) && src %in% names(df)) df[[src]] else rep(NA, n)
  })
  names(out) <- names(map)
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
}

.sdhq_with_notes <- function(df, notes) {
  attr(df, "notes") <- as.character(notes)
  df
}

.sdhq_meta <- function(x, name) {
  m <- attr(x, "sdhq_meta")
  if (is.null(m)) NULL else m[[name]]
}

#' Soccer tables: schedule, team stats, shots and club Elo
#'
#' Readers that return one tidy data frame per question, with fixed column
#' names, over tools that already exist. Each takes the league id first and the
#' season second. League ids are the ones used everywhere else in the package:
#' `"soccer"` is the Premier League, then `"mls"`, `"laliga"`, `"seriea"`,
#' `"bundesliga"`, `"ligue1"` and the rest. A season is a year: 2025 is 2025-26
#' in Europe and the 2025 season in MLS.
#'
#' | Reader | One row per | Calls and credits |
#' | --- | --- | --- |
#' | `soccer_read_schedule()` | match | 2 credits a page of 200 (about 2 pages for a league season) |
#' | `soccer_read_team_season_stats()` | club | 1 call, 5 credits |
#' | `soccer_read_shots()` | located shot | 1 call per club plus 1 to list them, 10 credits each (about 200 for a 20 club league); one club is 10 |
#' | `soccer_read_elo()` | club | 1 call, 2 credits |
#' | `soccer_read_elo_history()` | club per sampled date | 1 call per date, 2 credits each |
#'
#' Readers that can run up a bill check first and stop before the first
#' request when they would pass `max_calls`. [soccer_estimate_shots()] and
#' [soccer_estimate_elo_history()] return the calls and credits. Notes about a
#' pull (matches with no shot data, a missing stat) are in `attr(x, "notes")`.
#'
#' What is not covered, on purpose:
#' * No player-season tables: passing, carries, pressures, progressive actions
#'   and the like do not exist here. Shots, team stats, lineups and match events
#'   do.
#' * Team stats are per-match averages for a season. Possession and passing are
#'   `NA` (never 0) for league-seasons whose match sheets do not chart them.
#' * xG is our own location model (distance, angle, foot or header; no
#'   defenders, keeper or passes), not a feed from anyone else.
#'   `xg_point_in_time` is the backtest-safe version.
#' * Shots exist match by match from 2012-13 (MLS from 2008-09 and 2012).
#'   Earlier matches have goals, cards and substitutions only, and matches
#'   with goals only are left out of `soccer_read_shots()`.
#' * A club with more than 2,000 shots in one season comes back cut off, and
#'   the read says so.
#' * Elo history is a series of dated reads, not one call, so a long history
#'   costs credits (2 per date). There is no bulk export of it here.
#' * Competitions without a ratings model (the national team tournaments) have
#'   no Elo.
#' * Odds are not in the readers. Use [soccer_get_odds()] and friends directly;
#'   prices are information about the market.
#'
#' @param league League id, for example `"laliga"`.
#' @param season Season year, for example `2025`.
#' @param max_calls The most requests to make. A read that needs more stops
#'   before the first request and says what it would cost.
#' @param quiet If `TRUE`, do not message the credit estimate.
#' @inheritParams sdhq_call
#' @return A data frame with the same columns every time (an empty result still
#'   has them). `attr(x, "notes")` holds plain-language notes about the pull.
#' @name soccer-readers
#' @seealso [sdhq_load_season()], [sdhq_tools()]
#' @examples
#' \dontrun{
#' sched <- soccer_read_schedule("laliga", 2025)
#' team <- soccer_read_team_season_stats("laliga", 2025)
#' shots <- soccer_read_shots("laliga", 2025, team = "BAR")
#' elo <- soccer_read_elo("laliga", "2026-12-01")
#' hist <- soccer_read_elo_history("laliga", "BAR", "2024-08-01", "2026-12-01", step_days = 14)
#' }
NULL

#' @describeIn soccer-readers One row per match in a season: date, stage, both
#'   clubs with ids, the score, the result (`H`, `D` or `A`), venue.
#' @export
soccer_read_schedule <- function(league, season, max_calls = 100, key = Sys.getenv("SPORTSDATAHQ_API_KEY"),
                                 base_url = NULL, quiet = TRUE) {
  league <- .sdhq_need_league(league)
  season <- .sdhq_need_season(season)
  max_calls <- .sdhq_need_max_calls(max_calls)
  df <- sdhq_load_season("soccer", "list_games", season = season, max_calls = max_calls, league = league,
                         key = key, base_url = base_url, quiet = quiet)
  out <- .sdhq_pick(df, .sdhq_schedule_map, fixed = list(league = league))
  if (nrow(out) && all(is.na(out$season))) out$season <- season
  notes <- if (!isTRUE(attr(df, "complete"))) "The season is longer than max_calls allowed; later matches are missing." else character()
  .sdhq_with_notes(out, notes)
}

#' @describeIn soccer-readers One row per club: per-match averages for and
#'   against (goals, our xG, shots, possession, passing, discipline). `venue`
#'   is `"home"` or `"away"`; `last = 5` keeps each club's latest 5 matches.
#' @param venue `"home"`, `"away"` or `NULL` for both.
#' @param last Keep each club's latest N matches.
#' @export
soccer_read_team_season_stats <- function(league, season, venue = NULL, last = NULL,
                                          key = Sys.getenv("SPORTSDATAHQ_API_KEY"), base_url = NULL) {
  league <- .sdhq_need_league(league)
  season <- .sdhq_need_season(season)
  if (!is.null(venue) && !(length(venue) == 1L && venue %in% c("home", "away"))) {
    .sdhq_abort("`venue` must be \"home\" or \"away\".")
  }
  df <- sdhq_call("soccer", "get_team_stats", season = season, league = league, venue = venue, last = last,
                  key = key, rows = "teams", base_url = base_url)
  map <- c(c(team_id = "team_id", team = "abbrev", name = "display_name"),
           stats::setNames(.sdhq_team_stats_cols, .sdhq_team_stats_cols))
  body <- .sdhq_pick(df, map)
  out <- cbind(data.frame(league = rep(league, nrow(body)), season = rep(season, nrow(body))), body)
  meta_season <- .sdhq_meta(df, "season")
  if (nrow(out) && !is.null(meta_season)) out$season <- meta_season
  notes <- c(.sdhq_meta(df, "xg_note"), .sdhq_meta(df, "method"))
  .sdhq_with_notes(out, unlist(notes))
}

#' @describeIn soccer-readers One row per located shot: minute, club, player,
#'   outcome, body part, zone, x and y, distance, our xG. Reads one club at a
#'   time. x runs from the goal line (the penalty spot is 0.23), y across the
#'   pitch (0.5 is the centre).
#' @param team One club (id or abbreviation) for `soccer_read_shots()`, or the
#'   club to follow in `soccer_read_elo_history()` (`NULL` for every club).
#' @export
soccer_read_shots <- function(league, season, team = NULL, max_calls = 60,
                              key = Sys.getenv("SPORTSDATAHQ_API_KEY"), base_url = NULL) {
  league <- .sdhq_need_league(league)
  season <- .sdhq_need_season(season)
  max_calls <- .sdhq_need_max_calls(max_calls)
  per <- .sdhq_cost("get_shot_map")
  if (!is.null(team)) {
    refs <- as.character(team)[1]
    calls <- 1
  } else {
    listed <- sdhq_call("soccer", "list_teams", season = season, league = league, key = key, rows = "teams",
                        base_url = base_url)
    refs <- if (nrow(listed)) as.character(if ("team_id" %in% names(listed)) listed$team_id else listed$abbrev) else character()
    calls <- 1 + length(refs)
  }
  if (calls > max_calls) {
    .sdhq_abort(sprintf(paste0("This read needs %d calls (about %d credits), more than max_calls=%d. ",
                               "Raise max_calls or pass `team`."), calls, 1 + per * (calls - 1), max_calls))
  }
  notes <- character()
  goals_only <- 0
  pages <- list()
  for (ref in refs) {
    shots <- sdhq_call("soccer", "get_shot_map", team = ref, season = season, league = league,
                       include_shots = TRUE, key = key, rows = "shots", base_url = base_url)
    if (nrow(shots) >= .sdhq_shot_cap) {
      notes <- c(notes, sprintf("%s hit the %d shot cap in one call; its oldest shots are missing.", ref, .sdhq_shot_cap))
    }
    go <- .sdhq_meta(shots, "goals_only")
    if (is.list(go) && !is.null(go$matches)) goals_only <- goals_only + as.numeric(go$matches)
    if (nrow(shots)) {
      shots$.season <- if (!is.null(.sdhq_meta(shots, "season"))) .sdhq_meta(shots, "season") else season
      pages[[length(pages) + 1L]] <- shots
    }
  }
  if (goals_only > 0) {
    notes <- c(notes, sprintf("%d club-matches have goals only, with no shot-by-shot data, and are left out.", goals_only))
  }
  for (n in notes) warning(n, call. = FALSE)
  all <- .sdhq_bind(pages)
  if (nrow(all)) all <- all[!duplicated(all[c("game_id", "event_id")[c("game_id", "event_id") %in% names(all)]]), , drop = FALSE]
  body <- .sdhq_pick(all, stats::setNames(.sdhq_shot_cols, .sdhq_shot_cols))
  out <- cbind(data.frame(league = rep(league, nrow(body)),
                          season = if (nrow(all)) all$.season else integer()), body)
  rownames(out) <- NULL
  .sdhq_with_notes(out, notes)
}

#' @describeIn soccer-readers Calls and credits `soccer_read_shots()` will
#'   spend (a club list costs 1 credit).
#' @export
soccer_estimate_shots <- function(league, season, team = NULL, key = Sys.getenv("SPORTSDATAHQ_API_KEY"),
                                  base_url = NULL) {
  league <- .sdhq_need_league(league)
  season <- .sdhq_need_season(season)
  per <- .sdhq_cost("get_shot_map")
  if (!is.null(team)) return(list(calls = 1, credits = per))
  listed <- sdhq_call("soccer", "list_teams", season = season, league = league, key = key, rows = "teams",
                      base_url = base_url)
  n <- nrow(listed)
  list(calls = 1 + n, credits = .sdhq_cost("list_teams") + per * n)
}

.sdhq_elo_frame <- function(league, day, ratings) {
  as_of <- .sdhq_meta(ratings, "as_of")
  map <- c(rank = "rank", team_id = "team_id", team = "abbrev", name = "name", elo = "elo", last_game = "last_game")
  body <- .sdhq_pick(ratings, map)
  n <- nrow(body)
  head <- data.frame(league = rep(league, n),
                     date = rep(if (is.null(day)) as_of %||% NA_character_ else day, n),
                     as_of = rep(as_of %||% NA_character_, n), stringsAsFactors = FALSE)
  cbind(head, body)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

.sdhq_elo_days <- function(start, end, step_days) {
  a <- .sdhq_day(start, "start")
  b <- .sdhq_day(end, "end")
  if (b < a) .sdhq_abort("`end` is before `start`.")
  step <- suppressWarnings(as.integer(step_days))
  if (length(step) != 1L || is.na(step) || step < 1L) .sdhq_abort("`step_days` must be 1 or more.")
  days <- seq(a, b, by = step)
  if (days[length(days)] != b) days <- c(days, b)
  format(days, "%Y-%m-%d")
}

#' @describeIn soccer-readers Our club Elo for one competition as of a date
#'   (default: latest), strongest first, 2 credits. K 20, 60 points of home
#'   advantage, scaled by goal difference, pulled back toward 1500 between
#'   seasons.
#' @param date A date like `"2026-12-01"`, or `NULL` for the latest.
#' @param limit Ratings to return (the tool's maximum is 200, one call covers a
#'   competition).
#' @export
soccer_read_elo <- function(league, date = NULL, limit = .sdhq_elo_limit,
                            key = Sys.getenv("SPORTSDATAHQ_API_KEY"), base_url = NULL) {
  league <- .sdhq_need_league(league)
  day <- if (is.null(date)) NULL else format(.sdhq_day(date, "date"), "%Y-%m-%d")
  r <- sdhq_call("soccer", "get_ratings", league = league, date = day, limit = limit, key = key, rows = "ratings",
                 base_url = base_url)
  out <- .sdhq_elo_frame(league, day, r)
  .sdhq_with_notes(out[.sdhq_elo_columns], .sdhq_meta(r, "method"))
}

#' @describeIn soccer-readers Calls and credits `soccer_read_elo_history()`
#'   will spend (2 credits a sampled date).
#' @param start,end First and last date to sample.
#' @param step_days Days between sampled dates (default 30).
#' @export
soccer_estimate_elo_history <- function(start, end, step_days = 30) {
  n <- length(.sdhq_elo_days(start, end, step_days))
  list(calls = n, credits = .sdhq_cost("get_ratings") * n)
}

#' @describeIn soccer-readers Elo of one club (or every club when `team` is
#'   `NULL`) sampled every `step_days` from `start` to `end`. There is no single
#'   history call: each sampled date is one ratings read, so a long history
#'   needs `max_calls` raised. The check runs before any request. `team` matches
#'   an abbreviation, a name or a team id, ignoring case.
#' @export
soccer_read_elo_history <- function(league, team, start, end, step_days = 30, max_calls = 60,
                                    key = Sys.getenv("SPORTSDATAHQ_API_KEY"), base_url = NULL) {
  league <- .sdhq_need_league(league)
  max_calls <- .sdhq_need_max_calls(max_calls)
  days <- .sdhq_elo_days(start, end, step_days)
  per <- .sdhq_cost("get_ratings")
  if (length(days) > max_calls) {
    .sdhq_abort(sprintf("%d dates is %d calls (%d credits), more than max_calls=%d. Raise `step_days` or `max_calls`.",
                        length(days), length(days), per * length(days), max_calls))
  }
  want <- if (is.null(team)) NULL else tolower(trimws(as.character(team)[1]))
  pages <- list()
  for (day in days) {
    r <- sdhq_call("soccer", "get_ratings", league = league, date = day, limit = .sdhq_elo_limit, key = key,
                   rows = "ratings", base_url = base_url)
    if (!nrow(r)) next
    f <- .sdhq_elo_frame(league, day, r)
    if (!is.null(want)) {
      keep <- tolower(as.character(f$team)) == want | tolower(as.character(f$name)) == want |
        tolower(as.character(f$team_id)) == want
      f <- f[keep %in% TRUE, , drop = FALSE]
    }
    if (nrow(f)) pages[[length(pages) + 1L]] <- f
  }
  out <- if (length(pages)) .sdhq_bind(pages) else .sdhq_elo_frame(league, NULL, data.frame())[0, ]
  notes <- character()
  if (!is.null(want) && !nrow(out)) {
    notes <- sprintf("No rating for %s in %s between %s and %s.", team, league, days[1], days[length(days)])
    warning(notes, call. = FALSE)
  }
  .sdhq_with_notes(out[.sdhq_elo_columns], notes)
}
