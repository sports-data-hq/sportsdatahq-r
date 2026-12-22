# sportsdatahq

R client for the [SportsDataHQ](https://sportsdatahq.com) sports data web services: NBA, NFL, NHL, MLB, soccer, tennis, golf, MMA and cricket. Schedules, results, box scores, play-by-play, standings, ratings and betting lines, returned as data frames.

One function per tool (216 in all), generated from the services' OpenAPI specs. Every call uses your own API key and credits; the package ships no data.

## Install

Once the package is on CRAN:

```r
install.packages("sportsdatahq")
```

Until then, install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("sports-data-hq/sportsdatahq-r")
```

Get a free key at <https://app.sportsdatahq.com/signup>. Free accounts receive credits every month. Keep the key out of your scripts: put `SPORTSDATAHQ_API_KEY=...` in `~/.Renviron`, or set it for the session:

```r
Sys.setenv(SPORTSDATAHQ_API_KEY = "your-key")
```

A key that starts with `sk_sdhq_` works for every sport. A key from one sport's own site works for that sport.

## Example

```r
library(sportsdatahq)

# NBA standings, 2 credits
standings <- nba_get_standings(season = 2025)
head(standings[, c("abbrev", "wins", "losses")])

# Any tool by name, here NHL standings
sdhq_call("nhl", "get_standings", season = 2026)

# What the last call cost and what is left
sdhq_credits()
#> $used
#> [1] 2
#> $remaining
#> [1] 498

# A whole season of games, capped at 10 requests
games <- sdhq_load_season("nba", "games", season = 2025, max_calls = 10)
```

Responses that hold rows come back as data frames, with nested fields flattened into columns (`home.score`). Anything else comes back as a list. Wrappers are named `<sport>_<tool>`: `nba_get_odds()`, `nhl_get_plays()`, `soccer_list_teams()`, `tennis_get_rankings()`. Required arguments come first; every other filter defaults to `NULL` and is left out of the request.

See `vignette("getting-started")` for more.

## Soccer tables

`soccer_read_schedule()`, `soccer_read_team_season_stats()`, `soccer_read_shots()`, `soccer_read_elo()` and `soccer_read_elo_history()` return one tidy data frame per question, with fixed column names and the credits stated up front. League first, season second.

```r
sched <- soccer_read_schedule("laliga", 2025)            # one row per match, 2 credits a page
team  <- soccer_read_team_season_stats("laliga", 2025)   # per-match averages for and against, 5 credits
shots <- soccer_read_shots("laliga", 2025, team = "BAR") # one row per located shot, 10 credits a club
elo   <- soccer_read_elo("laliga", "2026-12-01")         # club Elo on a date, 2 credits
```

Reads that can run up a bill stop before the first request when they pass `max_calls`; `soccer_estimate_shots()` and `soccer_estimate_elo_history()` price them first. Not covered: player-season tables (passing, carries, pressures), and odds (use `soccer_get_odds()` directly). xG is our own location model. See `?"soccer-readers"`.

## Credit costs

Each tool has a fixed price per call. List them with `sdhq_tools()`, for example `sdhq_tools("nfl")`.

| Credits | What it buys |
|---|---|
| 1 | Team lists, player and event search, tournament lists |
| 2 | Schedules, standings, ratings, injuries, rankings, one game's results |
| 3 to 5 | One game, player or fighter in full, leaders, team stats, head to head |
| 10 | Play-by-play, shots, pitches, odds and prop lines by sportsbook |
| 25 | Full line-movement history and prop backtests (NFL, NBA, NHL, soccer) |

`sdhq_load_season()` pays the tool's price for every page it loads and tells you the worst case before it starts.

## Errors

Failed calls raise errors you can catch by class: `sdhq_auth_error` (missing or invalid key), `sdhq_credits_error` (out of credits), `sdhq_rate_limit_error`, and `sdhq_error` for the rest. Rate limited and temporarily unavailable responses are retried up to three times first.

## Development

The wrappers in `R/wrappers-*.R` and `R/registry.R` are generated. After the specs in `packages/python/specs/` change, run from the repository root:

```sh
python3 packages/r/generate.py
Rscript -e 'roxygen2::roxygenise("packages/r/sportsdatahq")'
```

## Data and rights

The data may be used to build your own analysis and products, but not redistributed as a raw feed. See <https://app.sportsdatahq.com/terms>. SportsDataHQ is independent and not affiliated with any league.

## License

MIT, see `LICENSE`.
