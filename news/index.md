# Changelog

## fitzRoy (development version)

### Breaking changes

- The 15 internal functions deprecated in 1.0.0 have advanced from
  [`lifecycle::deprecate_warn()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
  to
  [`lifecycle::deprecate_stop()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
  and now error with a pointer to their replacement instead of warning
  ([\#291](https://github.com/jimmyday12/fitzRoy/issues/291)):
  [`get_match_results()`](https://jimmyday12.github.io/fitzRoy/reference/get_match_results.md),
  [`get_afltables_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_afltables_stats.md),
  [`get_footywire_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_footywire_stats.md),
  [`update_footywire_stats()`](https://jimmyday12.github.io/fitzRoy/reference/update_footywire_stats.md),
  [`get_fixture()`](https://jimmyday12.github.io/fitzRoy/reference/get_fixture.md),
  [`get_footywire_betting_odds()`](https://jimmyday12.github.io/fitzRoy/reference/get_footywire_betting_odds.md),
  [`get_footywire_match_results()`](https://jimmyday12.github.io/fitzRoy/reference/get_footywire_match_results.md),
  [`get_footywire_match_ids()`](https://jimmyday12.github.io/fitzRoy/reference/get_footywire_match_ids.md),
  [`get_fryzigg_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_fryzigg_stats.md),
  [`get_aflw_player_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_player_stats.md),
  [`get_afl_fixture()`](https://jimmyday12.github.io/fitzRoy/reference/get_afl_fixture.md),
  [`return_ladder()`](https://jimmyday12.github.io/fitzRoy/reference/return_ladder.md),
  [`get_squiggle_data()`](https://jimmyday12.github.io/fitzRoy/reference/get_squiggle_data.md),
  [`get_aflw_cookie()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_cookie.md)
  and
  [`get_aflw_match_data()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_match_data.md).
  None are exported, so this only affects code calling them through
  `fitzRoy:::`.
- Removed `get_score_progression_raw()`, which has been defunct
  (`deprecate_stop()`) since 1.0.0.

### Other changes

- [`fetch_player_stats_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  (and `fetch_player_stats(source = "footywire")`) now uses
  `round_number` instead of ignoring it
  ([\#252](https://github.com/jimmyday12/fitzRoy/issues/252)). It reads
  the season’s match list from footywire, keeps only matches in the
  requested round(s) and downloads just those, rather than the whole
  season. `round_number` takes round numbers as footywire shows them
  (“Round 0” is `0`, finals follow on from the last home-and-away
  round), several rounds (e.g. `1:3`) or a round name such as
  `"Grand Final"`. `check_existing = TRUE` still returns matches already
  cached on fitzRoy_data and only scrapes the ones missing from the
  round. A round with no completed matches gives a warning and an empty
  tibble.
- [`fetch_betting_odds_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_betting_odds_footywire.md)
  now gives one clear warning when asked for seasons after 2020,
  explaining that footywire stopped publishing betting odds after the
  2020 season and that data is only available from 2010 to 2020
  ([\#157](https://github.com/jimmyday12/fitzRoy/issues/157)). This
  replaces the per-season “Skipping 2021, because it doesn’t have any
  data” warnings, and requesting only post-2020 seasons no longer
  quietly returns 2020 data. It returns `NULL` when no requested season
  has data (previously `NA` in some cases). The data availability is
  documented in
  [`?fetch_betting_odds_footywire`](https://jimmyday12.github.io/fitzRoy/reference/fetch_betting_odds_footywire.md).
- [`fetch_player_stats_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  no longer returns `ID = NA` for players missing from the cached ID
  table in fitzRoy_data
  ([\#286](https://github.com/jimmyday12/fitzRoy/issues/286)). Those IDs
  are now looked up from the player’s afltables page. This covers
  debutants since the cache was last updated (it froze for most of 2026
  while the weekly fitzRoy_data scraper was failing) and players whose
  afltables page has been renamed (e.g. `Charlie_Cameron.html` became
  `Charlie_Cameron3.html`).
- [`fetch_player_details_afl()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_details.md)
  (and `fetch_player_details(source = "AFL")`) now returns players
  during Sir Doug Nicholls Round
  ([\#261](https://github.com/jimmyday12/fitzRoy/issues/261),
  [\#262](https://github.com/jimmyday12/fitzRoy/issues/262)). For that
  round the AFL API returns Indigenous team names and abbreviations
  (e.g. “Kuwarna”/`KUW` for Adelaide, “Narrm”/`NAR` for Melbourne), so
  looking a team up by its display name or abbreviation matched nothing,
  gave a `no non-missing arguments to min; returning Inf` warning, and
  returned 0 rows. Teams are now resolved against the API’s stable club
  fields (`club.providerId`, `club.name`, `club.nickname`,
  `club.abbreviation`) and the team-name aliases, so “Adelaide”,
  “Adelaide Crows”, “Crows”, “ADEL” and “Kuwarna” all resolve to the
  same team whichever names the API is returning, with or without
  `official_teams = TRUE`. Matching is case-insensitive.
- The internal `find_team_id()` now errors with a message naming the
  team and the valid options when a team cannot be matched, instead of
  returning `Inf`. This was also behind the report in
  [\#295](https://github.com/jimmyday12/fitzRoy/issues/295) that
  `fetch_player_details(team = "Essendon", current = TRUE)` returned 0
  rows.
- `fetch_player_details_afl(comp = "AFLW", team = ...)` now requests the
  AFLW team. Without `official_teams = TRUE` it used the hard-coded AFLM
  team ids, which are different from the AFLW ones, so it returned no
  players.
- Functions that had a hard-coded season as their default now default to
  the current year, so they keep returning current data from 2027 on:
  [`fetch_outofcontract()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_outofcontract.md)
  /
  [`fetch_outofcontract_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_outofcontract_footywire.md)
  (was 2026),
  [`fetch_supercoach_scores()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_supercoach_scores.md)
  /
  [`fetch_fantasy_scores()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_fantasy_scores.md)
  (was 2025) and
  [`fetch_team_stats_vflstats()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_team_stats_vflstats.md)
  (was 2025).
- The Squiggle tests for
  [`fetch_results_squiggle()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_results.md),
  [`fetch_fixture_squiggle()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_fixture.md)
  and
  [`fetch_squiggle_data()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_squiggle_data.md)
  now skip instead of failing when api.squiggle.com.au refuses a CI
  runner’s request (e.g. `HTTP 403 Forbidden`), as the
  [`fetch_ladder_squiggle()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_ladder.md)
  test already did. Assertion failures still fail the build.
- The afltables tests for
  [`fetch_results_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_results.md),
  `fetch_team_stats(source = "afltables")`,
  [`fetch_player_details_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_details.md)
  and
  [`fetch_player_stats_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  now skip instead of failing when afltables.com is unreachable from a
  CI runner (e.g. `Connection timed out`), as the
  [`fetch_ladder_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_ladder.md)
  test already did
  ([\#303](https://github.com/jimmyday12/fitzRoy/issues/303)).
  Previously they were guarded only by `skip_if_offline()`, which checks
  r-project.org rather than afltables.com. Assertion failures still fail
  the build.
- Fixed `fetch_player_details(current = FALSE, source = "AFL")` and
  `fetch_player_details_afl(current = FALSE)`, which errored with
  `` `season` must be size N or 1, not M `` for every call
  ([\#295](https://github.com/jimmyday12/fitzRoy/issues/295)). The
  vector of historical seasons was passed whole to the season-id lookup
  and to each squad request; each season is now looked up and fetched
  with its own `compSeasonId` and the results are bound together.
  Historical data covers every season from 2012 up to and including
  `season` (the latest season when `season` is not supplied), so
  `season = 2014, current = FALSE` returns the 2012-2014 lists. In
  fitzRoy 1.5.0
  [`fetch_player_details()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_details.md)
  had no `season` argument, so a supplied `season` was silently ignored
  and the call returned 2012 to the current year; that remains the
  result when `season` is omitted. A season with no data on AFL.com.au
  is now skipped with a warning rather than failing the whole request.

## fitzRoy 1.8.0

CRAN release: 2026-08-23

- Made the test suite resilient to a data source being briefly
  unreachable
  ([\#292](https://github.com/jimmyday12/fitzRoy/issues/292)).
  `R CMD check` on CI was failing most runs because afltables.com or
  footywire.com timed out from a GitHub runner mid-run, which is a
  network blip rather than a code defect. The footywire-only test
  helpers are now source-agnostic (`tests/testthat/helper-network.R`)
  and applied to the afltables tests too, so a network failure skips the
  affected test instead of failing the build - and the resulting skip
  now names the source that actually failed rather than always blaming
  footywire.
- `get_afltables_urls()` and `get_afltables_player_ids()` now fail
  gracefully when afltables.com cannot be reached, returning an empty
  result / the stored player ids with an informative warning, instead of
  surfacing a confusing `` Must supply `.init` when `.x` is empty `` or
  `subscript out of bounds` error from downstream code.
- `get_afltables_player_ids()` now reports an informative message naming
  the resource when the cached player id file cannot be read, instead of
  readr’s bare “cannot open the connection”.
- [`get_aflw_detailed_data()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_detailed_data.md)
  no longer emits a deprecation warning naming
  [`get_aflw_cookie()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_cookie.md),
  a function callers never invoked and cannot reach through the public
  API. It (and the internal `fetch_match_stats_afl()`) now call
  [`get_afl_cookie()`](https://jimmyday12.github.io/fitzRoy/reference/get_afl_cookie.md)
  directly.
  [`get_aflw_cookie()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_cookie.md)
  remains deprecated and unchanged for anyone calling it themselves
  ([\#291](https://github.com/jimmyday12/fitzRoy/issues/291)).
- Fixed an `R CMD check` ERROR on CRAN’s machines.
  `test-fetch-player-stats.R` called
  [`fetch_results_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_results.md)
  at the top level of the file to work out the current season. Top-level
  test code runs before the `skip_on_cran()` / `skip_if_offline()`
  guards inside the `test_that()` blocks, so this made a network request
  on check machines with no internet access and failed the whole file
  with “cannot open the connection”. The season is now resolved lazily
  from inside the tests, after the skips.
- [`fetch_results_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_results.md)
  now fails gracefully with an informative message naming the resource
  when afltables.com cannot be reached, instead of surfacing readr’s
  bare “cannot open the connection” error.
- [`fetch_player_stats_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  and
  [`fetch_player_stats_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  now read canonical Parquet files from the `fitzroy_data` release
  instead of legacy `.rda` files. This is faster and more reliable.
  Returned data is unchanged.
- Added `nanoparquet` to Imports for lightweight Parquet reading.
- Fixed web-scraping requests being blocked by some sites’ bot
  protection, which was causing spurious connection failures
  (e.g. [`fetch_player_details_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_details.md),
  [`fetch_awards()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_awards.md),
  [`fetch_team_stats()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_team_stats.md)).
  fitzRoy now identifies itself with a descriptive User-Agent instead of
  R’s/curl’s generic default. Override it with
  `options(fitzRoy.user_agent = "your string")` if needed.

## fitzRoy 1.7.0

CRAN release: 2026-03-12

### New Features

- Added a `fetch_outofcontract` function (with
  `fetch_outofcontract_footywire`) to fetch AFL out-of-contract players
  for a given year (2025 onwards), enabling team list analysis and
  end-of-season contract reviews.
- Added a new set of functions to fetch AFL Supercoach and AFL Fantasy
  (Dream Team) scores from Footywire. The main wrapper function
  [`fetch_scores()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_scores.md)
  allows users to specify the scoring system (“supercoach” or
  “dream_team”) along with year and round inputs. This addition includes
  helper functions
  [`fetch_supercoach_scores()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_supercoach_scores.md)
  and
  [`fetch_fantasy_scores()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_fantasy_scores.md),
  which retrieve round-level performance metrics such as player
  rankings, salary, scores, and value.
- Added
  [`fetch_awards()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_awards.md)
  function with support for three AFL awards:
  - `brownlow` (player and team vote tallies from Footywire)
  - `allaustralian` (final team and full squad)
  - `risingstar` (nominations and round-level stats)
- Added a new wrapper function
  [`fetch_team_stats()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_team_stats.md)
  for retrieving team-level statistics from multiple sources.
- Improved code clarity and consistency with better error handling
  (`cli`), safer scoping (`.data$`), and modern `dplyr` syntax.
- Enhanced compatibility with other functions by ensuring consistent
  team naming and structure in outputs.

### Bug Fixes

- Fix duplicates for most recent game in
  [`fetch_player_stats_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  ([\#250](https://github.com/jimmyday12/fitzRoy/issues/250))
- Fix issues for `fetch_player_details` when indigenous names are used
  ([\#262](https://github.com/jimmyday12/fitzRoy/issues/262)),
  ([\#261](https://github.com/jimmyday12/fitzRoy/issues/261))
- Addresses new afl.com.au spelling of *Wallitj Marawar* in
  [`replace_teams()`](https://jimmyday12.github.io/fitzRoy/reference/replace_teams.md)
  ([\#259](https://github.com/jimmyday12/fitzRoy/issues/259))
- Fixed issue with `fetch_player_footywire_stats` not working with new
  season

## fitzRoy 1.6.0

CRAN release: 2024-12-10

### New Features

- New functions to plot match score worms `plot_score_worm` and
  `plot_score_worm_totals`  
- Include date of birth for each player in
  `fetch_player_stats_afltables`

### Bug Fixes

- Fix age for players playing on birthday in
  [`fetch_player_stats_afltables()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_stats.md)
  ([\#240](https://github.com/jimmyday12/fitzRoy/issues/240))
- Remove dupes for players drafted twice in
  [`fetch_player_details_footywire()`](https://jimmyday12.github.io/fitzRoy/reference/fetch_player_details.md)
  ([\#242](https://github.com/jimmyday12/fitzRoy/issues/242))
- Fixed bug where round 25 was returning NA in `fetch_results_afltables`
- Fixed a bug where certain games weren’t getting rescraped
  automatically in `fetch_player_stats_afltables`
  ([\#243](https://github.com/jimmyday12/fitzRoy/issues/243))
- Removed Fryzigg tests that were failing

## fitzRoy 1.5.0

CRAN release: 2024-07-30

### New Features

- Include Extra-Time scores in `fetch_player_stats_afltables` for any
  games that went to extra-time (HQET and AQET)
  ([\#155](https://github.com/jimmyday12/fitzRoy/issues/155))
- Include afltables url, Age, and Career.Games as at that game for each
  player in `fetch_player_stats_afltables`
- Include Coach and Home.Away for each team for each game in
  `fetch_player_stats_afltables`

### Bug Fixes

- Corrected date parsing issues for AFL tables data, ensuring accurate
  date formats.
  ([\#136](https://github.com/jimmyday12/fitzRoy/issues/136))
- Change way of fetching umpire names to avoid occasionally grabbing the
  wrong field from AFL tables
  ([\#170](https://github.com/jimmyday12/fitzRoy/issues/170))
- Fix substitute column - now contains on and off for all available
  games
- Fixes for players with incorrect AFL tables player ids - mainly due to
  player name changes.
- Fixed an issue where `find_season_id` was only returning the last 10
  seasons ([\#225](https://github.com/jimmyday12/fitzRoy/issues/225))
- Updating some deprecated CLI messaging functions
- Updated `replace_venues` to handle different data source naming
  conventions
  ([\#164](https://github.com/jimmyday12/fitzRoy/issues/164))

## fitzRoy 1.4.0

CRAN release: 2024-06-05

### New Features

- Updated the Squiggle API code to be more flexible
- Updated `replace_teams` to handle for indigenous round team names and
  made it more robust to handle random team name variations
  ([\#215](https://github.com/jimmyday12/fitzRoy/issues/215))

### Bug Fixes

- Fixed a bug where `fetch_footywire_stats` was breaking due to an
  ‘unused sub’ in game this year
  ([\#201](https://github.com/jimmyday12/fitzRoy/issues/201))
- Fixed a bug where `fetch_player_details` was failing
- Removed a test for `fetch_lineup` due to the response being unreliable
  depending on the time of year
- Fixed a bug where `fetch_fixture_footywire` wasn’t working for season
  2024 due to Opening round
  ([\#209](https://github.com/jimmyday12/fitzRoy/issues/209))
- Fixed a bug where `fetch_results_footywire` wasn’t working for season
  2024 due to Opening round
  ([\#211](https://github.com/jimmyday12/fitzRoy/issues/211))

## fitzRoy 1.3.0

CRAN release: 2023-03-01

- Fixed a bug where `fetch_footywire_stats` was breaking due to changes
  in the footywire site
- Fixed a bug with new debut players receiving an ID of 0 in
  `fetch_player_stats_afltables`
  ([\#189](https://github.com/jimmyday12/fitzRoy/issues/189))
- Fixed a bug with `fetch_player_stats_afl` where it was throwing an
  error if trying to get AFL stats for a new season. It now returns NULL
  instead of an error
  ([\#190](https://github.com/jimmyday12/fitzRoy/issues/190))
- Fixed a minor bug with the rendering of messages in
  `fetch_player_stats_afl`
  ([\#185](https://github.com/jimmyday12/fitzRoy/issues/185))
- Fixed a range of warnings that were either unhelpful or not being
  adequately captured in unit tests
- Added proper lifecycle deprecation to the old `get_` functions. These
  will be formally removed in the next release

## fitzRoy 1.2.0

CRAN release: 2022-09-29

### Breaking changes

- Fixed a bug in `fetch_player_stats_afltables` where NULL date was
  defaulting to 1897 instead of current season like other `fetch_*`
  functions ([\#175](https://github.com/jimmyday12/fitzRoy/issues/175)).
  This is breaking behaviour to previous versions so will bump the
  version number but it should be an expected change to make the
  argument consistent with others

### Second 2022 AFLW Season is now returned

- Having two seasons from the same year was preventing users from
  accessing the 2nd season. \* This release fixes this issue. Any AFLW
  related function should now return both seasons, which is not ideal
  but the best I can think of without moving towards named seasons
  ([\#184](https://github.com/jimmyday12/fitzRoy/issues/184))

### Non-AFL data

- There are now more competitions that the AFL source can download using
  the `comp` argument such as
  ([\#173](https://github.com/jimmyday12/fitzRoy/issues/173))

### Bug Fixes

- Fixed bug that was preventing Fremantle player details from being
  returned in `fetch_player_details_footwire`
  ([\#169](https://github.com/jimmyday12/fitzRoy/issues/169))

- Fixed bug that was causing an error if a round didn’t have full
  lineups

- Fixed issue in the cached data where some dates were missing,
  depending on when the data was scraped
  ([\#181](https://github.com/jimmyday12/fitzRoy/issues/181))

- Fixed issue where specific players were getting ID’s assigned
  incorrectly. I’ve partially fixed that issue but will only be useful
  for bugs found in 2021 onwards. I’ll have to manually fix older issues
  ([\#168](https://github.com/jimmyday12/fitzRoy/issues/168))

## fitzRoy 1.1.0

CRAN release: 2022-01-10

### New features

- Added new set of functions for fetching player details -
  `fetch_player_details` and associated helper functions
  `fetch_player_details_afl`, `fetch_player_details_footywire` and
  `fetch_player_details_afltables` will return the player details for a
  particular team and season

- Added function `fetch_coaches_votes` to retrieve AFLCA coaches votes
  for any given match [@jlholden26](https://github.com/jlholden26)

- Added function `calculate_coaches_vote_possibilities` to return all
  possible breakdowns of AFLCA coaches votes between two coaches
  [@jlholden26](https://github.com/jlholden26)

### Minor improvements and fixes

- Fixed an a bug in `fetch_fixture_footywire` for older versions of R
  [\#146](https://github.com/jimmyday12/fitzRoy/issues/146)

- Fixed type mismatch in `fetch_player_stats_afltables` and handling
  blank seasons in `fetch_ladder_afl`
  ([\#149](https://github.com/jimmyday12/fitzRoy/issues/149),
  [@cfranklin11](https://github.com/cfranklin11))

- Updated error message in `check_source` which is used in various
  functions [\#147](https://github.com/jimmyday12/fitzRoy/issues/147)

- Fixed issue with `fetch_results_afltabeles` caused by a `readr` update

## fitzRoy 1.0.0

CRAN release: 2021-03-16

### New Features

- Added a new group of `fetch_*` functions to provide a common API to
  various data sources. Each function has common arguments and provides
  consistent behaviour
- `fetch_fixture` and associated helper functions `fetch_fixture_afl`,
  `fetch_fixture_footywire` and `fetch_fixture_squiggle` will return the
  fixture for a particular season and round
- `fetch_results` and associated helper functions `fetch_results_afl`,
  `fetch_results_footywire`, `fetch_results_sqiggle` and
  `fetch_results_afltables` will return the results for a particular
  season and round
- `fetch_ladder` and associated helper functions `fetch_ladder_afl`,
  `fetch_ladder_sqiggle` and `fetch_ladder_afltables` will return the
  ladder for a particular season and round.
- `fetch_player_stats` and associated helper functions
  `fetch_player_stats_footywire`, `fetch_player_stats_afltables` and
  `fetch_player_stats_fryzigg` will return the match stats for a
  particular season and round.
- `fetch_lineup` and associated helper function `fetch_lineup_afl` will
  return the lineup for a particular season and round, including
  upcoming matches if teams have been announced

### Deprecated functions

The following have all been soft deprecated. They will still work but
likely be removed in a future version. \* Deprecated `get_afl_fixture` -
please use `fetch_fixture_afl` \* Deprecated `get_fixture` - use
`fetch_fixture_footywire` \* Deprecated `get_match_results` - use
`fetch_results_afltables` \* Deprecated `get_footywire_match_results` -
use `fetch_results_footywire` \* Deprecated `return_ladder` - use
`fetch_ladder_afltables` \* Deprecated `get_footywire_stats` - use
`fetch_footywire_stats` \* Deprecated `get_fryzigg_stats` - use
`fetch_player_stats_fryzigg` \* Deprecated `get_afltables_stats` - use
`fetch_player_stats_afltables` \* Deprecated `update_footywire_stats` -
use `fetch_player_stats_footywire` \* Deprecated
`get_footywire_betting_odds` - use `fetch_betting_odds_footywire` \*
Deprecated `get_score_progression_raw` - no replacement \* Deprecated
`get_footywire_match_ids` - use `fetch_footywire_match_ids` \*
Deprecated `get_aflw_cookie` - use `get_afl_cookie` \* Deprecated
`get_aflw_match_data` - use `fetch_results_afl` \* Deprecated
`get_aflw_player_stats` - use `fetch_player_stats_fryzigg`

### Minor changes and bug fixes

- Fixed issue with master branch being renamed to main
- Fixed issue with `fetch_betting_odds` not working in new season
- Fixed issue with `fetch_ladder` where it was returning only latest
  season [\#145](https://github.com/jimmyday12/fitzRoy/issues/145)
- Various fixes to data sources have been made on the data repo

## fitzRoy 0.3.3

CRAN release: 2021-01-12

### Breaking changes

- Changed how round numbers are calculated for Footywire data sets (from
  calendar weeks to using round labels in the HTML)
  [@cfranklin11](https://github.com/cfranklin11)

### New features

- Added AFL stats [@fryzigg](https://github.com/Fryzigg)
- Added team colours [@fryzigg](https://github.com/Fryzigg)
- Added AFLW stats [@fryzigg](https://github.com/Fryzigg)
- Added new function `get_footywire_match_results` to return results
  from recent games, in the case where afltables hasn’t updated
- Added new function `get_afl_fixture` to return fixture from afl.com.au
- Added new function `fetch_ladder_afl` to return data function from
  AFL.com.au
- Added new `fetch_ladder` generic function to return ladder data

### Minor improvements and fixes

- Fixed a bug with `get_afl_fixture` that was returning the wrong season
  if season was before 2012
- Removes all instances of `rvest::pluck` in preparation for it being
  depreciated in rvest 1.0.0 [see
  changelog](https://rvest.tidyverse.org/news/index.html),
  [@hadley](https://github.com/hadley)
- Fixed `get_footywire_betting_odds` to handle duplicate date/venue
  combination in the 2020 season without raising error
  ([\#123](https://github.com/jimmyday12/fitzRoy/issues/123),
  [@cfranklin11](https://github.com/cfranklin11))
- Fixed round calculations for `get_fixture` to handle the compressed
  2020 fixture
  ([\#125](https://github.com/jimmyday12/fitzRoy/issues/125),
  [\#128](https://github.com/jimmyday12/fitzRoy/issues/128),
  [\#132](https://github.com/jimmyday12/fitzRoy/issues/132),
  [@cfranklin11](https://github.com/cfranklin11))

## fitzRoy 0.3.2

CRAN release: 2020-05-23

### General changes

- The Updated AFLW API URL has been updated to reflect changes to the
  afl.com.au website. This should now be working for the new season.

### Bug Fixes

- Fixed `get_footywire_betting_odds` to return an empty data frame when
  only future seasons are requested rather than raising an error
  ([\#112](https://github.com/jimmyday12/fitzRoy/issues/112),
  [@cfranklin11](https://github.com/cfranklin11))
- Fixed issue with afltables data that caused issues with home/away team
  in drawn finals matches
  [\#116](https://github.com/jimmyday12/fitzRoy/issues/116)
- Fixed issue with duplicate rows in footywire data
  [\#115](https://github.com/jimmyday12/fitzRoy/issues/115)

## fitzRoy 0.3.1

CRAN release: 2020-01-21

- Updating vignettes to use internal data rather than downloading from
  the internet

## fitzRoy 0.3.0

CRAN release: 2020-01-08

### Breaking changes

- Addition of `replace_venues` - changes venue names for all data
  sources to match AFL Tables
  ([\#15](https://github.com/jimmyday12/fitzRoy/issues/15),
  [@cfranklin11](https://github.com/cfranklin11))

### Bug Fixes

- Updated `womens-stats` vignette to prevent it from running chunks if
  the cookie had failed.
- Fixed incorrect round numbers for fixture and betting data from
  `footywire.com`
  ([\#93](https://github.com/jimmyday12/fitzRoy/issues/93),
  [\#95](https://github.com/jimmyday12/fitzRoy/issues/95),
  [\#102](https://github.com/jimmyday12/fitzRoy/issues/102),
  [\#104](https://github.com/jimmyday12/fitzRoy/issues/104),
  [\#106](https://github.com/jimmyday12/fitzRoy/issues/106),
  [@cfranklin11](https://github.com/cfranklin11))

## fitzRoy 0.2.0

CRAN release: 2019-11-30

This release is in preparation for a CRAN submission. There are some
breaking changes and removal of early functions that are no longer
supported.

### Breaking changes

- Removal of included weather data - deprecated
- Removal of included player data - please use
  [`get_afltables_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_afltables_stats.md)
  or `update_afltables_stats()`
- Removal of included match data - please use
  [`get_match_results()`](https://jimmyday12.github.io/fitzRoy/reference/get_match_results.md)
- Removal of included fixture data - please use
  [`get_fixture()`](https://jimmyday12.github.io/fitzRoy/reference/get_fixture.md)

### New features

- Added `get_footywire_betting_odds` function that returns basic match
  and betting data from www.footywire.com.
  ([\#10](https://github.com/jimmyday12/fitzRoy/issues/10),
  [@cfranklin11](https://github.com/cfranklin11))

### General changes

- Separated out data to be hosted on it’s own repo at
  <https://github.com/jimmyday12/fitzroy_data>
- General tidy up in preparation for CRAN submission

## fitzRoy 0.1.13

- Updated Squiggle API to accept new parameters `ladder`, `standings`
  and `complete`.
  ([\#73](https://github.com/jimmyday12/fitzRoy/issues/73))
- Added parameter to `get_fixture` to allow Date to be formatted the
  same as `get_results`
  ([\#58](https://github.com/jimmyday12/fitzRoy/issues/58))
- Removed duplicate column in `player_data`
  ([\#59](https://github.com/jimmyday12/fitzRoy/issues/59))

## fitzRoy 0.1.12

- Fixed an error with player ID’s for 2019 season where new data was
  breaking an internal function
  ([\#67](https://github.com/jimmyday12/fitzRoy/issues/67))
- Fixed an error where Geelong v Melbourne game wasn’t getting parsed
  properly ([\#68](https://github.com/jimmyday12/fitzRoy/issues/68))
- Fixed an error with data on github not being up to date
  ([\#69](https://github.com/jimmyday12/fitzRoy/issues/69))

## fitzRoy 0.1.11

- Updated
  [`get_aflw_cookie()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_cookie.md)
  to align with change in site API
  ([\#62](https://github.com/jimmyday12/fitzRoy/issues/62))

## fitzRoy 0.1.10

- footywire scrapers no longer fail due to footywire.com updating their
  site ([\#61](https://github.com/jimmyday12/fitzRoy/issues/61))

## fitzRoy 0.1.9

- [`get_fixture()`](https://jimmyday12.github.io/fitzRoy/reference/get_fixture.md)
  now handles inconsistent assignment of Wednesday games and a related
  issue for some Round 1 matches where games were being assigned to the
  wrong round ([\#54](https://github.com/jimmyday12/fitzRoy/issues/54)
- [`get_fixture()`](https://jimmyday12.github.io/fitzRoy/reference/get_fixture.md)
  now handles the cancelled match in round 14, 2015
  ([\#56](https://github.com/jimmyday12/fitzRoy/issues/56),
  [@cfranklin11](https://github.com/cfranklin11))
- [`get_aflw_round_data()`](https://jimmyday12.github.io/fitzRoy/reference/get_aflw_round_data.md)
  now correctly loads data and passes all tests
  ([\#52](https://github.com/jimmyday12/fitzRoy/issues/52)
  [\#53](https://github.com/jimmyday12/fitzRoy/issues/53))
- `get_afltables_stats` no longer includes erroneous warning messages
  [\#44](https://github.com/jimmyday12/fitzRoy/issues/44)
- updated the included `fixture` data to 2019
  [\#50](https://github.com/jimmyday12/fitzRoy/issues/50)
- added [new
  vignette](https://jimmyday12.github.io/fitzRoy/articles/elo-ratings-example.html)
  for doing an ELO model using `fitzRoy`
  [\#43](https://github.com/jimmyday12/fitzRoy/issues/43)
- `get_afltables_stats` now returns one name per player. For players
  where their name changes on afltables.com, we always return the first
  instance of their spelling
  [\#47](https://github.com/jimmyday12/fitzRoy/issues/47)
- `get_afltables_stats` now returns consistent finals names for `round`.
  Full names are abbreviated to be consistent with past data
  [\#45](https://github.com/jimmyday12/fitzRoy/issues/45)

## fitzRoy 0.1.8

- new feature - Woman’s Stats. New set of functions for Woman’s data.
  Read the vignette
  [here](https://jimmyday12.github.io/fitzRoy/articles/womens-stats.html) -
  many thanks to [OscarLane](https://github.com/OscarLane)

## fitzRoy 0.1.7

- fixed bug for dependency of `stringr` package. Now updated to ensure
  version 1.3.1 or greater
  [\#33](https://github.com/jimmyday12/fitzRoy/issues/33)
- fixed bug with round number for finals
  [\#40](https://github.com/jimmyday12/fitzRoy/issues/40)
- added docker support, thanks to Matthew Erbs
  [\#13](https://github.com/jimmyday12/fitzRoy/issues/13)
- fixed bug with
  [`get_afltables_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_afltables_stats.md)
  where it was returning a grouped `tibble`. Thanks to tyluRp
  [\#38](https://github.com/jimmyday12/fitzRoy/issues/38)
- added a basic vignette. Thanks to
  [@Lingtax](https://github.com/Lingtax)

## fitzRoy 0.1.6

- fixed bug data was missing for Adelaide
  [\#27](https://github.com/jimmyday12/fitzRoy/issues/27)
- fixed bug where 2017 elimination final was parsing incorrectly due to
  extra time [\#28](https://github.com/jimmyday12/fitzRoy/issues/28)
- fixed bug where the default `start_date` missed Round 1, 1987
  [\#29](https://github.com/jimmyday12/fitzRoy/issues/29)
- fixed bug where certain games from 2018 that had ‘notes’ were being
  parsed incorrectly
  [\#30](https://github.com/jimmyday12/fitzRoy/issues/30)
- fixed bug where certain games from early 1900 were missing. Thanks to
  [Tony](https://x.com/MatterOfStats)
  [\#31](https://github.com/jimmyday12/fitzRoy/issues/31)
- fixed bug with `get_afltables_player_ids` where it was returning 0 for
  all players [\#34](https://github.com/jimmyday12/fitzRoy/issues/34)
- fixed bug with `get_afltables_player_ids` where it was returning 0 for
  GWS and Bulldogs players
- fixed bug with
  [`get_afltables_stats()`](https://jimmyday12.github.io/fitzRoy/reference/get_afltables_stats.md)
  where it was returning a grouped `tibble`. Thanks to tyluRp
  [\#38](https://github.com/jimmyday12/fitzRoy/issues/38)
- added a basic vignette. Thanks to
  [@Lingtax](https://github.com/Lingtax)

## fitzRoy 0.1.5

- new function `get_afltables_stats` returns a data frame containing
  aflplayer stats for the specified games
  [\#19](https://github.com/jimmyday12/fitzRoy/issues/19)
- new helper function `get_aflplayer_urls` returns the URLs of games
  falling within a date range. Useful to pass to `get_aflplayer_data`
- BREAKING CHANGE: removed `afldata` from the included data to reduce
  package size (in preparation for CRAN submission). Please use
  `update_aflplayer_data` or the helper functions
- fixed bug where `get_fixture` returned wrong teams
  [\#23](https://github.com/jimmyday12/fitzRoy/issues/23)

## fitzRoy 0.1.4

- `update_footywire` now more efficiently searches through missing
  match_ids

## fitzRoy 0.1.3

- Fixed bug where Fixture returned NA due to Bye rounds

## fitzRoy 0.1.2

- Added `get_squggle_data` function to return data from the [Squiggle
  API](https://api.squiggle.com.au)

## fitzRoy 0.1.1

- Added raw scoring profession data
- Added `get_score_procession_raw` function

## fitzRoy 0.1.0.9000

Initial release of FitzRoy package.

- Added historical data for footywire.com
- Added historical data for afltable.com
- Added function to get advanced player stats
- Added function to get fixture data
- Added function to get results data
- Added 2017 weather data

## fitzRoy 0.0.0.9000

- Created package
- Added a `NEWS.md` file to track changes to the package.
