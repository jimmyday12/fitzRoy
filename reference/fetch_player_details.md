# Fetch Player Details

`fetch_player_details` returns player details such as date of birth,
debut and other details. The exact details that are returned will depend
on which source is provided.

By default the source used will be the official AFL website.

`fetch_player_details_afl()`, `fetch_player_details_afltables()` and
`fetch_player_details_footywire()` can be called directly and return
data from the AFL website, AFL Tables and Footywire respectively.

The function will typically be used to return the current team lists.
For historical data, you can use `current = FALSE`. This will return all
historical data for AFL.com and Footywire data. For AFL.com, historical
data covers every season from 2012 up to and including `season` (the
latest season if `season` is not supplied). AFLTables data will always
return historical data.

## Usage

``` r
fetch_player_details(
  team = NULL,
  season = NULL,
  current = TRUE,
  comp = "AFLM",
  source = "AFL",
  player = NULL,
  player_id = NULL,
  match = c("exact", "regex", "fuzzy"),
  official_teams = FALSE,
  ...
)

fetch_player_details_afl(
  season = NULL,
  team = NULL,
  current = TRUE,
  comp = "AFLM",
  official_teams = FALSE
)

fetch_player_details_afltables(team = NULL)

fetch_player_details_footywire(team = NULL, current = TRUE)
```

## Arguments

- team:

  team the player played for in the season for, defaults to NULL which
  returns all teams

- season:

  Season in YYYY format

- current:

  logical, return the current team list for the current calendar year or
  all historical data

- comp:

  One of "AFLM" (default) or "AFLW"

- source:

  One of "AFL" (default), "footywire", "afltables"

- player:

  Character vector (optional). Filter by player name (exact/regex/fuzzy
  via `match`).

- player_id:

  Character or numeric vector (optional). Filter by player ID (if an ID
  column is present).

- match:

  One of "exact", "regex", or "fuzzy". Controls how `player` is matched.
  Default "exact".

- official_teams:

  Logical, defaults to `FALSE`. With `FALSE`, `team` can be fitzRoy's
  usual team name or any club name, nickname, abbreviation or Indigenous
  name the AFL API uses (e.g. "Adelaide", "Crows", "ADEL" or "Kuwarna"),
  and the returned `team` column uses fitzRoy's standard name (e.g.
  "Adelaide"). With `TRUE`, `team` is matched the same way but the
  `team` column keeps the name you gave. Use `fetch_teams_afl()` to see
  the API's team names. Only used when `source = "AFL"`.

- ...:

  Optional parameters passed onto various functions depending on source.

## Value

A Tibble with the details of the relevant players.

## See also

- fetch_player_details_afl for AFL.com data.

- fetch_player_details_footywire for Footywire data.

- fetch_player_details_afltables for AFL Tables data.

## Examples

``` r
if (FALSE) { # \dontrun{
# Return data for current Hawthorn players
fetch_player_details("Hawthorn")
fetch_player_details("Adelaide", current = FALSE, comp = "AFLW")
fetch_player_details("GWS", current = TRUE, source = "footywire")
} # }
```
