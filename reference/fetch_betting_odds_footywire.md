# Fetch AFL match betting odds from https://www.footywire.com

`fetch_betting_odds_footywire` returns a data frame containing betting
odds and basic match info for Men's AFL matches.

## Usage

``` r
fetch_betting_odds_footywire(
  start_season = "2010",
  end_season = lubridate::year(Sys.Date())
)
```

## Arguments

- start_season:

  First season to return, in yyyy format. Earliest season with data
  available is 2010.

- end_season:

  Last season to return, in yyyy format. The last season with data
  available is 2020 (see Data availability).

## Value

Returns a data frame containing betting odds and basic match info, or
`NULL` if none of the requested seasons have data.

## Details

The data frame contains the home and away team as well as venue.

## Data availability

Footywire stopped publishing betting odds after the 2020 season, so data
is only available for the 2010 to 2020 seasons. Requesting a later
season returns no data for it and gives a warning saying so
([\#157](https://github.com/jimmyday12/fitzRoy/issues/157)).

## Examples

``` r
if (FALSE) { # \dontrun{
fetch_betting_odds_footywire(2012, 2018)
} # }
```
