# Fetch Supercoach Scores

Fetch Supercoach Scores

## Usage

``` r
fetch_supercoach_scores(
  year = as.numeric(format(Sys.Date(), "%Y")),
  rounds = 1:30
)
```

## Arguments

- year:

  Integer. AFL season year. Defaults to the current year.

- rounds:

  Integer vector. Rounds to fetch (default: 1:30).

## Value

A data frame of Supercoach scores.
