# Fetch Out of Contract AFL Players

`fetch_outofcontract` returns a list of AFL players out of contract for
a specified year. It currently uses FootyWire as the data source.

## Usage

``` r
fetch_outofcontract(
  year = as.numeric(format(Sys.Date(), "%Y")),
  source = "footywire",
  ...
)
```

## Arguments

- year:

  Numeric. Year to fetch out of contract players (e.g. 2026). Defaults
  to the current year.

- source:

  Data source. Default "footywire".

- ...:

  Additional arguments passed to the source-specific function.

## Value

A tibble with Player, Years_Service, Status, and Club columns.
