test_that("scape_afltables_ works", {
  skip_if_afltables_unreachable()

  afltables_resilient({
    url_new <- "https://afltables.com/afl/stats/games/2018/030820180812.html"
    url_old <- "https://afltables.com/afl/stats/games/1897/030618970508.html"
    url_extra_time <- "https://afltables.com/afl/stats/games/2007/041820070914.html"
    expect_type(scrape_afltables_match(url_new), "list")
    expect_type(scrape_afltables_match(url_old), "list")
    expect_type(scrape_afltables_match(url_extra_time), "list")
    expect_error(scrape_afltables_match())
    expect_error(scrape_afltables_match(1))
    expect_error(scrape_afltables_match("a"))
  })
})

test_that("get_afltables_urls works", {
  skip_if_afltables_unreachable()

  afltables_resilient({
    # get_afltables_urls() swallows per-season failures, so an outage gives
    # back an empty vector rather than throwing - treat that as a skip.
    urls_new <- get_afltables_urls("2018-01-01", "2018-06-01")
    skip_if_afltables_empty(urls_new)
    expect_type(urls_new, "character")

    urls_old <- get_afltables_urls("1930-01-01", "1930-12-01")
    skip_if_afltables_empty(urls_old)
    expect_type(urls_old, "character")

    expect_error(get_afltables_urls())
    expect_error(suppresWarnings(get_afltables_urls("a")))
  })
})

test_that("get_afltables_player_ids works", {
  skip_if_afltables_unreachable()

  afltables_resilient({
    max_seas <- Sys.Date() %>%
      format("%Y") %>%
      as.numeric()

    ids <- get_afltables_player_ids(1897:2020)
    skip_if_afltables_empty(ids)
    expect_type(ids, "list")

    expect_type(get_afltables_player_ids(2017), "list")
    expect_type(get_afltables_player_ids(2021), "list")
    expect_error(get_afltables_player_ids())
    expect_error(suppressWarnings(get_afltables_player_ids("a")))
  })
})

# Issue #286: players missing from the cached ID table (debutants since the
# fitzRoy_data scraper last ran, or players whose afltables page was renamed)
# came back with ID = NA. They should be looked up from their own page.
test_that("scrape_afltables_player_id reads the ID from a player page", {
  page <- xml2::read_html(paste0(
    "<html><body><script>var r = [];</script>",
    "<h1>Sam Grlj</h1><script>document.write(r[13290]);</script>",
    "</body></html>"
  ))
  expect_identical(
    scrape_afltables_player_id("https://x/Sam_Grlj.html", read_page = function(u) page),
    13290L
  )

  no_id <- xml2::read_html("<html><body><script>var r = [];</script></body></html>")
  expect_identical(
    scrape_afltables_player_id("https://x/a.html", read_page = function(u) no_id),
    NA_integer_
  )

  expect_identical(
    scrape_afltables_player_id("https://x/a.html", read_page = function(u) stop("404")),
    NA_integer_
  )
})

test_that("fill_missing_afltables_ids fills only missing IDs, once per player", {
  debut_url <- "https://afltables.com/afl/stats/players/S/Sam_Grlj.html"
  renamed_url <- "https://afltables.com/afl/stats/players/C/Charlie_Cameron3.html"
  known_url <- "https://afltables.com/afl/stats/players/D/Dustin_Martin.html"

  df <- tibble::tibble(
    Round = c("1", "2", "3", "2", "3", "2"),
    url = c(known_url, debut_url, debut_url, renamed_url, renamed_url, NA),
    ID = c(11795, NA, NA, NA, NA, NA)
  )

  calls <- character()
  fetcher <- function(u) {
    calls <<- c(calls, u)
    c(
      "https://afltables.com/afl/stats/players/S/Sam_Grlj.html" = 13290L,
      "https://afltables.com/afl/stats/players/C/Charlie_Cameron3.html" = 12277L
    )[[u]]
  }

  out <- fill_missing_afltables_ids(df, id_fetcher = fetcher)

  expect_equal(out$ID, c(11795, 13290, 13290, 12277, 12277, NA))
  # Known IDs aren't re-fetched, and each missing player is fetched once
  expect_setequal(calls, c(debut_url, renamed_url))
  expect_length(calls, 2)
})

test_that("fill_missing_afltables_ids is a no-op when nothing is missing", {
  df <- tibble::tibble(url = "https://x/a.html", ID = 1L)
  fetcher <- function(u) stop("should not be called")
  expect_identical(fill_missing_afltables_ids(df, id_fetcher = fetcher), df)
  expect_identical(fill_missing_afltables_ids(tibble::tibble(ID = NA)), tibble::tibble(ID = NA))
})

test_that("fill_missing_afltables_ids warns about IDs it can't find", {
  df <- tibble::tibble(url = c("https://x/a.html", "https://x/b.html"), ID = c(NA, NA))
  fetcher <- function(u) if (u == "https://x/a.html") 5L else NA_integer_
  expect_warning(
    out <- fill_missing_afltables_ids(df, id_fetcher = fetcher),
    "Could not find an afltables ID"
  )
  expect_equal(out$ID, c(5, NA))
})

test_that("live: a recent debutant's ID can be read from afltables", {
  skip_on_cran()
  skip_if_afltables_unreachable()

  afltables_resilient({
    id <- scrape_afltables_player_id(
      "https://afltables.com/afl/stats/players/C/Charlie_Cameron3.html"
    )
    skip_if(is.na(id), "afltables.com returned no ID")
    expect_identical(id, 12277L)
  })
})
