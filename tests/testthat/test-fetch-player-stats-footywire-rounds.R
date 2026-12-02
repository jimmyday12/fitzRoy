# Offline tests for round filtering in fetch_player_stats_footywire() (#252).
# The footywire match list, the fitzRoy_data cache and the per-match scraper
# are all mocked, so nothing here touches the network.

match_list_html <- function() {
  xml2::read_html(test_path("fixtures", "footywire-match-list.html"))
}

# Minimal stand-in for the per-match scraper output
fake_match_stats <- function(ids, season = 2024) {
  round_names <- c(
    "11000" = "Round 0", "11001" = "Round 0", "11002" = "Round 1",
    "11003" = "Round 1", "11004" = "Round 2", "11005" = "Qualifying Final",
    "11006" = "Grand Final"
  )
  tibble::tibble(
    Date = as.Date("2024-03-14"),
    Season = season,
    Round = unname(round_names[as.character(ids)]),
    Player = paste("Player", ids),
    Match_id = as.numeric(ids)
  )
}

# Mock the network-facing pieces and record which match ids get scraped
local_footywire_mocks <- function(cache = fake_match_stats(numeric()),
                                  env = parent.frame()) {
  scraped <- new.env()
  scraped$ids <- NULL
  scraped$cache_loads <- 0

  local_mocked_bindings(
    read_html_fitzroy = function(url) match_list_html(),
    load_footywire_stats_cache = function() {
      scraped$cache_loads <- scraped$cache_loads + 1
      cache
    },
    fetch_footywire_stats = function(ids) {
      scraped$ids <- c(scraped$ids, ids)
      fake_match_stats(ids)
    },
    .env = env
  )

  scraped
}

test_that("parse_footywire_match_list() assigns each match to its round", {
  ml <- parse_footywire_match_list(match_list_html(), season = 2024)

  expect_equal(ml$Match_id, c(11000, 11001, 11002, 11003, 11004, 11005, 11006))
  expect_equal(
    ml$Round.Name,
    c(
      "Round 0", "Round 0", "Round 1", "Round 1", "Round 2",
      "Qualifying Final", "Grand Final"
    )
  )
  # Finals continue on from the last home-and-away round (2 here)
  expect_equal(ml$Round, c(0, 0, 1, 1, 2, 3, 6))
  expect_true(all(ml$Season == 2024))
})

test_that("parse_footywire_match_list() returns an empty tibble for an empty page", {
  ml <- parse_footywire_match_list(xml2::read_html("<html><body></body></html>"), 2024)
  expect_s3_class(ml, "tbl_df")
  expect_equal(nrow(ml), 0)
  expect_named(ml, c("Season", "Round.Name", "Round", "Match_id"))
})

test_that("round_number only scrapes matches in that round", {
  scraped <- local_footywire_mocks()

  dat <- fetch_player_stats_footywire(2024, round_number = 1, check_existing = FALSE) %>%
    suppressMessages()

  expect_equal(sort(scraped$ids), c(11002, 11003))
  expect_equal(sort(unique(dat$Match_id)), c(11002, 11003))
  expect_true(all(dat$Round == "Round 1"))
  expect_equal(scraped$cache_loads, 0)
})

test_that("round_number accepts round 0, several rounds and round names", {
  scraped <- local_footywire_mocks()

  dat0 <- fetch_player_stats_footywire(2024, round_number = 0, check_existing = FALSE) %>%
    suppressMessages()
  expect_equal(sort(unique(dat0$Match_id)), c(11000, 11001))

  dat12 <- fetch_player_stats_footywire(2024, round_number = 1:2, check_existing = FALSE) %>%
    suppressMessages()
  expect_equal(sort(unique(dat12$Match_id)), c(11002, 11003, 11004))

  gf_num <- fetch_player_stats_footywire(2024, round_number = 6, check_existing = FALSE) %>%
    suppressMessages()
  gf_name <- fetch_player_stats_footywire(2024, round_number = "grand final", check_existing = FALSE) %>%
    suppressMessages()
  expect_equal(gf_num$Match_id, 11006)
  expect_equal(gf_name, gf_num)
})

test_that("check_existing = TRUE uses the cache and only scrapes missing matches in the round", {
  # Cache has one of the two Round 1 matches plus matches from other rounds
  cache <- fake_match_stats(c(11000, 11001, 11002, 11004))
  scraped <- local_footywire_mocks(cache = cache)

  dat <- fetch_player_stats_footywire(2024, round_number = 1, check_existing = TRUE) %>%
    suppressMessages()

  expect_equal(scraped$cache_loads, 1)
  expect_equal(scraped$ids, 11003)
  expect_equal(sort(unique(dat$Match_id)), c(11002, 11003))
  expect_true(all(dat$Round == "Round 1"))
})

test_that("check_existing = TRUE returns the cache without scraping when the round is complete", {
  cache <- fake_match_stats(c(11000, 11001, 11002, 11003, 11004))
  scraped <- local_footywire_mocks(cache = cache)

  expect_message(
    dat <- fetch_player_stats_footywire(2024, round_number = 0, check_existing = TRUE),
    "No new matches found"
  )

  expect_null(scraped$ids)
  expect_equal(sort(unique(dat$Match_id)), c(11000, 11001))
})

test_that("round_number = NULL still returns the whole season", {
  scraped <- local_footywire_mocks()

  dat <- fetch_player_stats_footywire(2024, check_existing = FALSE) %>%
    suppressMessages()

  expect_equal(sort(scraped$ids), 11000:11006)
  expect_equal(sort(unique(dat$Match_id)), 11000:11006)
})

test_that("a round with no completed matches warns and scrapes nothing", {
  scraped <- local_footywire_mocks()

  expect_warning(
    dat <- suppressMessages(
      fetch_player_stats_footywire(2024, round_number = 20, check_existing = TRUE)
    ),
    "No completed matches found"
  )

  expect_equal(nrow(dat), 0)
  expect_null(scraped$ids)
  expect_equal(scraped$cache_loads, 0)
})

test_that("fetch_player_stats() passes round_number through to footywire", {
  scraped <- local_footywire_mocks()

  dat <- fetch_player_stats(2024, round_number = 2, source = "footywire", check_existing = FALSE) %>%
    suppressMessages()

  expect_equal(scraped$ids, 11004)
  expect_equal(unique(dat$Match_id), 11004)
})

test_that("invalid round_number types error clearly", {
  local_footywire_mocks()

  expect_error(
    suppressMessages(
      fetch_player_stats_footywire(2024, round_number = TRUE, check_existing = FALSE)
    ),
    "round_number"
  )
})
