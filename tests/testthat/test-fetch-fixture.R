test_that("fetch_fixture_afl works for various inputs", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  expect_s3_class(fetch_fixture_afl(), "tbl")

  # change year
  expect_s3_class(fetch_fixture_afl(2020), "tbl")
  expect_s3_class(fetch_fixture_afl(2018), "tbl")
  fetch_fixture_afl(2000) %>%
    expect_warning() %>%
    suppressWarnings()


  # change round number
  expect_s3_class(fetch_fixture_afl(2020, round_number = 1), "tbl")
  expect_s3_class(fetch_fixture_afl(2020, round_number = 2), "tbl")
  expect_s3_class(fetch_fixture_afl(2020, round_number = 50), "tbl")

  # change comp
  expect_s3_class(fetch_fixture_afl(2020, round_number = 1, comp = "AFLW"), "tbl")
  expect_error(fetch_fixture_afl(2020, round_number = 1, comp = "test"))
})

test_that("fetch_fixture_footywire works for various inputs", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # TODO fix warnings

    # test normal function
    expect_s3_class(fetch_fixture_footywire(), "tbl")

    # change year
    expect_s3_class(fetch_fixture_footywire(2020), "tbl")
    expect_s3_class(fetch_fixture_footywire(2018), "tbl")

    # change round number
    expect_s3_class(fetch_fixture_footywire(2020, round_number = 1), "tbl")
    expect_s3_class(fetch_fixture_footywire(2020, round_number = 2), "tbl")
    expect_s3_class(df <- fetch_fixture_footywire(2020, round_number = 50), "tbl")
    expect_equal(nrow(df), 0)
  })
})

test_that("fetch_fixture_squiggle returns data frame with required variables", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  network_resilient(
    {
      yr <- Sys.Date() %>%
        format("%Y") %>%
        as.numeric()

      expect_s3_class(fetch_fixture_squiggle(), "tbl")

      # change year
      expect_s3_class(fetch_fixture_squiggle(yr - 2, 1), "tbl")
      expect_equal(nrow(fetch_fixture_squiggle(yr + 2, 1)), 0)

      # change round number
      expect_s3_class(fetch_fixture_squiggle(yr - 1, 10), "tbl")
      expect_s3_class(fetch_fixture_squiggle(yr - 1, 20), "tbl")
      expect_s3_class(fetch_fixture_squiggle(yr - 1), "tbl")
    },
    source = "squiggle"
  )
})


test_that("fetch_fixture works", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # Test each source works
    expect_s3_class(fetch_fixture(2020, round_number = 1, source = "AFL", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_fixture(2020, round_number = 1, source = "footywire", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_fixture(2020, round_number = 1, source = "squiggle", comp = "AFLM"), "tbl")

    # non working sources
    expect_warning(fetch_fixture(2020, round_number = 1, source = "fryzigg", comp = "AFLM"))
    expect_warning(fetch_fixture(2020, round_number = 1, source = "afltables", comp = "AFLM"))

    # Test that AFLW works
    expect_s3_class(fetch_fixture(2020, round_number = 1, source = "AFL", comp = "AFLW"), "tbl")
    expect_error(fetch_player_stats(2020, round_number = 1, source = "squiggle", comp = "AFLW"))
    expect_error(fetch_player_stats(2020, round_number = 1, source = "footywire", comp = "AFLW"))
  })
})


## Defunct functions ----------------------------------------------------------
test_that("get_fixture() is defunct", {
  expect_error(get_fixture(2012), class = "defunctError")
  expect_error(get_fixture(2019, TRUE), class = "defunctError")
  expect_error(get_fixture("a"), class = "defunctError")
})

# The regression tests below used to run through get_fixture(), which only
# forwarded to fetch_fixture(source = "footywire").
test_that("footywire fixture filters out unplayed matches", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # On footywire.com.au/afl/footy/ft_match_list, the 2015 season has two
    # matches marked MATCH CANCELLED along with multiple byes that result in
    # NA dates if not filtered out
    fixture_df <- fetch_fixture(2015, source = "footywire")
    expect_equal(sum(is.na(fixture_df$Date)), 0)
  })
})

test_that("2020 season round numbers are correct through round 13", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # We filter for matches through round 12, because we don't want
    # unknown, future data changes to break tests
    fixture <- fetch_fixture(2020, source = "footywire") %>%
      dplyr::filter(.data$Round <= 13)

    n_duplicate_home_teams <- fixture %>%
      dplyr::group_by(Season, Round, Home.Team) %>%
      dplyr::filter(dplyr::n() > 1) %>%
      nrow()

    n_duplicate_away_teams <- fixture %>%
      dplyr::group_by(Season, Round, Home.Team) %>%
      dplyr::filter(dplyr::n() > 1) %>%
      nrow()

    expect_equal(n_duplicate_home_teams, n_duplicate_away_teams)
  })
})

test_that("round numbers don't increment across bye weeks without matches", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    calculate_max_round_lag <- function(rounds) {
      rounds %>%
        unique() %>%
        (function(round) {
          round - dplyr::lag(round, default = 0)
        }) %>%
        max()
    }

    fixture_rounds <- fetch_fixture(2019, source = "footywire")$Round
    expect_equal(calculate_max_round_lag(fixture_rounds), 1)
  })
})

test_that("fetch_fixture works for non-AFL leagues", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # Test each source works
  expect_s3_class(fetch_fixture(2022, round_number = 1, source = "AFL", comp = "WAFL"), "tbl")
  expect_s3_class(fetch_fixture(2022, round_number = 1, source = "AFL", comp = "VFL"), "tbl")
  expect_s3_class(fetch_fixture(2022, round_number = 1, source = "AFL", comp = "VFLW"), "tbl")
  expect_s3_class(fetch_fixture(2022, round_number = 1, source = "AFL", comp = "U18B"), "tbl")
  expect_s3_class(fetch_fixture(2019, round_number = 1, source = "AFL", comp = "U18G"), "tbl")

  # Check for warnings thrown
  fetch_fixture(2022, round_number = 1, source = "AFL", comp = "U18G") %>%
    expect_warning() %>%
    suppressWarnings()
})

test_that("get_afl_fixture() is defunct", {
  expect_error(get_afl_fixture(2020), class = "defunctError")
})
