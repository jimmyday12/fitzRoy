# Determine the most recent season that has afltables results.
#
# This *must not* run at file load time - top-level code in a test file runs
# before any `skip_on_cran()`/`skip_if_offline()` inside a `test_that()` block,
# so a network call here errors out the whole file on CRAN's check machines
# (which have no internet access) regardless of the skips below. Instead it is
# called lazily from inside each test that needs it, after the skips, and the
# result is cached for the remainder of the file's run.
.seas_cache <- NULL

latest_afltables_season <- function() {
  if (!is.null(.seas_cache)) {
    return(.seas_cache)
  }

  current_year <- as.numeric(format(Sys.Date(), "%Y"))

  x <- tryCatch(
    fetch_results_afltables(current_year),
    error = function(e) {
      testthat::skip(paste0("afltables results unavailable: ", conditionMessage(e)))
    }
  )

  seas <- if (nrow(x) == 0) current_year - 1 else current_year
  .seas_cache <<- seas
  seas
}


test_that("fetch_player_stats_afltables works for various inputs", {
  skip_if_afltables_unreachable()

  afltables_resilient({
    seas <- latest_afltables_season()

    # test normal function
    dat <- fetch_player_stats_afltables(seas)
    expect_s3_class(dat, "tbl")
    expect_lte(min(dat$Season), Sys.Date() %>% format("%Y") %>% as.numeric())
    expect_gte(max(dat$Season), Sys.Date() %>% format("%Y") %>% as.numeric() - 1)

    # change year
    dat_round1 <- fetch_player_stats_afltables(season = 2020, round_number = 1)
    expect_s3_class(dat_round1, "tbl")
    expect_equal(max(dat_round1$Season), 2020)
    expect_equal(min(dat_round1$Season), 2020)

    # change round number - doesn't do anything
    dat_round2 <- fetch_player_stats_afltables(season = 2020, round_number = 2)
    expect_equal(dat_round1, dat_round2)

    # Test Brownlow using previous season to ensure votes exist
    previous_season <- seas - 1
    previous_data <- fetch_player_stats_afltables(season = previous_season)
    # Remove finals games as no Brownlow Votes for finals
    previous_data <- previous_data %>%
      dplyr::filter(!stringr::str_detect(Round, "F"))
    expect_equal(sum(is.na(previous_data$Brownlow.Votes)), 0)

    # Test debutants aren't getting ID of 0
    zero_id <- dat %>% dplyr::filter(ID == 0)
    expect_equal(nrow(zero_id), 0)
  })
})

test_that("fetch_player_stats_footywire works for various inputs", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # test normal function
    dat <- fetch_player_stats_footywire()
    expect_s3_class(dat, "tbl")
    if (nrow(dat) > 0){
      expect_gte(min(dat$Season), Sys.Date() %>% format("%Y") %>% as.numeric() - 1)
      expect_gte(max(dat$Season), Sys.Date() %>% format("%Y") %>% as.numeric() - 1)
    }
  
    # change year
    dat_round1 <- fetch_player_stats_footywire(season = 2020, round_number = 1)
    expect_s3_class(dat_round1, "tbl")
    expect_equal(max(dat_round1$Season), 2020)
    expect_equal(min(dat_round1$Season), 2020)

    # round number filters to that round only (#252)
    expect_equal(unique(dat_round1$Round), "Round 1")
    expect_equal(dplyr::n_distinct(dat_round1$Match_id), 9)
    dat_round2 <- fetch_player_stats_footywire(season = 2020, round_number = 2)
    expect_equal(unique(dat_round2$Round), "Round 2")
    expect_length(intersect(dat_round1$Match_id, dat_round2$Match_id), 0)

    # certain games are correct - relates to bug in original data scrape
    gf <- fetch_player_stats_footywire(season = 2020) %>%
      dplyr::filter(Round == "Grand Final")
    expect_equal(nrow(gf), 44)

    # specific bug on a game with unused sub
    expect_s3_class(fetch_footywire_stats(10808), "tbl")
  })
})

test_that("fetch_player_stats_fryzigg works for various inputs", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # # test normal function
  # dat <- fetch_player_stats_fryzigg()
  # expect_s3_class(dat, "tbl")
  # 
  # # change year
  # dat_round1 <- fetch_player_stats_fryzigg(season = 2019, round_number = 1)
  # expect_s3_class(dat_round1, "tbl")
  # expect_equal(min(dat_round1$match_date), "2019-03-21")
  # expect_equal(max(dat_round1$match_date), "2019-09-28")
  # 
  # # change comp
  # expect_s3_class(fetch_player_stats_fryzigg(season = 2019, round_number = 1, comp = "AFLW"), "tbl")
  # 
  # 
  # # change round number - doesn't do anything
  # dat_round2 <- fetch_player_stats_fryzigg(season = 2019, round_number = 2)
  # expect_equal(dat_round1, dat_round2)
})


test_that("fetch_player_stats works", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    # Test each source works
    expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "AFL", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "afltables", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "footywire", comp = "AFLM"), "tbl")
    #expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "fryzigg", comp = "AFLM"), "tbl")

    # non working sources
    expect_warning(fetch_player_stats(2020, round_number = 1, source = "squiggle", comp = "AFLM"))

    # Test that AFLW works
    expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "AFL", comp = "AFLW"), "tbl")
    #expect_s3_class(fetch_player_stats(2020, round_number = 1, source = "fryzigg", comp = "AFLW"), "tbl")

    expect_error(fetch_player_stats(2020, round_number = 1, source = "afltables", comp = "AFLW"))
    expect_error(fetch_player_stats(2020, round_number = 1, source = "afltables", comp = "AFLW"))
    expect_error(fetch_player_stats(2020, round_number = 1, source = "footywire", comp = "AFLW"))
  })
})


test_that("fetch_player_stats_afltables returns expected column names and types", {
  skip_if_afltables_unreachable()

  afltables_resilient({
    dat <- fetch_player_stats_afltables(season = 2020)
    col_names <- names(dat)
    col_classes <- vapply(dat, function(x) class(x)[[1L]], character(1L))

    expect_snapshot(col_names)
    expect_snapshot(col_classes)
  })
})

test_that("fetch_player_stats_footywire returns expected column names and types", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    dat <- fetch_player_stats_footywire(season = 2020)
    col_names <- names(dat)
    col_classes <- vapply(dat, function(x) class(x)[[1L]], character(1L))

    expect_snapshot(col_names)
    expect_snapshot(col_classes)
  })
})

test_that("fetch_player_stats works for non-AFL leagues", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # Test each source works
  expect_s3_class(fetch_player_stats(2022, round_number = 1, source = "AFL", comp = "WAFL"), "tbl")
  expect_s3_class(fetch_player_stats(2022, round_number = 1, source = "AFL", comp = "VFL"), "tbl")
  expect_s3_class(fetch_player_stats(2022, round_number = 1, source = "AFL", comp = "VFLW"), "tbl")
  expect_s3_class(fetch_player_stats(2022, round_number = 1, source = "AFL", comp = "U18B"), "tbl")
  expect_s3_class(fetch_player_stats(2019, round_number = 1, source = "AFL", comp = "U18G"), "tbl")

  # Check for warnings thrown
  fetch_player_stats(2022, round_number = 1, source = "AFL", comp = "U18G") %>%
    expect_warning() %>%
    suppressWarnings()
})

test_that("old player stats functions are defunct", {
  expect_error(get_afltables_stats(), class = "defunctError")
  expect_error(get_fryzigg_stats(), class = "defunctError")
  expect_error(get_aflw_player_stats(), class = "defunctError")
})
