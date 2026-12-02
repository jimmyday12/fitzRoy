test_that("fetch_lineup_afl works for various inputs", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  expect_s3_class(fetch_lineup_afl(2020, round_number = 1), "tbl")

  # change year
  expect_s3_class(fetch_lineup_afl(2018, round_number = 1), "tbl")
  fetch_lineup_afl(2000, round_number = 1) %>%
    expect_warning() %>%
    suppressWarnings()


  # change round number
  expect_s3_class(fetch_lineup_afl(2020, round_number = 1), "tbl")
  expect_s3_class(fetch_lineup_afl(2020, round_number = 2), "tbl")

  fetch_lineup_afl(2020, round_number = 50) %>%
    expect_warning() %>%
    suppressWarnings()

  # change comp
  expect_s3_class(fetch_lineup_afl(2020, round_number = 1, comp = "AFLW"), "tbl")
  expect_error(fetch_lineup_afl(2020, round_number = 1, comp = "test"))

  # Check future year and round
  # current_year <- as.numeric(substr(Sys.Date(),1,4))
  # fetch_lineup_afl(current_year + 1, round_number = 1, comp = "AFLM") %>%
  #  expect_warning() %>%
  #  suppressWarnings()
  # expect_null(fetch_lineup_afl(current_year, round_number = 23, comp = "AFLM"))
})



test_that("fetch_lineup works", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # Test each source works
  expect_s3_class(fetch_lineup(2020, round_number = 1, source = "AFL", comp = "AFLM"), "tbl")

  # non working sources
  expect_warning(fetch_lineup(2020, round_number = 1, source = "footywire", comp = "AFLM"))
  expect_warning(fetch_lineup(2020, round_number = 1, source = "squiggle", comp = "AFLM"))
  expect_warning(fetch_lineup(2020, round_number = 1, source = "fryzigg", comp = "AFLM"))
  expect_warning(fetch_lineup(2020, round_number = 1, source = "afltables", comp = "AFLM"))

  # Test that AFLW works
  expect_s3_class(fetch_lineup(2020, round_number = 1, source = "AFL", comp = "AFLW"), "tbl")
  expect_error(fetch_lineup(2020, round_number = 1, source = "squiggle", comp = "AFLW"))
  expect_error(fetch_lineup(2020, round_number = 1, source = "footywire", comp = "AFLW"))
  expect_error(fetch_lineup(2020, round_number = 1, source = "fryizgg", comp = "AFLW"))
  expect_error(fetch_lineup(2020, round_number = 1, source = "afltables", comp = "AFLW"))
})


test_that("fetch_lineup works for non-AFL leagues", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # Test each source works
  expect_s3_class(fetch_lineup(2022, round_number = 1, source = "AFL", comp = "WAFL"), "tbl")
  expect_s3_class(fetch_lineup(2022, round_number = 1, source = "AFL", comp = "VFL"), "tbl")
  expect_s3_class(fetch_lineup(2022, round_number = 1, source = "AFL", comp = "VFLW"), "tbl")
  expect_s3_class(fetch_lineup(2022, round_number = 1, source = "AFL", comp = "U18B"), "tbl")
  expect_s3_class(fetch_lineup(2019, round_number = 1, source = "AFL", comp = "U18G"), "tbl")

  # Check for warnings thrown
  fetch_lineup(2022, round_number = 1, source = "AFL", comp = "U18G") %>%
    expect_warning() %>%
    suppressWarnings()
})
