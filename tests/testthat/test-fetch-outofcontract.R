test_that("fetch_outofcontract_footywire returns valid tibble", {
  skip_if_footywire_unreachable()

  footywire_resilient({
  
    yr <- Sys.Date() %>%
      format("%Y") %>%
      as.numeric()
  
    data <- fetch_outofcontract_footywire(year = yr+1)
  
    expect_s3_class(data, "tbl_df")
    expect_true(all(c("Player", "Years_Service", "Status", "Club") %in% colnames(data)))
    expect_gt(nrow(data), 0)
  })
})

test_that("fetch_outofcontract works with footywire for multiple years", {
  skip_if_footywire_unreachable()

  footywire_resilient({
  
    yr <- Sys.Date() %>%
      format("%Y") %>%
      as.numeric()
  
    for (yr in c(yr, yr+1)) {
      data <- fetch_outofcontract(year = yr, source = "footywire")
      expect_s3_class(data, "tbl_df")
      expect_true(all(c("Player", "Years_Service", "Status", "Club") %in% colnames(data)))
      expect_gt(nrow(data), 0)
    }
  })
})

test_that("fetch_outofcontract errors on unsupported source", {
  skip_if_footywire_unreachable()

  footywire_resilient({
  
    yr <- Sys.Date() %>%
      format("%Y") %>%
      as.numeric()
  
    expect_error(
      fetch_outofcontract(year = yr, source = "unknownsource"),
      regexp = "Source 'unknownsource' is not supported"
    )
  })
})

test_that("fetch_outofcontract errors on unsupported year", {
  # Years before 2025 are rejected before any request is made, so this needs
  # no network. (It used to pass `current year - 1`, which is a supported year,
  # so it only "passed" when the footywire request itself happened to fail.)
  expect_error(
    fetch_outofcontract(year = 2024, source = "footywire"),
    regexp = "Only years 2025 and onwards are supported"
  )
})

test_that("fetch_outofcontract defaults to the current year", {
  current_year <- as.numeric(format(Sys.Date(), "%Y"))
  expect_equal(eval(formals(fetch_outofcontract)$year), current_year)
  expect_equal(eval(formals(fetch_outofcontract_footywire)$year), current_year)
})
