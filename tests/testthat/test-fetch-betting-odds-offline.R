# Offline tests for fetch_betting_odds_footywire()'s handling of seasons after
# 2020, when footywire stopped publishing betting odds (#157). The page reader
# is mocked, so nothing here touches the network.

# A betting page with a season dropdown but no odds table, like footywire's
# blank post-2020 pages
blank_betting_page <- function(years) {
  options <- paste0("<option>", years, "</option>", collapse = "")
  xml2::read_html(paste0(
    "<html><body><form><select>", options, "</select></form></body></html>"
  ))
}

local_betting_page_mock <- function(dropdown_years, fail_after_2020 = FALSE,
                                    env = parent.frame()) {
  requested <- new.env()
  requested$seasons <- NULL

  local_mocked_bindings(
    fetch_betting_odds_page_footywire = function(season) {
      requested$seasons <- c(requested$seasons, season)
      if (fail_after_2020 && season > 2020) stop("HTTP error 404.")
      blank_betting_page(dropdown_years)
    },
    .env = env
  )

  requested
}

test_that("seasons after 2020 give one clear warning that data stops at 2020", {
  local_betting_page_mock(2010:2020)

  expect_warning(
    res <- fetch_betting_odds_footywire(2021, 2023),
    class = "fitzRoy_betting_odds_unavailable"
  )
  expect_null(res)

  msg <- tryCatch(
    fetch_betting_odds_footywire(2021, 2023),
    warning = function(w) conditionMessage(w)
  )
  expect_match(msg, "2021")
  expect_match(msg, "2023")
  expect_match(msg, "after the 2020 season", fixed = TRUE)
  expect_match(msg, "2010 to 2020", fixed = TRUE)
})

test_that("blank post-2020 pages still listed in the dropdown get the same warning", {
  requested <- local_betting_page_mock(2010:2026)

  expect_warning(
    res <- fetch_betting_odds_footywire(2024, 2025),
    class = "fitzRoy_betting_odds_unavailable"
  )
  expect_null(res)
  # The dropdown page, then each listed season
  expect_equal(requested$seasons, c(2010, 2024, 2025))
})

test_that("a failed read of a post-2020 page is treated as no data", {
  local_betting_page_mock(2010:2026, fail_after_2020 = TRUE)

  expect_warning(
    res <- fetch_betting_odds_footywire(2022, 2022),
    class = "fitzRoy_betting_odds_unavailable"
  )
  expect_null(res)
})

test_that("a range spanning 2020 warns once about the later seasons", {
  local_betting_page_mock(2010:2020)

  warnings <- character()
  withCallingHandlers(
    fetch_betting_odds_footywire(2020, 2022),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  unavailable <- grep("after the 2020 season", warnings, fixed = TRUE, value = TRUE)
  expect_length(unavailable, 1)
  expect_match(unavailable, "2021")
  expect_match(unavailable, "2022")
  # The (mocked) blank 2020 page gets the ordinary "no data" warning instead
  expect_false(grepl("season 2020", unavailable, fixed = TRUE))
  expect_true(any(grepl("Skipping season 2020", warnings, fixed = TRUE)))
})

test_that("invalid seasons error without reaching footywire", {
  requested <- local_betting_page_mock(2010:2020)

  expect_error(fetch_betting_odds_footywire("2018-01-01"), "start_season")
  expect_error(fetch_betting_odds_footywire(2016, "not a year"), "end_season")
  expect_null(requested$seasons)
})
