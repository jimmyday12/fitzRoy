test_that("fetch_player_details works for various inputs", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()
  
  # Overall
  expect_gt(nrow(fetch_player_details(team = "Adelaide")), 0)
  
})

test_that("fetch_player_details_afl works for various inputs", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()
  
  # Overall
  expect_gt(nrow(fetch_player_details(team = "Adelaide")), 0)

  # Team
  expect_s3_class(fetch_player_details_afl(2021, team = "Hawthorn") %>% suppressWarnings(), "tbl")
  expect_s3_class(fetch_player_details_afl(2021) %>% suppressWarnings(), "tbl")

  # Comp
  expect_s3_class(fetch_player_details_afl(2021, team = "Brisbane Lions", comp = "AFLW"), "tbl")

  # Year
  expect_s3_class(fetch_player_details_afl(2019, team = "Adelaide"), "tbl")
  expect_s3_class(fetch_player_details_afl(NULL, team = "GWS"), "tbl")

  # Check wrong arguments
  expect_error(fetch_player_details_afltables(season = 2021, team = "Hawks"))
  expect_error(fetch_player_details_afltables(season = 20))
  expect_error(fetch_player_details_afltables(season = 2020, team = "Hawthorn", comp = "AFLW"))
})



test_that("fetch_player_details_afltables works for various inputs", {
  # Check wrong team. The team is validated before any request is made, so
  # this needs no network and stays outside afltables_resilient(); the regexp
  # makes sure it is the invalid-team error, not a network error, that passes.
  expect_error(
    fetch_player_details_afltables("Hawks"),
    regexp = "not a valid input for afltables teams"
  )

  skip_if_afltables_unreachable()

  afltables_resilient({
    df <- fetch_player_details_afltables("Hawthorn")
    expect_s3_class(df, "tbl")
    expect_gt(nrow(df), 0)
  })
})

test_that("fetch_player_details_footywire works for various inputs", {
  skip_if_footywire_unreachable()

  footywire_resilient({


    # test normal function
    df <- fetch_player_details_footywire("Hawthorn", current = TRUE)
    expect_s3_class(df, "tbl")
    expect_gt(nrow(df), 0)

    # Check old team - not doing because it's so slow
    # expect_s3_class(fetch_player_details_footywire("GWS", current = FALSE), "tbl")

    # Check wrong team
    expect_error(fetch_player_details_footywire("Hawks"))
  })
})




test_that("fetch_player_details works AFLM", {
  skip_if_footywire_unreachable()

  footywire_resilient({

    yr <- Sys.Date() %>%
      format("%Y") %>%
      as.numeric()

    # first check if there is going to be current data
    aflm_res <- suppressWarnings(fetch_results_afl(yr - 1, 1, "AFLM"))
    testthat::skip_if(is.null(aflm_res))

    # Test each source works

    expect_s3_class(fetch_player_details(current = TRUE, team = "Hawthorn", source = "afltables", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_player_details(current = TRUE, team = "Hawthorn", source = "footywire", comp = "AFLM"), "tbl")
    expect_s3_class(fetch_player_details(current = TRUE, team = "Hawthorn", source = "AFL", comp = "AFLM"), "tbl")

    # non working sources
    # expect_warning(fetch_player_details("Hawthorn", source = "AFL", comp = "AFLM"))

    # Test that AFLW works for AFL and fails for others
    expect_s3_class(fetch_player_details(current = TRUE, team = "Geelong", source = "AFL", comp = "AFLW"), "tbl")
    expect_error(fetch_player_details(current = TRUE, team = "Hawthorn", source = "afltables", comp = "AFLW"))
    expect_error(fetch_player_details(current = TRUE, team = "Hawthorn", source = "footywire", comp = "AFLW"))
  })
})

test_that("fetch_player_details works AFLW", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  yr <- Sys.Date() %>%
    format("%Y") %>%
    as.numeric()

  # first check if there is going to be current data
  aflw_res <- suppressWarnings(fetch_results_afl(2023, 1, "AFLW"))
  testthat::skip_if(is.null(aflw_res))


  # Test that AFLW works for AFL and fails for others
  expect_s3_class(fetch_player_details(current = TRUE, team = "Geelong", source = "AFL", comp = "AFLW"), "tbl")
  expect_error(fetch_player_details(current = TRUE, team = "Hawthorn", source = "afltables", comp = "AFLW"))
  expect_error(fetch_player_details(current = TRUE, team = "Hawthorn", source = "footywire", comp = "AFLW"))
})


test_that("fetch_player_details works for non-AFL leagues", {
  testthat::skip_if_offline()
  testthat::skip_on_cran()

  # Test each source works
  expect_s3_class(fetch_player_details_afl(2022, comp = "VFL"), "tbl")
  expect_s3_class(fetch_player_details_afl(2022, team = "Casey Demons", comp = "VFL"), "tbl")
  expect_s3_class(fetch_player_details_afl(2022, comp = "WAFL"), "tbl")
  expect_s3_class(fetch_player_details_afl(2022, comp = "U18B"), "tbl")
  expect_s3_class(fetch_player_details_afl(2019, comp = "U18G"), "tbl")

  # Check for warnings thrown
  fetch_player_details_afl(2022, comp = "U18G") %>%
    expect_warning() %>%
    suppressWarnings()
})

# Offline regression tests for #295. `httr::GET()` is replaced by a fake AFL
# API that knows two teams and the 2012-2014 seasons, each season with its
# own compSeasonId. Every squad has two players whose `id` encodes the
# compSeasonId it was requested with, so a squad fetched with the wrong
# season's id is detectable from the output.
fake_afl_api <- function(env = parent.frame()) {
  season_ids <- c("2012" = 11, "2013" = 22, "2014" = 33)
  squad_requests <- list()

  json_response <- function(url, body) {
    structure(
      list(
        url = url,
        status_code = 200L,
        headers = httr::insensitive(list(`content-type` = "application/json")),
        content = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      ),
      class = "response"
    )
  }

  fake_get <- function(url = NULL, config = list(), ..., handle = NULL) {
    query <- list(...)$query

    if (grepl("/compseasons", url)) {
      # newest first, like the real API
      return(json_response(url, list(compSeasons = data.frame(
        id = c(rev(unname(season_ids)), 99),
        name = c(paste(rev(names(season_ids)), "Toyota AFL Premiership"), "1999 Legacy Season")
      ))))
    }

    if (grepl("/competitions", url)) {
      return(json_response(url, list(competitions = data.frame(
        id = 1, code = "AFL", name = "AFL Premiership"
      ))))
    }

    if (grepl("/teams", url)) {
      return(json_response(url, list(
        meta = list(pagination = list(numPages = 1)),
        teams = data.frame(
          id = c(1, 9),
          abbreviation = c("ADEL", "HAW"),
          name = c("Adelaide Crows", "Hawthorn"),
          teamType = "MEN",
          club = data.frame(
            id = c(101, 109), providerId = c("CD_T10", "CD_T90"),
            name = c("Adelaide", "Hawthorn"), abbreviation = c("ADEL", "HAW"),
            nickname = c("Crows", "Hawks")
          )
        )
      )))
    }

    if (grepl("/squads", url)) {
      team_id <- as.numeric(query$teamId)
      comp_season_id <- as.numeric(query$compSeasonId)
      squad_requests[[length(squad_requests) + 1]] <<- c(
        teamId = team_id, compSeasonId = comp_season_id
      )
      return(json_response(url, list(squad = list(players = data.frame(
        player = data.frame(
          firstName = c("Player", "Player"),
          surname = c("One", "Two"),
          id = comp_season_id * 1000 + team_id * 10 + 1:2
        )
      )))))
    }

    stop("Unexpected request in fake AFL API: ", url)
  }

  testthat::local_mocked_bindings(GET = fake_get, .package = "httr", .env = env)

  list(
    season_ids = season_ids,
    squad_requests = function() do.call(rbind, squad_requests)
  )
}

test_that("fetch_player_details(current = FALSE) fetches each season with its own compSeasonId (#295)", {
  api <- fake_afl_api()

  df <- suppressMessages(
    fetch_player_details(team = NULL, season = 2014, current = FALSE, source = "AFL")
  )

  expect_s3_class(df, "tbl")
  # 3 seasons (2012-2014) x 2 teams x 2 players
  expect_equal(nrow(df), 12)
  expect_setequal(unique(df$season), 2012:2014)
  expect_setequal(unique(df$team), c("Adelaide Crows", "Hawthorn"))

  # every row came from the squad request for its own season's compSeasonId
  expect_equal(df$id %/% 1000, unname(api$season_ids[as.character(df$season)]))

  # one squad request per team per season, nothing more
  requests <- as.data.frame(api$squad_requests())
  expect_equal(nrow(requests), 6)
  expect_setequal(
    paste(requests$teamId, requests$compSeasonId),
    paste(rep(c(1, 9), times = 3), rep(api$season_ids, each = 2))
  )
})

test_that("fetch_player_details_afl(current = FALSE) defaults to 2012 to the latest season and skips missing seasons", {
  api <- fake_afl_api()
  local_mocked_bindings(check_season = function(x = NULL) if (is.null(x)) 2015 else x)

  # the fake API has no 2015 season, so it is skipped with a warning
  suppressWarnings(expect_warning(
    df <- suppressMessages(fetch_player_details_afl(current = FALSE)),
    "No player details data found for season 2015"
  ))

  expect_setequal(unique(df$season), 2012:2014)
  expect_equal(df$id %/% 1000, unname(api$season_ids[as.character(df$season)]))
})

test_that("fetch_player_details_afl(current = TRUE) still fetches a single season", {
  api <- fake_afl_api()

  df <- suppressMessages(fetch_player_details_afl(2013, team = "Hawthorn")) %>%
    suppressWarnings()

  expect_equal(nrow(df), 2)
  expect_equal(unique(df$season), 2013)
  expect_equal(unique(df$id %/% 1000), api$season_ids[["2013"]])
  expect_equal(unname(api$squad_requests()[, "teamId"]), 9)
})
