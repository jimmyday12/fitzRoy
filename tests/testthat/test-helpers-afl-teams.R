# Team resolution against the AFL API teams endpoint, with HTTP mocked.
#
# Fixtures (tests/testthat/fixtures):
# - afl-teams-sdn-round-2025.json: the `fetch_teams_afl("AFLM")` output posted in
#   https://github.com/jimmyday12/fitzRoy/issues/261, captured during Sir Doug
#   Nicholls Round 2025, when the API returned Indigenous team names and
#   abbreviations (e.g. "Kuwarna"/KUW for Adelaide, "Narrm"/NAR for Melbourne).
# - afl-teams-2026.json: the AFLM and AFLW teams the API returned outside that
#   round, with the usual names and abbreviations.

fake_afl_response <- function(url, body) {
  structure(
    list(
      url = url,
      status_code = 200L,
      headers = structure(
        list(`content-type` = "application/json"),
        class = c("insensitive", "list")
      ),
      content = charToRaw(enc2utf8(body))
    ),
    class = "response"
  )
}

# Mock httr::GET so that the teams endpoint returns `fixture` and the squads
# endpoint returns a one-player squad whose player id is the requested teamId.
# Records each squad request's teamId in the returned environment.
local_mock_afl_api <- function(fixture, env = parent.frame()) {
  teams_json <- paste(readLines(test_path("fixtures", fixture), warn = FALSE), collapse = "\n")
  calls <- new.env()
  calls$squad_team_ids <- integer(0)

  local_mocked_bindings(
    GET = function(url, ..., query = list()) {
      if (grepl("/teams", url)) {
        return(fake_afl_response(url, teams_json))
      }
      if (grepl("/squads", url)) {
        team_id <- as.integer(query$teamId)
        calls$squad_team_ids <- c(calls$squad_team_ids, team_id)
        squad <- list(squad = list(players = list(list(
          player = list(firstName = "Test", surname = "Player", id = team_id)
        ))))
        return(fake_afl_response(url, jsonlite::toJSON(squad, auto_unbox = TRUE)))
      }
      stop("Unexpected request in test: ", url)
    },
    .package = "httr",
    .env = env
  )
  local_mocked_bindings(
    find_season_id = function(season, comp = "AFLM") 73,
    .env = env
  )

  calls
}

legacy_aflm_teams <- c(
  "Adelaide" = 1, "Brisbane Lions" = 2, "Collingwood" = 3, "Gold Coast" = 4,
  "Carlton" = 5, "North Melbourne" = 6, "Port Adelaide" = 7,
  "Western Bulldogs" = 8, "Hawthorn" = 9, "Geelong" = 10, "St Kilda" = 11,
  "Essendon" = 12, "Sydney" = 13, "Fremantle" = 14, "GWS" = 15,
  "Richmond" = 16, "Melbourne" = 17, "West Coast" = 18
)

test_that("fetch_teams_afl parses the Sir Doug Nicholls Round fixture", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  teams <- fetch_teams_afl("AFLM")
  expect_equal(nrow(teams), 18)
  expect_equal(teams$name[teams$id == 1], "Kuwarna")
  expect_equal(teams$abbreviation[teams$id == 17], "NAR")
  expect_equal(teams$club.providerId[teams$id == 1], "CD_O1")
})

test_that("find_team_id resolves every club during Sir Doug Nicholls Round (#261, #262)", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  for (team in names(legacy_aflm_teams)) {
    expect_no_warning(id <- find_team_id(team, "AFLM"))
    expect_identical(id, unname(legacy_aflm_teams[[team]]), label = team)
  }
})

test_that("find_team_id resolves Indigenous names, club fields and aliases", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  # Indigenous names and abbreviations returned by the API
  expect_equal(find_team_id("Kuwarna"), 1)
  expect_equal(find_team_id("KUW"), 1)
  expect_equal(find_team_id("Narrm"), 17)
  expect_equal(find_team_id("Yartapuulti"), 7)
  expect_equal(find_team_id("Euro-Yroke"), 11)
  expect_equal(find_team_id("Walyalup"), 14)
  expect_equal(find_team_id("Wallitj Marawar"), 18)
  expect_equal(find_team_id("Waalitj Marawar"), 18)

  # Usual abbreviations the API is not currently returning
  expect_equal(find_team_id("ADEL"), 1)
  expect_equal(find_team_id("MELB"), 17)

  # Club name, nickname, provider id, and case-insensitivity
  expect_equal(find_team_id("Adelaide Crows"), 1)
  expect_equal(find_team_id("Demons"), 17)
  expect_equal(find_team_id("CD_O18"), 17)
  expect_equal(find_team_id("west coast eagles"), 18)
  expect_equal(find_team_id("Bombers"), 12)

  # Vector input
  expect_equal(find_team_id(c("Adelaide", "Melbourne")), c(1, 17))
})

test_that("find_team_id errors clearly instead of returning Inf", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  expect_error(find_team_id("Not A Team"), "Could not find an AFL API team")
  expect_error(find_team_id("Not A Team"), "Not A Team")
})

test_that("find_team_id returns all teams when team is NULL", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  teams <- find_team_id(NULL)
  expect_s3_class(teams, "data.frame")
  expect_equal(nrow(teams), 18)
})

test_that("find_team_id uses the comp's own ids outside Sir Doug Nicholls Round", {
  local_mock_afl_api("afl-teams-2026.json")

  for (team in names(legacy_aflm_teams)) {
    expect_identical(find_team_id(team, "AFLM"), unname(legacy_aflm_teams[[team]]), label = team)
  }

  # AFLW teams share the club but have their own team ids
  expect_equal(find_team_id("Adelaide", "AFLW"), 19)
  expect_equal(find_team_id("Geelong", "AFLW"), 26)
  expect_equal(find_team_id("Kuwarna", "AFLW"), 19)
  expect_equal(find_team_id("Essendon", "AFLW"), 118)
  expect_error(find_team_id("Not A Team", "AFLW"), "Could not find an AFL API team")
})

test_that("team_abr_afl2 and find_matching_team handle Indigenous names", {
  local_mock_afl_api("afl-teams-sdn-round-2025.json")

  expect_equal(team_abr_afl2("Adelaide"), "KUW")
  expect_equal(team_abr_afl2("Narrm"), "NAR")
  expect_null(team_abr_afl2("Not A Team"))
  expect_error(team_check_afl2("Not A Team"), "not a valid input")

  teams <- fetch_teams_afl("AFLM")
  expect_equal(find_matching_team("Melbourne", teams), "Narrm")
  expect_equal(find_matching_team("Port Adelaide", teams), "Yartapuulti")
  expect_null(find_matching_team("Not A Team", teams))
})

test_that("fetch_player_details_afl returns players during Sir Doug Nicholls Round (#261, #262)", {
  calls <- local_mock_afl_api("afl-teams-sdn-round-2025.json")

  for (team in c("Adelaide", "Essendon", "Fremantle", "Melbourne", "Port Adelaide", "St Kilda", "West Coast")) {
    res <- suppressWarnings(suppressMessages(fetch_player_details_afl(2025, team = team)))
    expect_gt(nrow(res), 0)
    expect_equal(res$id, unname(legacy_aflm_teams[[team]]), label = team)
    expect_equal(res$team, team)
  }

  res <- suppressMessages(fetch_player_details_afl(2025, team = "Melbourne", official_teams = TRUE))
  expect_equal(res$id, 17)
  res <- suppressMessages(fetch_player_details_afl(2025, team = "Narrm", official_teams = TRUE))
  expect_equal(res$id, 17)

  expect_error(
    suppressMessages(fetch_player_details_afl(2025, team = "Not A Team", official_teams = TRUE)),
    "Could not find an AFL API team"
  )
})

test_that("fetch_player_details(team = 'Essendon', current = TRUE) returns rows (#295)", {
  calls <- local_mock_afl_api("afl-teams-2026.json")

  res <- suppressWarnings(suppressMessages(
    fetch_player_details(team = "Essendon", current = TRUE, source = "AFL")
  ))
  expect_gt(nrow(res), 0)
  expect_equal(calls$squad_team_ids, 12L)
})

test_that("fetch_player_details_afl requests the AFLW team id for AFLW", {
  calls <- local_mock_afl_api("afl-teams-2026.json")

  res <- suppressWarnings(suppressMessages(
    fetch_player_details_afl(2025, team = "Geelong", comp = "AFLW")
  ))
  expect_equal(calls$squad_team_ids, 26L)
})

test_that("fetch_player_details_afl accepts team aliases by default and returns the standard name", {
  calls <- local_mock_afl_api("afl-teams-sdn-round-2025.json")

  aliases <- c("Adelaide", "Adelaide Crows", "Crows", "ADEL", "KUW", "Kuwarna", "adelaide", "CD_O1")
  for (team in aliases) {
    res <- suppressWarnings(suppressMessages(fetch_player_details_afl(2025, team = team)))
    expect_equal(res$id, 1, label = team)
    expect_equal(res$team, "Adelaide", label = team)
  }

  res <- suppressWarnings(suppressMessages(fetch_player_details_afl(2025, team = "Narrm")))
  expect_equal(res$team, "Melbourne")
  res <- suppressWarnings(suppressMessages(fetch_player_details_afl(2025, team = "Giants")))
  expect_equal(res$team, "GWS")

  expect_error(
    suppressWarnings(suppressMessages(fetch_player_details_afl(2025, team = "Not A Team"))),
    "Could not find an AFL API team"
  )
})

test_that("fetch_player_details_afl keeps the given team name with official_teams = TRUE", {
  calls <- local_mock_afl_api("afl-teams-2026.json")

  res <- suppressMessages(fetch_player_details_afl(2025, team = "Crows", official_teams = TRUE))
  expect_equal(res$id, 1)
  expect_equal(res$team, "Crows")
})

test_that("fetch_player_details_afl returns the standard name for AFLW aliases", {
  calls <- local_mock_afl_api("afl-teams-2026.json")

  res <- suppressWarnings(suppressMessages(
    fetch_player_details_afl(2025, team = "Crows", comp = "AFLW")
  ))
  expect_equal(calls$squad_team_ids, 19L)
  expect_equal(res$team, "Adelaide")
})

test_that("fetch_player_details passes official_teams on to fetch_player_details_afl", {
  calls <- local_mock_afl_api("afl-teams-2026.json")

  res <- suppressWarnings(suppressMessages(
    fetch_player_details(team = "Crows", source = "AFL")
  ))
  expect_equal(res$team, "Adelaide")

  res <- suppressMessages(
    fetch_player_details(team = "Crows", source = "AFL", official_teams = TRUE)
  )
  expect_equal(res$team, "Crows")

  # The historical (current = FALSE) path passes it on too
  res <- suppressMessages(
    fetch_player_details(team = "Crows", season = 2013, current = FALSE, source = "AFL", official_teams = TRUE)
  )
  expect_equal(unique(res$team), "Crows")
  expect_equal(unique(res$season), c(2012, 2013))
})

test_that("standard_team_name_afl falls back to the API name for non-AFL clubs", {
  api_teams <- data.frame(
    id = c(1, 88, 999),
    name = c("Kuwarna", "Box Hill Hawks", "Some VFL Team"),
    club.providerId = c("CD_O1", NA, "CD_O999"),
    stringsAsFactors = FALSE
  )
  expect_equal(
    standard_team_name_afl(c(1, 88, 999), api_teams),
    c("Adelaide", "Box Hill Hawks", "Some VFL Team")
  )
  expect_equal(
    standard_team_name_afl(1, api_teams[, c("id", "name")]),
    "Kuwarna"
  )
})
