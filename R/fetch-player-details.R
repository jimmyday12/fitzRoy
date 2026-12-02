#' Fetch Player Details
#'
#' @description
#' `fetch_player_details` returns player details such as date of birth, debut
#' and other details. The exact details that are returned will depend on which
#' source is provided.
#'
#' By default the source used will be the official AFL website.
#'
#' [fetch_player_details_afl()], [fetch_player_details_afltables()] and [fetch_player_details_footywire()]
#' can be called directly and return data from the AFL website, AFL Tables and Footywire respectively.
#'
#' The function will typically be used to return the current team lists. For historical data, you can use
#' `current = FALSE`. This will return all historical data for AFL.com and Footywire data.
#' For AFL.com, historical data covers every season from 2012 up to and including `season`
#' (the latest season if `season` is not supplied).
#' AFLTables data will always return historical data.
#'
#' @param team team the player played for in the season for, defaults to NULL which returns all teams
#' @param season Season in YYYY format
#' @param current logical, return the current team list for the current calendar year or all historical data
#' @param comp One of "AFLM" (default) or "AFLW"
#' @param source One of "AFL" (default), "footywire", "afltables"
#' @param player Character vector (optional). Filter by player name (exact/regex/fuzzy via `match`).
#' @param player_id Character or numeric vector (optional). Filter by player ID (if an ID column is present).
#' @param match One of "exact", "regex", or "fuzzy". Controls how `player` is matched. Default "exact".
#' @param ... Optional parameters passed onto various functions depending on source.
#'
#' @return A Tibble with the details of the relevant players.
#' @export
#'
#' @examples
#' \dontrun{
#' # Return data for current Hawthorn players
#' fetch_player_details("Hawthorn")
#' fetch_player_details("Adelaide", current = FALSE, comp = "AFLW")
#' fetch_player_details("GWS", current = TRUE, source = "footywire")
#' }
#'
#' @family fetch player details functions
#' @seealso
#' * [fetch_player_details_afl] for AFL.com data.
#' * [fetch_player_details_footywire] for Footywire data.
#' * [fetch_player_details_afltables] for AFL Tables data.
fetch_player_details <- function(team = NULL,
                                 season = NULL,
                                 current = TRUE,
                                 comp = "AFLM",
                                 source = "AFL",
                                 player = NULL,
                                 player_id = NULL,
                                 match = c("exact","regex","fuzzy"),
                                 official_teams = FALSE,
                                 ...) {
  # checks
  check_comp_source(comp, source)
  match <- match.arg(match)
  
  # messaging
  if (source == "afltables") {
    cli::cli_inform("For the afltables source, details are returned for all seasons. Ignoring `current` argument")
  } else if (current) {
    cli::cli_inform("Returning player details for current season from source `{source}`")
  } else {
    cli::cli_inform("Returning historical player details from source `{source}`")
  }
  
  # fetch
  if (source == "AFL" && (is.null(season) || !current)) {
    # historical data covers 2012 to `season`, so a single call handles it
    dat <- fetch_player_details_afl(team = team, season = season, comp = comp, current = current, official_teams = official_teams)
  } else if (source == "AFL") {
    dat <- purrr::map_dfr(
      season,
      ~ fetch_player_details_afl(team = team, season = .x, current = current, comp = comp, official_teams = official_teams)
    )
  } else if (source == "afltables") {
    dat <- fetch_player_details_afltables(team = team)
  } else if (source == "footywire") {
    dat <- fetch_player_details_footywire(team = team, current = current)
  } else {
    dat <- NULL
  }
  
  if (is.null(dat)) {
    cli::cli_warn('The source "{source}" does not have Player Details data. Please use one of "afltables" and "footywire"')
    return(dat)
  }
  
  # optional filtering by player / player_id
  out <- .filter_players(dat, player = player, player_id = player_id, match = match)
  
  if ((length(player) || length(player_id)) && nrow(out) == 0) {
    cli::cli_inform('No rows matched the supplied player/player_id filter for source "{source}".')
  }
  
  out
}

#' @param season Season in YYYY format
#' @param official_teams Logical, defaults to `FALSE`. With `FALSE`, `team` can be fitzRoy's usual team name or any club name, nickname, abbreviation or Indigenous name the AFL API uses (e.g. "Adelaide", "Crows", "ADEL" or "Kuwarna"), and the returned `team` column uses fitzRoy's standard name (e.g. "Adelaide"). With `TRUE`, `team` is matched the same way but the `team` column keeps the name you gave. Use `fetch_teams_afl()` to see the API's team names. Only used when `source = "AFL"`.
#' @rdname fetch_player_details
#' @export
fetch_player_details_afl <- function(season = NULL, team = NULL, current = TRUE, comp = "AFLM", official_teams = FALSE) {
  # perform some validation
  season <- check_season(season)
  check_comp(comp)

  # `current = FALSE` returns every season from 2012 (the first season with
  # squads on the AFL API) up to and including `season`, which defaults to the
  # latest season. Each season has its own compSeasonId, so look them up and
  # fetch them one at a time (#295).
  if (!current && max(season) >= 2012) {
    season <- 2012:max(season)
  }

  comp_seas_ids <- purrr::map(season, function(yr) {
    id <- find_season_id(yr, comp)

    # If it's not current season, check previous season
    if (is.null(id) && current) id <- find_season_id(yr - 1, comp)

    if (is.null(id)) {
      cli::cli_warn("No player details data found for season {yr} on AFL.com.au for {comp}")
    }
    id
  })

  found <- !purrr::map_lgl(comp_seas_ids, is.null)

  # If still not found, return null
  if (!any(found)) {
    return(NULL)
  }

  season <- season[found]
  comp_seas_ids <- comp_seas_ids[found]

  if (!comp %in% c("AFLM", "AFLW") | official_teams == TRUE) official_teams <- TRUE

  # resolve the team to its AFL API id. Matching uses stable club fields, so it
  # still works when the API returns Indigenous team names (Sir Doug Nicholls
  # Round), and it looks the id up for `comp` (AFLW ids differ from AFLM ones).
  # With `official_teams = FALSE`, `team` can be any name `find_team_id()`
  # recognises, and the returned `team` column uses fitzRoy's standard name for
  # it (e.g. "Crows" and "Kuwarna" both give "Adelaide").
  if (!is.null(team)) {
    api_teams <- fetch_teams_afl(comp)
    if (!official_teams) {
      team_check_afl(team)
    }
    team_ids <- find_team_id(team, comp, api_teams = api_teams)
    team_names <- if (official_teams) team else standard_team_name_afl(team_ids, api_teams)
  } else {
    team_dat <- find_team_id(team, comp = comp)
    team_ids <- team_dat$id
    team_names <- team_dat$name
  }

  df <- purrr::map2_dfr(season, comp_seas_ids, function(yr, id) {
    args <- list(
      teamId = team_ids,
      team = team_names,
      compSeasonId = id
    )
    purrr::pmap_dfr(args, fetch_squad_afl, season = yr)
  })

  df <- df %>%
    dplyr::mutate(data_accessed = Sys.Date())

  return(df)
}

#' @rdname fetch_player_details
#' @export
fetch_player_details_afltables <- function(team = NULL) {
  if (is.null(team)) {
    cli::cli_progress_message("Fetching player details for all teams")

    teams <- c(
      "Adelaide", "Brisbane Lions", "Brisbane Bears",
      "Carlton", "Collingwood", "Essendon", "Fitzroy",
      "Fremantle", "GWS", "Geelong", "Gold Coast",
      "Hawthorn", "Melbourne", "North Melbourne",
      "Port Adelaide", "Richmond", "St Kilda",
      "Sydney", "West Coast", "University",
      "Western Bulldogs"
    )

    details_data <- teams %>%
      purrr::map_dfr(get_player_details_afltables)

    return(details_data)
  } else {
    details_data <- get_player_details_afltables(team)

    return(details_data)
  }
}

#' @rdname fetch_player_details
#' @export
fetch_player_details_footywire <- function(team = NULL, current = TRUE) {
  if (current == TRUE) {
    fetch_player_details_footywire_current(team)
  } else {
    fetch_player_details_footywire_past(team)
  }
}
