#' Fetch Valid Teams from AFL API
#'
#' Returns a dataframe of teams
#'
#' @param comp "AFLM" or "AFLW"
#' @keywords internal
#' @noRd
fetch_teams_afl <- function(comp) {
  team_api <- function(page) {
    api <- "https://aflapi.afl.com.au/afl/v2/teams"

    resp <- httr::GET(
      url = api,
      query = list(
        "pageSize" = "1000",
        page = page
      ),
      fitzroy_ua()
    )

    cont <- parse_resp_afl(resp)
  }

  cont <- team_api(0)

  # check_for_more
  if (cont$meta$pagination$numPages > 1) {
    page_ind <- 0:(cont$meta$pagination$numPages - 1)

    teams <- page_ind %>%
      purrr::map(team_api) %>%
      purrr::map_dfr(purrr::pluck, "teams")
  } else {
    teams <- cont$teams
  }


  df <- teams %>%
    dplyr::select(
      "id", "abbreviation",
      "name", "teamType",
      "club.id", "club.providerId", "club.name", "club.abbreviation", "club.nickname"
    ) %>%
    stats::na.omit()

  type <- dplyr::case_when(
    comp == "AFLM" ~ "MEN",
    comp == "AFLW" ~ "WOMEN",
    comp == "VFL" ~ "VFL_MEN",
    comp == "VFLW" ~ "VFL_WOMEN",
    comp == "U18B" ~ "U18_BOYS",
    comp == "U18G" ~ "U18_GIRLS",
    comp == "WAFL" ~ "WAFL_MEN",
    is.null(comp) ~ "ALL",
    TRUE ~ ""
  )

  if (type == "ALL") {
    return(df)
  }

  df[df$teamType == type, ]
}



#' Find Team ID
#'
#' Returns the AFL API ID for a team in `comp`.
#'
#' `team` is resolved with [match_team_afl()], so it can be the API team name or
#' abbreviation, the club name, abbreviation, nickname or provider ID, or any
#' alias in [create_team_mapping()]. This keeps working when the API swaps team
#' names for Indigenous names during Sir Doug Nicholls Round.
#'
#' @param team AFL team name (or any identifier accepted by `match_team_afl()`).
#'   If `NULL`, the full teams data frame for `comp` is returned.
#' @param comp "AFLM" or "AFLW"
#' @param api_teams Optional data frame from `fetch_teams_afl(comp)`, to avoid
#'   fetching it again when the caller already has it.
#' @keywords internal
#' @noRd
find_team_id <- function(team, comp = "AFLM", api_teams = NULL) {
  check_comp(comp)

  df <- if (is.null(api_teams)) fetch_teams_afl(comp) else api_teams

  if (is.null(team)) {
    return(df)
  }

  vapply(team, function(x) {
    idx <- match_team_afl(x, df)
    if (length(idx) == 0) {
      cli::cli_abort(c(
        "Could not find an AFL API team matching {.val {x}} for the {.val {comp}} comp.",
        "i" = "Valid teams are: {.val {sort(unique(df$club.name))}}.",
        "i" = "Run {.code fitzRoy:::fetch_teams_afl(\"{comp}\")} to see the teams the API returns."
      ))
    }
    as.numeric(min(df$id[idx]))
  }, numeric(1), USE.NAMES = FALSE)
}

#' Stable AFL API club identifiers
#'
#' The AFL API's team `name` and `abbreviation` change during Sir Doug Nicholls
#' Round (e.g. Adelaide becomes "Kuwarna"/"KUW"). The club provider ID does not,
#' and is shared by a club's men's and women's teams. `abbreviation` is the
#' team abbreviation the API uses the rest of the year.
#'
#' @keywords internal
#' @noRd
afl_club_ids <- function() {
  data.frame(
    team = c(
      "Adelaide", "Brisbane Lions", "Carlton", "Collingwood", "Essendon",
      "Fremantle", "Geelong", "Gold Coast", "GWS", "Hawthorn", "Melbourne",
      "North Melbourne", "Port Adelaide", "Richmond", "St Kilda", "Sydney",
      "West Coast", "Western Bulldogs"
    ),
    abbreviation = c(
      "ADEL", "BL", "CARL", "COLL", "ESS", "FRE", "GEEL", "GCFC", "GWS", "HAW",
      "MELB", "NMFC", "PORT", "RICH", "STK", "SYD", "WCE", "WB"
    ),
    providerId = c(
      "CD_O1", "CD_O3", "CD_O5", "CD_O6", "CD_O9", "CD_O10", "CD_O11", "CD_O14",
      "CD_O16", "CD_O17", "CD_O18", "CD_O20", "CD_O24", "CD_O25", "CD_O27",
      "CD_O28", "CD_O30", "CD_O31"
    ),
    stringsAsFactors = FALSE
  )
}

#' Match a team against the AFL API teams data
#'
#' Matching is case-insensitive and tries, in order:
#' 1. the API's team and club fields (`name`, `abbreviation`, `club.name`,
#'    `club.nickname`, `club.abbreviation`, `club.providerId`);
#' 2. the stable club provider ID (see `afl_club_ids()`) of the club the input
#'    names, either directly, by its usual abbreviation (e.g. "ADEL" during Sir
#'    Doug Nicholls Round), or through an alias in [create_team_mapping()];
#' 3. the other aliases of the input in [create_team_mapping()] against the
#'    API's team and club fields.
#'
#' Fields are checked one at a time so an exact team name wins over, say, a
#' nickname that another team shares.
#'
#' @param team A single team name or identifier.
#' @param api_teams Data frame from `fetch_teams_afl()`.
#' @return Integer row indices of `api_teams` that match; `integer(0)` if none.
#' @keywords internal
#' @noRd
match_team_afl <- function(team, api_teams) {
  if (is.null(team) || length(team) != 1 || is.na(team) || nrow(api_teams) == 0) {
    return(integer(0))
  }

  normalise <- function(x) tolower(trimws(as.character(x)))

  fields <- c(
    "name", "abbreviation", "club.name", "club.nickname",
    "club.abbreviation", "club.providerId"
  )
  fields <- fields[fields %in% names(api_teams)]

  match_fields <- function(candidates) {
    candidates <- normalise(candidates)
    for (field in fields) {
      idx <- which(normalise(api_teams[[field]]) %in% candidates)
      if (length(idx) > 0) {
        return(idx)
      }
    }
    integer(0)
  }

  # 1. Direct match on the API's own fields
  idx <- match_fields(team)
  if (length(idx) > 0) {
    return(idx)
  }

  # 2. Input or its aliases -> canonical club -> stable provider ID
  team_mapping <- create_team_mapping()
  key <- names(team_mapping)[normalise(names(team_mapping)) == normalise(team)]
  aliases <- unique(c(team, unlist(team_mapping[key], use.names = FALSE)))

  clubs <- afl_club_ids()
  is_club <- normalise(clubs$team) %in% normalise(aliases) |
    normalise(clubs$abbreviation) %in% normalise(team)
  if (any(is_club) && "club.providerId" %in% names(api_teams)) {
    idx <- which(api_teams$club.providerId %in% clubs$providerId[is_club])
    if (length(idx) > 0) {
      return(idx)
    }
  }

  # 3. Other aliases against the API's fields
  match_fields(aliases)
}

#' Create comprehensive team name mapping
#'
#' @keywords internal
#' @noRd
create_team_mapping <- function() {
  list(
    # Adelaide variations
    "Adelaide" = c("Adelaide", "Adelaide Crows", "Crows", "Kuwarna", "Adelaide Football Club", "AFC"),
    "Adelaide Crows" = c("Adelaide", "Adelaide Crows", "Crows", "Kuwarna", "Adelaide Football Club", "AFC"),
    "Crows" = c("Adelaide", "Adelaide Crows", "Crows", "Kuwarna", "Adelaide Football Club", "AFC"),
    "Kuwarna" = c("Adelaide", "Adelaide Crows", "Crows", "Kuwarna", "Adelaide Football Club", "AFC"),
    
    # Brisbane variations
    "Brisbane" = c("Brisbane", "Brisbane Lions", "Lions", "Brisbane Football Club", "BFC"),
    "Brisbane Lions" = c("Brisbane", "Brisbane Lions", "Lions", "Brisbane Football Club", "BFC"),
    "Lions" = c("Brisbane", "Brisbane Lions", "Lions", "Brisbane Football Club", "BFC"),
    
    # Carlton variations
    "Carlton" = c("Carlton", "Blues", "Carlton Football Club", "CFC"),
    "Blues" = c("Carlton", "Blues", "Carlton Football Club", "CFC"),
    
    # Collingwood variations
    "Collingwood" = c("Collingwood", "Magpies", "Pies", "Collingwood Football Club"),
    "Magpies" = c("Collingwood", "Magpies", "Pies", "Collingwood Football Club"),
    
    # Essendon variations
    "Essendon" = c("Essendon", "Bombers", "Essendon Football Club", "EFC"),
    "Bombers" = c("Essendon", "Bombers", "Essendon Football Club", "EFC"),
    
    # Fremantle variations
    "Fremantle" = c("Fremantle", "Dockers", "Walyalup", "Fremantle Football Club", "FFC"),
    "Dockers" = c("Fremantle", "Dockers", "Walyalup", "Fremantle Football Club", "FFC"),
    "Walyalup" = c("Fremantle", "Dockers", "Walyalup", "Fremantle Football Club", "FFC"),
    
    # GWS variations
    "GWS" = c("GWS", "GWS GIANTS", "GWS Giants", "GIANTS", "Giants", "Greater Western Sydney", "Greater Western Sydney Giants"),
    "GWS GIANTS" = c("GWS", "GWS GIANTS", "GWS Giants", "GIANTS", "Giants", "Greater Western Sydney", "Greater Western Sydney Giants"),
    "GIANTS" = c("GWS", "GWS GIANTS", "GWS Giants", "GIANTS", "Giants", "Greater Western Sydney", "Greater Western Sydney Giants"),
    
    # Geelong variations
    "Geelong" = c("Geelong", "Geelong Cats", "Cats", "Geelong Football Club", "GFC"),
    "Geelong Cats" = c("Geelong", "Geelong Cats", "Cats", "Geelong Football Club", "GFC"),
    "Cats" = c("Geelong", "Geelong Cats", "Cats", "Geelong Football Club", "GFC"),
    
    # Gold Coast variations
    "Gold Coast" = c("Gold Coast", "Gold Coast SUNS", "SUNS", "Suns", "Gold Coast Football Club", "GCFC"),
    "Gold Coast SUNS" = c("Gold Coast", "Gold Coast SUNS", "SUNS", "Suns", "Gold Coast Football Club", "GCFC"),
    "SUNS" = c("Gold Coast", "Gold Coast SUNS", "SUNS", "Suns", "Gold Coast Football Club", "GCFC"),
    
    # Hawthorn variations
    "Hawthorn" = c("Hawthorn", "Hawks", "Hawthorn Football Club", "HFC"),
    "Hawks" = c("Hawthorn", "Hawks", "Hawthorn Football Club", "HFC"),
    
    # Melbourne variations
    "Melbourne" = c("Melbourne", "Demons", "Narrm", "Melbourne Football Club", "MFC"),
    "Demons" = c("Melbourne", "Demons", "Narrm", "Melbourne Football Club", "MFC"),
    "Narrm" = c("Melbourne", "Demons", "Narrm", "Melbourne Football Club", "MFC"),
    
    # North Melbourne variations
    "North Melbourne" = c("North Melbourne", "Kangaroos", "North", "North Melbourne Football Club", "NMFC"),
    "Kangaroos" = c("North Melbourne", "Kangaroos", "North", "North Melbourne Football Club", "NMFC"),
    
    # Port Adelaide variations
    "Port Adelaide" = c("Port Adelaide", "Power", "Yartapuulti", "Port Adelaide Football Club", "PAFC"),
    "Power" = c("Port Adelaide", "Power", "Yartapuulti", "Port Adelaide Football Club", "PAFC"),
    "Yartapuulti" = c("Port Adelaide", "Power", "Yartapuulti", "Port Adelaide Football Club", "PAFC"),
    
    # Richmond variations
    "Richmond" = c("Richmond", "Tigers", "Richmond Football Club", "RFC"),
    "Tigers" = c("Richmond", "Tigers", "Richmond Football Club", "RFC"),
    
    # St Kilda variations
    "St Kilda" = c("St Kilda", "Saints", "Euro-Yroke", "St Kilda Football Club", "SKFC"),
    "Saints" = c("St Kilda", "Saints", "Euro-Yroke", "St Kilda Football Club", "SKFC"),
    "Euro-Yroke" = c("St Kilda", "Saints", "Euro-Yroke", "St Kilda Football Club", "SKFC"),
    
    # Sydney variations
    "Sydney" = c("Sydney", "Sydney Swans", "Swans", "Sydney Football Club", "SFC"),
    "Sydney Swans" = c("Sydney", "Sydney Swans", "Swans", "Sydney Football Club", "SFC"),
    "Swans" = c("Sydney", "Sydney Swans", "Swans", "Sydney Football Club", "SFC"),
    
    # West Coast variations
    "West Coast" = c("West Coast", "West Coast Eagles", "Eagles", "Waalitj Marawar", "Wallitj Marawar", "West Coast Football Club", "WCFC"),
    "West Coast Eagles" = c("West Coast", "West Coast Eagles", "Eagles", "Waalitj Marawar", "Wallitj Marawar", "West Coast Football Club", "WCFC"),
    "Eagles" = c("West Coast", "West Coast Eagles", "Eagles", "Waalitj Marawar", "Wallitj Marawar", "West Coast Football Club", "WCFC"),
    "Waalitj Marawar" = c("West Coast", "West Coast Eagles", "Eagles", "Waalitj Marawar", "Wallitj Marawar", "West Coast Football Club", "WCFC"),
    "Wallitj Marawar" = c("West Coast", "West Coast Eagles", "Eagles", "Waalitj Marawar", "Wallitj Marawar", "West Coast Football Club", "WCFC"),
    
    # Western Bulldogs variations
    "Western Bulldogs" = c("Western Bulldogs", "Bulldogs", "Dogs", "Footscray", "Western Bulldogs Football Club", "WBFC"),
    "Bulldogs" = c("Western Bulldogs", "Bulldogs", "Dogs", "Footscray", "Western Bulldogs Football Club", "WBFC")
  )
}

#' Find matching team name from API response using comprehensive mapping
#'
#' @param input_team Team name provided by user
#' @param api_teams Data frame from fetch_teams_afl
#' @keywords internal
#' @noRd
find_matching_team <- function(input_team, api_teams) {
  idx <- match_team_afl(input_team, api_teams)

  if (length(idx) == 0) {
    return(NULL)
  }

  api_teams$name[idx[which.min(api_teams$id[idx])]]
}

#' Warn that `fetch_player_details_afl()` team matching will change
#'
#' Used when `official_teams = FALSE`. Teams are no longer checked against a
#' hard-coded list here: `find_team_id()` resolves the team (including club
#' names, nicknames, abbreviations and Indigenous names) and errors with the
#' valid options if it can't.
#'
#' @param team Team
#'
#' @keywords internal
#' @noRd
team_check_afl <- function(team) {
  cli::cli_warn("In future versions of `fetch_player_details`, teams will need to match the official AFL API teams.
              You can use `official_teams = TRUE` to test this behaviour and change your code before this breaking change",
    .frequency = "regularly",
    .frequency_id = "fpd_depr",
    id = "fpd_depr"
  )

  invisible(team)
}

#' fitzRoy's standard team names for AFL API team ids
#'
#' Maps AFL API team ids to the standard names in `afl_club_ids()` (e.g.
#' "Adelaide", "Geelong", "GWS") through the stable club provider ID, so the
#' name is the same whichever alias was used to find the team, including during
#' Sir Doug Nicholls Round. Teams without a standard name (e.g. outside the
#' AFLM and AFLW comps) fall back to the API's team name.
#'
#' @param team_ids AFL API team ids, e.g. from `find_team_id()`.
#' @param api_teams Data frame from `fetch_teams_afl()`.
#' @return Character vector the same length as `team_ids`.
#' @keywords internal
#' @noRd
standard_team_name_afl <- function(team_ids, api_teams) {
  rows <- match(team_ids, api_teams$id)
  api_names <- api_teams$name[rows]

  if (!"club.providerId" %in% names(api_teams)) {
    return(api_names)
  }

  clubs <- afl_club_ids()
  std_names <- clubs$team[match(api_teams$club.providerId[rows], clubs$providerId)]
  ifelse(is.na(std_names), api_names, std_names)
}

#' Internal function to return team name abbreviation for AFL API
#' @param team Team name
#' @param return_id Should we return the team ID used by the API instead of the abbreviation?
#' @export
team_abr_afl <- function(team, return_id = FALSE) {
  cli::cli_warn("In future versions of `fetch_player_details`, teams will need to match the official AFL API teams.
              You can use `official_teams = TRUE` to test this behaviour and change your code before this breaking change",
    .frequency = "regularly",
    .frequency_id = "fpd_depr",
    id = "fpd_depr"
  )

  if (return_id) {
    # Internal function
    dplyr::case_when(
      team == "Adelaide" ~ 1,
      team == "Kuwarna" ~ 1,
      team == "Brisbane Lions" ~ 2,
      team == "Collingwood" ~ 3,
      team == "Gold Coast" ~ 4,
      team == "Carlton" ~ 5,
      team == "North Melbourne" ~ 6,
      team == "Port Adelaide" ~ 7,
      team == "Yartapuulti" ~ 7,
      team == "Western Bulldogs" ~ 8,
      team == "Hawthorn" ~ 9,
      team == "Geelong" ~ 10,
      team == "St Kilda" ~ 11,
      team == "Euro-Yroke" ~ 11,
      team == "Essendon" ~ 12,
      team == "Sydney" ~ 13,
      team == "Fremantle" ~ 14,
      team == "Walyalup" ~ 14,
      team == "GWS" ~ 15,
      team == "Richmond" ~ 16,
      team == "Melbourne" ~ 17,
      team == "Narrm" ~ 17,
      team == "West Coast" ~ 18,
      team == "Waalitj Marawar" ~ 18,
      TRUE ~ -1
    )
  } else {
    # Internal function
    dplyr::case_when(
      team == "Adelaide" ~ "ADEL",
      team == "Kuwarna" ~ "KUW",
      team == "Brisbane Lions" ~ "BL",
      team == "Collingwood" ~ "COLL",
      team == "Gold Coast" ~ "GCFC",
      team == "Carlton" ~ "CARL",
      team == "North Melbourne" ~ "NMFC",
      team == "Port Adelaide" ~ "PORT",
      team == "Yartapuulti" ~ "YAR",
      team == "Western Bulldogs" ~ "WB",
      team == "Hawthorn" ~ "HAW",
      team == "Geelong" ~ "GEEL",
      team == "St Kilda" ~ "STK",
      team == "Euro-Yroke" ~ "EUR",
      team == "Essendon" ~ "ESS",
      team == "Sydney" ~ "SYD",
      team == "Fremantle" ~ "FRE",
      team == "Walyalup" ~ "WAL",
      team == "GWS" ~ "GWS",
      team == "Richmond" ~ "RICH",
      team == "Melbourne" ~ "MELB",
      team == "Narrm" ~ "NAR",
      team == "West Coast" ~ "WCE",
      team == "Waalitj Marawar" ~ "WAA",
      TRUE ~ team
    )
  }

}


#' Check if a team is valid for afl website
#'
#' @param team Team name
#' @param comp Competition
#' @keywords internal
#' @noRd
team_check_afl2 <- function(team, comp = "AFLM") {
  valid_teams <- fetch_teams_afl(comp)
  matched_team <- find_matching_team(team, valid_teams)
  
  if (is.null(matched_team)) {
    cli::cli_abort("\"{team}\" is not a valid input for afl teams for the \"{comp}\" comp.
                            Run `fetch_teams_afl(\"{comp}\")` to see a list of valid teams")
  }
}

#' Internal function to return team name abbreviation for AFL API
#' @param team Team name
#' @param comp Competition
#' @keywords internal
#' @export
team_abr_afl2 <- function(team, comp = "AFLM") {
  teams <- fetch_teams_afl(comp)
  idx <- match_team_afl(team, teams)

  if (length(idx) == 0) {
    return(NULL)
  }

  teams$abbreviation[idx[which.min(teams$id[idx])]]
}

#' Find Comp ID
#'
#' Returns the ID for the comp
#'
#' @param comp One of "AFLM" or "AFLW"
#' @keywords internal
#' @noRd
find_comp_id <- function(comp) {
  comp <- check_comp(comp)

  api_url <- httr::modify_url("https://aflapi.afl.com.au",
    path = "/afl/v2/competitions?pageSize=50"
  )

  resp <- httr::GET(api_url, fitzroy_ua())

  cont <- parse_resp_afl(resp)

  cont$competitions <- cont$competitions %>%
    dplyr::filter(!stringr::str_detect(.data$name, "Legacy"))

  if (comp == "AFLM") comp <- "AFL"

  ids <- cont$competitions$id[cont$competitions$code == comp]
  min(ids, na.rm = TRUE)
}

#' Get AFL Stats cookie (internal function)
#'
#' Gets a cookie from http://www.afl.com.au/ to authenticate
#' further requests.
#'
#' @return token code
#' @importFrom magrittr %>%
#'
#' @examples
#' \dontrun{
#' cookie <- get_afl_cookie()
#' }
#' @export
get_afl_cookie <- function() {
  response <- httr::POST("https://api.afl.com.au/cfs/afl/WMCTok", fitzroy_ua()) # nolint
  httr::content(response)$token
}

#' Find Season ID
#'
#' Returns the ID for the season
#'
#' @param season Season, in YYYY format.
#' @keywords internal
#' @noRd
find_season_id <- function(season, comp = "AFLM") {
  # check inputs
  season <- check_season(season)
  comp <- check_comp(comp)

  comp_id <- find_comp_id(comp)

  api <- httr::modify_url("https://aflapi.afl.com.au",
    path = paste0("/afl/v2/competitions/", comp_id, "/compseasons", "?pageSize=100")
  )

  resp <- httr::GET(api, fitzroy_ua())

  cont <- parse_resp_afl(resp)

  comp_ids <- cont$compSeasons %>%
    dplyr::filter(!stringr::str_detect(.data$name, "Legacy")) %>%
    dplyr::mutate(season = as.numeric(gsub("^.*([0-9]{4}).*", "\\1", .data$name)))

  id <- comp_ids$id[comp_ids$season == season]

  id <- id[!is.na(id)]

  if (length(id) < 1) {
    cli::cli_warn("Could not find a matching ID to the {comp} for {season}")
    return(NULL)
  }
  return(id)
}

#' Find Season ID
#'
#' Returns the ID for the season
#'
#' @param season Season, in YYYY format.
#' @keywords internal
#' @noRd
find_round_id <- function(round_number,
                          season = NULL,
                          season_id = NULL,
                          comp = "AFLM",
                          providerId = FALSE,
                          future_rounds = TRUE) {
  if (providerId) {
    id_name <- "providerId"
  } else {
    id_name <- "id"
  }

  # check inputs
  season <- check_season(season)
  comp <- check_comp(comp)

  if (is.null(season_id)) season_id <- find_season_id(season, comp)

  api <- httr::modify_url("https://aflapi.afl.com.au",
    path = paste0(
      "/afl/v2/compseasons/",
      season_id,
      "/rounds"
    )
  )

  resp <- httr::GET(api,
    query = list(pageSize = 30),
    fitzroy_ua()
  )

  cont <- parse_resp_afl(resp)

  df <- cont$rounds

  if (!future_rounds) {
    df <- df[df$utcStartTime < Sys.Date() & df$utcStartTime != "", ]
  }

  if (is.null(round_number)) {
    id <- df[, id_name]
  } else {
    id <- df[df$roundNumber %in% round_number, id_name]
  }


  if (length(id) < 1) {
    cli::cli_warn("No data found for specified round number and season")
    return(NULL)
  }
  return(id)
}


#' Returns match roster
#'
#' @param id Match ID from AFL website
#' @param cookie cookie from AFL website, can be returned with `get_afl_cookie`
#' @keywords internal
#' @noRd
fetch_match_roster_afl <- function(id, cookie = NULL) {
  if (is.null(cookie)) cookie <- get_afl_cookie()

  api <- httr::modify_url("https://api.afl.com.au",
    path = paste0("/cfs/afl/matchRoster/full/", id)
  )

  resp <- httr::GET(
    url = api,
    httr::add_headers(
      "x-media-mis-token" = cookie
    ),
    fitzroy_ua()
  )

  if (httr::status_code(resp) == 404) {
    cli::cli_warn("No match found for match ID {.val {id}}. Returning NULL")
    return(NULL)
  }
  cont <- parse_resp_afl(resp)

  cont$matchRoster$homeTeam$clubDebuts <- list()
  cont$matchRoster$homeTeam$milestones <- list()
  cont$matchRoster$homeTeam$ins <- list()
  cont$matchRoster$homeTeam$outs <- list()

  home_df <- cont$matchRoster$homeTeam %>%
    purrr::compact() %>%
    purrr::flatten_dfr() %>%
    dplyr::mutate(teamType = "home")

  cont$matchRoster$awayTeam$clubDebuts <- list()
  cont$matchRoster$awayTeam$milestones <- list()
  cont$matchRoster$awayTeam$ins <- list()
  cont$matchRoster$awayTeam$outs <- list()

  away_df <- cont$matchRoster$awayTeam %>%
    purrr::compact() %>%
    purrr::flatten_dfr() %>%
    dplyr::mutate(teamType = "away")

  dplyr::bind_rows(home_df, away_df)
}

#' Returns match stats for a given match ID
#'
#' @param id Match ID from AFL website
#' @param cookie cookie from AFL website, can be returned with `get_afl_cookie`
#' @keywords internal
#' @noRd
fetch_match_stats_afl <- function(id, cookie = NULL) {
  if (is.null(cookie)) cookie <- get_afl_cookie()

  api <- httr::modify_url(
    url = "https://api.afl.com.au",
    path = paste0("/cfs/afl/playerStats/match/", id)
  )

  resp <- httr::GET(
    url = api,
    httr::add_headers(
      "x-media-mis-token" = cookie
    ),
    fitzroy_ua()
  )

  cont <- parse_resp_afl(resp)

  home_df <- cont$homeTeamPlayerStats %>%
    dplyr::select(-"teamId", -"playerStats.lastUpdated") %>%
    clean_names_playerstats_afl() %>%
    tibble::as_tibble() %>%
    dplyr::mutate(teamStatus = "home")

  away_df <- cont$awayTeamPlayerStats %>%
    dplyr::select(-"teamId", -"playerStats.lastUpdated") %>%
    clean_names_playerstats_afl() %>%
    tibble::as_tibble() %>%
    dplyr::mutate(teamStatus = "away")


  # return(home_df)
  df <- dplyr::bind_rows(home_df, away_df) %>%
    dplyr::mutate(providerId = id)

  return(df)
}


#' Cleans names for player stats
#'
#' @param x data frame returned from `fetch_match_stats_afl`
#' @keywords internal
#' @noRd
clean_names_playerstats_afl <- function(x) {
  names(x) <- gsub(x = names(x), pattern = "playerStats\\.", replacement = "")
  # names(x) <- gsub(x = names(x), pattern = "player\\.", replacement = "")
  names(x) <- gsub(x = names(x), pattern = "stats\\.", replacement = "")
  names(x) <- gsub(x = names(x), pattern = "playerName\\.", replacement = "")
  return(x)
}

#' Fetches results of all matches in a round
#'
#' @param id round id returned by `find_round_id`
#' @param cookie cookie returned by `get_afl_cookie`
#' @keywords internal
#' @noRd
fetch_round_results_afl <- function(id, cookie = NULL) {
  if (is.null(cookie)) cookie <- get_afl_cookie()

  url_api <- httr::modify_url("http://api.afl.com.au",
    path = paste0("/cfs/afl/matchItems/round/", id)
  )

  resp <- httr::GET(
    url_api,
    httr::add_headers("x-media-mis-token" = cookie),
    fitzroy_ua()
  )

  cont <- parse_resp_afl(resp)

  df <- dplyr::as_tibble(cont$items)

  # Fix names
  names(df) <- gsub(x = names(df), pattern = "score\\.", replacement = "")

  # add date
  df <- df %>%
    dplyr::mutate(match.date = lubridate::ymd_hms(.data$match.date))

  # remove unwanted columns
  df <- df %>%
    dplyr::select(-dplyr::contains(c("url", "link", "Videos")))

  return(df)
}


#' Fetches squad
#'
#' @param teamId team id returned by `find_team_id`
#' @param compSeasonId comp season id returned by `find_season_id`
#' @keywords internal
#' @noRd

fetch_squad_afl <- function(teamId, team, season, compSeasonId) {
  cli::cli_progress_step("Fetching player details for {team}, {season}")
  api <- "https://aflapi.afl.com.au//afl/v2/squads"

  resp <- httr::GET(
    url = api,
    query = list(
      "teamId" = teamId,
      "compSeasonId" = compSeasonId,
      "pageSize" = "1000"
    ),
    fitzroy_ua()
  )

  if (httr::http_error(resp)) {
    return(NULL)
  }
  cont <- parse_resp_afl(resp)

  df <- dplyr::as_tibble(cont$squad$players)

  names(df) <- gsub("player.", "", names(df))

  df %>%
    dplyr::mutate(
      season = season,
      team = team
    ) %>%
    dplyr::select(
      "firstName",
      "surname",
      "id",
      "team",
      "season",
      dplyr::everything()
    )
}

#' Parses afl response and checks for errors
#'
#' @param resp response object returned from POST/GET
#' @keywords internal
#' @noRd
parse_resp_afl <- function(resp) {
  if (httr::http_type(resp) != "application/json") {
    cli::cli_abort("API did not return json")
  }

  parsed <- resp %>%
    httr::content(as = "text", encoding = "UTF-8") %>%
    jsonlite::fromJSON(flatten = TRUE)

  if (httr::http_error(resp)) {
    cli::cli_abort(
      "GitHub API request failed
        {httr::status_code(resp)} - {parsed$techMessage}"
    )
  }
  return(parsed)
}