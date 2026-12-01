#' Check if a team is valid for footywire
#'
#' @param team Team
#'
#' @keywords internal
#' @noRd
team_check_footywire <- function(team) {
  valid_teams <- c(
    "Adelaide", "Brisbane Lions",
    "Carlton", "Collingwood", "Essendon",
    "Fremantle", "GWS", "Geelong", "Gold Coast",
    "Hawthorn", "Melbourne", "North Melbourne",
    "Kangaroos", "Port Adelaide", "Richmond", "St Kilda",
    "Sydney", "West Coast",
    "Western Bulldogs"
  )

  valid <- team %in% valid_teams

  if (!valid) {
    cli::cli_abort("{team} is not a valid input for footywire teams.
                            Should be one of {glue::glue_collapse(valid_teams, sep = \", \")} ")
  }

  valid
}

#' @keywords internal
#' @noRd

get_team_abrev_footywire <- function(team) {
  team_abr <- dplyr::case_when(
    team == "Adelaide" ~ "adelaide-crows",
    team == "Brisbane Lions" ~ "brisbane-lions",
    team == "Carlton" ~ "carlton-blues",
    team == "Collingwood" ~ "collingwood-magpies",
    team == "Essendon" ~ "essendon-bombers",
    team == "Fremantle" ~ "fremantle-dockers",
    team == "GWS" ~ "greater-western-sydney-giants",
    team == "Geelong" ~ "geelong-cats",
    team == "Gold Coast" ~ "gold-coast-suns",
    team == "Hawthorn" ~ "hawthorn-hawks",
    team == "Melbourne" ~ "melbourne-demons",
    team == "Kangaroos" ~ "kangaroos",
    team == "Port Adelaide" ~ "port-adelaide-power",
    team == "Richmond" ~ "richmond-tigers",
    team == "St Kilda" ~ "st-kilda-saints",
    team == "Sydney" ~ "sydney-swans",
    team == "West Coast" ~ "west-coast-eagles",
    team == "Western Bulldogs" ~ "western-bulldogs",
    TRUE ~ ""
  )

  return(team_abr)
}


#' Helper function for \code{get_footywire_stats}
#'
#' @param x URL of the match
#' @param id Match ID number
#'
#' @keywords internal
#' @noRd
footywire_html <- function(x, id) {

  game_details <- x %>% rvest::html_node("tr:nth-child(2) .lnorm") %>% rvest::html_text(trim = TRUE)
  Round <- strsplit(game_details, ",", fixed = TRUE)[[1]][1] %>% trimws()
  venue <- strsplit(game_details, ",", fixed = TRUE)[[1]][2] %>% trimws()
  
  game_details_date <- x %>% rvest::html_node(".lnormtop tr:nth-child(3) .lnorm") %>% rvest::html_text(trim = TRUE)
  game_date <- strsplit(game_details_date, ",", fixed = TRUE)[[1]][2] %>% trimws() %>% lubridate::dmy()
  season <- lubridate::year(game_date)
  
  home_team <- x %>% rvest::html_node("#matchscoretable tr:nth-child(2) a") %>% rvest::html_text(trim = TRUE)
  away_team <- x %>% rvest::html_node("#matchscoretable tr~ tr+ tr a") %>% rvest::html_text(trim = TRUE)
  
  # normalise player column name before any across/select
  standardise_player_col <- function(df) {
    if (!is.data.frame(df) || !nrow(df)) return(df)
    # replace NBSP & trim
    names(df) <- names(df) |>
      stringr::str_replace_all("\u00A0", " ") |>
      trimws()
    cand <- which(tolower(names(df)) %in% c("player","name","players","player_name"))
    if (!length(cand)) cand <- 1L
    names(df)[cand[1]] <- "Player"
    df
  }
  
  home_stats <- x %>%
    rvest::html_nodes("table") %>%
    .[[13]] %>%
    rvest::html_table(header = TRUE) %>%
    tibble::as_tibble() %>%
    janitor::remove_empty("cols") %>%
    standardise_player_col() %>%
    dplyr::mutate(
      Team = home_team,
      Opposition = away_team,
      Status = "Home"
    ) %>%
    dplyr::mutate(dplyr::across(
      dplyr::where(is.character),
      ~ dplyr::na_if(.x, "Unused Substitute")
    )) %>%
    dplyr::mutate(dplyr::across(
      -tidyselect::any_of(c("Player","Team","Opposition","Status")),
      ~ suppressWarnings(as.numeric(gsub("[^0-9.-]", "", .x)))
    ))
  
  away_stats <- x %>%
    rvest::html_nodes("table") %>%
    .[[18]] %>%
    rvest::html_table(header = TRUE) %>%
    tibble::as_tibble() %>%
    janitor::remove_empty("cols") %>%
    standardise_player_col() %>%
    dplyr::mutate(
      Team = away_team,
      Opposition = home_team,
      Status = "Away"
    ) %>%
    dplyr::mutate(dplyr::across(
      dplyr::where(is.character),
      ~ dplyr::na_if(.x, "Unused Substitute")
    )) %>%
    dplyr::mutate(dplyr::across(
      -tidyselect::any_of(c("Player","Team","Opposition","Status")),
      ~ suppressWarnings(as.numeric(gsub("[^0-9.-]", "", .x)))
    ))
  
  player_stats <- dplyr::bind_rows(home_stats, away_stats) %>%
    dplyr::mutate(
      Round = Round,
      Venue = venue,
      Season = season,
      Date = game_date,
      Match_id = id
    ) %>%
    dplyr::relocate("Date", "Season", "Round", "Venue", 
                    "Player", "Team", "Opposition", "Status", 
                    .before = dplyr::everything()) %>%
    janitor::remove_empty("cols")
  
  names(player_stats) <- make.names(names(player_stats))
  player_stats
}

#' Helper function for \code{get_footywire_stats}
#'
#' @param id A match id from afltables
#'
#' @keywords internal
#' @noRd
get_match_data <- function(id) {
  # Create URL
  default_url <- "http://www.footywire.com/afl/footy/ft_match_statistics?mid="
  basic_url <- paste(default_url, id, sep = "")
  advanced_url <- paste(default_url, id, "&advv=Y", sep = "")

  cli::cli_progress_step("Getting data from footywire for match id {id}")

  # Check if URL exists
  footywire_basic <- tryCatch(
    read_html_fitzroy(basic_url),
    error = function(e) FALSE
  )

  if (!is.list(footywire_basic)) {
    stop("Couldn't Find basic table")
  } else {
    # Check if Advanced Page exist? If it doesn't, the script breaks
    # since the html tables have different nodes
    advanced_empty <- footywire_basic %>%
      rvest::html_nodes(".notice") %>%
      rvest::html_text() %>%
      stringr::str_detect("Advanced") %>%
      rlang::is_empty()

    # Check advanced exists
    if (advanced_empty) {
      stop("This function only works on matches from 2010 onwards")
    } else {
      # If it does, grab the basic data
      player_stats_basic <- footywire_html(footywire_basic, id)

      # If it does, create access the URL and create the data table.
      # Also merge with basic
      Sys.sleep(0.5)

      # Check if Advanced URL exists
      footywire_advanced <- tryCatch(
        read_html_fitzroy(advanced_url),
        error = function(e) FALSE
      )

      if (is.list(footywire_advanced)) {
        player_stats_advanced <- footywire_html(footywire_advanced, id)

        # Join them
        info_columns <- c(
          "Date", "Season", "Round", "Venue", "Player",
          "Team", "Opposition", "Status", "Match_id", "GA"
        )
        player_stats_table <- player_stats_advanced %>%
          dplyr::select(-dplyr::one_of(info_columns)) %>%
          dplyr::bind_cols(player_stats_basic) %>%
          dplyr::select(dplyr::one_of(info_columns), dplyr::everything())

        # Tidy Names
        player_stats_table <- player_stats_table %>%
          dplyr::rename(
            DE = "DE.",
            TOG = "TOG.",
            One.Percenters = "X1."
          )
      }
    }
  }
  return(player_stats_table)
}

#' GFetch aftables match ids
#'
#' Returns available match idds for a given season
#'
#' @param season A numeric value for season year
#'
#' @keywords internal
#' @noRd
fetch_footywire_match_ids <- function(season) {
  url <- paste0("https://www.footywire.com/afl/footy/ft_match_list?year=", season)

  url %>%
    read_html_fitzroy() %>%
    rvest::html_nodes(".data:nth-child(5) a") %>%
    rvest::html_attr("href") %>%
    stringr::str_extract("[0-9]+")
}

#' Fetch footywire match IDs with their rounds
#'
#' Reads footywire's match list page for each season and returns one row per
#' completed match, with the round it was played in.
#'
#' @param season A numeric vector of seasons.
#' @return A tibble with columns `Season`, `Round.Name`, `Round` and
#'   `Match_id`.
#'
#' @keywords internal
#' @noRd
fetch_footywire_match_list <- function(season) {
  season %>%
    purrr::map(function(s) {
      paste0("https://www.footywire.com/afl/footy/ft_match_list?year=", s) %>%
        read_html_fitzroy() %>%
        parse_footywire_match_list(season = s)
    }) %>%
    dplyr::bind_rows()
}

#' Parse a footywire match list page
#'
#' Walks the rows of footywire's `ft_match_list` page in order. Round header
#' rows (e.g. "Round 1", "Qualifying Final") set the current round, and each
#' match row that links to its match statistics (the 5th `.data` cell) is
#' recorded against that round.
#'
#' @param html An xml document of a `ft_match_list` page.
#' @param season The season the page is for.
#' @return A tibble with columns `Season`, `Round.Name`, `Round` and
#'   `Match_id`. `Round` is the round number: "Round N" is `N` (so footywire's
#'   "Round 0" is the Opening Round) and finals continue on from the last
#'   home-and-away round.
#'
#' @keywords internal
#' @noRd
parse_footywire_match_list <- function(html, season) {
  empty <- tibble::tibble(
    Season = numeric(), Round.Name = character(),
    Round = numeric(), Match_id = numeric()
  )

  # Only the innermost rows: the page nests its tables, so outer rows would
  # otherwise contain the text of every round
  rows <- rvest::html_nodes(html, xpath = "//tr[not(.//tr)]")
  if (length(rows) == 0) {
    return(empty)
  }

  round_name_regex <- stringr::regex("round|final", ignore_case = TRUE)

  current_round <- NA_character_
  round_names <- character()
  ids <- character()

  for (row in rows) {
    link <- row %>%
      rvest::html_nodes(".data:nth-child(5) a") %>%
      rvest::html_attr("href")

    if (length(link) > 0) {
      ids <- c(ids, stringr::str_extract(link[[1]], "\\d+"))
      round_names <- c(round_names, current_round)
      next
    }

    # Round headers have no .data cells; match rows without a stats link
    # (byes, upcoming matches) are skipped
    has_data_cells <- length(rvest::html_nodes(row, ".data")) > 0
    text <- stringr::str_squish(rvest::html_text(row))
    if (!has_data_cells && nzchar(text) && nchar(text) <= 30 &&
      stringr::str_detect(text, round_name_regex)) {
      current_round <- text
    }
  }

  if (length(ids) == 0) {
    return(empty)
  }

  tibble::tibble(
    Season = as.numeric(season),
    Round.Name = round_names,
    Round = footywire_round_number(round_names),
    Match_id = as.numeric(ids)
  ) %>%
    dplyr::filter(!is.na(.data$Match_id))
}

#' Convert footywire round names to round numbers
#'
#' "Round N" becomes `N`. Finals are numbered on from the last home-and-away
#' round of the season (week 1 of the finals is the last round + 1, and so on).
#'
#' @param round_names A character vector of round names for one season.
#' @return A numeric vector the same length as `round_names`, `NA` where the
#'   name couldn't be parsed.
#'
#' @keywords internal
#' @noRd
footywire_round_number <- function(round_names) {
  if (length(round_names) == 0) {
    return(numeric())
  }

  regular <- stringr::str_match(round_names, DIGITS)[, 2] %>%
    as.numeric()
  max_regular <- suppressWarnings(max(regular, na.rm = TRUE))
  if (!is.finite(max_regular)) max_regular <- 0

  parse <- parse_round_name(max_regular)

  round_names %>%
    purrr::map_dbl(function(name) {
      if (is.na(name)) {
        return(NA_real_)
      }
      out <- parse(name)
      if (is.null(out)) NA_real_ else as.numeric(out)
    })
}

#' Extract match data
#'
#' Extracts match data from footywire given a valid match ID.
#'
#' @param match_id An XML file returned from `xml2::read_html`
#'
#' @keywords internal
#' @noRd
extract_match_data <- function(match_id) {
  # pb$tick()
  match_url <- paste0("https://www.footywire.com/afl/footy/ft_match_statistics?mid=", match_id)

  xml <- read_html_fitzroy(match_url)
  extract_footywire_match_table(xml)
}


#' Extract footywire match table
#'
#' Returns match results table from an XML file.
#'
#' @param xml An XML file returned from `xml2::read_html`
#'
#' @keywords internal
#' @noRd
extract_footywire_match_table <- function(xml) {
  tbl <- xml %>%
    rvest::html_nodes("#matchscoretable") %>%
    rvest::html_table() %>%
    .[[1]]

  tbl <- tbl %>%
    dplyr::rename(Points = "Final") %>%
    dplyr::select(
      "Team",
      "Points"
    ) %>%
    dplyr::mutate(Status = c("Home", "Away")) %>%
    tidyr::pivot_wider(
      names_from = "Status",
      values_from = c("Team", "Points"),
      names_sep = "."
    ) %>%
    dplyr::rename(
      Home.Team = "Team.Home",
      Away.Team = "Team.Away",
      Home.Points = "Points.Home",
      Away.Points = "Points.Away"
    )

  match_details <- extract_footywire_match_details(xml)

  tbl <- tbl %>%
    dplyr::mutate(
      Date = match_details$date,
      Time = match_details$time,
      Round = match_details$round,
      Venue = match_details$venue
    ) %>%
    dplyr::select(
      "Date",
      "Time",
      "Round",
      "Venue",
      "Home.Team",
      "Away.Team",
      "Home.Points",
      "Away.Points"
    )

  return(tbl)
}


#' Extract footywire match details
#'
#' Returns match details such as round, venue, date from an XML file.
#'
#' @param xml An XML file returned from `xml2::read_html`
#'
#' @keywords internal
#' @noRd
extract_footywire_match_details <- function(xml) {
  details <- xml %>%
    rvest::html_nodes(".lnorm") %>%
    rvest::html_text()

  date_time <- lubridate::dmy_hm(details[[2]])
  date <- date_time %>% as.Date()
  time <- date_time %>% strftime(format = "%H:%M", tz = "UTC")

  round <- stringr::str_split(details[[1]], ",")[[1]][1]
  venue <- stringr::str_split(details[[1]], ",")[[1]][2]

  list(
    date = date,
    time = time,
    round = round,
    venue = venue
  )
}


#' Parse round name
#'
#' Helper function to parse round name from footywire
#'
#' @param max_regular_round_number Max round regular round number for season
#'
#' @keywords internal
#' @noRd
parse_round_name <- function(max_regular_round_number) {
  FINALS_WEEK <- stringr::regex("Finals\\s+Week\\s+(\\d+)", ignore_case = TRUE)
  QUALIFYING_FINALS <- stringr::regex("qualifying", ignore_case = TRUE)
  ELIMINATION_FINALS <- stringr::regex("elimination", ignore_case = TRUE)
  # One bloody week in 2010 uses 'One' instead of '1' on
  # https://www.footywire.com/afl/footy/afl_betting
  FINALS_WEEK_ONE <- stringr::regex("Finals\\s+Week\\s+One", ignore_case = TRUE)
  SEMI_FINALS <- stringr::regex("semi", ignore_case = TRUE)
  PRELIMINARY_FINALS <- stringr::regex("preliminary", ignore_case = TRUE)
  GRAND_FINAL <- stringr::regex("grand", ignore_case = TRUE)


  return(
    function(round_name) {
      round_number <- stringr::str_match(round_name, DIGITS)[[2]]

      if (!is.na(round_number)) {
        return(round_number)
      }

      finals_week <- stringr::str_match(round_name, FINALS_WEEK)[[2]]

      if (!is.na(finals_week)) {
        # Betting data uses the format "YYYY Finals Week N" to label finals rounds
        # so we can just add N to max round to get the round number
        return(as.numeric(finals_week) + max_regular_round_number)
      }

      is_first_finals_week <- !is.na(stringr::str_match(round_name, QUALIFYING_FINALS)) ||
        !is.na(stringr::str_match(round_name, ELIMINATION_FINALS)) ||
        !is.na(stringr::str_match(round_name, FINALS_WEEK_ONE))

      if (is_first_finals_week) {
        return(max_regular_round_number + 1)
      }

      if (!is.na(stringr::str_match(round_name, SEMI_FINALS))) {
        return(max_regular_round_number + 2)
      }

      if (!is.na(stringr::str_match(round_name, PRELIMINARY_FINALS))) {
        return(max_regular_round_number + 3)
      }

      if (!is.na(stringr::str_match(round_name, GRAND_FINAL))) {
        return(max_regular_round_number + 4)
      }
    }
  )
}

#' Calculate round number for footywire data
#'
#' Helper function to parse round number from footywire
#'
#' @param round_names Names of rounds
#'
#' @keywords internal
#' @noRd
calculate_round_number <- function(round_names) {
  max_regular_round_number <- round_names %>%
    stringr::str_match_all(., DIGITS) %>%
    unlist(.) %>%
    .[!stringr::str_detect(., "Round")] %>%
    as.numeric(.) %>%
    max(., na.rm = TRUE)

  round_names %>%
    purrr::map(., parse_round_name(max_regular_round_number)) %>%
    unlist(.)
}

#' Scrape footywire player statistics.
#'
#' \code{fetch_footywire_stats} returns a dataframe containing player match stats from footywire from 2010 onwards.
#'
#' The dataframe contains both basic and advanced player statistics from each match specified in the match_id input.
#' To find match ID, find the relevant matches on https://wwww.footywire.com
#'
#' @param ids A vector containing match id's to return. Can be a single value or vector of values.
#'
#'
#' @keywords internal
#' @noRd
fetch_footywire_stats <- function(ids) {
  if (missing(ids)) stop("Please provide an ID between 1 and 9999")
  if (!is.numeric(ids)) stop("ID must be numeric between 1 and 9999")

  # Initialise dataframe
  dat <- as.data.frame(matrix(ncol = 42, nrow = 44))

  # Now get data
  # First, only proceed if we've accessed the URL
  length_ids <- length(ids)
  cli::cli_progress_step("Getting data from {.url https://www.footywire.com} for {.val {length_ids}} match{?es}")

  # Loop through data using map
  dat <- ids %>%
    purrr::map_df(~
      get_match_data(id = .x))

  # Rearrange
  dat <- dat %>%
    dplyr::arrange(.data$Date, .data$Match_id, dplyr::desc(.data$Status))

  # Finish and return
  return(dat)
}

DIGITS <- stringr::regex("round\\s+(\\d+)", ignore_case = TRUE)
