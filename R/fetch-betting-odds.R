#' Fetch AFL match betting odds from https://www.footywire.com
#'
#' \code{fetch_betting_odds_footywire} returns a data frame containing betting odds and basic match info for Men's AFL matches.
#'
#' The data frame contains the home and away team as well as venue.
#'
#' @section Data availability:
#' Footywire stopped publishing betting odds after the 2020 season, so data is
#' only available for the 2010 to 2020 seasons. Requesting a later season
#' returns no data for it and gives a warning saying so
#' ([#157](https://github.com/jimmyday12/fitzRoy/issues/157)).
#'
#' @param start_season First season to return, in yyyy format. Earliest season with data available is 2010.
#' @param end_season Last season to return, in yyyy format. The last season
#'   with data available is 2020 (see Data availability).
#' @return Returns a data frame containing betting odds and basic match info,
#'   or `NULL` if none of the requested seasons have data.
#'
#' @examples
#' \dontrun{
#' fetch_betting_odds_footywire(2012, 2018)
#' }
#' @export
#' @importFrom magrittr %>%
#' @importFrom rlang .data
fetch_betting_odds_footywire <- function(start_season = "2010",
                                         end_season = lubridate::year(Sys.Date())) {
  if (inherits(start_season, "Date")) start_season <- format(start_season, "%Y")
  if (inherits(end_season, "Date")) end_season <- format(end_season, "%Y")

  rename_home_away_columns <- function(col_name) {
    paste0(
      ifelse(grepl("_home$", col_name), "Home.", "Away."),
      # pivot_wider automatically prepends an '_' when joining column names,
      # so we have to remove it along with our home/away labels
      as.character(col_name) %>% stringr::str_remove(., "_home$|_away$")
    )
  }

  row_padding <- function(row, max_row_length) {
    pad_length <- max_row_length - length(row)

    if (pad_length == 0) {
      return(list())
    }

    1:pad_length %>% purrr::map(~NA)
  }

  normalize_row_length <- function(rows) {
    max_row_length <- rows %>%
      purrr::map(length) %>%
      unlist() %>%
      max()

    rows %>% purrr::map(~ c(row_padding(., max_row_length), .))
  }

  extract_text <- function(table_row_html) {
    table_row_html %>%
      rvest::html_text(.) %>%
      stringr::str_split(., "\\n") %>%
      # str_split returns a list of length 1 that contains the split strings,
      # resulting in a list of table rows, each with a list of character
      # vectors but it's easier to just work with a list of character vectors
      unlist() %>%
      stringr::str_trim(.)
  }

  fetch_valid_seasons <- function() {
    page <- fetch_betting_odds_page_footywire(2010)
    years <- page %>%
      rvest::html_nodes("option") %>%
      rvest::html_text() %>%
      stringr::str_extract("[0-9]*")

    as.numeric(years[!years == ""])
  }

  extract_table_rows <- function(page_html, season) {
    data_table_row_selector <- "form table table table tr"

    table_rows <- page_html %>%
      rvest::html_nodes(., data_table_row_selector)

    if (length(table_rows) == 0) {
      return(NULL)
    }

    table_rows <- table_rows %>%
      purrr::map(extract_text)

    append_rounds_to_match_rows <- function(cumulative_rows, current_row) {
      ROUND_ROW <- stringr::regex("Round \\d+|Final", ignore_case = TRUE)
      is_round_node <- all(stringr::str_detect(current_row, ROUND_ROW))

      if (is_round_node) {
        current_round <- current_row
        rows <- cumulative_rows$rows
      } else {
        current_round <- cumulative_rows$current_round
        rows <- c(cumulative_rows$rows, list(c(current_row, current_round)))
      }

      list(current_round = current_round, rows = rows)
    }

    column_label_row <- table_rows[[2]]
    is_column_label_row <- function(row) {
      length(row) == length(column_label_row) && all(row == column_label_row)
    }

    table_rows %>%
      purrr::discard(., ~ is_column_label_row(.x) || all(.x == "")) %>%
      purrr::reduce(., append_rounds_to_match_rows, .init = list()) %>%
      .$rows %>%
      normalize_row_length(.) %>%
      purrr::map(~ c(.x, as.character(season)))
  }

  convert_to_data_frame <- function(raw_season_data) {
    if (is.null(raw_season_data)) {
      return(NULL)
    }
    raw_betting_col_names <- c(
      "Date",
      "Venue",
      "blank_one",
      "Team",
      "Score",
      "Margin",
      "Win.Odds",
      "Win.Paid",
      "Line.Odds",
      "colon",
      "redundant_line_paid",
      "Line.Paid",
      "blank_two",
      "blank_three",
      "Round.Name",
      "Season"
    )

    n_columns <- length(raw_betting_col_names)

    raw_season_values <- unlist(raw_season_data)
    season_values <- if (is.null(raw_season_values)) {
      # Need two rows-worth of NAs to allow for Home and Away columns after pivoting
      rep_len(NA, n_columns * 2)
    } else {
      raw_season_values
    }

    season_values %>%
      matrix(
        .,
        ncol = n_columns,
        byrow = TRUE,
        dimnames = list(NULL, raw_betting_col_names)
      ) %>%
      as.data.frame(.) %>%
      tidyr::fill(c("Date", "Venue")) %>%
      dplyr::mutate(
        Date = lubridate::dmy(.data$Date),
        Venue = as.character(.data$Venue),
        Team = as.character(.data$Team),
        Score = as.character(.data$Score) %>% as.numeric(.),
        Margin = as.character(.data$Margin) %>%
          stringr::str_replace_all(., "\\+", "") %>%
          as.numeric(.),
        Win.Odds = as.character(.data$Win.Odds) %>% as.numeric(.),
        Win.Paid = as.character(.data$Win.Paid) %>% as.numeric(.),
        Line.Odds = as.character(.data$Line.Odds) %>%
          stringr::str_replace_all(., "\\+", "") %>%
          as.numeric(.),
        Line.Paid = as.character(.data$Line.Paid) %>% as.numeric(.),
        Round = calculate_round_number(.data$Round.Name) %>% as.numeric(.),
        Season = as.character(.data$Season) %>% as.numeric(.),
        # Raw betting data has two rows per match: the top team is home
        # and the bottom is away
        Home.Away = ifelse(dplyr::row_number() %% 2 == 1, "home", "away"),
        # We need a unique Match.ID to pivot rows correctly, because there are
        # some duplicate date/venue combinations
        Match.ID = ceiling(seq(dplyr::row_number()) / 2)
      )
  }

  start_season <- suppressWarnings(as.numeric(start_season))
  end_season <- suppressWarnings(as.numeric(end_season))

  if (length(start_season) != 1 || is.na(start_season)) {
    stop("start_season couldn't be coerced to a valid year.")
  }
  if (length(end_season) != 1 || is.na(end_season)) {
    stop("end_season couldn't be coerced to a valid year.")
  }

  if (start_season < first_betting_season) {
    warning(
      paste0(
        first_betting_season, " is the first season for which betting data is available, ",
        "so starting from ", first_betting_season, " instead of ", start_season
      )
    )
    start_season <- first_betting_season
  }

  requested_seasons <- if (start_season <= end_season) start_season:end_season else numeric()

  if (length(requested_seasons) == 0) {
    cli::cli_warn("No valid seasons found")
    return(NULL)
  }

  # Seasons after 2020 are only fetched if footywire still lists them
  valid_seasons <- fetch_valid_seasons()
  season_range <- requested_seasons[requested_seasons %in% valid_seasons]

  read_season <- function(season) {
    if (season <= last_betting_season) {
      return(fetch_betting_odds_page_footywire(season))
    }
    # footywire no longer publishes these, so a failed read is "no data"
    tryCatch(fetch_betting_odds_page_footywire(season), error = function(e) NULL)
  }

  betting_dfs <- season_range %>%
    purrr::map(function(season) {
      page <- read_season(season)
      if (is.null(page)) {
        return(NULL)
      }
      extract_table_rows(page, season)
    }) %>%
    purrr::map(convert_to_data_frame)

  has_data <- !purrr::map_lgl(betting_dfs, is.null)
  missing_seasons <- setdiff(requested_seasons, season_range[has_data])

  warn_missing_betting_seasons(missing_seasons)

  if (!any(has_data)) {
    return(NULL)
  }

  betting_dfs %>%
    dplyr::bind_rows(.) %>%
    dplyr::select(
      -c(
        "blank_one", "colon", "redundant_line_paid",
        "blank_two", "blank_three", "Round.Name"
      )
    ) %>%
    tidyr::pivot_wider(
      .,
      names_from = c("Home.Away"),
      values_from = c(
        "Team", "Score", "Margin",
        "Win.Odds", "Win.Paid", "Line.Odds", "Line.Paid"
      )
    ) %>%
    dplyr::select(., !c("Match.ID")) %>%
    dplyr::rename_if(
      ., names(.) %>% grepl("_home$|_away$", .),
      rename_home_away_columns
    ) %>%
    dplyr::mutate_at(c("Home.Team", "Away.Team"), replace_teams) %>%
    dplyr::mutate(Venue = replace_venues(.data$Venue)) %>%
    dplyr::filter(!is.na(.data$Date)) %>%
    dplyr::arrange(.data$Date)
}


first_betting_season <- 2010
last_betting_season <- 2020

#' Read a footywire betting odds page
#'
#' @param season Season to read.
#' @return An xml document.
#' @keywords internal
#' @noRd
fetch_betting_odds_page_footywire <- function(season) {
  paste0("https://www.footywire.com/afl/footy/afl_betting?year=", season) %>%
    read_html_fitzroy()
}

#' Warn about requested betting odds seasons with no data
#'
#' Seasons after `last_betting_season` get one warning explaining that
#' footywire stopped publishing betting odds after 2020
#' ([#157](https://github.com/jimmyday12/fitzRoy/issues/157)).
#'
#' @param seasons Requested seasons that returned no data.
#' @keywords internal
#' @noRd
warn_missing_betting_seasons <- function(seasons) {
  after <- seasons[seasons > last_betting_season]
  before <- seasons[seasons <= last_betting_season]

  if (length(after) > 0) {
    cli::cli_warn(
      c(
        "No betting odds available for {cli::qty(length(after))}season{?s} {.val {after}}.",
        "i" = "Footywire stopped publishing betting odds after the {.val {last_betting_season}} season, so {.fn fetch_betting_odds_footywire} only has data from {.val {first_betting_season}} to {.val {last_betting_season}}."
      ),
      class = "fitzRoy_betting_odds_unavailable"
    )
  }

  if (length(before) > 0) {
    n <- length(before)
    cli::cli_warn("Skipping {cli::qty(n)}season{?s} {.val {before}}, because {cli::qty(n)}{?it doesn't/they don't} have any data.")
  }

  invisible(seasons)
}
