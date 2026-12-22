library(readr)
library(stringr)
library(data.table)
library(lubridate)
library(dplyr)
library(googlesheets4)

#' @title  **Import a Google Sheet**
#' @description Import a Google Sheet
#'
#' @param url Google Sheet URL
#' @param sheet_name Sheet name in the Google Sheets file
#' @param current_season_info Info for current season
#' @return data.frame read from the Google Sheet
#' @import readr
#' @import stringr
#' @import data.table
#' @export

get_google_sheet <- function(
  url = "https://docs.google.com/spreadsheets/d/1sywjZ6quCmbLBq_wEEXZEDzcW0NeBpCtRaT3W1hDkhI",
  sheet_name = NA,
  current_season_info
) {
  if (is.na(sheet_name)) {
    sheet_name <- paste0(
      "Fantasy Teams ",
      as.numeric(current_season_info$season_year) - 1,
      "-",
      current_season_info$season_year
    )
  }

  gs4_deauth()

  df <- read_sheet(
    ss = url,
    sheet = sheet_name,
    col_names = FALSE,
    col_types = "c",
    trim_ws = TRUE
  ) |>
    transpose(
      make.names = 1
    ) %>%
    select(
      which(
        !is.na(names(.))
      )
    )

  is_valid_hex_color <- function(color) {
    if (
      grepl(
        "^#([0-9a-fA-F]{3}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$",
        color
      )
    ) {
      return(color)
    } else {
      return(sample(colors(), 1))
    }
  }

  v <- Vectorize(is_valid_hex_color)

  df <- df |>
    mutate(
      team_colour = v(team_colour),
      trade_date = trade_date |>
        as.Date(
          "%m/%d/%Y"
        )
    )

  return(df)
}
