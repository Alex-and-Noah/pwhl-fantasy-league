library(dplyr)
library(tibble)
library(purrr)
library(glue)
library(cli)

#' @title  **Get PWHL Fantasy Teams and Points**
#' @description Get PWHL Fantasy rosters, points to date and overall standings
#'
#' @param season_id Current season ID
#' @param current_season_info Info for current season
#' @param current_schedule Entire schedule for current season
#' @param current_date Current date
#' @param team_stats All PWHL player info and stats
#' @param player_boxes_per_game Player boxes for each game of the current season
#' @return data.frames of fantasy team/roster scores and standings
#' @export

get_fantasy_teams <- function(
  season_id,
  current_season_info,
  current_schedule,
  current_date,
  team_stats,
  player_boxes_per_game
) {
  cli_alert_info("Getting PWHL Fantasy League Google Sheet...")

  df <- get_google_sheet(
    current_season_info = current_season_info
  )

  df <- left_join(
    df,
    rownames_to_column(
      current_schedule,
      var = "last_game_row_name_of_trade_date"
    ),
    by = join_by(
      closest(
        trade_date >= game_date
      )
    ),
    multiple = "last"
  ) |>
    filter(
      !is.na(
        team_name
      )
    ) |>
    select(
      c(
        names(
          df
        ),
        last_game_row_name_of_trade_date
      )
    )

  fantasy_teams <- list()

  fantasy_team_boxes_per_date <- list()

  for (i in seq_len(nrow(df))) {
    fantasy_teams[[
      df$team_name[[i]]
    ]] <- list()

    cli_alert_info(
      "Getting PWHL Fantasy Team info: {df$team_name[[i]]}..."
    )

    fantasy_teams[[
      df$team_name[[i]]
    ]][[
      "info"
    ]] <- df[
      i,
      intersect(
        names(df),
        c(
          "participant_name",
          "team_colour",
          "team_image",
          "trade_date",
          "old_player",
          "new_player",
          "last_game_row_name_of_trade_date"
        )
      )
    ]

    fantasy_teams[[
      df$team_name[[i]]
    ]][[
      "roster"
    ]] <- filter_for_roster_names(
      team_stats,
      df[
        i,
        c(
          "forward_1",
          "forward_2",
          "forward_3",
          "forward_4",
          "forward_5",
          "forward_6",
          "defender_1",
          "defender_2",
          "defender_3",
          "defender_4",
          "goalie_1",
          "goalie_2",
          "new_player"
        )
      ] |>
        as.list()
    ) |>
      compute_fantasy_roster_points_overall(
        fantasy_teams[[
          df$team_name[[i]]
        ]][[
          "info"
        ]],
        player_boxes_per_game[
          intersect(
            names(player_boxes_per_game),
            current_schedule |>
              filter(
                game_date <= current_date
              ) |>
              select(
                game_id
              ) |>
              pull()
          )
        ]
      )

    days_seq <- seq(
      current_schedule$game_date |>
        first(),
      min(
        current_schedule$game_date |>
          last(),
        current_date
      ),
      by = "day"
    )

    fantasy_team_boxes_per_date_for_team <- lapply(
      days_seq,
      function(d) {
        compute_fantasy_roster_points_overall(
          fantasy_teams[[
            df$team_name[[i]]
          ]][[
            "roster"
          ]],
          fantasy_teams[[
            df$team_name[[i]]
          ]][[
            "info"
          ]],
          player_boxes_per_game[
            intersect(
              names(player_boxes_per_game),
              current_schedule |>
                filter(
                  game_date == d
                ) |>
                select(
                  game_id
                ) |>
                pull()
            )
          ]
        ) |>
          map(
            ~ mutate(
              .x,
              game_date = d
            )
          )
      }
    )

    fantasy_team_boxes_per_date[[
      df$team_name[[i]]
    ]] <- list(
      "skaters" = map(
        fantasy_team_boxes_per_date_for_team,
        1
      ) |>
        bind_rows(),
      "goalies" = map(
        fantasy_team_boxes_per_date_for_team,
        2
      ) |>
        bind_rows()
    )

    for (d in days_seq) {
      d_date <- as.Date(d)

      fantasy_teams[[
        df$team_name[[i]]
      ]][[
        "info"
      ]][[
        paste0(
          "fantasy_points_",
          d_date
        )
      ]] <- fantasy_team_boxes_per_date[[
        df$team_name[[i]]
      ]] %>%
        map(
          ~ .x |>
            filter(
              game_date <= d
            ) |>
            summarise(
              across(
                "fantasy_points",
                \(x) sum(x, na.rm = TRUE)
              )
            )
        ) |>
        unlist() |>
        sum()
    }

    if (!(current_date %in% days_seq)) {
      fantasy_teams[[
        df$team_name[[i]]
      ]][["info"]][[
        paste0(
          "fantasy_points_",
          current_date
        )
      ]] <- max(
        (fantasy_teams[[
          df$team_name[[i]]
        ]][[
          "info"
        ]][[
          paste0(
            "fantasy_points_",
            current_date - 1
          )
        ]]),
        0
      )
    }
  }

  saveRDS(
    fantasy_team_boxes_per_date,
    file = glue("data/fantasy_team_boxes_per_date_season_{season_id}.RDS")
  )

  return(
    fantasy_teams
  )
}
