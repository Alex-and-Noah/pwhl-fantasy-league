library(dplyr)
library(magrittr)
library(cli)

#' @title  **Compute PWHL Fantasy Team Standings**
#' @description Compute PWHL fantasy team standings to date.
#'
#' @param fantasy_teams Fantasy team info and rosters
#' @return A data frame with aggregated fantasy team standings
#' @import dplyr
#' @import magrittr
#' @import cli
#' @export

compute_standings <- function(
  current_date,
  fantasy_teams
) {
  cli_alert_info("Computing PWHL Fantasy League standings...")
  standings <- fantasy_teams %>%
    map(`[[`, 1) %>%
    bind_rows() |>
    mutate(
      fantasy_team_name = names(fantasy_teams),
      fantasy_points = !!sym(
        paste0(
          "fantasy_points_",
          current_date
        )
      )
    ) |>
    replace_na(
      list(
        fantasy_points = 0
      )
    ) |>
    arrange(
      desc(fantasy_points),
      fantasy_team_name
    ) |>
    select(
      team_colour,
      team_image,
      fantasy_team_name,
      fantasy_points
    )

  standings_yesterday <- fantasy_teams %>%
    map(`[[`, 1) %>%
    bind_rows() |>
    mutate(
      fantasy_team_name = names(fantasy_teams),
      fantasy_points_yesterday = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(1),
            current_schedule$game_date |> min()
          )
        )
      ),
      fantasy_points_yesterday = case_when(
        current_date - days(1) < (current_schedule$game_date |> min()) &
          fantasy_points_yesterday ~ 0,
        .default = fantasy_points_yesterday
      ),
      fantasy_points_earned_yesterday = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(1),
            current_schedule$game_date |> min()
          )
        )
      ) -
        !!sym(
          paste0(
            "fantasy_points_",
            max(
              current_date - days(2),
              current_schedule$game_date |> min()
            )
          )
        )
    ) |>
    replace_na(
      list(
        fantasy_points_yesterday = 0
      )
    ) |>
    arrange(
      -fantasy_points_yesterday,
      fantasy_team_name
    ) |>
    select(
      team_colour,
      team_image,
      fantasy_team_name,
      fantasy_points_yesterday,
      fantasy_points_earned_yesterday
    )

  standings_two_days_ago <- fantasy_teams %>%
    map(`[[`, 1) %>%
    bind_rows() |>
    mutate(
      fantasy_team_name = names(fantasy_teams),
      fantasy_points_two_days_ago = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(2),
            current_schedule$game_date |> min()
          )
        )
      ),
      fantasy_points_two_days_ago = case_when(
        current_date - days(1) < (current_schedule$game_date |> min()) &
          fantasy_points_two_days_ago ~ 0,
        .default = fantasy_points_two_days_ago
      ),
      fantasy_points_earned_two_days_ago = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(2),
            current_schedule$game_date |> min()
          )
        )
      ) -
        !!sym(
          paste0(
            "fantasy_points_",
            max(
              current_date - days(3),
              current_schedule$game_date |> min()
            )
          )
        )
    ) |>
    replace_na(
      list(
        fantasy_points_two_days_ago = 0
      )
    ) |>
    arrange(
      -fantasy_points_two_days_ago,
      fantasy_team_name
    ) |>
    select(
      team_colour,
      team_image,
      fantasy_team_name,
      fantasy_points_two_days_ago,
      fantasy_points_earned_two_days_ago
    )

  standings_one_week_ago <- fantasy_teams %>%
    map(`[[`, 1) %>%
    bind_rows() |>
    mutate(
      fantasy_team_name = names(fantasy_teams),
      fantasy_points_one_week_ago = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(8),
            current_schedule$game_date |> min()
          )
        )
      ),
      fantasy_points_one_week_ago = case_when(
        current_date - days(8) < (current_schedule$game_date |> min()) &
          fantasy_points_one_week_ago ~ 0,
        .default = fantasy_points_one_week_ago
      ),
      fantasy_points_earned_last_week = !!sym(
        paste0(
          "fantasy_points_",
          max(
            current_date - days(1),
            current_schedule$game_date |> min()
          )
        )
      ) -
        !!sym(
          paste0(
            "fantasy_points_",
            max(
              current_date - days(8),
              current_schedule$game_date |> min()
            )
          )
        )
    ) |>
    arrange(
      -fantasy_points_one_week_ago,
      fantasy_team_name
    ) |>
    select(
      team_colour,
      team_image,
      fantasy_team_name,
      fantasy_points_one_week_ago,
      fantasy_points_earned_last_week
    )

  standings <- standings |>
    mutate(
      position_change_yesterday = (match(
        standings_yesterday$fantasy_team_name,
        standings_two_days_ago$fantasy_team_name
      ) -
        seq_len(
          nrow(
            standings
          )
        )) |>
        sign(),
      position_change_since_last_week = (match(
        standings$fantasy_team_name,
        standings_one_week_ago$fantasy_team_name
      ) -
        seq_len(
          nrow(
            standings
          )
        )) |>
        sign()
    ) |>
    merge(
      standings_yesterday,
      sort = FALSE
    ) |>
    merge(
      standings_two_days_ago,
      sort = FALSE
    ) |>
    merge(
      standings_one_week_ago,
      sort = FALSE
    ) |>
    mutate(
      fantasy_points_change_yesterday = fantasy_points_yesterday -
        fantasy_points_two_days_ago,
      fantasy_points_change_since_last_week = fantasy_points -
        fantasy_points_one_week_ago
    ) |>
    # select(
    #   -fantasy_points_yesterday,
    #   -fantasy_points_one_week_ago,
    # ) |>
    arrange(
      -fantasy_points
    )

  standings_over_time <- fantasy_teams |>
    map(`[[`, 1) |>
    bind_rows() |>
    mutate(
      fantasy_team_name = names(fantasy_teams)
    ) |>
    arrange(
      desc(
        !!sym(
          paste0(
            "fantasy_points_",
            current_date
          )
        )
      ),
      fantasy_team_name
    ) |>
    mutate(
      !!paste0(
        "standings_",
        current_date
      ) := row_number()
    ) |>
    select(
      team_colour,
      team_image,
      fantasy_team_name,
      paste0(
        "standings_",
        current_date
      )
    ) |>
    arrange(
      fantasy_team_name
    )

  days_seq <- seq(
    current_schedule$game_date |>
      first(),
    max(
      min(
        current_schedule$game_date |>
          last(),
        current_date
      ) -
        days(1),
      current_schedule$game_date |>
        first()
    ),
    by = "day"
  )

  for (d in rev(
    days_seq
  )) {
    d_date <- as.Date(d)

    standings_over_time <- standings_over_time |>
      mutate(
        !!sym(
          paste0(
            "standings_",
            d_date
          )
        ) := fantasy_teams |>
          map(`[[`, 1) |>
          bind_rows() |>
          mutate(
            fantasy_team_name = names(fantasy_teams)
          ) |>
          arrange(
            desc(
              !!sym(
                paste0(
                  "fantasy_points_",
                  d_date
                )
              )
            ),
            fantasy_team_name
          ) |>
          mutate(
            !!paste0(
              "standings_",
              d_date
            ) := row_number()
          ) |>
          arrange(
            fantasy_team_name
          ) |>
          select(
            !!paste0(
              "standings_",
              d_date
            )
          ) |>
          pull()
      )
  }

  standings <- standings |>
    merge(
      standings_over_time
    )

  return(standings)
}
