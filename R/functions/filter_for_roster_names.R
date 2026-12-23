library(magrittr)
library(purrr)

#' @title  **Filter for PWHL Fantasy Rosters**
#' @description Filter all players for those in PWHL fantasy rosters
#'
#' @param team_stats data.frame of the PWHL players
#' @param player_names List of Fantasy rosters names
#' @return A named list of the fantasy roster players
#' @import magrittr
#' @export

filter_for_roster_names <- function(
  team_stats,
  player_names
) {
  return(
    list(
      skaters = team_stats %>%
        map_df(
          ~ filter(
            .$skaters,
            name %in% player_names
          )
        ),
      goalies = team_stats %>%
        map_df(
          ~ filter(
            .$goalies,
            name %in% player_names
          )
        )
    )
  )
}
