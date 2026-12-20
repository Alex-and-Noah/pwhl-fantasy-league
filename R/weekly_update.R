library(blastula)
library(dplyr)
library(tidyr)
library(glue)
library(purrr)
library(gt)
library(gtExtras)
library(htmltools)
library(R6)

if (!dir.exists("data/emails")) {
  dir.create("data/emails")
}

df <- read.csv("static/newsletter.csv")

spotlight <- df |>
  mutate(date = as.Date(date) - Sys.Date()) |>
  filter(!is.na(bio), date >= 0) |>
  slice_min(date)

# df |>
#   mutate(
#     bio = case_when(
#       team == spotlight$team ~ NA,
#       .default = bio
#     )
#   ) |>
#   write.csv("static/newsletter.csv", row.names = FALSE)

WeeklyUpdate <- R6::R6Class(
  classname = "WeeklyUpdate",
  public = list(
    season_id = NULL,
    team = NULL,
    name = NULL,
    roster_skaters = NULL,
    roster_goalies = NULL,
    this_week_roster = NULL,
    three_stars = NULL,
    spotlight = NULL,
    all_data = NULL,
    summary_stats = NULL,
    current_date = NULL,
    last_week = NULL,
    fantasy_teams = NULL,
    trade_alert = NULL,
    team_info = NULL,
    this_weeks_skaters = NULL,
    this_weeks_goalies = NULL,
    game_outcomes = NULL,
    weekly_points = NULL,
    weekly_standings = NULL,
    weekly_standings_table = NULL,
    email_data = NULL,
    email_content = NULL,
    initialize = function(team = NA, current_date = Sys.Date()) {
      self$email_data <- read.csv("static/newsletter.csv")

      self$spotlight <- spotlight

      self$season_id <- readRDS("data/season_id.RDS")

      player_boxes_per_game <- readRDS(glue(
        "data/player_boxes_per_game_season_{self$season_id}.RDS"
      ))

      self$fantasy_teams <- readRDS(glue(
        "data/fantasy_teams_season_{self$season_id}.RDS"
      ))

      self$team_info <- readRDS(glue(
        "data/team_info_season_{self$season_id}.RDS"
      ))

      self$current_date <- current_date
      self$last_week <- self$current_date - 7

      current_schedule <- readRDS(glue(
        "data/current_schedule_season_{self$season_id}.RDS"
      )) |>
        dplyr::filter(
          game_date < self$current_date,
          game_date >= self$last_week
        )

      # overwrite so code still works when season is young
      self$last_week <- max(self$last_week, current_schedule$game_date |> min())

      this_weeks_games <- current_schedule$game_id |> c()

      self$this_weeks_skaters <- player_boxes_per_game[this_weeks_games] |>
        purrr::map(1) |>
        purrr::list_rbind()

      self$this_weeks_goalies <- player_boxes_per_game[this_weeks_games] |>
        purrr::map(2) |>
        purrr::list_rbind()

      self$weekly_standings <- readRDS(
        glue("data/standings_season_{self$season_id}.RDS")
      ) |>
        select(
          1:4,
          fantasy_points_change_since_last_week,
          glue("standings_{self$current_date}"),
          glue("standings_{self$last_week}")
        ) |>
        mutate(
          position_change = (.data[[glue("standings_{self$current_date}")]] -
            .data[[glue("standings_{self$last_week}")]]),
          position_change = case_when(
            position_change > 0 ~ "arrow-down",
            position_change == 0 ~ NA,
            position_change < 0 ~ "arrow-up"
          )
        ) |>
        select(
          team_colour,
          team_image,
          fantasy_team_name,
          fantasy_points,
          fantasy_points_change_since_last_week,
          position_change,
          glue("standings_{self$current_date}"),
          glue("standings_{self$last_week}")
        ) |>
        mutate(
          team_image = paste0(
            "<img src=\"",
            team_image,
            "\" style=\"width:5vh;\">"
          )
        )

      self$team <- team
      self$name <- self$fantasy_teams[[self$team]]$info$participant_name
      self$get_personalized_stats()

      self$trade_alert <- self$fantasy_teams |>
        map(
          `[[`,
          1
        ) |>
        bind_rows() |>
        mutate(
          team_name = names(
            self$fantasy_teams
          )
        ) |>
        filter(
          !is.na(trade_date),
          as.Date(self$current_date) > trade_date,
          as.Date(self$last_week - 1) < trade_date
        ) |>
        mutate(
          expression = glue::glue(
            "{team_name} trade {old_player} for {new_player}!"
          )
        )

      # self$get_all_data()
      self$make_email()
    },

    get_personalized_stats = function() {
      self$roster_skaters <- self$this_weeks_skaters |>
        dplyr::filter(
          player_id %in%
            self$fantasy_teams[[self$team]][["roster"]][[
              "skaters"
            ]]$player_id,
          !(name %in% c(self$fantasy_teams[[self$team]][["info"]]$old_player))
        ) |>
        dplyr::mutate(starting = as.numeric(starting))

      self$roster_goalies <- self$this_weeks_goalies |>
        filter(
          player_id %in%
            self$fantasy_teams[[self$team]][["roster"]][[
              "goalies"
            ]]$player_id,
          !(name %in% c(self$fantasy_teams[[self$team]][["info"]]$old_player))
        )

      self$this_week_roster <- bind_rows(
        self$roster_skaters,
        self$roster_goalies
      )

      self$summary_stats <- self$this_week_roster |>
        summarize(across(where(is.numeric), \(x) sum(x, na.rm = TRUE))) |>
        select(-c(team_id, game_id, faceoff_pct, starting)) |>
        select(fantasy_points, everything()) |>
        rename_with(
          ~ stringr::str_to_title(stringr::str_replace_all(.x, "_", " "))
        ) |>
        pivot_longer(
          cols = everything(),
          names_to = "statistic",
          values_to = "value"
        )

      self$three_stars <- self$this_week_roster |>
        arrange(desc(fantasy_points)) |>
        head(3)

      self$game_outcomes <- data.frame(
        statistic = c(
          "Total Games",
          "Unique Games",
          "Unique Players",
          "Unique Wins",
          "Unique Ot Losses"
        ),
        value = c(
          nrow(self$this_week_roster),
          self$this_week_roster |> select(game_id) |> unique() |> nrow(),
          self$this_week_roster |> select(player_id) |> unique() |> nrow(),
          self$this_week_roster |>
            filter(win == 1) |>
            select(game_id) |>
            unique() |>
            nrow(),
          self$this_week_roster |>
            filter(ot_loss == 1) |>
            select(game_id) |>
            unique() |>
            nrow()
        )
      )

      invisible(self)
    },

    make_weekly_table = function() {
      self$weekly_standings |>
        arrange(desc(fantasy_points)) |>
        mutate(
          fantasy_points = paste0(
            round(
              fantasy_points,
              2
            ),
            " (+",
            round(
              fantasy_points_change_since_last_week,
              2
            ),
            ")"
          ),
          `Overall Position` = !!sym(glue("standings_{self$current_date}"))
        ) |>
        select(
          -c(
            glue("standings_{self$current_date}"),
            glue("standings_{self$last_week}")
          )
        ) |>
        filter(
          fantasy_team_name == self$team |
            lag(fantasy_team_name, n = 1) == self$team |
            lead(fantasy_team_name, n = 1) == self$team |
            lag(fantasy_team_name, n = 2) == self$team |
            lead(fantasy_team_name, n = 2) == self$team |
            lag(fantasy_team_name, n = 3) == self$team |
            lead(fantasy_team_name, n = 3) == self$team
        ) |>
        gt() |>
        fmt_icon(
          columns = position_change,
          fill_color = c(
            "arrow-up" = "#128800ff",
            "arrow-down" = "#c50101ff",
            height = "1.5em"
          )
        ) |>
        tab_style(
          style = list(
            cell_fill(
              color = from_column(
                column = "team_colour"
              )
            ),
            cell_text(
              weight = "bold"
            )
          ),
          locations = cells_body(
            columns = team_image
          )
        ) |>
        fmt_markdown(
          columns = team_image
        ) |>
        cols_hide(
          c(
            team_colour,
            fantasy_points_change_since_last_week
          )
        ) |>
        cols_move(
          columns = c(
            fantasy_team_name,
            position_change,
            fantasy_points
          ),
          after = team_image
        ) |>
        cols_label(
          team_image = "",
          fantasy_team_name = "Team Name",
          fantasy_points_change_since_last_week = "",
          position_change = "",
          fantasy_points = "Points"
        ) |>
        cols_align(
          columns = everything(),
          align = "center"
        ) |>
        sub_missing(
          columns = everything(),
          rows = everything(),
          missing_text = ""
        ) |>
        tab_options(
          table.background.color = "#F5F5F5",
          column_labels.background.color = "#2B2D42",
          table.font.size = px(16),
          heading.align = "center",
          table.border.top.color = "transparent",
          table.border.bottom.color = "transparent",
          table_body.hlines.color = "transparent",
          table_body.border.bottom.color = "transparent",
          column_labels.border.bottom.color = "transparent",
          column_labels.border.top.color = "transparent",
          quarto.disable_processing = TRUE
        ) |>
        tab_style_body(
          style = cell_borders(
            sides = c("top", "right", "left", "bottom"),
            weight = px(0) # Remove row borders
          ),
          fn = function(x) {
            is.numeric(x) | is.character(x)
          }
        ) |>
        opt_css(
          css = "
  table tr:nth-child(odd) {
    background-color: #e0dedeff;
  }

  
        #team-table .gt_title {
                display: flex;
                justify-content: center;
                align-items: center;
                gap: 5px;
              }"
        )
    },

    make_point_table = function() {
      self$summary_stats |>
        filter(
          statistic %in%
            c(
              "Win",
              "Ot Loss",
              "Goals",
              "Assists",
              "Shots",
              "Blocked Shots",
              "Saves",
              "Shutout"
            )
        ) |>
        mutate(
          Points = case_when(
            statistic == "Win" ~ value * 2,
            statistic == "Ot Loss" ~ value,
            statistic == "Goals" ~ value * 2,
            statistic == "Assists" ~ value,
            statistic == "Shots" ~ value * 0.1,
            statistic == "Blocked Shots" ~ value * 0.1,
            statistic == "Saves" ~ value * 0.05,
            statistic == "Shutout" ~ value
          )
        ) |>
        gt(rowname_col = "statistic") |>
        fmt_integer(
          columns = value,
          rows = c(1, 2, 5:last_col())
        ) |>
        grand_summary_rows(
          columns = c(Points),
          fns = list(
            Total ~ sum(.)
          ),
          fmt = ~ fmt_number(., use_seps = FALSE)
        ) |>
        cols_label(
          value = "Count"
        ) |>
        tab_header(
          title = div(
            HTML(
              web_image(
                self$fantasy_teams[[self$team]]$info$team_image
              )
            ),
            div(
              self$team
            ),
            HTML(
              web_image(
                self$fantasy_teams[[self$team]]$info$team_image
              )
            ),
            style = css(
              `display` = "flex",
              `justify-content` = "center",
              `align-items` = "center",
              `gap` = "12px"
            )
          )
        ) |>
        tab_options(
          table.background.color = '#F5F5F5',
          heading.background.color = self$fantasy_teams[[
            self$team
          ]]$info$team_colour,
          heading.align = "center",
          table.font.size = px(16),
          table.border.top.color = 'transparent',
          table.border.bottom.color = 'transparent',
          table_body.hlines.color = 'transparent',
          table_body.border.bottom.color = 'transparent',
          column_labels.border.bottom.color = 'transparent',
          column_labels.border.top.color = 'transparent'
        ) |>
        opt_css(
          css = '
              table tr:nth-child(odd) {
              background-color: #e0dedeff;
              }
              
            #team-table   .gt_title {
                display: flex;
                justify-content: center;
                align-items: center;
                gap: 5px;
              }'
        )
    },

    make_three_stars_table = function() {
      bind_rows(
        self$three_stars |>
          mutate(
            player_id = as.numeric(player_id)
          ) |>
          inner_join(
            self$fantasy_teams[[self$team]]$roster$skaters |>
              mutate(
                player_id = as.numeric(player_id)
              ) |>
              select(
                player_id,
                player_headshot
              ),
            by = join_by(
              player_id
            )
          ),
        self$three_stars |>
          mutate(
            player_id = as.numeric(player_id)
          ) |>
          inner_join(
            self$fantasy_teams[[self$team]]$roster$goalies |>
              mutate(
                player_id = as.numeric(player_id)
              ) |>
              select(
                player_id,
                player_headshot
              ),
            by = join_by(
              player_id
            )
          )
      ) |>
        left_join(
          self$team_info |>
            mutate(
              team_id = as.numeric(team_id)
            ),
          by = join_by(
            team_id
          )
        ) |>
        arrange(
          desc(fantasy_points)
        ) |>
        mutate(
          position = replace_values(
            position,
            c(
              "C",
              "LW",
              "RW"
            ) ~ "F",
            c(
              "LD",
              "RD",
              "D"
            ) ~ "D",
            "G" ~ "G"
          )
        ) |>
        select(
          team_id,
          player_headshot,
          name,
          position,
          goals,
          assists,
          shots,
          blocked_shots,
          saves,
          shutout,
          win,
          ot_loss,
          fantasy_points,
          team_logo,
          colours_1
        ) |>
        mutate(
          role = position,
          weekly_rank_icon = "fas fa-star",
          weekly_rank_icon_colour = c(
            "#c7ad1b",
            "silver",
            "#CD7F32"
          )[seq_len(n())]
        ) |>
        rename(
          c(
            Headshot = "player_headshot",
            Name = "name",
            Pos = "position",
            Role = "role",
            Logo = "team_logo",
            Colour = "colours_1",
            G = "goals",
            A = "assists",
            SH = "shots",
            BLK = "blocked_shots",
            SVS = "saves",
            SO = "shutout",
            W = "win",
            OTL = "ot_loss",
            Pts = "fantasy_points"
          )
        ) |>
        mutate(
          Headshot = paste0(
            "<img src='",
            Headshot,
            "' style='width:40px;min-width:40px;height:40px;flex-shrink:0;object-fit:cover;border:1px solid ",
            Colour,
            ";border-radius:50%;'/>"
          ),
          Logo = paste0(
            "<img src='",
            Logo,
            "' style='width:30px;height:30px;'/>"
          )
        ) |>
        select(
          weekly_rank_icon,
          weekly_rank_icon_colour,
          Headshot,
          Name,
          Pos,
          Role,
          Logo,
          G,
          A,
          SH,
          BLK,
          SVS,
          SO,
          W,
          OTL,
          Pts,
        ) |>
        mutate(
          G = as.numeric(G),
          A = as.numeric(A),
          SH = as.numeric(SH),
          BLK = as.numeric(BLK),
          SVS = as.numeric(SVS),
          SO = as.numeric(SO),
          W = as.numeric(W),
          OTL = as.numeric(OTL),
          Pts = as.numeric(Pts)
        ) |>
        gt() |>
        sub_missing(
          everything(),
          missing_text = "-"
        ) |>
        cols_hide(
          c(
            Pos,
            Role
          )
        ) |>
        fmt_markdown(
          columns = c(
            Headshot,
            Logo
          )
        ) |>
        fmt_icon(
          weekly_rank_icon,
          height = "1em",
          # stroke_color = "black",
          # stroke_width = "15px",
          fill_color = from_column(
            "weekly_rank_icon_colour"
          )
        ) |>
        cols_align(
          align = "center",
          columns = c(
            weekly_rank_icon,
            Headshot,
            G,
            A,
            SH,
            BLK,
            SVS,
            SO,
            W,
            OTL,
            Pts
          )
        ) |>
        cols_align(
          align = "left",
          columns = Name
        ) |>
        tab_options(
          table.background.color = '#F5F5F5',
          column_labels.background.color = '#2B2D42',
          table.font.size = px(16),
          heading.align = "center",
          table.border.top.color = 'transparent',
          table.border.bottom.color = 'transparent',
          table_body.hlines.color = 'transparent',
          table_body.border.bottom.color = 'transparent',
          column_labels.border.bottom.color = 'transparent',
          column_labels.border.top.color = 'transparent'
        ) |>
        cols_label(
          weekly_rank_icon = "",
          Headshot = "",
          Logo = ""
        ) |>
        cols_hide(
          c(
            weekly_rank_icon_colour
          )
        ) |>
        cols_width(
          weekly_rank_icon ~ px(40),
          Headshot ~ px(50),
          Name ~ px(160),
          G ~ px(40),
          A ~ px(40),
          SH ~ px(40),
          BLK ~ px(40),
          SVS ~ px(40),
          SO ~ px(40),
          W ~ px(40),
          OTL ~ px(40),
          Pts ~ px(60)
        ) |>
        tab_header(
          title = div(
            HTML(
              web_image(
                self$fantasy_teams[[self$team]]$info$team_image
              )
            ),
            div(
              self$team
            ),
            HTML(
              web_image(
                self$fantasy_teams[[self$team]]$info$team_image
              )
            ),
            style = css(
              `display` = "flex",
              `justify-content` = "center",
              `align-items` = "center",
              `gap` = "12px"
            )
          )
        ) |>
        tab_options(
          table.background.color = '#F5F5F5',
          heading.background.color = self$fantasy_teams[[
            self$team
          ]]$info$team_colour,
          heading.align = "center",
          table.font.size = px(16),
          table.border.top.color = 'transparent',
          table.border.bottom.color = 'transparent',
          table_body.hlines.color = 'transparent',
          table_body.border.bottom.color = 'transparent',
          column_labels.border.bottom.color = 'transparent',
          column_labels.border.top.color = 'transparent'
        ) |>
        opt_css(
          css = '
              table tr:nth-child(odd) {
              background-color: #e0dedeff;
              }
            '
        )
    },

    make_email = function() {
      unique_players <- self$game_outcomes |>
        filter(statistic == "Unique Players") |>
        select(value) |>
        as.numeric()

      unique_games <- self$game_outcomes |>
        filter(statistic == "Unique Games") |>
        select(value) |>
        as.numeric()

      standing_change <- self$weekly_standings |>
        filter(fantasy_team_name == self$team) |>
        mutate(
          delta = (.data[[glue("standings_{self$current_date}")]] -
            .data[[glue("standings_{self$last_week}")]]) |>
            as.numeric(),
          expression = case_when(
            delta == 0 ~ "Over the past week your position did not change.",
            delta < 0 ~ glue::glue(
              'Over the past week your position increased by {-delta}.'
            ),
            delta > 0 ~ glue::glue(
              'Over the past week your position decreased by {delta}.'
            ),
            .default = ""
          )
        )

      fantasy_point_table <- self$make_point_table()

      three_stars_table <- self$make_three_stars_table()

      weekly_standings_table <- self$make_weekly_table()
      self$email_content <- compose_email(
        body = md(
          glue(
            "
# Hello {self$team}/{self$name},

Here is your weekly PWHL Fantasy League Update! This week's email is sponsored by Meadow and Rambouillet. Thank you to our sponsors!

## Some website changes

- Since the website only updates once daily in the morning, we've updated the standings tables to show total FP as well as FP earned yesterday.
- Check out the new **[Today's Games](https://alex-and-noah.github.io/pwhl-fantasy-league/todays_games.html)** page to get an overview of your Fantasy Roster's participation in today's games!

## This Week's Spotlight: {self$spotlight$team}

{self$spotlight$bio}

{if(nrow(self$trade_alert) >0) {

paste0('## Trade Alert!\n\n',
self$trade_alert |> 
  glue_data(
    '- {expression}'
  ) |> 
  glue_collapse(sep = '\n')

      )
    } else{
    paste0('## No trades this week.\n\n'
    }}

## Your Overview

Since {format(self$last_week, '%A, %B %d')}, {self$team} had {unique_players} out of 12 players playing across {unique_games} game(s).

{stringr::str_squish(as_raw_html(fantasy_point_table))}

## Three stars

Your three stars of the week (3 top performing players) are

{stringr::str_squish(as_raw_html(three_stars_table))}

# Overall

{standing_change$expression |> as.character()} Note the following table only shows a maximum of 3 rows above and below your position. For the full standings table please see [the website](https://alex-and-noah.github.io/pwhl-fantasy-league/).

{stringr::str_squish(as_raw_html(weekly_standings_table))}

"
          )
        ),
        footer = md(
          "Something look off? Reply to this email, open an issue or a PR on [Github](https://github.com/Alex-and-Noah/pwhl-fantasy-league/issues)."
        )
      )
      self$email_content |>
        saveRDS(
          file = glue::glue(
            "data/emails/{self$name}.RDS"
          )
        )

      cli::cli_alert_info("Saved email content for {self$name}")

      invisible(self)
    }
  )
)

opt_in <- df |> filter(newsletter == "Yes")

for (team in opt_in$team) {
  WeeklyUpdate$new(
    team
  )
}
