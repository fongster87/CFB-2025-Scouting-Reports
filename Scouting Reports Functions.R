#cleaning data

# Route Helper
simplify_route <- function(route_thrown) {
  
  route <- tolower(route_thrown)
  route <- stringr::str_squish(route)
  
  dplyr::case_when(
    is.na(route) | route == "" ~ NA_character_,
    
    # Screens first
    stringr::str_detect(route, "screen|bubble") ~ "Screen",
    
    # Flats / swings / arrows
    stringr::str_detect(route, "flat|swing|arrow") ~ "Flat",
    
    # Crossers / drags / overs
    stringr::str_detect(route, "cross|drag|over|shallow") ~ "Cross/Drag",
    
    # Go / vertical family
    stringr::str_detect(route, "go|fly|fade|vertical|wheel|seam|sluggo|stutter go|post-corner go|corner-go|back shoulder") ~ "Go",
    
    # Post family
    stringr::str_detect(route, "post") ~ "Post",
    
    # Corner family
    stringr::str_detect(route, "corner") ~ "Corner",
    
    # Out family
    stringr::str_detect(route, "\\bout\\b|out-&-up|out & up|out up|whip-out|hitch-out|speed out") ~ "Out",
    
    # In / dig / under family
    stringr::str_detect(route, "\\bin\\b|dig|under|whip-in|hitch-in|angle right|angle left") ~ "Dig",
    
    # Slant family
    stringr::str_detect(route, "slant") ~ "Slant",
    
    # Curl / hitch / comeback / stop / sit / pivot
    stringr::str_detect(route, "curl|hitch|comeback|stop|sit|pivot|turn|shoot") ~ "Curl",
    
    TRUE ~ "Other"
  )
}

#clean full data 
clean_play_type <- function(df) {

  # ------------------------------------------------------------
  # 0. Basic compatibility checks / preservation
  # ------------------------------------------------------------

  # Preserve original gain/loss before making any adjustments
  df$gain_loss_raw <- df$gain_loss


  # ------------------------------------------------------------
  # 1. Adjust missing gain/loss values
  #
  # Convert clear zero-yard pass outcomes to 0, while leaving
  # other unknown/missing gain_loss values as NA.
  # ------------------------------------------------------------
  
  df <- df |>
    mutate(
      gain_loss_adj = case_when(

        is.na(gain_loss) &
          pass_result %in% c(
            "INCOMPLETE",
            "BATTED PASS",
            "THROWN AWAY",
            "INTERCEPTION",
            "HIT AS THREW",
            "SPIKE"
          ) ~ 0,

        TRUE ~ gain_loss
      )
    )


  # ------------------------------------------------------------
  # 2. Create detailed play type
  #
  # Important:
  # no_play is NOT used to overwrite play_type.
  #
  # This preserves information such as:
  # "This was a 21-yard pass, but it was nullified."
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      play_type = case_when(

        # Special play situations
        coalesce(punt_fake, 0) == 1 ~ "fake punt",

        coalesce(field_goal_fake, 0) == 1 ~ "fake field goal",

        pass_result == "SPIKE" ~ "spike",

        actual_poa == "QB KNEEL" ~ "kneel",

        pass_result == "SACK" ~ "sack",

        actual_poa == "QB SCRAMBLE" ~ "qb scramble",

        !is.na(special_teams_type) &
          special_teams_type != "" ~ "special teams",

        # Standard offensive plays
        run_pass == "R" ~ "R",

        run_pass == "P" ~ "P",

        # Preserve unknown/unclassified plays
        run_pass == "X" ~ "X",

        TRUE ~ "other"
      )
    )


  # ------------------------------------------------------------
  # 3. Create core analysis flags
  #
  # These variables should drive your denominators.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      # Valid normal offensive/defensive scrimmage snap
      valid_scrimmage_play =
        coalesce(no_play, 0) == 0 &
        play_type %in% c(
          "R",
          "P",
          "sack",
          "qb scramble"
        ),


      # Dropback definition:
      # pass + sack + scramble
      dropback =
        valid_scrimmage_play &
        play_type %in% c(
          "P",
          "sack",
          "qb scramble"
        ),


      # Designed rushing attempt
      designed_run =
        valid_scrimmage_play &
        play_type == "R",


      # QB scramble
      scramble =
        valid_scrimmage_play &
        play_type == "qb scramble",


      # Sack
      sack =
        valid_scrimmage_play &
        play_type == "sack",


      # Actual pass attempt category
      #
      # Spikes are already classified separately and therefore
      # do not enter this denominator.
      pass_attempt =
        valid_scrimmage_play &
        play_type == "P",


      # Any legitimate offensive tendency snap
      tendency_play =
        valid_scrimmage_play,


      # Plays usable for normal efficiency calculations
      efficiency_play =
        valid_scrimmage_play &
        !is.na(gain_loss_adj)
    )


  # ------------------------------------------------------------
  # 4. Broad play family
  #
  # Useful for scouting report grouping.
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      play_family = case_when(

        designed_run ~ "Designed Run",

        scramble ~ "Scramble",

        dropback ~ "Dropback",

        play_type == "kneel" ~ "Kneel",

        play_type == "spike" ~ "Spike",

        play_type %in% c(
          "fake punt",
          "fake field goal"
        ) ~ "Fake",

        play_type == "special teams" ~ "Special Teams",

        TRUE ~ "Other"
      )
    )


  # ------------------------------------------------------------
  # 5. Blitz / rush structure
  #
  # Blitz is NA when the concept is not applicable.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      rush_count = case_when(
        dropback ~ passrush_players_count,
        TRUE ~ NA_real_
      ),

      blitz = case_when(
        dropback &
          passrush_players_count > 4 ~ 1L,

        dropback &
          passrush_players_count <= 4 ~ 0L,

        TRUE ~ NA_integer_
      ),

      heavy_pressure = case_when(
        dropback &
          passrush_players_count >= 6 ~ 1L,

        dropback &
          passrush_players_count < 6 ~ 0L,

        TRUE ~ NA_integer_
      )
    )


  # ------------------------------------------------------------
  # 6. Down and distance buckets
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      down_distance = case_when(

        down == 1 ~ "1st Down",

        down == 2 & distance <= 3 ~
          "2nd & Short (3 or Less)",

        down == 2 &
          distance >= 4 &
          distance <= 6 ~
          "2nd & Medium (4-6)",

        down == 2 &
          distance >= 7 ~
          "2nd & Long (7+)",


        down == 3 &
          distance <= 3 ~
          "3rd & Short (3 or Less)",

        down == 3 &
          distance >= 4 &
          distance <= 6 ~
          "3rd & Medium (4-6)",

        down == 3 &
          distance >= 7 ~
          "3rd & Long (7+)",


        down == 4 &
          distance <= 3 ~
          "4th & Short (3 or Less)",

        down == 4 &
          distance >= 4 &
          distance <= 6 ~
          "4th & Medium (4-6)",

        down == 4 &
          distance >= 7 ~
          "4th & Long (7+)",

        TRUE ~ NA_character_
      ),

      down_distance = factor(
        down_distance,
        levels = c(
          "1st Down",

          "2nd & Short (3 or Less)",
          "2nd & Medium (4-6)",
          "2nd & Long (7+)",

          "3rd & Short (3 or Less)",
          "3rd & Medium (4-6)",
          "3rd & Long (7+)",

          "4th & Short (3 or Less)",
          "4th & Medium (4-6)",
          "4th & Long (7+)"
        )
      )
    )


  # ------------------------------------------------------------
  # 7. Additional useful situation flags
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      early_down =
        valid_scrimmage_play &
        down %in% c(1, 2),

      late_down =
        valid_scrimmage_play &
        down %in% c(3, 4),

      short_yardage =
        valid_scrimmage_play &
        distance <= 3,

      obvious_passing_down =
        valid_scrimmage_play &
        (
          (down == 2 & distance >= 7) |
          (down %in% c(3, 4) & distance >= 7)
        )
    )


  # ------------------------------------------------------------
  # 8. Field zone
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      field_zone = case_when(

        field_position >= -10 &
          field_position <= -1 ~
          "Own 1-10",

        field_position >= -25 &
          field_position <= -11 ~
          "Own 11-25",

        field_position >= -50 &
          field_position <= -26 ~
          "Own 26-50",

        (
          field_position == 50 |
          (
            field_position >= 21 &
            field_position <= 49
          )
        ) ~
          "50 - Opponent 21",

        field_position >= 6 &
          field_position <= 20 ~
          "Red Zone",

        field_position >= 1 &
          field_position <= 5 ~
          "Goal Line",

        TRUE ~ NA_character_
      ),

      field_zone = factor(
        field_zone,
        levels = c(
          "Own 1-10",
          "Own 11-25",
          "Own 26-50",
          "50 - Opponent 21",
          "Red Zone",
          "Goal Line"
        )
      )
    )


  # ------------------------------------------------------------
  # 9. Explosive plays
  #
  # Keeps designed runs, scrambles, and passes separate.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      explosive_run =
        valid_scrimmage_play &
        play_type == "R" &
        gain_loss_adj >= 10,

      explosive_scramble =
        valid_scrimmage_play &
        play_type == "qb scramble" &
        gain_loss_adj >= 10,

      explosive_pass =
        valid_scrimmage_play &
        play_type == "P" &
        gain_loss_adj >= 20,

      explosive_play =
        coalesce(explosive_run, FALSE) |
        coalesce(explosive_scramble, FALSE) |
        coalesce(explosive_pass, FALSE)
    )


  # ------------------------------------------------------------
  # 10. Offensive success
  #
  # Invalid/non-scrimmage plays receive NA rather than failure.
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      offensive_success = case_when(

        !valid_scrimmage_play ~ NA_integer_,

        is.na(gain_loss_adj) ~ NA_integer_,

        down == 1 &
          gain_loss_adj >= 0.50 * distance ~ 1L,

        down == 2 &
          gain_loss_adj >= 0.70 * distance ~ 1L,

        down %in% c(3, 4) &
          gain_loss_adj >= distance ~ 1L,

        TRUE ~ 0L
      )
    )


  # ------------------------------------------------------------
  # 11. Additional efficiency flags
  #
  # Useful for automated scouting reports.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      negative_play = case_when(
        !efficiency_play ~ NA_integer_,

        gain_loss_adj < 0 ~ 1L,

        TRUE ~ 0L
      ),

      zero_or_negative_play = case_when(
        !efficiency_play ~ NA_integer_,

        gain_loss_adj <= 0 ~ 1L,

        TRUE ~ 0L
      )
    )


  # ------------------------------------------------------------
  # 12. Route groups
  #
  # Only classify actual thrown-pass plays with route data.
  # Sacks and scrambles stay in the dropback denominator, but
  # not the route-frequency denominator.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      route_known =
        pass_attempt &
        !is.na(route_thrown) &
        route_thrown != "",

      route_group = case_when(

        route_known ~ simplify_route(route_thrown),

        TRUE ~ NA_character_
      )
    )


  # ------------------------------------------------------------
  # 13. Coverage classification
  #
  # Preserve:
  # 1. raw coverage
  # 2. man/zone family
  # 3. more useful structural family
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      coverage_raw = pass_coverage_basic,


      # -------------------------
      # Man vs Zone
      # -------------------------

      coverage_type = case_when(

        pass_coverage_basic %in% c(
          "COVER 0",
          "COVER 1",
          "COVER 2 MAN",
          "BRACKET",
          "COVER 1 DOUBLE"
        ) ~ "Man",


        pass_coverage_basic %in% c(
          "COVER 2",
          "COVER 3",
          "COVER 4",
          "COVER 6",
          "COVER 2 CLOUD",
          "COVER 3 CLOUD",
          "COVER 3 SEAM",
          "COVER 3 DBL CLOUD",
          "RED ZONE",
          "PREVENT",
          "GOAL LINE"
        ) ~ "Zone",

        TRUE ~ NA_character_
      ),


      # -------------------------
      # More detailed structure
      # -------------------------

      coverage_structure = case_when(

        pass_coverage_basic == "COVER 0" ~
          "Cover 0",

        pass_coverage_basic %in% c(
          "COVER 1",
          "COVER 1 DOUBLE"
        ) ~
          "Cover 1",

        pass_coverage_basic == "COVER 2 MAN" ~
          "2-Man",

        pass_coverage_basic == "BRACKET" ~
          "Bracket",


        pass_coverage_basic %in% c(
          "COVER 2",
          "COVER 2 CLOUD"
        ) ~
          "Cover 2",

        pass_coverage_basic %in% c(
          "COVER 3",
          "COVER 3 CLOUD",
          "COVER 3 SEAM",
          "COVER 3 DBL CLOUD"
        ) ~
          "Cover 3",

        pass_coverage_basic == "COVER 4" ~
          "Cover 4",

        pass_coverage_basic == "COVER 6" ~
          "Cover 6",

        pass_coverage_basic %in% c(
          "RED ZONE",
          "GOAL LINE",
          "PREVENT"
        ) ~
          "Situational",

        TRUE ~ NA_character_
      )
    )


  # ------------------------------------------------------------
  # 14. Coverage denominator flag
  #
  # Prevents accidentally calculating coverage tendencies over
  # runs, special teams, etc.
  # ------------------------------------------------------------

  df <- df |>
    mutate(
      coverage_known =
        dropback &
        !is.na(pass_coverage_basic) &
        pass_coverage_basic != ""
    )


  # ------------------------------------------------------------
  # 15. Competitive-situation flags
  #
  # Keep garbage time available, but make filtering easy.
  # ------------------------------------------------------------

  df <- df |>
    mutate(

      competitive_play =
        valid_scrimmage_play &
        coalesce(garbage_time, 0) == 0,

      competitive_dropback =
        dropback &
        coalesce(garbage_time, 0) == 0,

      competitive_run =
        designed_run &
        coalesce(garbage_time, 0) == 0
    )


  # ------------------------------------------------------------
  # 16. Penalty presence flag
  #
  # Uses the penalty column when present in the dataset.
  # ------------------------------------------------------------

  if ("penalty" %in% names(df)) {

    df <- df |>
      mutate(
        penalty_play =
          !is.na(penalty) &
          penalty != ""
      )

  }


  # ------------------------------------------------------------
  # Return cleaned dataset
  # ------------------------------------------------------------

  return(df)
}


# Offense 

## Separate Plays 

offensive_plays_subset <- function(df, team_name) {
  df |> 
    filter(offense == team_name, valid_scrimmage_play)
}

passing_off_subset <- function(df, team_name) {
  df |> filter(offense == team_name, dropback)
}

rushing_off_subset <- function(df, team_name) {
  df |> filter(offense == team_name, designed_run | scramble)
}

## Overview 

### Basic Stats Per Game

offense_stats_summary <- function(all_plays, team_name) {
  
  # --------------------------------------------------
  # 1. Identify team games and final points scored
  # --------------------------------------------------
  
  team_games <- all_plays |>
    filter(home_team == team_name | away_team == team_name) |>
    distinct(game_id, home_team, away_team, home_score, away_score)
  
  points_by_game <- team_games |>
    group_by(game_id) |>
    summarize(
      points_for = if_else(
        first(home_team) == team_name,
        max(home_score, na.rm = TRUE),
        max(away_score, na.rm = TRUE)
      ),
      .groups = "drop"
    )
  
  # --------------------------------------------------
  # 2. Offensive production by game
  #
  # total_yards:
  #   run + pass + scramble + sacks
  #
  # pass_yards:
  #   actual pass plays only
  #
  # rush_yards:
  #   designed runs + QB scrambles
  # --------------------------------------------------
  
  offense_summary <- all_plays |>
    filter(offense == team_name, valid_scrimmage_play) |>
    group_by(game_id) |>
    summarize(
      total_yards = sum(gain_loss_adj, na.rm = TRUE),
      
      pass_yards = sum(gain_loss_adj[play_type == "P"], na.rm = TRUE),
      
      rush_yards = sum(gain_loss_adj[designed_run | scramble],na.rm = TRUE),
      
      sack_yards = sum(gain_loss_adj[sack], na.rm = TRUE),
      
      .groups = "drop"
    )
  
  
  # --------------------------------------------------
  # 3. Join game-level scoring and offense
  #
  # replace_na prevents missing offensive game totals
  # from being silently removed from averages.
  # --------------------------------------------------
  
  points_by_game |>
    left_join(
      offense_summary,
      by = "game_id"
    ) |>
    mutate(
      across(
        c(total_yards, pass_yards, rush_yards, sack_yards),
        ~ tidyr::replace_na(.x, 0)
      )
    ) |>
    summarize(
      
      games = n_distinct(game_id),
      
      points_per_game = round(mean(points_for, na.rm = TRUE), 2),
      
      yards_per_game = round(mean(total_yards), 2),
      
      pass_yards_per_game = round(mean(pass_yards), 2),
      
      rush_yards_per_game = round(mean(rush_yards), 2),
      
      sack_yards_per_game = round(mean(sack_yards), 2)
    )
}

### Run vs Pass Pie Chart 

run_pass_pie_chart <- function(selected_plays, plot_title = "Run vs Pass Usage") {
  
  selected_plays <- selected_plays |>
    filter(valid_scrimmage_play)
  
  rushing_plays <- selected_plays |>
    filter(designed_run | scramble)
  
  passing_plays <- selected_plays |>
    filter(play_type %in% c("P", "sack"))
  
  total_plays <- nrow(rushing_plays) + nrow(passing_plays)
  
  if (total_plays == 0) {
    plot.new()
    title(main = plot_title)
    text(0.5, 0.5, "No run/pass plays available")
    return(invisible(NULL))
  }
  
  run_percentage <- nrow(rushing_plays) / total_plays * 100
  pass_percentage <- nrow(passing_plays) / total_plays * 100
  
  colors <- if (run_percentage > pass_percentage) {
    c("green4", "red2")
  } else if (pass_percentage > run_percentage) {
    c("red2", "green4")
  } else {
    c("yellow", "yellow")
  }
  
  pie(
    c(run_percentage, pass_percentage),
    labels = paste0(
      c("Run", "Pass"),
      " (",
      round(c(run_percentage, pass_percentage), 1),
      "%)"
    ),
    col = colors,
    main = plot_title
  )
}

### Yards Per Play Barplot 

yards_per_barplot <- function(selected_plays, plot_title = "Offensive Yards Per Play") {
  
  selected_plays <- selected_plays |>
    filter(valid_scrimmage_play)
  
  rushing_plays <- selected_plays |>
    filter(designed_run | scramble)
  
  passing_plays <- selected_plays |>
    filter(play_type %in% c("P", "sack"))
  
  yds_play <- mean(selected_plays$gain_loss_adj, na.rm = TRUE)
  yds_run <- mean(rushing_plays$gain_loss_adj, na.rm = TRUE)
  yds_pass <- mean(passing_plays$gain_loss_adj, na.rm = TRUE)
  
  yards <- c(yds_play, yds_run, yds_pass)
  yards[is.nan(yards)] <- 0
  
  # Color scale:
  # 3.0 or below = red
  # 5.5 = yellow
  # 8.0 or above = green
  get_yards_color <- function(x) {
    
    red_point <- 3.0
    avg_point <- 5.7
    green_point <- 8.0
    
    if (x <= avg_point) {
      # Red -> Yellow
      pct <- (x - red_point) / (avg_point - red_point)
      pct <- max(0, min(1, pct))
      
      rgb(
        red = 1,
        green = pct,
        blue = 0
      )
      
    } else {
      # Yellow -> Green
      pct <- (x - avg_point) / (green_point - avg_point)
      pct <- max(0, min(1, pct))
      
      rgb(
        red = 1 - pct,
        green = 1,
        blue = 0
      )
    }
  }
  
  colors <- sapply(yards, get_yards_color)
  
  y_max <- max(yards, na.rm = TRUE)
  
  if (!is.finite(y_max) || y_max <= 0) {
    y_max <- 1
  }
  
  bars <- barplot(
    height = yards,
    names.arg = c("YDS/PLAY", "YDS/RUN", "YDS/PASS"),
    col = colors,
    border = "black",
    main = plot_title,
    ylim = c(0, y_max + 1.5),
    ylab = "Yards"
  )
  
  text(
    x = bars,
    y = yards + 0.25,
    labels = round(yards, 2),
    cex = 1.25,
    pos = 3
  )
}
### Personnel Barplot

basic_personnel_plot <- function(selected_plays,
                                 col1 = "red2",
                                 col2 = "yellow",
                                 col3 = "green4") {
  
  selected_plays <- selected_plays |>
    filter(
      valid_scrimmage_play,
      !is.na(offensive_personnel_basic),
      offensive_personnel_basic != ""
    )
  
  if (nrow(selected_plays) == 0) {
    plot.new()
    title(main = "Top 5 Basic Offensive Personnel Usage")
    text(0.5, 0.5, "No offensive personnel data available")
    return(invisible(NULL))
  }
  
  selected_plays <- selected_plays |>
    mutate(
      offensive_personnel_basic = gsub(
        "\\s*\\(.*?\\)",
        "",
        offensive_personnel_basic
      )
    )
  
  off_personnel_basic <- selected_plays |>
    group_by(offensive_personnel_basic) |>
    summarize(
      plays = n(),
      percentage_use = round(plays / nrow(selected_plays) * 100, 2),
      yards_per_play = mean(gain_loss_adj, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(desc(plays)) |>
    slice_head(n = 5)
  
  get_colors <- function(values) {
    
    if (length(unique(values[!is.na(values)])) == 1) {
      return(rep("yellow", length(values)))
    }
    
    pal <- colorRampPalette(c(col1, col2, col3))(100)
    
    bins <- cut(
      values,
      breaks = seq(
        min(values, na.rm = TRUE),
        max(values, na.rm = TRUE),
        length.out = 101
      ),
      include.lowest = TRUE
    )
    
    pal[as.numeric(bins)]
  }
  
  colors <- get_colors(off_personnel_basic$percentage_use)
  
  bars <- barplot(
    off_personnel_basic$percentage_use,
    names.arg = off_personnel_basic$offensive_personnel_basic,
    ylim = c(0, max(off_personnel_basic$percentage_use) + 10),
    main = "Top 5 Basic Offensive Personnel Usage",
    col = colors,
    ylab = "Percentage of Plays Used",
    cex.names = 0.9,
    xlab = "Personnel"
  )
  
  text(
    x = bars,
    y = off_personnel_basic$percentage_use + 2,
    labels = paste0(off_personnel_basic$percentage_use, "%"),
    cex = 1,
    pos = 3
  )
}


### Formation Plot 
formation_plot <- function(offensive_plays, col1 = "red2", col2 = "yellow", col3 = "green4") {
  
  offensive_plays <- offensive_plays |>
    filter(
      valid_scrimmage_play,
      !is.na(offensive_formation_group),
      offensive_formation_group != ""
    )
  
  if (nrow(offensive_plays) == 0) {
    plot.new()
    title(main = "Top 5 Offensive Formation Group Usage")
    text(0.5, 0.5, "No offensive formation data available")
    return(invisible(NULL))
  }
  
  get_colors <- function(values) {
    
    if (length(unique(values[!is.na(values)])) == 1) {
      return(rep("yellow", length(values)))
    }
    
    pal <- colorRampPalette(c(col1, col2, col3))(100)
    
    bins <- cut(
      values,
      breaks = seq(min(values, na.rm = TRUE), max(values, na.rm = TRUE), length.out = 101),
      include.lowest = TRUE
    )
    
    pal[as.numeric(bins)]
  }
  
  off_formation_group <- offensive_plays |>
    group_by(offensive_formation_group) |>
    summarize(
      plays = n(),
      percentage_use = round(plays / nrow(offensive_plays) * 100, 2),
      .groups = "drop"
    ) |>
    arrange(desc(plays)) |>
    slice_head(n = 5) |>
    arrange(percentage_use)
  
  colors <- get_colors(off_formation_group$percentage_use)
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mar = c(5, 10, 4, 2))
  
  formation_group_plot <- barplot(
    off_formation_group$percentage_use,
    names.arg = off_formation_group$offensive_formation_group,
    xlim = c(0, max(off_formation_group$percentage_use) + 5),
    main = "Top 5 Offensive Formation Group Usage",
    col = colors,
    xlab = "Percentage of Plays Used",
    horiz = TRUE,
    las = 1,
    ylab = "Formation Group"
  )
  
  text(
    y = formation_group_plot,
    x = off_formation_group$percentage_use + 1,
    labels = paste0(off_formation_group$percentage_use, "%"),
    cex = 0.9,
    pos = 4
  )
}

### Down & Distance Chart 

down_distance_off_chart <- function(offensive_plays) {
  
  offensive_plays |>
    filter(valid_scrimmage_play, !is.na(down_distance)) |>
    group_by(down_distance) |>
    summarize(
      plays = n(),
      yards_per_play = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      avg_epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      pass_rate = round(mean(play_type %in% c("P", "sack")), 2),
      run_rate = round(mean(designed_run | scramble), 2),
      explosive_run_rate = round(mean(explosive_run | explosive_scramble, na.rm = TRUE), 2),
      explosive_pass_rate = round(mean(explosive_pass, na.rm = TRUE), 2),
      explosive_play_rate = round(mean(explosive_play, na.rm = TRUE), 2),
      .groups = "drop"
    )
}

## Pass 

### Passing Stats 

passing_stats_summary <- function(passing_plays) {
  
  passing_plays |>
    filter(pass_attempt) |>
    summarize(
      completions = sum(pass_result == "COMPLETE", na.rm = TRUE),
      attempts = n(),
      completion_percentage = round(completions / attempts * 100, 2),
      yards = sum(gain_loss_adj, na.rm = TRUE),
      ypa = round(yards / attempts, 2),
      tds = sum(!is.na(touchdown) & touchdown != "" & startsWith(touchdown, offense), na.rm = TRUE),
      interceptions = sum(!is.na(interception) & interception != ""),
      success_rate = round(mean(offensive_success, na.rm = TRUE), 2),
      epa_per_play = round(mean(expected_points_added, na.rm = TRUE), 2)
    )
}

### Heatmap

passing_heatmap <- function(passing_off, col1 = "red2", col2 = "yellow", col3 = "green4",
                            offense_defense = "Offense") {
  
  pass <- passing_off |>
    filter(pass_attempt) |>
    mutate(
      bin = cut(
        pass_depth,
        breaks = c(-Inf, 0, 5, 10, 15, 20, Inf),
        labels = c("Behind LOS", "0-5", "5-10", "10-15", "15-20", "20+"),
        right = FALSE
      )
    ) |>
    filter(!is.na(bin), pass_direction %in% c("L", "M", "R"))
  
  pass_bins <- pass |>
    group_by(bin, pass_direction) |>
    summarize(
      completions = sum(pass_result == "COMPLETE", na.rm = TRUE),
      attempts = n(),
      comp_per = round(completions / attempts * 100, 2),
      yards = sum(gain_loss_adj, na.rm = TRUE),
      tds = sum(!is.na(touchdown) & touchdown != ""),
      int = sum(!is.na(interception) & interception != ""),
      .groups = "drop"
    )
  
  passing_heatmap_data <- pass_bins |>
    mutate(
      bin = factor(bin, levels = c("Behind LOS", "0-5", "5-10", "10-15", "15-20", "20+")),
      pass_direction = factor(
        pass_direction,
        levels = c("L", "M", "R"),
        labels = c("Outside Left", "Between Numbers", "Outside Right")
      )
    ) |>
    complete(
      bin,
      pass_direction,
      fill = list(completions = 0, attempts = 0, comp_per = 0, yards = 0, tds = 0, int = 0)
    ) |>
    mutate(
      label = paste0(
        completions, "/", attempts, "\n",
        yards, " yds\n",
        tds, " TD, ", int, " INT"
      )
    )
  
  ggplot(passing_heatmap_data, aes(x = pass_direction, y = bin, fill = comp_per)) +
    geom_tile(color = "white", linewidth = 1.2) +
    geom_text(aes(label = label), color = "black", fontface = "bold", size = 4.2) +
    scale_fill_gradientn(
      colours = c(col1, col2, col3),
      values = scales::rescale(c(0, 50, 100), from = c(0, 100)),
      limits = c(0, 100),
      name = "Comp %"
    ) +
    geom_hline(yintercept = 1.5, color = "black", linewidth = 2) +
    geom_hline(yintercept = 3.5, color = "yellow", linewidth = 2) +
    labs(
      x = NULL,
      y = NULL,
      title = paste0(offense_defense, " Passing Heat Map by Depth of Target and Direction")
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(face = "bold"),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 15),
      plot.margin = margin(10, 10, 10, 10)
    )
}

### Route Tree

route_summary_table <- function(passing_plays) {
  
  passing_plays |>
    filter(route_known, !is.na(route_group), route_group != "") |>
    group_by(route_group) |>
    summarize(
      targets = n(),
      catches = sum(pass_result == "COMPLETE", na.rm = TRUE),
      yards = sum(gain_loss_adj, na.rm = TRUE),
      tds = sum(!is.na(touchdown) & touchdown != "", na.rm = TRUE),
      ints = sum(!is.na(interception) & interception != "", na.rm = TRUE),
      catch_pct = round(catches / targets * 100, 1),
      yards_per_target = round(yards / targets, 2),
      success_rate = round(mean(offensive_success, na.rm = TRUE), 2),
      avg_epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      .groups = "drop"
    ) |>
    mutate(
      target_pct = round(targets / sum(targets) * 100, 1)
    ) |>
    select(route_group, targets, target_pct, catches, catch_pct,yards, yards_per_target, tds, ints, success_rate, avg_epa) |>
    arrange(desc(targets))
}

### Coverage Performance

coverage_performance <- function(passing_plays) {
  
  passing_plays |>
    filter(coverage_known, !is.na(coverage_type)) |>
    group_by(coverage_type) |>
    summarize(
      plays = n(),
      yards_allowed_per_play = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      avg_epa_allowed = round(mean(expected_points_added, na.rm = TRUE), 2),
      success_rate_allowed = round(mean(offensive_success, na.rm = TRUE), 2),
      explosive_play_rate = round(mean(explosive_play, na.rm = TRUE), 2),
      .groups = "drop"
    )
}

### Sacks 

sacks_down_distance <- function(passing_plays) {
  passing_plays |> 
    filter(dropback, !is.na(down_distance)) |>
    group_by(down_distance) |>
    summarize(
      dropbacks = n(),
      sacks = sum(play_type == "sack", na.rm = TRUE),
      sack_rate = round(sacks / dropbacks * 100, 1),
      pressures = sum(!is.na(quarterback_pressure) & trimws(quarterback_pressure) != ""),
      pressure_rate = round(pressures / dropbacks * 100, 1),
      avg_epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      .groups = "drop"
    )
}

### Blitz Protections

blitz_protections <- function(passing_plays) {
  passing_plays |>
    filter(dropback, !is.na(blitz)) |>
    group_by(blitz_type = if_else(blitz == 1, "Blitz", "No Blitz")) |>
    summarize(
      dropbacks = n(),
      sacks = sum(sack, na.rm = TRUE),
      sack_rate = round(sacks / dropbacks * 100, 1),
      pressures = sum(!is.na(quarterback_pressure) & trimws(quarterback_pressure) != ""),
      pressure_rate = round(pressures / dropbacks * 100, 1),
      yards_per_play = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      avg_epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      .groups = "drop"
    )
}


### Pressure Heatmap

pressure_source_rate_heatmap <- function(passing_plays) {
  
  dropbacks <- passing_plays |>
    filter(
      play_type %in% c("P", "sack"),
      !is.na(offensive_line_on_field),
      offensive_line_on_field != ""
    )
  
  if (nrow(dropbacks) == 0) {
    plot.new()
    title(main = "Pressure and Sack Rates by Protection Position")
    text(0.5, 0.5, "No passing plays available")
    return()
  }
  
  # --------------------------------------------------
  # OL map
  # Assumes offensive_line_on_field is ordered:
  # LT; LG; C; RG; RT
  # --------------------------------------------------
  ol_map <- dropbacks |>
    select(play_id, offensive_line_on_field) |>
    distinct() |>
    tidyr::separate(
      offensive_line_on_field,
      into = c("LT", "LG", "C", "RG", "RT"),
      sep = ";\\s*",
      fill = "right",
      extra = "drop"
    ) |>
    mutate(
      across(
        c(LT, LG, C, RG, RT),
        ~ stringr::str_trim(.x)
      )
    ) |>
    tidyr::pivot_longer(
      cols = c(LT, LG, C, RG, RT),
      names_to = "protection_position",
      values_to = "jersey"
    ) |>
    filter(!is.na(jersey), jersey != "")
  
  
  # --------------------------------------------------
  # RB map
  # --------------------------------------------------
  rb_map <- dropbacks |>
    select(play_id, running_backs) |>
    distinct() |>
    filter(
      !is.na(running_backs),
      running_backs != ""
    ) |>
    tidyr::separate_rows(running_backs, sep = ";") |>
    mutate(
      jersey = stringr::str_extract(running_backs, "\\d+"),
      protection_position = "RB"
    ) |>
    select(play_id, jersey, protection_position)
  
  
  # --------------------------------------------------
  # TE map
  # --------------------------------------------------
  te_map <- dropbacks |>
    select(play_id, tight_ends) |>
    distinct() |>
    filter(
      !is.na(tight_ends),
      tight_ends != ""
    ) |>
    tidyr::separate_rows(tight_ends, sep = ";") |>
    mutate(
      jersey = stringr::str_extract(tight_ends, "\\d+"),
      protection_position = "TE"
    ) |>
    select(play_id, jersey, protection_position)
  
  
  protector_map <- bind_rows(
    ol_map,
    rb_map,
    te_map
  ) |>
    mutate(
      jersey = stringr::str_trim(jersey)
    ) |>
    filter(
      !is.na(jersey),
      jersey != ""
    ) |>
    distinct()
  
  
  # --------------------------------------------------
  # Pressure allowed players
  # Handles multiple players:
  # "CALA 55; CALA 64"
  # --------------------------------------------------
  pressure_allowed <- dropbacks |>
    transmute(
      play_id,
      pressure_allowed = coalesce(
        na_if(quarterback_pressure_allowed, ""),
        na_if(beaten_by_defender_allowed, "")
      ),
      sack_allowed = play_type == "sack" | pass_rush_result == "SACK"
    ) |>
    filter(
      !is.na(pressure_allowed),
      pressure_allowed != ""
    ) |>
    tidyr::separate_rows(pressure_allowed, sep = ";") |>
    mutate(
      pressure_allowed = stringr::str_squish(pressure_allowed),
      jersey = stringr::str_extract(pressure_allowed, "\\d+$")
    ) |>
    filter(
      !is.na(jersey),
      jersey != ""
    ) |>
    left_join(
      protector_map,
      by = c("play_id", "jersey")
    ) |>
    mutate(
      protection_position = ifelse(
        is.na(protection_position),
        "Other",
        protection_position
      )
    ) |>
    transmute(
      play_id,
      protection_position,
      sack_allowed
    )
  
  
  # --------------------------------------------------
  # Unblocked pressure bucket
  # --------------------------------------------------
  unblocked_pressures <- dropbacks |>
    filter(
      !is.na(unblocked_pressure),
      unblocked_pressure != ""
    ) |>
    tidyr::separate_rows(unblocked_pressure, sep = ";") |>
    transmute(
      play_id,
      protection_position = "Unblocked",
      sack_allowed = play_type == "sack" | pass_rush_result == "SACK"
    )
  
  
  pressure_data <- bind_rows(
    pressure_allowed,
    unblocked_pressures
  )
  
  if (nrow(pressure_data) == 0) {
    plot.new()
    title(main = "Pressure and Sack Rates by Protection Position")
    text(0.5, 0.5, "No pressure events available")
    return()
  }
  
  total_dropbacks <- n_distinct(dropbacks$play_id)
  
  position_levels <- c(
    "LT",
    "LG",
    "C",
    "RG",
    "RT",
    "TE",
    "RB",
    "Unblocked",
    "Other"
  )
  
  
  pressure_summary <- pressure_data |>
    group_by(protection_position) |>
    summarize(
      pressures = n(),
      sacks = sum(sack_allowed, na.rm = TRUE),
      .groups = "drop"
    ) |>
    complete(
      protection_position = position_levels,
      fill = list(
        pressures = 0,
        sacks = 0
      )
    ) |>
    mutate(
      pressure_rate = pressures / total_dropbacks,
      sack_rate = sacks / total_dropbacks
    )
  
  
  heatmap_data <- pressure_summary |>
    select(
      protection_position,
      pressure_rate,
      sack_rate
    ) |>
    pivot_longer(
      cols = c(pressure_rate, sack_rate),
      names_to = "metric",
      values_to = "rate"
    ) |>
    mutate(
      metric = recode(
        metric,
        pressure_rate = "Pressure Rate",
        sack_rate = "Sack Rate"
      ),
      protection_position = factor(
        protection_position,
        levels = position_levels
      ),
      metric = factor(
        metric,
        levels = c("Sack Rate", "Pressure Rate")
      )
    ) |>
    group_by(metric) |>
    mutate(
      scaled_rate = case_when(
        metric == "Pressure Rate" ~ pmin(rate / 0.10, 1),
        metric == "Sack Rate" ~ pmin(rate / 0.02, 1),
        TRUE ~ 0
      )
    ) |>
    ungroup()
  
  lg <- ol_map |>
    filter(protection_position == "LG")
  
  unique(lg$jersey)
  
  dropbacks |>
    transmute(
      play_id,
      pressure_allowed = coalesce(
        na_if(quarterback_pressure_allowed, ""),
        na_if(beaten_by_defender_allowed, "")
      ),
      sack_allowed = play_type == "sack" | pass_rush_result == "SACK"
    ) |>
    filter(
      !is.na(pressure_allowed),
      pressure_allowed != ""
    ) |>
    tidyr::separate_rows(pressure_allowed, sep = ";") |>
    mutate(
      pressure_allowed = stringr::str_squish(pressure_allowed),
      jersey = stringr::str_extract(pressure_allowed, "\\d+$")
    ) |>
    filter(
      !is.na(jersey),
      jersey != ""
    ) |>
    left_join(
      protector_map,
      by = c("play_id", "jersey")
    ) |>
    mutate(
      protection_position = ifelse(
        is.na(protection_position),
        "Other",
        protection_position
      )
    ) |>
    transmute(
      play_id,
      protection_position,
      jersey,
      sack_allowed
    ) |>
    group_by(jersey) |>
    summarize(
      pressures = n(),
      sacks = sum(sack_allowed, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      pressure_rate = pressures / total_dropbacks,
      sack_rate = sacks / total_dropbacks
    ) |> arrange(desc(pressures))
  
  ggplot(
    heatmap_data,
    aes(
      x = protection_position,
      y = metric,
      fill = scaled_rate
    )
  ) +
    geom_tile(
      color = "white",
      linewidth = 1.25
    ) +
    geom_text(
      aes(
        label = scales::percent(rate, accuracy = 0.1),
        color = scaled_rate > 0.70
      ),
      size = 3.8,
      fontface = "bold"
    ) +
    scale_color_manual(
      values = c("black", "white"),
      guide = "none"
    ) +
    scale_fill_gradientn(
      colors = c("green4", "yellow", "red2"),
      limits = c(0, 1),
      breaks = c(0, 0.5, 1),
      labels = c("Low", "Average", "High")
    ) +
    labs(
      title = "Pressure and Sack Rates by Position",
      subtitle = "Rates per team dropback",
      x = NULL,
      y = NULL,
      fill = "Pressure Allowed"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(
        face = "bold",
        size = 9,
        angle = 0
      ),
      axis.text.y = element_text(
        face = "bold",
        size = 10
      ),
      plot.title = element_text(
        face = "bold",
        size = 15
      ),
      plot.subtitle = element_text(
        size = 10
      ),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      legend.key.width = unit(1.4, "cm"),
      plot.margin = margin(10, 10, 10, 10)
    )
}

## Run 


### Rushing Stats 

rushing_stats_summary <- function(rushing_plays) {
  
  rushing_plays |>
    filter(valid_scrimmage_play, designed_run | scramble) |>
    summarize(
      attempts = n(),
      yards = sum(gain_loss_adj, na.rm = TRUE),
      ypc = round(yards / attempts, 2),
      tds = sum(!is.na(touchdown) & touchdown != "" & startsWith(touchdown, offense), na.rm = TRUE),
      fumbles_lost = sum(!is.na(fumble) & fumble != "" & !is.na(fumble_recovery) & fumble_recovery != "" & fumble != fumble_recovery),
      success_rate = round(mean(offensive_success, na.rm = TRUE), 2),
      epa_per_play = round(mean(expected_points_added, na.rm = TRUE), 2)
    )
}

### Concept Success Rate 

run_concept_success_plot <- function(rushing_plays, col1 = "red2",col2 = "yellow", col3 = "green4") {
  
  concept_summary <- rushing_plays |>
    filter(
      valid_scrimmage_play,
      designed_run | scramble,
      !is.na(primary_run_concept),
      primary_run_concept != ""
    ) |>
    group_by(primary_run_concept) |>
    summarize(
      plays = n(),
      success_rate = round(mean(offensive_success, na.rm = TRUE), 2),
      .groups = "drop"
    ) |>
    arrange(success_rate)
  
  if (nrow(concept_summary) == 0) {
    plot.new()
    title(main = "Run Concept Success Rate")
    text(0.5, 0.5, "No run concepts available")
    return()
  }
  
  get_colors <- function(values) {
    if (length(unique(values[!is.na(values)])) == 1) {
      return(rep("yellow", length(values)))
    }
    
    pal <- colorRampPalette(c(col1, col2, col3))(100)
    
    bins <- cut(
      values,
      breaks = seq(min(values, na.rm = TRUE), max(values, na.rm = TRUE), length.out = 101),
      include.lowest = TRUE
    )
    
    pal[as.numeric(bins)]
  }
  
  colors <- get_colors(concept_summary$success_rate)
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mar = c(5, 9, 4, 3))
  
  bars <- barplot(
    height = concept_summary$success_rate,
    names.arg = concept_summary$primary_run_concept,
    horiz = TRUE,
    las = 1,
    col = colors,
    xlim = c(0, 1),
    main = "Run Concept Success Rate",
    xlab = "Success Rate",
    ylab = "",
    cex.names = 0.9
  )
  
  text(
    y = bars,
    x = concept_summary$success_rate + 0.03,
    labels = paste0(round(concept_summary$success_rate * 100, 1), "%"),
    cex = 0.9,
    pos = 4
  )
}

### Run Direction 

run_direction_plot <- function(rushing_off, col1 = "red2", col2 = "yellow", col3 = "green4",
                               offense_defense = "Offense") {
  
  plot_order <- c(
    "JET SWEEP / END AROUND L",
    "LE", "LT", "LG", "ML", "MR", "RG", "RT", "RE",
    "JET SWEEP / END AROUND R",
    "QB SCRAMBLE"
  )
  
  run_direction_off <- rushing_off |>
    filter(valid_scrimmage_play, designed_run | scramble, !is.na(actual_poa), actual_poa != "") |>
    mutate(
      actual_poa = case_when(
        actual_poa %in% c("JET SWEEP LEFT", "END AROUND - LEFT", "REVERSE LEFT") ~ "JET SWEEP / END AROUND L",
        actual_poa %in% c("JET SWEEP RIGHT", "END AROUND - RIGHT", "REVERSE - RIGHT") ~ "JET SWEEP / END AROUND R",
        actual_poa == "QB SCRAMBLE" ~ "QB SCRAMBLE",
        TRUE ~ actual_poa
      )
    ) |>
    group_by(actual_poa) |>
    summarize(
      plays_used = n(),
      total_yards = sum(gain_loss_adj, na.rm = TRUE),
      yards_per_carry = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      tds = sum(!is.na(touchdown) & touchdown != ""),
      .groups = "drop"
    )
  
  plot_df <- run_direction_off |>
    right_join(tibble(actual_poa = plot_order), by = "actual_poa") |>
    mutate(
      plays_used = replace_na(plays_used, 0),
      total_yards = replace_na(total_yards, 0),
      yards_per_carry = replace_na(yards_per_carry, 0),
      tds = replace_na(tds, 0),
      actual_poa = factor(actual_poa, levels = plot_order)
    ) |>
    arrange(actual_poa) |>
    mutate(
      x = row_number(),
      xmin = x - 0.48,
      xmax = x + 0.48,
      ymin = 0,
      ymax = 1,
      label = paste0(
        plays_used, " ATT\n",
        sprintf("%.1f", yards_per_carry), " YPC\n",
        total_yards, " YDS\n",
        tds, " TD"
      )
    )
  
  scale_mid <- 4.5
  max_deviation <- max(abs(plot_df$yards_per_carry - scale_mid), na.rm = TRUE)
  
  if (!is.finite(max_deviation) || max_deviation == 0) {
    max_deviation <- 1
  }
  
  scale_limits <- c(
    scale_mid - max_deviation,
    scale_mid + max_deviation
  )
  
  ggplot(plot_df) +
    geom_rect(
      aes(
        xmin = xmin,
        xmax = xmax,
        ymin = ymin,
        ymax = ymax,
        fill = yards_per_carry
      ),
      color = "black",
      linewidth = 0.6
    ) +
    geom_text(
      aes(x = x, y = 0.57, label = label),
      size = 3.3,
      fontface = "bold",
      lineheight = 0.95
    ) +
    geom_text(
      data = plot_df |>
        filter(!actual_poa %in% c(
          "JET SWEEP / END AROUND L",
          "JET SWEEP / END AROUND R",
          "QB SCRAMBLE"
        )),
      aes(x = x, y = -0.13, label = actual_poa),
      size = 4.2,
      fontface = "bold"
    ) +
    geom_text(
      data = plot_df |>
        filter(actual_poa %in% c(
          "JET SWEEP / END AROUND L",
          "JET SWEEP / END AROUND R",
          "QB SCRAMBLE"
        )),
      aes(x = x, y = -0.23, label = actual_poa),
      angle = 55,
      size = 3.1,
      fontface = "bold",
      vjust = 0.5,
      hjust = 0.5
    ) +
    scale_fill_gradient2(
      low = col1,
      mid = col2,
      high = col3,
      midpoint = 4.5,
      limits = scale_limits,
      name = "Yards/Carry"
    ) +
    coord_cartesian(
      xlim = c(0.45, nrow(plot_df) + 0.55),
      ylim = c(-0.30, 1.05),
      clip = "off"
    ) +
    labs(
      title = paste0(offense_defense, " Run Direction Breakdown")
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 18,
        face = "bold",
        hjust = 0.5,
        margin = margin(b = 8)
      ),
      legend.position = "bottom",
      legend.title = element_text(size = 11, face = "bold"),
      legend.text = element_text(size = 9),
      legend.key.width = unit(1.4, "cm"),
      legend.key.height = unit(0.25, "cm"),
      plot.margin = margin(12, 25, 45, 25)
    )
}
### Yards Contact 

yards_contact_plot <- function(rushing_plays) {
  
  contact_summary <- rushing_plays |>
    filter(valid_scrimmage_play, designed_run | scramble, !is.na(yards_after_contact), !is.na(gain_loss_adj)) |>
    mutate(yards_before_contact = gain_loss_adj - yards_after_contact) |>
    summarize(
      yards_before_contact = mean(yards_before_contact, na.rm = TRUE),
      yards_after_contact = mean(yards_after_contact, na.rm = TRUE)
    )
  
  if (!is.finite(contact_summary$yards_before_contact) ||
      !is.finite(contact_summary$yards_after_contact)) {
    plot.new()
    title(main = "Rushing Yards Before/After Contact")
    text(0.5, 0.5, "No contact yardage data available")
    return(invisible(NULL))
  }
  
  yards_matrix <- matrix(
    c(contact_summary$yards_before_contact, contact_summary$yards_after_contact),
    nrow = 2
  )
  
  rownames(yards_matrix) <- c("Before Contact", "After Contact")
  
  y_max <- sum(yards_matrix)
  
  if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  
  barplot(
    yards_matrix,
    beside = FALSE,
    col = c("gray80", "green4"),
    names.arg = "Rush Yards",
    main = "Rushing Yards Before/After Contact",
    ylab = "Yards Per Rush",
    ylim = c(0, y_max + 1),
    legend.text = rownames(yards_matrix),
    args.legend = list(x = "topright")
  )
  
  text(
    x = 0.7,
    y = contact_summary$yards_before_contact / 2,
    labels = round(contact_summary$yards_before_contact, 2)
  )
  
  text(
    x = 0.7,
    y = contact_summary$yards_before_contact + contact_summary$yards_after_contact / 2,
    labels = round(contact_summary$yards_after_contact, 2)
  )
}


## Run Vs D_Fronts 
run_vs_fronts <- function(rushing_plays) {
  
  rushing_plays <- rushing_plays |>
    filter(
      valid_scrimmage_play,
      designed_run | scramble,
      !is.na(defensive_front_name),
      defensive_front_name != ""
    )
  
  total_plays <- nrow(rushing_plays)
  
  if (total_plays == 0) {
    return(tibble())
  }
  
  rushing_plays |>
    group_by(defensive_front_name) |>
    summarize(
      plays = n(),
      yards = sum(gain_loss_adj, na.rm = TRUE),
      ypc = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      success_rate = round(mean(offensive_success, na.rm = TRUE), 2),
      usage_rate = round(plays / total_plays * 100, 1),
      explosive_run_rate = round(mean(explosive_run | explosive_scramble, na.rm = TRUE) * 100, 1),
      negative_play_rate = round(mean(gain_loss_adj < 0, na.rm = TRUE) * 100, 1),
      stuff_rate = round(mean(gain_loss_adj <= 0, na.rm = TRUE) * 100, 1),
      avg_box_players = round(mean(box_players_count, na.rm = TRUE), 2),
      .groups = "drop"
    ) |>
    arrange(desc(plays))
}

# Defense 

## Separate Plays 

defensive_plays_subset <- function(df, team_name) {
  df |>
    filter(defense == team_name, valid_scrimmage_play)
}

passing_def_subset <- function(df, team_name) {
  df |>
    filter(defense == team_name, dropback)
}

rushing_def_subset <- function(df, team_name) {
  df |>
    filter(defense == team_name, designed_run | scramble)
}

## Overview 

### Basic Stats Per Game

defense_stats_summary <- function(all_plays, team_name) {
  
  team_games <- all_plays |>
    filter(home_team == team_name | away_team == team_name) |>
    group_by(game_id) |>
    summarize(
      home_team = first(home_team),
      away_team = first(away_team),
      home_score = max(home_score, na.rm = TRUE),
      away_score = max(away_score, na.rm = TRUE),
      .groups = "drop"
    )
  
  points_by_game <- team_games |>
    mutate(
      points_allowed = ifelse(home_team == team_name, away_score, home_score)
    ) |>
    select(game_id, points_allowed)
  
  defense_summary <- all_plays |>
    filter(defense == team_name, valid_scrimmage_play) |>
    group_by(game_id) |>
    summarize(
      total_yards_allowed = sum(gain_loss_adj, na.rm = TRUE),
      pass_yards_allowed = sum(gain_loss_adj[play_type == "P"], na.rm = TRUE),
      rush_yards_allowed = sum(gain_loss_adj[designed_run | scramble], na.rm = TRUE),
      sack_yards = sum(gain_loss_adj[sack], na.rm = TRUE),
      .groups = "drop"
    )
  
  points_by_game |>
    left_join(defense_summary, by = "game_id") |>
    mutate(
      across(
        c(total_yards_allowed, pass_yards_allowed, rush_yards_allowed, sack_yards),
        ~ replace_na(.x, 0)
      )
    ) |>
    summarize(
      games = n_distinct(game_id),
      points_allowed_per_game = round(mean(points_allowed, na.rm = TRUE), 2),
      yards_allowed_per_game = round(mean(total_yards_allowed), 2),
      pass_yards_allowed_per_game = round(mean(pass_yards_allowed), 2),
      rush_yards_allowed_per_game = round(mean(rush_yards_allowed), 2),
      sack_yards_per_game = round(mean(sack_yards), 2)
    )
}

### Defense Package Pie Chart 

d_package_plot <- function(defensive_plays) {
  
  defensive_plays <- defensive_plays |>
    filter(
      valid_scrimmage_play,
      !is.na(def_package),
      def_package != ""
    )
  
  if (nrow(defensive_plays) == 0) {
    plot.new()
    title(main = "Defensive Package Usage")
    text(0.5, 0.5, "No defensive package data available")
    return(invisible(NULL))
  }
  
  get_colors <- function(values) {
    
    if (length(unique(values[!is.na(values)])) == 1) {
      return(rep("yellow", length(values)))
    }
    
    pal <- colorRampPalette(c("red2", "yellow", "green4"))(100)
    
    bins <- cut(
      values,
      breaks = seq(min(values, na.rm = TRUE), max(values, na.rm = TRUE), length.out = 101),
      include.lowest = TRUE
    )
    
    pal[as.numeric(bins)]
  }
  
  d_package_summary <- defensive_plays |>
    group_by(def_package) |>
    summarize(
      plays = n(),
      percentage_use = round(plays / nrow(defensive_plays) * 100, 2),
      yards_per_play = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      epa = round(mean(expected_points_added, na.rm = TRUE), 2),
      .groups = "drop"
    ) |>
    arrange(desc(percentage_use))
  
  colors <- get_colors(d_package_summary$percentage_use)
  
  pie(
    d_package_summary$percentage_use,
    labels = paste0(
      d_package_summary$def_package,
      "\n",
      d_package_summary$percentage_use,
      "%"
    ),
    col = colors,
    main = "Defensive Package Usage"
  )
}

### Down Distance Chart 

down_distance_def_chart <- function(defensive_plays) {
  
  defensive_plays |>
    filter(valid_scrimmage_play, !is.na(down_distance)) |>
    group_by(down_distance) |>
    summarize(
      plays = n(),
      yards_per_play = round(mean(gain_loss_adj, na.rm = TRUE), 2),
      avg_epa_allowed = round(mean(expected_points_added, na.rm = TRUE), 2),
      success_rate_allowed = round(mean(offensive_success, na.rm = TRUE), 2),
      explosive_play_rate = round(mean(explosive_play, na.rm = TRUE), 2),
      blitz_rate = round(mean(blitz, na.rm = TRUE), 2),
      stunt_rate = round(mean(stunt, na.rm = TRUE), 2),
      avg_box_players = round(mean(box_players_count, na.rm = TRUE), 2),
      .groups = "drop"
    )
}

## Pass 

### Man vs Zone 

man_vs_zone_use <- function(passing_defense) {
  
  passing_defense |>
    filter(
      dropback,
      coverage_known,
      !is.na(coverage_type),
      !is.na(down_distance)
    ) |>
    count(
      down_distance,
      coverage_type,
      name = "coverage_count"
    ) |>
    group_by(down_distance) |>
    mutate(
      coverage_pct = round(coverage_count / sum(coverage_count) * 100, 1)
    ) |>
    ungroup() |>
    select(
      down_distance,
      coverage_type,
      coverage_pct
    ) |>
    pivot_wider(
      names_from = coverage_type,
      values_from = coverage_pct,
      values_fill = 0
    )
}

## Run 
