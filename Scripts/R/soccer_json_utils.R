suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
  library(jsonlite)
})

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

scalarize <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA)
  }

  if (is.list(x) && length(x) == 1) {
    x <- x[[1]]
  }

  if (length(x) == 1) {
    return(x[[1]])
  }

  x
}

infer_defense_side <- function(attack_side) {
  if (is.na(attack_side)) {
    stop("meta.team is missing.")
  }

  if (attack_side == "home team") {
    return("away team")
  }

  if (attack_side == "away team") {
    return("home team")
  }

  stop(sprintf("Unexpected team label: %s", attack_side))
}

parse_attack_json <- function(json_file, position_map = NULL) {
  attack_raw <- jsonlite::fromJSON(json_file, simplifyVector = FALSE)
  meta <- attack_raw$meta %||% list()
  frames <- attack_raw$frames %||% list()

  if (length(frames) == 0) {
    stop(sprintf("No frames found in %s", json_file))
  }

  meta_out <- list(
    attack_id = as.character(scalarize(meta$attack_id) %||% NA_character_),
    team = as.character(scalarize(meta$team) %||% NA_character_),
    success_shot = as.logical(scalarize(meta$success_shot) %||% NA),
    success_goal = as.logical(scalarize(meta$success_goal) %||% NA)
  )

  ball_tbl <- map_dfr(frames, function(fr) {
    tibble(
      frame = as.integer(scalarize(fr$frame)),
      period = as.integer(scalarize(fr$period)),
      x = as.numeric(scalarize(fr$ball$x_att)),
      y = as.numeric(scalarize(fr$ball$y_att))
    )
  }) %>%
    arrange(frame)

  players_tbl <- map_dfr(frames, function(fr) {
    frame_id <- as.integer(scalarize(fr$frame))
    period_id <- as.integer(scalarize(fr$period))
    players <- fr$players %||% list()

    map_dfr(players, function(pl) {
      pid <- as.character(scalarize(pl$player_id))
      pos <- NA_character_

      if (!is.null(position_map) && pid %in% names(position_map)) {
        pos <- position_map[[pid]]
      }

      tibble(
        frame = frame_id,
        period = period_id,
        player_id = pid,
        team_side = as.character(scalarize(pl$team_side)),
        is_detected = as.logical(scalarize(pl$is_detected)),
        x = as.numeric(scalarize(pl$x_att)),
        y = as.numeric(scalarize(pl$y_att)),
        position = pos
      )
    })
  })

  list(
    meta = meta_out,
    players = players_tbl,
    ball = ball_tbl
  )
}

compute_group_com <- function(players_df, position_group) {
  if (nrow(players_df) == 0) {
    return(c(NA_real_, NA_real_))
  }

  group_df <- players_df %>%
    filter(!is.na(position), position %in% position_group)

  if (nrow(group_df) == 0) {
    return(c(NA_real_, NA_real_))
  }

  c(
    mean(group_df$x, na.rm = TRUE),
    mean(group_df$y, na.rm = TRUE)
  )
}

compute_angle_deg <- function(back_com, mid_com, front_com) {
  if (any(!is.finite(c(back_com, mid_com, front_com)))) {
    return(NA_real_)
  }

  v1 <- mid_com - back_com
  v2 <- front_com - mid_com
  n1 <- sqrt(sum(v1^2))
  n2 <- sqrt(sum(v2^2))

  if (n1 < 1e-9 || n2 < 1e-9) {
    return(NA_real_)
  }

  cval <- sum(v1 * v2) / (n1 * n2)
  cval <- max(-1, min(1, cval))
  acos(cval) * 180 / pi
}

position_groups_default <- function() {
  list(
    back = c("LB", "LCB", "CB", "RCB", "RB", "LWB", "RWB"),
    mid = c("DM", "LDM", "RDM", "CM", "LCM", "RCM", "LM", "RM", "AM", "LAM", "RAM"),
    front = c("CF", "ST", "LW", "RW", "LF", "RF")
  )
}

resolve_data_dir <- function(default_dir = file.path("Data", "2017461windows")) {
  env_dir <- Sys.getenv("SOCCER_DATA_DIR", unset = "")
  if (nzchar(env_dir)) {
    return(env_dir)
  }
  default_dir
}

resolve_out_dir <- function(data_dir) {
  env_out <- Sys.getenv("SOCCER_OUT_DIR", unset = "")
  if (nzchar(env_out)) {
    return(env_out)
  }
  file.path(data_dir, "out")
}
