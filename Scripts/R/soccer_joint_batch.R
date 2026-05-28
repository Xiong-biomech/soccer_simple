suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(readxl)
  library(ggplot2)
  library(tidyr)
  library(tibble)
})

source(file.path("Scripts", "R", "soccer_json_utils.R"))

# ---------- SETTINGS ----------
data_dir <- resolve_data_dir()
out_dir <- resolve_out_dir(data_dir)
pad <- 5
snap_frame_mode <- "middle"   # middle, first, last
use_detected_only <- TRUE

snap_frame_mode_env <- Sys.getenv("SOCCER_SNAP_FRAME_MODE", unset = "")
if (nzchar(snap_frame_mode_env)) {
  snap_frame_mode <- snap_frame_mode_env
}

use_detected_only_env <- tolower(Sys.getenv("SOCCER_USE_DETECTED_ONLY", unset = ""))
if (use_detected_only_env %in% c("true", "false")) {
  use_detected_only <- identical(use_detected_only_env, "true")
}

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

pos_xlsx <- file.path(data_dir, "position.xlsx")
if (!file.exists(pos_xlsx)) {
  stop(sprintf("Missing mapping file: %s", pos_xlsx))
}

position_tbl <- readxl::read_excel(pos_xlsx) %>%
  transmute(
    player_id = as.character(player_id),
    player_position = as.character(player_position)
  ) %>%
  distinct(player_id, .keep_all = TRUE)

if (!all(c("player_id", "player_position") %in% names(position_tbl))) {
  stop("position.xlsx must have columns: player_id, player_position")
}

position_map <- setNames(position_tbl$player_position, position_tbl$player_id)
groups <- position_groups_default()

json_files <- list.files(
  path = data_dir,
  pattern = "^attack_.*\\.json$",
  full.names = TRUE
)

if (length(json_files) == 0) {
  stop(sprintf("No attack_*.json files found in %s", data_dir))
}

process_one_attack <- function(json_file) {
  parsed <- parse_attack_json(json_file, position_map = position_map)
  players <- parsed$players
  ball <- parsed$ball
  meta <- parsed$meta

  frame_ids <- sort(unique(ball$frame))
  n_t <- length(frame_ids)

  pick_snap_frame <- function(mode, ids) {
    if (mode == "first") {
      return(ids[1])
    }
    if (mode == "last") {
      return(ids[length(ids)])
    }
    ids[round(length(ids) / 2)]
  }

  snap_frame <- pick_snap_frame(snap_frame_mode, frame_ids)
  defend_side <- infer_defense_side(meta$team)

  attack_back <- matrix(NA_real_, nrow = n_t, ncol = 2)
  attack_mid <- matrix(NA_real_, nrow = n_t, ncol = 2)
  attack_front <- matrix(NA_real_, nrow = n_t, ncol = 2)
  attack_angle <- rep(NA_real_, n_t)

  def_back <- matrix(NA_real_, nrow = n_t, ncol = 2)
  def_mid <- matrix(NA_real_, nrow = n_t, ncol = 2)
  def_front <- matrix(NA_real_, nrow = n_t, ncol = 2)
  def_angle <- rep(NA_real_, n_t)

  ball_xy <- matrix(NA_real_, nrow = n_t, ncol = 2)
  periods <- rep(NA_integer_, n_t)

  for (idx in seq_along(frame_ids)) {
    frame_id <- frame_ids[idx]

    cur_players <- players %>% filter(frame == frame_id)
    cur_ball <- ball %>% filter(frame == frame_id)

    periods[idx] <- cur_ball$period[1]
    ball_xy[idx, ] <- c(cur_ball$x[1], cur_ball$y[1])

    attack_players <- cur_players %>% filter(team_side == meta$team)
    defense_players <- cur_players %>% filter(team_side == defend_side)

    if (use_detected_only) {
      attack_players <- attack_players %>% filter(is_detected)
      defense_players <- defense_players %>% filter(is_detected)
    }

    attack_back[idx, ] <- compute_group_com(attack_players, groups$back)
    attack_mid[idx, ] <- compute_group_com(attack_players, groups$mid)
    attack_front[idx, ] <- compute_group_com(attack_players, groups$front)
    attack_angle[idx] <- compute_angle_deg(
      attack_back[idx, ],
      attack_mid[idx, ],
      attack_front[idx, ]
    )

    def_back[idx, ] <- compute_group_com(defense_players, groups$back)
    def_mid[idx, ] <- compute_group_com(defense_players, groups$mid)
    def_front[idx, ] <- compute_group_com(defense_players, groups$front)
    def_angle[idx] <- compute_angle_deg(
      def_back[idx, ],
      def_mid[idx, ],
      def_front[idx, ]
    )
  }

  attack_id_safe <- meta$attack_id
  if (is.na(attack_id_safe) || attack_id_safe == "") {
    attack_id_safe <- tools::file_path_sans_ext(basename(json_file))
  }

  out_tbl <- tibble(
    attack_file = basename(json_file),
    attack_id = attack_id_safe,
    attack_side = meta$team,
    defense_side = defend_side,
    success_shot = meta$success_shot,
    success_goal = meta$success_goal,
    frame = frame_ids,
    period = periods,
    ball_x = ball_xy[, 1],
    ball_y = ball_xy[, 2],
    attack_back_x = attack_back[, 1],
    attack_back_y = attack_back[, 2],
    attack_mid_x = attack_mid[, 1],
    attack_mid_y = attack_mid[, 2],
    attack_front_x = attack_front[, 1],
    attack_front_y = attack_front[, 2],
    attack_angle_deg = attack_angle,
    def_back_x = def_back[, 1],
    def_back_y = def_back[, 2],
    def_mid_x = def_mid[, 1],
    def_mid_y = def_mid[, 2],
    def_front_x = def_front[, 1],
    def_front_y = def_front[, 2],
    def_angle_deg = def_angle
  )

  csv_out <- file.path(out_dir, sprintf("%s_teamCOM_angle.csv", attack_id_safe))
  readr::write_csv(out_tbl, csv_out)

  snap_idx <- which(frame_ids == snap_frame)[1]
  current_players <- players %>% filter(frame == snap_frame)

  xlims <- range(c(players$x, ball$x), na.rm = TRUE) + c(-pad, pad)
  ylims <- range(c(players$y, ball$y), na.rm = TRUE) + c(-pad, pad)

  chain_tbl <- bind_rows(
    tibble(
      side = "attack",
      group = c("back", "mid", "front"),
      x = c(attack_back[snap_idx, 1], attack_mid[snap_idx, 1], attack_front[snap_idx, 1]),
      y = c(attack_back[snap_idx, 2], attack_mid[snap_idx, 2], attack_front[snap_idx, 2])
    ),
    tibble(
      side = "defense",
      group = c("back", "mid", "front"),
      x = c(def_back[snap_idx, 1], def_mid[snap_idx, 1], def_front[snap_idx, 1]),
      y = c(def_back[snap_idx, 2], def_mid[snap_idx, 2], def_front[snap_idx, 2])
    )
  ) %>%
    filter(is.finite(x), is.finite(y)) %>%
    mutate(group = factor(group, levels = c("back", "mid", "front")))

  ball_snap <- ball %>% filter(frame == snap_frame)

  p <- ggplot() +
    geom_point(
      data = current_players,
      aes(x = x, y = y, color = team_side),
      size = 2.2,
      alpha = 0.85
    ) +
    geom_path(
      data = chain_tbl,
      aes(x = x, y = y, color = side, group = side),
      linewidth = 1
    ) +
    geom_point(
      data = chain_tbl,
      aes(x = x, y = y, shape = group, color = side),
      size = 3
    ) +
    geom_point(
      data = ball_snap,
      aes(x = x, y = y),
      shape = 8,
      size = 4,
      color = "black"
    ) +
    coord_fixed(xlim = xlims, ylim = ylims) +
    labs(
      title = sprintf(
        "%s | frame %d | attack=%s (shot=%s goal=%s)",
        attack_id_safe,
        snap_frame,
        meta$team,
        meta$success_shot,
        meta$success_goal
      ),
      x = "x_att",
      y = "y_att",
      color = "team",
      shape = "line"
    ) +
    theme_minimal(base_size = 12)

  png_out <- file.path(out_dir, sprintf("%s_frame_%d_COMcheck.png", attack_id_safe, snap_frame))
  ggsave(png_out, p, width = 11, height = 6.5, dpi = 200)

  list(table = out_tbl, csv = csv_out, png = png_out)
}

all_out <- map(json_files, function(f) {
  message(sprintf("Processing %s", basename(f)))
  tryCatch(
    process_one_attack(f),
    error = function(e) {
      warning(sprintf("FAILED %s: %s", basename(f), e$message))
      NULL
    }
  )
}) %>%
  compact()

if (length(all_out) == 0) {
  stop("No attacks were processed successfully.")
}

master_tbl <- bind_rows(map(all_out, "table"))
master_csv <- file.path(out_dir, "all_attacks_teamCOM_angle.csv")
readr::write_csv(master_tbl, master_csv)

message(sprintf("Done. Master table saved to: %s", master_csv))
