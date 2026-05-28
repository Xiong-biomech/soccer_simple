suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(ggplot2)
  library(tidyr)
  library(tibble)
})

source(file.path("Scripts", "R", "soccer_json_utils.R"))

# ---------- SETTINGS ----------
data_dir <- resolve_data_dir()
out_dir <- resolve_out_dir(data_dir)
pad <- 5
fps <- 10
snap_frame_mode <- "middle"   # middle, first, last

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

json_files <- list.files(
  path = data_dir,
  pattern = "^attack_.*\\.json$",
  full.names = TRUE
)

if (length(json_files) == 0) {
  stop(sprintf("No attack_*.json files found in %s", data_dir))
}

snap_frame_mode_env <- Sys.getenv("SOCCER_SNAP_FRAME_MODE", unset = "")
if (nzchar(snap_frame_mode_env)) {
  snap_frame_mode <- snap_frame_mode_env
}

fps_env <- suppressWarnings(as.integer(Sys.getenv("SOCCER_FPS", unset = "")))
if (!is.na(fps_env) && fps_env > 0) {
  fps <- fps_env
}

pick_snap_frame <- function(mode, ids) {
  if (mode == "first") {
    return(ids[1])
  }
  if (mode == "last") {
    return(ids[length(ids)])
  }
  ids[round(length(ids) / 2)]
}

make_frame_plot <- function(players, ball, frame_id, xlims, ylims, attack_id, team_label) {
  cur_players <- players %>% filter(frame == frame_id)
  ball_traj <- ball %>% filter(frame <= frame_id)

  player_trails <- players %>%
    filter(frame <= frame_id) %>%
    group_by(team_side, player_id) %>%
    filter(n() >= 2) %>%
    ungroup()

  p <- ggplot() +
    geom_path(
      data = player_trails,
      aes(x = x, y = y, group = interaction(team_side, player_id), color = team_side),
      alpha = 0.18,
      linewidth = 0.4
    ) +
    geom_path(
      data = ball_traj,
      aes(x = x, y = y),
      linewidth = 1,
      color = "black"
    ) +
    geom_point(
      data = cur_players,
      aes(x = x, y = y, color = team_side, alpha = is_detected),
      size = 2.4
    ) +
    geom_point(
      data = ball %>% filter(frame == frame_id),
      aes(x = x, y = y),
      shape = 8,
      size = 4,
      color = "black"
    ) +
    scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.4), guide = "none") +
    coord_fixed(xlim = xlims, ylim = ylims) +
    labs(
      title = sprintf("Attack %s | frame %d | team=%s", attack_id, frame_id, team_label),
      x = "x_att",
      y = "y_att",
      color = "team"
    ) +
    theme_minimal(base_size = 12)

  p
}

build_gif_if_possible <- function(players, ball, frame_ids, out_path, xlims, ylims, attack_id, team_label, fps) {
  if (!requireNamespace("magick", quietly = TRUE)) {
    warning("Package 'magick' is not installed. GIF export skipped.")
    return(FALSE)
  }

  tmp_dir <- tempfile("attack_frames_")
  dir.create(tmp_dir, recursive = TRUE)

  frame_paths <- map_chr(seq_along(frame_ids), function(i) {
    f <- frame_ids[i]
    p <- make_frame_plot(players, ball, f, xlims, ylims, attack_id, team_label)

    frame_path <- file.path(tmp_dir, sprintf("frame_%04d.png", i))
    ggsave(frame_path, p, width = 11, height = 6.5, dpi = 120)
    frame_path
  })

  imgs <- magick::image_read(frame_paths)
  gif <- magick::image_animate(imgs, fps = fps, optimize = TRUE)
  magick::image_write(gif, path = out_path, format = "gif")

  unlink(tmp_dir, recursive = TRUE)
  TRUE
}

process_one_attack <- function(json_file) {
  parsed <- parse_attack_json(json_file)
  players <- parsed$players %>% select(-position)
  ball <- parsed$ball
  meta <- parsed$meta

  attack_id_safe <- meta$attack_id
  if (is.na(attack_id_safe) || attack_id_safe == "") {
    attack_id_safe <- tools::file_path_sans_ext(basename(json_file))
  }

  base_name <- tools::file_path_sans_ext(basename(json_file))

  players_csv <- file.path(out_dir, paste0(base_name, "_players_tidy.csv"))
  ball_csv <- file.path(out_dir, paste0(base_name, "_ball_tidy.csv"))

  readr::write_csv(players, players_csv)
  readr::write_csv(ball, ball_csv)

  frame_ids <- sort(unique(ball$frame))
  snap_frame <- pick_snap_frame(snap_frame_mode, frame_ids)

  xlims <- range(c(players$x, ball$x), na.rm = TRUE) + c(-pad, pad)
  ylims <- range(c(players$y, ball$y), na.rm = TRUE) + c(-pad, pad)

  snap_plot <- make_frame_plot(
    players = players,
    ball = ball,
    frame_id = snap_frame,
    xlims = xlims,
    ylims = ylims,
    attack_id = attack_id_safe,
    team_label = meta$team
  )

  snap_png <- file.path(out_dir, paste0(base_name, "_snapshot.png"))
  ggsave(snap_png, snap_plot, width = 11, height = 6.5, dpi = 200)

  gif_path <- file.path(out_dir, paste0(base_name, "_positions.gif"))
  gif_ok <- build_gif_if_possible(
    players = players,
    ball = ball,
    frame_ids = frame_ids,
    out_path = gif_path,
    xlims = xlims,
    ylims = ylims,
    attack_id = attack_id_safe,
    team_label = meta$team,
    fps = fps
  )

  list(
    players_csv = players_csv,
    ball_csv = ball_csv,
    snapshot_png = snap_png,
    gif_path = if (gif_ok) gif_path else NA_character_
  )
}

walk(json_files, function(f) {
  message(sprintf("Processing %s", basename(f)))
  tryCatch(
    process_one_attack(f),
    error = function(e) {
      warning(sprintf("FAILED %s: %s", basename(f), e$message))
      NULL
    }
  )
})

message(sprintf("Done. Outputs saved to: %s", out_dir))
