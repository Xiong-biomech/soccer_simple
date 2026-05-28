suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(tibble)
})

source(file.path("Scripts", "R", "soccer_json_utils.R"))

# ---------- SETTINGS ----------
data_dir <- resolve_data_dir()
out_dir <- resolve_out_dir(data_dir)

attack_side <- "away team"
k_active <- 8
k_nn <- 2
alpha <- 1
eps_w <- 1e-6

do_crp <- TRUE
smooth_window <- 11

attack_side_env <- Sys.getenv("SOCCER_ATTACK_SIDE", unset = "")
if (nzchar(attack_side_env)) {
  attack_side <- attack_side_env
}

stem_env <- Sys.getenv("SOCCER_MODEL_ATTACK_STEM", unset = "")
if (!nzchar(stem_env)) {
  stem_env <- "attack_1"
}

players_csv <- file.path(out_dir, sprintf("%s_players_tidy.csv", stem_env))
ball_csv <- file.path(out_dir, sprintf("%s_ball_tidy.csv", stem_env))

if (!file.exists(players_csv) || !file.exists(ball_csv)) {
  available_players <- list.files(out_dir, pattern = "_players_tidy\\.csv$", full.names = TRUE)

  if (length(available_players) == 0) {
    stop("Missing tidy CSV files. Run soccer_visual_batch.R first.")
  }

  players_csv <- available_players[1]
  stem_guess <- sub("_players_tidy\\.csv$", "", basename(players_csv))
  ball_csv <- file.path(out_dir, sprintf("%s_ball_tidy.csv", stem_guess))

  if (!file.exists(ball_csv)) {
    stop(sprintf("Found %s but missing matching ball tidy file.", basename(players_csv)))
  }

  message(sprintf("Using first available attack stem for modeling: %s", stem_guess))
}

players <- readr::read_csv(players_csv, show_col_types = FALSE)
ball <- readr::read_csv(ball_csv, show_col_types = FALSE)
frames <- sort(unique(ball$frame))

unwrap_na <- function(x) {
  out <- x
  idx <- which(!is.na(x))
  if (length(idx) <= 1) {
    return(out)
  }

  u <- x[idx]
  for (i in 2:length(u)) {
    d <- u[i] - u[i - 1]
    if (d > pi) {
      u[i:length(u)] <- u[i:length(u)] - 2 * pi
    } else if (d < -pi) {
      u[i:length(u)] <- u[i:length(u)] + 2 * pi
    }
  }

  out[idx] <- u
  out
}

moving_average <- function(x, k) {
  if (k <= 1 || all(is.na(x))) {
    return(x)
  }

  half <- floor(k / 2)
  out <- rep(NA_real_, length(x))

  for (i in seq_along(x)) {
    left <- max(1, i - half)
    right <- min(length(x), i + half)
    out[i] <- mean(x[left:right], na.rm = TRUE)
  }

  out
}

smooth_and_derivative <- function(x, k = 11) {
  xs <- moving_average(x, k)
  dx <- c(NA_real_, diff(xs))
  list(xs = xs, dx = dx)
}

build_knn_edges <- function(xy, k_nn, alpha, eps_w) {
  n <- nrow(xy)
  if (n < 2) {
    return(tibble())
  }

  dmat <- as.matrix(stats::dist(xy))
  diag(dmat) <- Inf

  pairs <- list()
  cidx <- 1

  for (i in seq_len(n)) {
    nn <- order(dmat[i, ], decreasing = FALSE)[seq_len(min(k_nn, n - 1))]
    for (j in nn) {
      a <- min(i, j)
      b <- max(i, j)
      pairs[[cidx]] <- c(a, b)
      cidx <- cidx + 1
    }
  }

  edge_mat <- unique(do.call(rbind, pairs))
  i_idx <- edge_mat[, 1]
  j_idx <- edge_mat[, 2]

  p1 <- xy[i_idx, , drop = FALSE]
  p2 <- xy[j_idx, , drop = FALSE]
  dist_ij <- sqrt(rowSums((p2 - p1)^2))
  w <- eps_w + dist_ij^alpha

  tibble(
    i = i_idx,
    j = j_idx,
    dist = dist_ij,
    mid_x = (p1[, 1] + p2[, 1]) / 2,
    mid_y = (p1[, 2] + p2[, 2]) / 2,
    w = w
  )
}

com_edges <- matrix(NA_real_, nrow = length(frames), ncol = 2)
ball_xy <- matrix(NA_real_, nrow = length(frames), ncol = 2)
residual <- matrix(NA_real_, nrow = length(frames), ncol = 2)
edge_angle <- rep(NA_real_, length(frames))
edge_len <- rep(NA_real_, length(frames))
edge_ids <- rep(NA_character_, length(frames))

for (t in seq_along(frames)) {
  f <- frames[t]

  b <- ball %>% filter(frame == f)
  if (nrow(b) == 0) {
    next
  }

  bx <- b$x[1]
  by <- b$y[1]
  ball_xy[t, ] <- c(bx, by)

  attackers <- players %>%
    filter(frame == f, team_side == attack_side)

  if (nrow(attackers) < k_active) {
    next
  }

  attackers <- attackers %>%
    mutate(d2 = (x - bx)^2 + (y - by)^2) %>%
    arrange(d2) %>%
    slice_head(n = k_active)

  xy <- as.matrix(attackers %>% select(x, y))
  ids <- attackers$player_id

  edges <- build_knn_edges(xy, k_nn = k_nn, alpha = alpha, eps_w = eps_w)
  if (nrow(edges) == 0) {
    next
  }

  wsum <- sum(edges$w)
  cx <- sum(edges$w * edges$mid_x) / wsum
  cy <- sum(edges$w * edges$mid_y) / wsum

  com_edges[t, ] <- c(cx, cy)
  residual[t, ] <- c(bx - cx, by - cy)

  edge_to_ball <- (edges$mid_x - bx)^2 + (edges$mid_y - by)^2
  m_idx <- which.min(edge_to_ball)

  p1 <- xy[edges$i[m_idx], ]
  p2 <- xy[edges$j[m_idx], ]
  v <- p2 - p1

  edge_angle[t] <- atan2(v[2], v[1])
  edge_len[t] <- sqrt(sum(v^2))
  edge_ids[t] <- paste0(ids[edges$i[m_idx]], "_", ids[edges$j[m_idx]])
}

coord <- list(
  crp = rep(NA_real_, length(frames)),
  mean_abs_crp = NA_real_,
  sd_crp = NA_real_
)

if (do_crp) {
  x1 <- unwrap_na(edge_angle)
  x2 <- unwrap_na(atan2(residual[, 2], residual[, 1]))

  x1_sd <- smooth_and_derivative(x1, k = smooth_window)
  x2_sd <- smooth_and_derivative(x2, k = smooth_window)

  phi1 <- atan2(x1_sd$dx, x1_sd$xs)
  phi2 <- atan2(x2_sd$dx, x2_sd$xs)

  crp <- atan2(sin(phi1 - phi2), cos(phi1 - phi2))

  coord$crp <- crp
  coord$mean_abs_crp <- mean(abs(crp), na.rm = TRUE)
  coord$sd_crp <- stats::sd(crp, na.rm = TRUE)
}

residual_norm <- sqrt(rowSums(residual^2))

feat <- tibble(
  mean_abs_residual = mean(residual_norm, na.rm = TRUE),
  sd_abs_residual = stats::sd(residual_norm, na.rm = TRUE),
  mean_edge_len = mean(edge_len, na.rm = TRUE),
  sd_edge_len = stats::sd(edge_len, na.rm = TRUE),
  mean_abs_crp = coord$mean_abs_crp,
  sd_crp = coord$sd_crp
)

result <- list(
  frames = frames,
  com_edges = com_edges,
  ball_xy = ball_xy,
  residual = residual,
  edge_angle = edge_angle,
  edge_len = edge_len,
  edge_ids = edge_ids,
  coord = coord,
  feat = feat
)

saveRDS(result, file.path(out_dir, "attack_team_body_features.rds"))
readr::write_csv(feat, file.path(out_dir, "attack_team_body_features.csv"))

p_res <- tibble(
  frame = frames,
  residual_x = residual[, 1],
  residual_y = residual[, 2]
) %>%
  pivot_longer(cols = c(residual_x, residual_y), names_to = "axis", values_to = "value")

p1 <- ggplot(p_res, aes(frame, value, color = axis)) +
  geom_line() +
  theme_minimal(base_size = 12) +
  labs(title = "Ball residual relative to edge-weighted COM", y = "residual")

ggsave(file.path(out_dir, "attack_team_body_residual.png"), p1, width = 10, height = 4, dpi = 180)

p2 <- ggplot(tibble(frame = frames, edge_len = edge_len), aes(frame, edge_len)) +
  geom_line(color = "steelblue") +
  theme_minimal(base_size = 12) +
  labs(title = "Representative edge length over time", y = "length")

ggsave(file.path(out_dir, "attack_team_body_edge_length.png"), p2, width = 10, height = 4, dpi = 180)

if (do_crp) {
  p3 <- ggplot(tibble(frame = frames, crp = coord$crp), aes(frame, crp)) +
    geom_line(color = "firebrick") +
    theme_minimal(base_size = 12) +
    labs(
      title = sprintf("CRP (mean|CRP| = %.3f)", coord$mean_abs_crp),
      y = "radians"
    )

  ggsave(file.path(out_dir, "attack_team_body_crp.png"), p3, width = 10, height = 4, dpi = 180)
}

message(sprintf("Done. Features saved under %s", out_dir))
