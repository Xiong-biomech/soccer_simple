# ============================================================
# 0. Load required packages
# ============================================================
library(tidyverse)
library(ggplot2)
library(jsonlite)
library(dplyr)
library(purrr)
library(data.table)


# ============================================================
# 1. Load dynamic event data and match-level metadata
# ============================================================
dat1 = read.csv("./Data/2017461_dynamic_events.csv")
names(dat1)

match_json <- "./Data/2017461_match.json" 

match_meta <- jsonlite::fromJSON(match_json, simplifyVector = TRUE)

home_team_id <- as.character(match_meta$home_team$id)
away_team_id <- as.character(match_meta$away_team$id)

home_team_id
away_team_id


# ============================================================
# 2. Clean dynamic event data
#    Keep only event timing, attacking side, and shot/goal outcomes.
# ============================================================
# dynamic events data clean
events <- dat1

# keep only some columns
events_min <- events %>%
  transmute(
    event_id,
    frame_start,
    frame_end,
    attacking_side,      # home,away
    lead_to_shot = as.logical(lead_to_shot),
    lead_to_goal = as.logical(lead_to_goal)
  )





# ============================================================
# 3. Load tracking data from JSONL
#    Each row corresponds to one tracking frame.
# ============================================================
tracking_file <- "./Data/2017461_tracking_extrapolated.jsonl"

read_tracking_jsonl <- function(path, pagesize = 2000L) {
  con <- file(path, open = "r")
  on.exit(close(con), add = TRUE)
  jsonlite::stream_in(con, verbose = FALSE, pagesize = pagesize)
}

track_raw <- read_tracking_jsonl(tracking_file, pagesize = 3000L)



# ============================================================
# 4. Build a frame-level timeline
#    Extract frame, period, timestamp, possession team, and ball location.
# ============================================================
timeline <- track_raw %>%
  transmute(
    frame = as.integer(frame),
    period = suppressWarnings(as.integer(period)),
    timestamp = suppressWarnings(as.numeric(timestamp)),
    poss_player_id = if ("player_id" %in% names(possession)) as.character(possession$player_id) else NA_character_,
    poss_team = if ("group" %in% names(possession)) as.character(possession$group) else NA_character_,
    ball_x = if ("x" %in% names(ball_data)) as.numeric(ball_data$x) else NA_real_,
    ball_y = if ("y" %in% names(ball_data)) as.numeric(ball_data$y) else NA_real_
  ) %>%
  arrange(frame)

# check 
table(timeline$poss_team, useNA = "ifany")



# ============================================================
# 5. Fill very short missing possession-team gaps
#    This smooths short NA runs without changing longer uncertain segments.
# ============================================================
fill_short_na <- function(x, max_gap = 5L) {
  x2 <- x
  r <- rle(is.na(x2))
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  na_runs <- which(r$values)
  
  for (k in na_runs) {
    len <- r$lengths[k]
    if (len <= max_gap) {
      st <- starts[k]; ed <- ends[k]
      prev_val <- if (st > 1) x2[st - 1] else NA_character_
      next_val <- if (ed < length(x2)) x2[ed + 1] else NA_character_
      fill_val <- if (!is.na(prev_val)) prev_val else next_val
      if (!is.na(fill_val)) x2[st:ed] <- fill_val
    }
  }
  x2
}

timeline <- timeline %>%
  mutate(
    poss_team_filled = fill_short_na(poss_team, max_gap = 5L)
  )

# check
table(timeline$poss_team_filled, useNA = "ifany")


# ============================================================
# 6. Split the match into possession segments
#    A new segment starts whenever the filled possession team changes.
# ============================================================
timeline <- timeline %>%
  mutate(
    poss_change = poss_team_filled != dplyr::lag(poss_team_filled),
    poss_change = ifelse(is.na(poss_change), TRUE, poss_change),
    poss_seg_id = cumsum(poss_change)
  )

segments <- timeline %>%
  group_by(poss_seg_id) %>%
  summarise(
    team = dplyr::first(poss_team_filled),
    start_frame = min(frame, na.rm = TRUE),
    end_frame   = max(frame, na.rm = TRUE),
    n_frames    = dplyr::n(),
    duration_s  = n_frames / 10,  # 10 fps
    start_ball_x = dplyr::first(ball_x),
    end_ball_x   = dplyr::last(ball_x),
    start_ball_y = dplyr::first(ball_y),
    end_ball_y   = dplyr::last(ball_y),
    .groups = "drop"
  ) %>%
  filter(!is.na(team))

summary(segments$duration_s)
head(segments, 10)



# ============================================================
# 7. Initial attack-chain version
#    At this stage, each possession segment is treated as one attack.
# ============================================================
attack_chains_v1 <- segments %>%
  mutate(
    attack_id = poss_seg_id 
  )

nrow(attack_chains_v1)



# ============================================================
# 8. Estimate attacking direction
#    Use first-half ball movement to infer home/away attacking direction,
#    then flip directions for the second half.
# ============================================================
unique(timeline$poss_team_filled)

home_lbl <- "home team"
away_lbl <- "away team"

timeline2 <- timeline %>%
  arrange(period, frame) %>%
  mutate(
    same_team  = (poss_team_filled == lag(poss_team_filled)),
    same_period = (period == lag(period)),
    dx_ball = ball_x - lag(ball_x),
    dx_ball = ifelse(same_team & same_period, dx_ball, NA_real_)
  )

dir_est <- timeline2 %>%
  filter(period == 1, !is.na(poss_team_filled), !is.na(dx_ball)) %>%
  group_by(poss_team_filled) %>%
  summarise(
    mean_dx = mean(dx_ball, na.rm = TRUE),
    n = sum(!is.na(dx_ball)),
    .groups = "drop"
  )

print(dir_est)

home_mean_dx_p1 <- dir_est$mean_dx[dir_est$poss_team_filled == home_lbl]
home_dir_p1 <- ifelse(home_mean_dx_p1 >= 0, 1L, -1L)
away_dir_p1 <- -home_dir_p1

# direction
home_dir_p2 <- -home_dir_p1
away_dir_p2 <- -away_dir_p1


timeline2 <- timeline2 %>%
  mutate(
    attack_sign = case_when(
      period == 1 & poss_team_filled == home_lbl ~ home_dir_p1,
      period == 1 & poss_team_filled == away_lbl ~ away_dir_p1,
      period == 2 & poss_team_filled == home_lbl ~ home_dir_p2,
      period == 2 & poss_team_filled == away_lbl ~ away_dir_p2,
      TRUE ~ NA_integer_
    ),
    ball_x_att = attack_sign * ball_x,   
    ball_y_att = ball_y                  
  )

# check
timeline2 <- timeline2 %>%
  mutate(
    dx_att = ball_x_att - lag(ball_x_att),
    dx_att = ifelse(same_team & same_period, dx_att, NA_real_)
  )

check_dir <- timeline2 %>%
  filter(!is.na(dx_att), !is.na(poss_team_filled)) %>%
  group_by(poss_team_filled, period) %>%
  summarise(
    mean_dx_att = mean(dx_att, na.rm = TRUE),
    median_dx_att = median(dx_att, na.rm = TRUE),
    .groups = "drop"
  )

print(check_dir)









# ============================================================
# 9. Attach attacking-direction coordinates to each possession segment
#    progress_att measures movement toward the attacking goal.
# ============================================================
frame_lookup <- timeline2 %>%
  select(frame, period, ball_x_att, ball_y_att)

segments2 <- segments %>%
  left_join(frame_lookup, by = c("start_frame" = "frame")) %>%
  rename(period_start = period,
         start_ball_x_att = ball_x_att,
         start_ball_y_att = ball_y_att) %>%
  left_join(frame_lookup, by = c("end_frame" = "frame")) %>%
  rename(period_end = period,
         end_ball_x_att = ball_x_att,
         end_ball_y_att = ball_y_att) %>%
  mutate(
    period = ifelse(!is.na(period_start), period_start, period_end),
    progress_att = end_ball_x_att - start_ball_x_att
  )

table(segments2$period, useNA = "ifany")
summary(segments2$progress_att)

segments2 %>%
  arrange(desc(progress_att)) %>%
  select(poss_seg_id, team, period, duration_s, start_frame, end_frame,
         start_ball_x_att, end_ball_x_att, progress_att) %>%
  head(10)


# ============================================================
# 10. First filter for candidate attacking possessions
#     Keep possessions with enough duration and forward progress.
# ============================================================
attack_candidates <- segments2 %>%
  filter(duration_s >= 2, progress_att >= 10)

nrow(attack_candidates)
attack_candidates %>% head(10)







# ============================================================
# 11. Merge nearby same-team possession segments into longer attack chains
#     Short gaps between same-team segments are allowed.
# ============================================================
seg <- as.data.table(segments2)

seg <- seg[!is.na(team) & !is.na(period) & !is.na(start_frame) & !is.na(end_frame)]

setorder(seg, period, start_frame)

gap_max <- 20L  

seg[, gap_frames := shift(start_frame, type = "lag") %>% { start_frame - . - 1L }]
seg[, same_team_prev := team == shift(team, type = "lag")]
seg[, same_period_prev := period == shift(period, type = "lag")]

seg[, new_chain := TRUE]
seg[!is.na(gap_frames) & same_team_prev & same_period_prev & gap_frames <= gap_max,
    new_chain := FALSE]

seg[, attack_id := cumsum(new_chain)]

attack_chains <- seg[, .(
  team = first(team),
  period = first(period),
  start_frame = min(start_frame),
  end_frame   = max(end_frame),
  duration_s  = (max(end_frame) - min(start_frame) + 1L) / 10,
  n_segments  = .N,
  start_ball_x_att = first(start_ball_x_att),
  end_ball_x_att   = last(end_ball_x_att),
  progress_att     = last(end_ball_x_att) - first(start_ball_x_att)
), by = .(attack_id)]

attack_chains[order(-progress_att)][1:10]
summary(attack_chains$duration_s)
summary(attack_chains$progress_att)




# ============================================================
# 12. Final filter for attack-chain candidates
#     Use stricter thresholds after merging short gaps.
# ============================================================
attack_candidates2 <- attack_chains[duration_s >= 3 & progress_att >= 15]
nrow(attack_candidates2)
attack_candidates2[order(-progress_att)][1:10]






# ============================================================
# 13. Map team labels to official team IDs
# ============================================================
attack_candidates2 <- attack_candidates2 %>%
  mutate(
    team_id = case_when(
      team == "home team" ~ home_team_id,
      team == "away team" ~ away_team_id,
      TRUE ~ NA_character_
    )
  )

table(attack_candidates2$team, attack_candidates2$team_id)




# ============================================================
# 14. Match attacking chains with event outcomes
#     Label each attack chain by whether it led to a shot or goal.
# ============================================================
# match event data
events_min <- dat1 %>%
  transmute(
    event_id,
    frame_start = as.integer(frame_start),
    team_id = as.character(team_id),
    lead_to_shot = as.logical(lead_to_shot),
    lead_to_goal = as.logical(lead_to_goal)
  )



attack_outcomes <- attack_candidates2 %>%
  rowwise() %>%
  mutate(
    success_shot = any(
      events_min$team_id == team_id &
        events_min$frame_start >= start_frame &
        events_min$frame_start <= end_frame &
        events_min$lead_to_shot,
      na.rm = TRUE
    ),
    success_goal = any(
      events_min$team_id == team_id &
        events_min$frame_start >= start_frame &
        events_min$frame_start <= end_frame &
        events_min$lead_to_goal,
      na.rm = TRUE
    )
  ) %>%
  ungroup()









# ============================================================
# 15. Build frame-level tracking windows for each selected attack
#     Store ball and player locations in attacking-direction coordinates.
# ============================================================
### now merge tracking data

ball_x <- as.numeric(track_raw$ball_data$x)
ball_y <- as.numeric(track_raw$ball_data$y)
period <- as.integer(track_raw$period)   
frame  <- as.integer(track_raw$frame)




chain_sign <- function(team_label, period_val) {
  if (team_label == "home team" && period_val == 1) return(home_dir_p1)
  if (team_label == "home team" && period_val == 2) return(home_dir_p2)
  if (team_label == "away team" && period_val == 1) return(away_dir_p1)
  if (team_label == "away team" && period_val == 2) return(away_dir_p2)
  return(NA_integer_)
}



build_window_A <- function(team_label, period_val, start_frame, end_frame) {
  sgn <- chain_sign(team_label, period_val)

  fr <- start_frame:end_frame
  idx <- fr + 1L  
  
  bx_att <- sgn * ball_x[idx]
  by_att <- ball_y[idx]  
  
  players_list <- lapply(idx, function(j) {
    pd <- track_raw$player_data[[j]]      # name: x,y,player_id,is_detected
    if (is.null(pd) || length(pd) == 0) return(tibble())
    
    df <- as.data.frame(pd, stringsAsFactors = FALSE)
    tibble(
      player_id   = as.character(df$player_id),
      x_att       = sgn * as.numeric(df$x),
      y_att       = as.numeric(df$y),
      is_detected = as.logical(df$is_detected)
    )
  })
  
  tibble(
    frame = fr,
    period = period[idx],
    ball_x_att = bx_att,
    ball_y_att = by_att,
    players = players_list
  )
}

attack_outcomes <- attack_outcomes %>%
  mutate(
    window_A = pmap(
      list(team, period, start_frame, end_frame),
      build_window_A
    )
  )



attack_outcomes$window_A[[1]] %>% glimpse()

attack_outcomes$window_A[[1]]$players[[1]] %>% head(25)



# ============================================================
# 16. Map each player ID to home/away team labels
# ============================================================
# mapping player id to team

player_team_map <- match_meta$players %>%
  transmute(
    player_id = as.character(id),         
    team_id   = as.character(team_id),
    team_side = case_when(
      team_id == home_team_id ~ "home team",
      team_id == away_team_id ~ "away team",
      TRUE ~ NA_character_
    )
  ) %>%
  distinct(player_id, .keep_all = TRUE)


clean_players_one_frame <- function(players_df, player_team_map) {
  
  if (!inherits(players_df, "data.frame")) return(players_df)
  
  if (nrow(players_df) == 0 || ncol(players_df) == 0) return(players_df)
  
  if (!("player_id" %in% names(players_df))) return(players_df)
  
  players_df %>%
    mutate(player_id = as.character(player_id)) %>%
    left_join(
      player_team_map %>% select(player_id, team_side),
      by = "player_id"
    )
}


# ============================================================
# 17. Add team-side labels to the player table inside each frame
# ============================================================
attack_outcomes <- attack_outcomes %>%
  mutate(
    window_A = map(
      window_A,
      ~ .x %>%
        mutate(
          players = map(players, clean_players_one_frame, player_team_map = player_team_map)
        )
    )
  )

attack_outcomes$window_A[[1]]$players[[1]] %>% head(25)
table(attack_outcomes$window_A[[1]]$players[[1]]$team_side, useNA = "ifany")


attack_outcomes$window_A[[1]]



# ============================================================
# 18. Save outputs
#     Save a flat attack-chain table, one JSON file per attack,
#     and the full nested RDS object for later analysis.
# ============================================================
## save as readable table

out_dir <- "./Data"  
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(out_dir, "2017461windows_A_json"), showWarnings = FALSE, recursive = TRUE)

attack_chains_flat <- attack_outcomes %>%
  transmute(
    attack_id,
    team, team_id,
    period,
    start_frame, end_frame,
    duration_s,
    progress_att,
    success_shot,
    success_goal
  )

write.csv(attack_chains_flat,
          file = file.path(out_dir, "attack_chains_2017461.csv"),
          row.names = FALSE)

df_to_records <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(list())
  df <- as.data.frame(df)  
  lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
}

window_to_frames <- function(win_tbl) {
  win_tbl <- as.data.frame(win_tbl)
  lapply(seq_len(nrow(win_tbl)), function(i) {
    list(
      frame  = win_tbl$frame[i],
      period = win_tbl$period[i],
      ball = list(
        x_att = win_tbl$ball_x_att[i],
        y_att = win_tbl$ball_y_att[i]
      ),
      players = df_to_records(win_tbl$players[[i]])
    )
  })
}

walk(seq_len(nrow(attack_outcomes)), function(i) {
  row <- attack_outcomes[i, ]
  
  obj <- list(
    meta = list(
      attack_id    = row$attack_id,
      team         = row$team,
      team_id      = row$team_id,
      period       = row$period,
      start_frame  = row$start_frame,
      end_frame    = row$end_frame,
      duration_s   = row$duration_s,
      progress_att = row$progress_att,
      success_shot = row$success_shot,
      success_goal = row$success_goal
    ),
    frames = window_to_frames(row$window_A[[1]])
  )
  
  jsonlite::write_json(
    obj,
    path = file.path(out_dir, "2017461windows_A_json", paste0("attack_", row$attack_id, ".json")),
    pretty = FALSE,
    auto_unbox = FALSE,  
    null = "null"
  )
})

# raw results for record
saveRDS(attack_outcomes, file = file.path(out_dir, "attack_outcomes2017461.rds"))

