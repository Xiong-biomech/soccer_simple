library(tidyverse)
library(ggplot2)

## load event data
attack_outcomes_game1 <- readRDS("./Data/attack_outcomes.rds")
head(attack_outcomes_game1)

attack_outcomes_game1$window_A[[1]]
attack_outcomes_game1$window_A[[1]] %>% glimpse()
attack_outcomes_game1$window_A[[95]]$players[[1]] %>% head(25)


## load data obtained from xiongpi
game1_dir <- "./Data/game1"

csv_files <- list.files(
  path = game1_dir,
  pattern = "\\.csv$",
  full.names = TRUE
)

length(csv_files)
head(csv_files)

read_one_attack_csv <- function(file_path) {
  
  attack_id <- file_path %>%
    basename() %>%
    str_extract("^\\d+") %>%
    as.integer()
  
  dat <- read_csv(file_path, show_col_types = FALSE)
  
  dat %>%
    mutate(attack_id = attack_id)
}


biomech_long <- map_dfr(csv_files, read_one_attack_csv)

## keep needed columns for now
biomech_long <- biomech_long %>% dplyr::select(attack_id,attack_side, success_shot, success_goal,
                                               frame, period,def_angle_deg,attack_angle_deg)


# remove attacks with too many missing values
attack_qc <- biomech_tau %>%
  group_by(attack_id) %>%
  summarise(
    n_total = n(),
    n_def_nonNA = sum(!is.na(def_angle_deg)),
    n_att_nonNA = sum(!is.na(attack_angle_deg)),
    .groups = "drop"
  )

# which ones are bad
bad_attacks <- attack_qc %>%
  filter(
    n_def_nonNA < 10 | 
      n_att_nonNA < 10
  ) %>%
  pull(attack_id)

length(bad_attacks)


####### calculate some simplified metrics #######

## make time scale the same

tau_grid <- seq(0, 1, length.out = 101)

# 
biomech_tau <- biomech_long %>%
  arrange(attack_id, frame) %>%
  group_by(attack_id) %>%
  mutate(
    frame0 = first(frame),
    frame1 = last(frame),
    tau = if_else(frame1 > frame0,
                  (frame - frame0) / (frame1 - frame0),
                  0)  
  ) %>%
  ungroup() %>%
  select(-frame0, -frame1)


# remove bad ones
biomech_tau <- biomech_tau %>%
  filter(!attack_id %in% bad_attacks)

#
resample_one_attack <- function(df_attack, tau_grid) {
  df_attack <- df_attack %>% arrange(tau)
  
  tibble(
    attack_id = df_attack$attack_id[1],
    attack_side = df_attack$attack_side[1],
    success_shot = df_attack$success_shot[1],
    success_goal = df_attack$success_goal[1],
    period = df_attack$period[1],
    tau = tau_grid,
    def_angle_deg = approx(x = df_attack$tau, y = df_attack$def_angle_deg,
                           xout = tau_grid, rule = 2)$y,
    attack_angle_deg = approx(x = df_attack$tau, y = df_attack$attack_angle_deg,
                              xout = tau_grid, rule = 2)$y
  )
}

#
biomech_resampled <- biomech_tau %>%
  group_by(attack_id) %>%
  group_split() %>%
  map_dfr(resample_one_attack, tau_grid = tau_grid)

# quick check
biomech_resampled %>% glimpse()
biomech_resampled %>% count(attack_id) %>% summarise(min_n = min(n), max_n = max(n))




# quick check one attact
aid <- 1

p1 <- biomech_tau %>%
  filter(attack_id == aid) %>%
  ggplot(aes(tau, attack_angle_deg)) +
  geom_line() +
  labs(title = paste("Raw (tau) attack", aid))

p2 <- biomech_resampled %>%
  filter(attack_id == aid) %>%
  ggplot(aes(tau, attack_angle_deg)) +
  geom_line() +
  labs(title = paste("Resampled (101) attack", aid))

p1; p2



### Calculate metrics

trapz_auc <- function(t, y) {
  ok <- !is.na(t) & !is.na(y)
  t <- t[ok]; y <- y[ok]
  if (length(y) < 2) return(NA_real_)
  sum(diff(t) * (head(y, -1) + tail(y, -1)) / 2)
}

attack_level_features <- biomech_resampled %>%
  group_by(attack_id) %>%
  summarise(
    # keep baseline covariates 
    attack_side  = first(attack_side),
    success_shot = first(success_shot),
    success_goal = first(success_goal),
    period       = first(period),
    
    # def_angle_deg summaries
    def_mean = mean(def_angle_deg, na.rm = TRUE),
    def_min  = min(def_angle_deg,  na.rm = TRUE),
    def_max  = max(def_angle_deg,  na.rm = TRUE),
    def_auc  = trapz_auc(tau, def_angle_deg),
    
    # trend: slope from simple linear regression def ~ tau
    def_slope = {
      ok <- !is.na(def_angle_deg) & !is.na(tau)
      if (sum(ok) >= 2) coef(lm(def_angle_deg[ok] ~ tau[ok]))[2] else NA_real_
    },
    
    # location of peak / min in normalized time
    def_t_peak = {
      ok <- !is.na(def_angle_deg)
      if (sum(ok) >= 1) tau[which.max(ifelse(ok, def_angle_deg, -Inf))][1] else NA_real_
    },
    def_t_min = {
      ok <- !is.na(def_angle_deg)
      if (sum(ok) >= 1) tau[which.min(ifelse(ok, def_angle_deg,  Inf))][1] else NA_real_
    },
    
    # attack_angle_deg summaries
    att_mean = mean(attack_angle_deg, na.rm = TRUE),
    att_min  = min(attack_angle_deg,  na.rm = TRUE),
    att_max  = max(attack_angle_deg,  na.rm = TRUE),
    att_auc  = trapz_auc(tau, attack_angle_deg),
    
    att_slope = {
      ok <- !is.na(attack_angle_deg) & !is.na(tau)
      if (sum(ok) >= 2) coef(lm(attack_angle_deg[ok] ~ tau[ok]))[2] else NA_real_
    },
    
    att_t_peak = {
      ok <- !is.na(attack_angle_deg)
      if (sum(ok) >= 1) tau[which.max(ifelse(ok, attack_angle_deg, -Inf))][1] else NA_real_
    },
    att_t_min = {
      ok <- !is.na(attack_angle_deg)
      if (sum(ok) >= 1) tau[which.min(ifelse(ok, attack_angle_deg,  Inf))][1] else NA_real_
    },
    
    .groups = "drop"
  )


attack_level_features <- attack_level_features %>%
  mutate(
    def_range = def_max - def_min,
    att_range = att_max - att_min
  )

attack_level_features <- attack_level_features %>%
  left_join(
    biomech_resampled %>%
      group_by(attack_id) %>%
      summarise(
        def_delta = last(def_angle_deg) - first(def_angle_deg),
        att_delta = last(attack_angle_deg) - first(attack_angle_deg),
        .groups="drop"
      ),
    by = "attack_id"
  )





## Try logistic regression model
library(MuMIn)

dat_mod <- attack_level_features %>%
  mutate(
    success_shot = as.integer(success_shot),  # 0/1
    success_goal = as.integer(success_goal),
    attack_side  = factor(attack_side),
    period       = factor(period)
  )


fit_global <- glm( # global model
  success_shot ~ period +
    def_mean + def_min + def_max + def_auc + def_slope +
    att_mean + att_min + att_max + att_auc + att_slope +
    def_delta + att_delta,
  data = dat_mod,
  family = binomial()
)
summary(fit_global)

options(na.action = "na.fail")  

dd <- dredge(fit_global, rank = "AICc")  
head(dd)


top_models <- get.models(dd, subset = delta < 2)
length(top_models)

# the one with AICc 
best_model <- get.models(dd, subset = 1)[[1]]
summary(best_model)

imp <- sw(dd)
imp

# re-fit model:
fit_screen <- glm(success_shot ~ 
                    def_min + def_slope + def_delta +
                    att_mean + att_auc + att_slope,
                    data = dat_mod, family = binomial())
summary(fit_screen)

# OR + 95% CI
broom::tidy(fit_screen, conf.int = TRUE, exponentiate = TRUE)




## functional linear regression

# prepare functional data
biomech_resampled <- biomech_resampled %>%
  arrange(attack_id, tau)

X_def <- biomech_resampled %>%
  select(attack_id, tau, def_angle_deg) %>%
  pivot_wider(names_from = tau, values_from = def_angle_deg) %>%
  arrange(attack_id) %>%
  select(-attack_id) %>%
  as.matrix()

X_att <- biomech_resampled %>%
  select(attack_id, tau, attack_angle_deg) %>%
  pivot_wider(names_from = tau, values_from = attack_angle_deg) %>%
  arrange(attack_id) %>%
  select(-attack_id) %>%
  as.matrix()

# response
y <- biomech_resampled %>%
  distinct(attack_id, success_shot) %>%
  arrange(attack_id) %>%
  pull(success_shot)

library(refund)

X_def_mat <- X_def   # 85 x 101
X_att_mat <- X_att   # 85 x 101

dat_pfr <- data.frame(
  success_shot = y
)

fit_pfr <- pfr(
  success_shot ~
    lf(X_def_mat, argvals = tgrid) +
    lf(X_att_mat, argvals = tgrid),
  data = dat_pfr,
  family = binomial()
)

summary(fit_pfr)



par(mfrow = c(1,2))
plot(fit_pfr, select = 1, shade = TRUE, main = "Defense functional effect")
plot(fit_pfr, select = 2, shade = TRUE, main = "Attack functional effect")
par(mfrow = c(1,1))




library(mgcv)

tgrid <- seq(0, 1, length.out = ncol(X_def_mat))

make_impulse_mat <- function(m) {
  I <- diag(m)
  I
}

imp_def <- make_impulse_mat(length(tgrid))
imp_att <- make_impulse_mat(length(tgrid))

newdat_def <- data.frame(
  X_def_mat = I(imp_def),   
  X_att_mat = I(matrix(0, nrow = nrow(imp_def), ncol = ncol(X_att_mat))) 
)


p_def <- plot(fit_pfr, select = 1, se = TRUE, plot = FALSE)[[1]]
p_att <- plot(fit_pfr, select = 2, se = TRUE, plot = FALSE)[[2]]

df_def <- tibble(
  tau = p_def$x,
  fit = p_def$fit,
  se  = p_def$se
)

df_att <- tibble(
  tau = p_att$x,
  fit = p_att$fit,
  se  = p_att$se
)

ggplot(df_def, aes(tau, fit)) +
  geom_ribbon(aes(ymin = fit - 2*se, ymax = fit + 2*se), alpha = 0.2) +
  geom_line() +
  labs(x = "tau", y = "Effect (log-odds scale)", title = "Defense functional effect")

ggplot(df_att, aes(tau, fit)) +
  geom_ribbon(aes(ymin = fit - 2*se, ymax = fit + 2*se), alpha = 0.2) +
  geom_line() +
  labs(x = "tau", y = "Effect (log-odds scale)", title = "Attack functional effect")



df_att <- df_att %>%
  mutate(
    OR = exp(fit),
    OR_low = exp(fit - 2*se),
    OR_high = exp(fit + 2*se)
  )

ggplot(df_att, aes(tau, OR)) +
  geom_ribbon(aes(ymin = OR_low, ymax = OR_high), alpha = 0.2) +
  geom_line() +
  geom_hline(yintercept = 1, linetype = 2) +
  labs(x = "tau", y = "Multiplicative effect on odds (approx.)",
       title = "Attack functional effect (OR scale)")


df_def <- df_def %>%
  mutate(
    OR = exp(fit),
    OR_low = exp(fit - 2*se),
    OR_high = exp(fit + 2*se)
  )

ggplot(df_def, aes(tau, OR)) +
  geom_ribbon(aes(ymin = OR_low, ymax = OR_high), alpha = 0.2) +
  geom_line() +
  geom_hline(yintercept = 1, linetype = 2) +
  labs(x = "tau", y = "Multiplicative effect on odds (approx.)",
       title = "Defend functional effect (OR scale)")
