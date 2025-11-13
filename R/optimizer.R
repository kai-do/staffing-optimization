source('./R/synthetic_data.R')


assign_df <- expand.grid(
  personnel_id = personnel_df$personnel_id,
  position_id   = unit_positions_df$position_id,
  stringsAsFactors = FALSE) %>% 
  left_join(personnel_df, by = "personnel_id") %>%
  left_join(unit_positions_df, by = "position_id") %>%
  rowwise() %>%
  filter((position_type == 'officer' & caa_ofc == 1) |
           (position_type == 'engineer' & caa_eng == 1) |
           (position_type == 'firefighter')) 


assign_min_df <- assign_df %>% 
  select(unit_id, position_id, personnel_id, rank, pay_rate_56)


### AI Code:

library(dplyr)
library(tidyr)
library(lpSolve)

# --- 1. Index sets ---------------------------------------------------------

positions  <- sort(unique(assign_min_df$position_id))
personnel  <- sort(unique(assign_min_df$personnel_id))

n_pos <- length(positions)
n_per <- length(personnel)
n_vars <- n_pos * n_per   # FIXED: authoritative variable count

# --- 2. Build canonical variable index (position × personnel) -------------

var_index <- expand.grid(
  position_id  = positions,
  personnel_id = personnel,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

# Mark allowed assignments
allowed_df <- var_index %>%
  left_join(assign_min_df %>% mutate(allowed = 1),
            by = c("position_id", "personnel_id")) %>%
  mutate(allowed = ifelse(is.na(allowed), 0, allowed))

allowed_vec <- allowed_df$allowed   # length n_vars

# --- 3. Build cost vector (aligned to variable index) ---------------------

pay_lookup <- assign_min_df %>%
  distinct(personnel_id, pay_rate_56)

obj <- allowed_df %>%
  #left_join(pay_lookup, by = "personnel_id") %>%
  mutate(cost = pay_rate_56) %>%
  pull(cost)

# Forbidden assignments will have cost but will be forced to zero by constraints.

# --- 4. Build constraints --------------------------------------------------

# A. Position constraints (must assign exactly 1 person per position)
pos_con <- matrix(0, nrow = n_pos, ncol = n_vars)
for (i in seq_len(n_pos)) {
  pos_con[i, which(var_index$position_id == positions[i])] <- 1
}
pos_rhs <- rep(1, n_pos)
pos_dir <- rep("=", n_pos)

# B. Personnel constraints (each person at most 1 position)
person_con <- matrix(0, nrow = n_per, ncol = n_vars)
for (j in seq_len(n_per)) {
  person_con[j, which(var_index$personnel_id == personnel[j])] <- 1
}
person_rhs <- rep(1, n_per)
person_dir <- rep("<=", n_per)

# C. Forbidden assignments: x_j = 0 for all j where allowed_vec == 0
forbidden_idx <- which(allowed_vec == 0)

forb_con <- NULL
forb_dir <- NULL
forb_rhs <- NULL

if (length(forbidden_idx) > 0) {
  forb_con <- matrix(0, nrow = length(forbidden_idx), ncol = n_vars)
  for (k in seq_along(forbidden_idx)) {
    forb_con[k, forbidden_idx[k]] <- 1
  }
  forb_dir <- rep("=", length(forbidden_idx))
  forb_rhs <- rep(0, length(forbidden_idx))
}

# Combine constraints
const_mat <- rbind(pos_con, person_con, forb_con)
const_dir <- c(pos_dir, person_dir, forb_dir)
const_rhs <- c(pos_rhs, person_rhs, forb_rhs)

# --- 5. Solve --------------------------------------------------------------

sol <- lp(
  direction = "min",
  objective.in = obj,
  const.mat = const_mat,
  const.dir = const_dir,
  const.rhs = const_rhs,
  all.bin = TRUE
)

if (sol$status != 0) stop("Solver failed: infeasible.")

assign_vec <- sol$solution

# --- 6. Build final solution DF -------------------------------------------

solution_df <- allowed_df %>%
  mutate(decision = assign_vec) %>%
  filter(decision == 1) %>%
  left_join(assign_min_df,
            by = c("position_id", "personnel_id")) %>%
  select(unit_id, position_id, personnel_id, rank, pay_rate_56)

print(solution_df)

