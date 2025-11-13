library(tidyverse)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)
library(truncnorm)
library(tibble)

### Personnel

# Parameters
n_personnel <- 20
n_units <- 5


ranks <- c('Battalion Chief', 'Captain', 'Lieutenant', 'Engineer', 'Firefighter')

# These probabilities can be calibrated to the real world dataset if desired. 
rank_probs <- c(1/15, 2/15, 3/15, 4/15, 5/15)


specialty_df <- tribble(
  ~specialty,              ~prob,
  "900",                    0.01,
  "firefighter_probation",  0.05,
  "hazmat",                 0.15,
  "helo_tech",              0.01,
  "medops",                 0.05,
  "paramedic",              0.35,
  "technical_rescue",       0.15,
  "tiller_cert",            0.05,
  "training_division",      0.02,
  "truck_cert",             0.10
)

spec_prob_lookup <- setNames(specialty_df$prob, specialty_df$specialty)

pay_rate_df <- tribble(
  ~rank,             ~grade,  ~min_56hr, ~max_56hr,
  "Battalion Chief", "FIRE6", 25.75,     39.49,
  "Captain",         "FIRE6", 25.75,     39.49,
  "Lieutenant",      "FIRE5", 23.08,     35.38,
  "Engineer",        "FIRE4", 20.15,     30.90,
  "Firefighter",     "FIRE2", 18.06,     27.69
)


random_df <- function(n, specs) {
  as.data.frame(
    lapply(specs, function(f) f(n))
  )
}

can_act_as <- function(rank) {
  lookup <- c(
    "Firefighter" = "Engineer",
    "Engineer" = "Lieutenant",
    "Lieutenant" = "Captain",
    "Captain" = "Battalion Chief",
    "Battalion Chief" = "Battalion Chief"
  )
  return(lookup[rank])
}

calc_pay_rate <- function(rank) {
  sapply(rank, function(r) {
    row <- filter(pay_rate_df, rank == r)
    
    # compute reasonable sd = (range / 4)
    sd_val <- (row$max_56hr - row$min_56hr) / 4
    
    rtruncnorm(
      n = 1,
      a = row$min_56hr,
      b = row$max_56hr,
      mean = (row$min_56hr + row$max_56hr) / 2,
      sd = sd_val
    )
  })
}

personnel_df <- random_df(n = n_personnel, specs = list(personnel_id = function(n) paste0("P", seq_len(n)),
                                                rank = function(n) sample(ranks, n, replace = TRUE, prob = rank_probs),
                                                #`900`                = function(n) rbinom(n, 1, spec_prob_lookup["900"]),
                                                #firefighter_probation= function(n) rbinom(n, 1, spec_prob_lookup["firefighter_probation"]),
                                                hazmat               = function(n) rbinom(n, 1, spec_prob_lookup["hazmat"]),
                                                #helo_tech            = function(n) rbinom(n, 1, spec_prob_lookup["helo_tech"]),
                                                medops               = function(n) rbinom(n, 1, spec_prob_lookup["medops"]),
                                                paramedic            = function(n) rbinom(n, 1, spec_prob_lookup["paramedic"]),
                                                technical_rescue     = function(n) rbinom(n, 1, spec_prob_lookup["technical_rescue"]),
                                                tiller_cert          = function(n) rbinom(n, 1, spec_prob_lookup["tiller_cert"]),
                                                training_division    = function(n) rbinom(n, 1, spec_prob_lookup["training_division"]),
                                                truck_cert           = function(n) rbinom(n, 1, spec_prob_lookup["truck_cert"])
                                                )) %>%
  mutate(pay_rate_56 = calc_pay_rate(rank),
         caa_bc = case_when(can_act_as(rank) == "Battalion Chief" ~ 1, TRUE ~ 0),
         #caa_cap = case_when(can_act_as(rank) %in% c("Captain", "Battalion Chief") ~ 1, TRUE ~ 0),
         #caa_lt = case_when(can_act_as(rank) %in% c("Captain", "Battalion Chief", "Lieutenant") ~ 1, TRUE ~ 0),
         caa_ofc = case_when(can_act_as(rank) %in% c("Captain", "Battalion Chief", "Lieutenant") ~ 1, TRUE ~ 0),
         caa_eng = case_when(can_act_as(rank) %in% c("Captain", "Battalion Chief", "Lieutenant", "Engineer") ~ 1, TRUE ~ 0),
         )




### Units

unit_requirements_df <- read.csv('./datasets/unit_requirements.csv')

unit_prob_df <- tribble(
  ~unit_type,     ~prob,
  "ARFF",          0.03,
  "Engine ALS",    0.40,
  "Engine BLS",    0.25,
  "Engine HM",     0.02,
  "Rescue(2)",     0.10,
  "Truck",         0.08,
  "Truck HM",      0.02,
  "Tiller",        0.05,
  "Tiller HM",     0.01,
  "HazMat(2)",     0.02,
  "Rescue/MO",     0.02
)


unit_prob_lookup <- setNames(unit_prob_df$prob, unit_prob_df$unit_type)


unit_df <- random_df(
  n = n_units,
  specs = list(
    
    unit_id = function(n) paste0("U", seq_len(n)),
    
    unit_type = function(n)
      sample(names(unit_prob_lookup), n,
             replace = TRUE,
             prob = unit_prob_lookup)
    
  )
)

unit_positions_df <- unit_requirements_df %>%
  inner_join(unit_df) %>%
  mutate(
    officer  = map(officer_min,  ~ paste0("officer_",  seq_len(.x))),
    engineer = map(engineer_min, ~ paste0("engineer_", seq_len(.x))),
    firefighter       = map(ff_min,       ~ paste0("ff_",       seq_len(.x)))
  ) %>%
  pivot_longer(
    cols = c(officer, engineer, firefighter),
    names_to = "position_type",
    values_to = "position"
  ) %>%
  unnest(position) %>%
  mutate(position_id = paste0(unit_id, '_', position))

