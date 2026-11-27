# 09_preliminary_regressions.R
# Preliminary logistic regressions:
# session progression -> like, favorite, share
#
# These models are preliminary and do not yet include
# Pyktok video-level controls or activity moderators.

library(tidyverse)
library(broom)

# --------------------------------------------------
# 1. Create output folders
# --------------------------------------------------

dir.create(
  "output/regressions",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "output/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# --------------------------------------------------
# 2. Load progression datasets
# --------------------------------------------------

like_data <- readRDS(
  "data/processed/like_progression.rds"
)

favorite_data <- readRDS(
  "data/processed/favorite_progression.rds"
)

share_data <- readRDS(
  "data/processed/share_progression.rds"
)

cat("\n--- DATA LOADED ---\n")

cat(
  "Like observations:",
  nrow(like_data),
  "\n"
)

cat(
  "Favorite observations:",
  nrow(favorite_data),
  "\n"
)

cat(
  "Share observations:",
  nrow(share_data),
  "\n"
)


# --------------------------------------------------
# 3. Prepare variables
# --------------------------------------------------

prepare_regression_data <- function(data) {
  
  data %>%
    filter(
      !is.na(progression_bin)
    ) %>%
    mutate(
      
      # Reference category:
      # first 20% of viewing session
      progression_bin = relevel(
        factor(progression_bin),
        ref = "0–20%"
      ),
      
      participant_id = factor(
        participant_id
      ),
      
      day_of_week = factor(
        day_of_week
      ),
      
      hour_of_day = factor(
        hour_of_day
      ),
      
      # Session length is strongly right-skewed.
      # Log transformation reduces influence
      # of extremely long sessions.
      log_session_length = log1p(
        session_length
      )
    )
}


like_model_data <- prepare_regression_data(
  like_data
)

favorite_model_data <- prepare_regression_data(
  favorite_data
)

share_model_data <- prepare_regression_data(
  share_data
)


# --------------------------------------------------
# 4. Check model samples
# --------------------------------------------------

cat("\n--- MODEL SAMPLES ---\n")

cat(
  "Like model observations:",
  nrow(like_model_data),
  "\n"
)

cat(
  "Favorite model observations:",
  nrow(favorite_model_data),
  "\n"
)

cat(
  "Share model observations:",
  nrow(share_model_data),
  "\n"
)

cat(
  "\nLike events:",
  sum(like_model_data$liked),
  "\n"
)

cat(
  "Favorite events:",
  sum(favorite_model_data$favorited),
  "\n"
)

cat(
  "Share events:",
  sum(share_model_data$shared),
  "\n"
)


# --------------------------------------------------
# 5. Preliminary LIKE model
# --------------------------------------------------
#
# Logistic regression:
#
# Like =
# session progression bins
# + session length
# + day of week
# + time of day
# + participant fixed effects
#
# 0–20% is the reference progression category.

cat(
  "\n======================================\n"
)
cat(
  "ESTIMATING LIKE MODEL\n"
)
cat(
  "======================================\n"
)

like_model <- glm(
  liked ~
    progression_bin +
    log_session_length +
    day_of_week +
    hour_of_day +
    participant_id,
  data = like_model_data,
  family = binomial(
    link = "logit"
  )
)

cat(
  "Like model completed.\n"
)


# --------------------------------------------------
# 6. Preliminary FAVORITE model
# --------------------------------------------------

cat(
  "\n======================================\n"
)
cat(
  "ESTIMATING FAVORITE MODEL\n"
)
cat(
  "======================================\n"
)

favorite_model <- glm(
  favorited ~
    progression_bin +
    log_session_length +
    day_of_week +
    hour_of_day +
    participant_id,
  data = favorite_model_data,
  family = binomial(
    link = "logit"
  )
)

cat(
  "Favorite model completed.\n"
)


# --------------------------------------------------
# 7. Preliminary SHARE model
# --------------------------------------------------

cat(
  "\n======================================\n"
)
cat(
  "ESTIMATING SHARE MODEL\n"
)
cat(
  "======================================\n"
)

share_model <- glm(
  shared ~
    progression_bin +
    log_session_length +
    day_of_week +
    hour_of_day +
    participant_id,
  data = share_model_data,
  family = binomial(
    link = "logit"
  )
)

cat(
  "Share model completed.\n"
)


# --------------------------------------------------
# 8. Extract progression coefficients
# --------------------------------------------------
#
# exponentiate = TRUE converts log-odds coefficients
# into odds ratios.
#
# Odds ratio:
# 1.00 = no difference from first 20%
# <1.00 = lower odds than first 20%
# >1.00 = higher odds than first 20%.

extract_progression_results <- function(
    model,
    outcome_name
) {
  
  broom::tidy(
    model,
    conf.int = FALSE,
    exponentiate = FALSE
  ) %>%
    filter(
      str_detect(
        term,
        "^progression_bin"
      )
    ) %>%
    mutate(
      
      progression_bin = case_when(
        
        str_detect(
          term,
          "20–40%"
        ) ~ "20–40%",
        
        str_detect(
          term,
          "40–60%"
        ) ~ "40–60%",
        
        str_detect(
          term,
          "60–80%"
        ) ~ "60–80%",
        
        str_detect(
          term,
          "80–100%"
        ) ~ "80–100%",
        
        TRUE ~ term
      ),
      
      odds_ratio = exp(
        estimate
      ),
      
      ci_lower = exp(
        estimate -
          1.96 * std.error
      ),
      
      ci_upper = exp(
        estimate +
          1.96 * std.error
      ),
      
      outcome = outcome_name,
      
      p_value = p.value
    ) %>%
    select(
      outcome,
      progression_bin,
      odds_ratio,
      ci_lower,
      ci_upper,
      p_value
    )
}

like_results <- extract_progression_results(
  like_model,
  "Like"
)

favorite_results <- extract_progression_results(
  favorite_model,
  "Favorite"
)

share_results <- extract_progression_results(
  share_model,
  "Share"
)


progression_results <- bind_rows(
  like_results,
  favorite_results,
  share_results
)


# --------------------------------------------------
# 9. Display progression results
# --------------------------------------------------

cat(
  "\n======================================\n"
)
cat(
  "SESSION PROGRESSION RESULTS\n"
)
cat(
  "REFERENCE CATEGORY = 0–20%\n"
)
cat(
  "======================================\n"
)

print(
  progression_results %>%
    mutate(
      across(
        c(
          odds_ratio,
          ci_lower,
          ci_upper
        ),
        ~ round(.x, 3)
      ),
      
      p_value = round(
        p_value,
        4
      )
    ),
  n = Inf
)


# --------------------------------------------------
# 10. Create significance indicator
# --------------------------------------------------

progression_results <- progression_results %>%
  mutate(
    
    significant_05 =
      p_value < 0.05,
    
    significance = case_when(
      
      p_value < 0.001 ~ "***",
      
      p_value < 0.01 ~ "**",
      
      p_value < 0.05 ~ "*",
      
      TRUE ~ ""
    )
  )


# --------------------------------------------------
# 11. Model fit statistics
# --------------------------------------------------

model_fit <- tibble(
  
  outcome = c(
    "Like",
    "Favorite",
    "Share"
  ),
  
  observations = c(
    nobs(like_model),
    nobs(favorite_model),
    nobs(share_model)
  ),
  
  AIC = c(
    AIC(like_model),
    AIC(favorite_model),
    AIC(share_model)
  ),
  
  null_deviance = c(
    like_model$null.deviance,
    favorite_model$null.deviance,
    share_model$null.deviance
  ),
  
  residual_deviance = c(
    like_model$deviance,
    favorite_model$deviance,
    share_model$deviance
  )
)


cat(
  "\n--- MODEL FIT ---\n"
)

print(
  model_fit
)


# --------------------------------------------------
# 12. Save results
# --------------------------------------------------

write_csv(
  progression_results,
  "output/regressions/preliminary_progression_results.csv"
)

write_csv(
  model_fit,
  "output/regressions/preliminary_model_fit.csv"
)


# Save models themselves
saveRDS(
  like_model,
  "output/regressions/like_model_preliminary.rds"
)

saveRDS(
  favorite_model,
  "output/regressions/favorite_model_preliminary.rds"
)

saveRDS(
  share_model,
  "output/regressions/share_model_preliminary.rds"
)


# --------------------------------------------------
# 13. Save full coefficient tables
# --------------------------------------------------
# Use Wald confidence intervals instead of profile
# confidence intervals. This is much faster for the
# very large regression datasets used here.

create_fast_coefficient_table <- function(model) {
  
  broom::tidy(
    model,
    conf.int = FALSE,
    exponentiate = FALSE
  ) %>%
    mutate(
      odds_ratio = exp(estimate),
      
      ci_lower = exp(
        estimate - 1.96 * std.error
      ),
      
      ci_upper = exp(
        estimate + 1.96 * std.error
      )
    )
}


like_full <- create_fast_coefficient_table(
  like_model
)

favorite_full <- create_fast_coefficient_table(
  favorite_model
)

share_full <- create_fast_coefficient_table(
  share_model
)


write_csv(
  like_full,
  "output/regressions/like_model_full.csv"
)

write_csv(
  favorite_full,
  "output/regressions/favorite_model_full.csv"
)

write_csv(
  share_full,
  "output/regressions/share_model_full.csv"
)

cat(
  "\nFull coefficient tables saved successfully.\n"
)

# --------------------------------------------------
# 14. Finish
# --------------------------------------------------

cat(
  "\n======================================\n"
)

cat(
  "PRELIMINARY REGRESSIONS COMPLETE\n"
)

cat(
  "======================================\n"
)

cat(
  "\nMain results saved to:\n"
)

cat(
  "output/regressions/preliminary_progression_results.csv\n"
)