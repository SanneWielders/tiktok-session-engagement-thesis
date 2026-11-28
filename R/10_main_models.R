# 10_main_models.R
# ============================================================
# MAIN HYPOTHESIS MODELS: H1-H3
#
# H1: Session progression -> Like
# H2: Session progression -> Favorite
# H3: Session progression -> Share
#
# Three specifications per outcome:
# 1. Full sample
# 2. Same base model on metadata-complete sample
# 3. Metadata-adjusted model
#
# Participant fixed effects are included.
# Session length is intentionally omitted from the primary
# specification because it is mechanically related to
# absolute session position.
# ============================================================

library(tidyverse)
library(broom)

dir.create("data/processed/models", recursive = TRUE, showWarnings = FALSE)
dir.create("output/models", recursive = TRUE, showWarnings = FALSE)

position_levels <- c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")

prepare_model_data <- function(data) {
  data %>%
    mutate(
      session_position_bin = factor(
        session_position_bin,
        levels = position_levels
      ),
      day_of_week = factor(day_of_week),
      hour_of_day = factor(hour_of_day),
      participant_id = factor(participant_id),
      log_video_duration = log1p(video_duration)
    )
}

fit_outcome_models <- function(data, outcome_var, outcome_label) {

  data <- prepare_model_data(data)

  full_formula <- as.formula(
    paste0(
      outcome_var,
      " ~ session_position_bin + day_of_week + hour_of_day + factor(participant_id)"
    )
  )

  metadata_formula <- as.formula(
    paste0(
      outcome_var,
      " ~ session_position_bin + day_of_week + hour_of_day + ",
      "log_video_duration + video_popularity + factor(participant_id)"
    )
  )

  metadata_complete <- data %>%
    filter(
      !is.na(video_duration),
      video_duration > 0,
      !is.na(video_popularity)
    )

  model_full <- glm(
    full_formula,
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  model_metadata_base <- glm(
    full_formula,
    data = metadata_complete,
    family = binomial(link = "logit"),
    model = TRUE
  )

  model_metadata_adjusted <- glm(
    metadata_formula,
    data = metadata_complete,
    family = binomial(link = "logit"),
    model = TRUE
  )

  reduced_formula <- update(
    full_formula,
    . ~ . - session_position_bin
  )

  reduced_model <- glm(
    reduced_formula,
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  omnibus <- anova(
    reduced_model,
    model_full,
    test = "LRT"
  )

  coefficient_table <- broom::tidy(
    model_full,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    filter(str_detect(term, "^session_position_bin")) %>%
    mutate(
      outcome = outcome_label,
      specification = "Full sample",
      .before = 1
    )

  metadata_base_table <- broom::tidy(
    model_metadata_base,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    filter(str_detect(term, "^session_position_bin")) %>%
    mutate(
      outcome = outcome_label,
      specification = "Metadata-complete base",
      .before = 1
    )

  metadata_adjusted_table <- broom::tidy(
    model_metadata_adjusted,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    filter(str_detect(term, "^session_position_bin")) %>%
    mutate(
      outcome = outcome_label,
      specification = "Metadata-adjusted",
      .before = 1
    )

  omnibus_table <- tibble(
    outcome = outcome_label,
    statistic = omnibus$Deviance[2],
    df = omnibus$Df[2],
    p_value = omnibus$"Pr(>Chi)"[2],
    n = nobs(model_full)
  )

  list(
    model_full = model_full,
    model_metadata_base = model_metadata_base,
    model_metadata_adjusted = model_metadata_adjusted,
    reduced_model = reduced_model,
    coefficient_table = coefficient_table,
    metadata_base_table = metadata_base_table,
    metadata_adjusted_table = metadata_adjusted_table,
    omnibus_table = omnibus_table
  )
}

like_data <- readRDS("data/processed/like_analysis_position_bins.rds")
favorite_data <- readRDS("data/processed/favorite_analysis_position_bins.rds")
share_data <- readRDS("data/processed/share_analysis_position_bins.rds")

cat("\n--- MAIN MODEL SAMPLE SIZES ---\n")
cat("Like:", nrow(like_data), "\n")
cat("Favorite:", nrow(favorite_data), "\n")
cat("Share:", nrow(share_data), "\n")

like_results <- fit_outcome_models(like_data, "liked", "Like")
favorite_results <- fit_outcome_models(favorite_data, "favorited", "Favorite")
share_results <- fit_outcome_models(share_data, "shared", "Share")

saveRDS(like_results$model_full, "data/processed/models/like_model_full.rds")
saveRDS(favorite_results$model_full, "data/processed/models/favorite_model_full.rds")
saveRDS(share_results$model_full, "data/processed/models/share_model_full.rds")

saveRDS(
  like_results$model_metadata_base,
  "data/processed/models/like_model_metadata_base.rds"
)
saveRDS(
  favorite_results$model_metadata_base,
  "data/processed/models/favorite_model_metadata_base.rds"
)
saveRDS(
  share_results$model_metadata_base,
  "data/processed/models/share_model_metadata_base.rds"
)

saveRDS(
  like_results$model_metadata_adjusted,
  "data/processed/models/like_model_metadata_adjusted.rds"
)
saveRDS(
  favorite_results$model_metadata_adjusted,
  "data/processed/models/favorite_model_metadata_adjusted.rds"
)
saveRDS(
  share_results$model_metadata_adjusted,
  "data/processed/models/share_model_metadata_adjusted.rds"
)

saveRDS(like_results$reduced_model, "data/processed/models/like_model_reduced.rds")
saveRDS(
  favorite_results$reduced_model,
  "data/processed/models/favorite_model_reduced.rds"
)
saveRDS(share_results$reduced_model, "data/processed/models/share_model_reduced.rds")

all_coefficients <- bind_rows(
  like_results$coefficient_table,
  favorite_results$coefficient_table,
  share_results$coefficient_table,
  like_results$metadata_base_table,
  favorite_results$metadata_base_table,
  share_results$metadata_base_table,
  like_results$metadata_adjusted_table,
  favorite_results$metadata_adjusted_table,
  share_results$metadata_adjusted_table
)

omnibus_results <- bind_rows(
  like_results$omnibus_table,
  favorite_results$omnibus_table,
  share_results$omnibus_table
)

write_csv(
  all_coefficients,
  "output/models/main_model_position_effects.csv"
)

write_csv(
  omnibus_results,
  "output/models/main_model_omnibus_tests.csv"
)

saveRDS(
  all_coefficients,
  "data/processed/models/main_model_position_effects.rds"
)

saveRDS(
  omnibus_results,
  "data/processed/models/main_model_omnibus_tests.rds"
)

cat("\n--- FULL-SAMPLE POSITION EFFECTS ---\n")
print(
  all_coefficients %>%
    filter(specification == "Full sample") %>%
    select(outcome, term, estimate, conf.low, conf.high, p.value),
  n = Inf
)

cat("\n--- METADATA-ADJUSTED POSITION EFFECTS ---\n")
print(
  all_coefficients %>%
    filter(specification == "Metadata-adjusted") %>%
    select(outcome, term, estimate, conf.low, conf.high, p.value),
  n = Inf
)

cat("\n--- OMNIBUS SESSION-POSITION TESTS ---\n")
print(omnibus_results, n = Inf)

cat("\n======================================\n")
cat("SCRIPT 10 COMPLETE: MAIN MODELS\n")
cat("======================================\n")
