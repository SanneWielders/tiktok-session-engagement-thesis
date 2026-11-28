# 11_moderation_models.R
# ============================================================
# MODERATION MODELS: H4A AND H4B
#
# H4a:
# Usage frequency moderates the session-progression effect.
#
# Usage frequency =
# average reconstructed sessions per active TikTok day.
#
# H4b:
# Usage intensity moderates the session-progression effect.
#
# Usage intensity =
# average watched videos per reconstructed session.
#
# Participant fixed effects absorb the moderator main effects,
# but the session-position x moderator interactions remain
# identifiable.
# ============================================================

library(tidyverse)
library(broom)

dir.create("data/processed/models", recursive = TRUE, showWarnings = FALSE)
dir.create("output/models", recursive = TRUE, showWarnings = FALSE)

position_levels <- c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")

# ============================================================
# 1. CONSTRUCT PARTICIPANT-LEVEL MODERATORS
# ============================================================

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
) %>%
  mutate(
    participant_id = as.character(participant_id),
    active_date = as.Date(timestamp)
  )

participant_daily <- watch_sessions %>%
  group_by(
    participant_id,
    active_date
  ) %>%
  summarise(
    sessions_on_day = n_distinct(session_id),
    videos_on_day = n(),
    .groups = "drop"
  )

participant_frequency <- participant_daily %>%
  group_by(participant_id) %>%
  summarise(
    active_days = n_distinct(active_date),
    usage_frequency = mean(sessions_on_day),
    .groups = "drop"
  )

participant_intensity <- watch_sessions %>%
  group_by(
    participant_id,
    session_id
  ) %>%
  summarise(
    videos_in_session = n(),
    .groups = "drop"
  ) %>%
  group_by(participant_id) %>%
  summarise(
    usage_intensity = mean(videos_in_session),
    .groups = "drop"
  )

participant_moderators <- participant_frequency %>%
  left_join(
    participant_intensity,
    by = "participant_id"
  ) %>%
  mutate(
    usage_frequency_z = as.numeric(scale(usage_frequency)),
    usage_intensity_z = as.numeric(scale(usage_intensity))
  )

cat("\n--- PARTICIPANT MODERATORS ---\n")
print(participant_moderators, n = Inf)

cat("\n--- MODERATOR SUMMARY ---\n")
print(
  participant_moderators %>%
    summarise(
      frequency_mean = mean(usage_frequency),
      frequency_sd = sd(usage_frequency),
      frequency_min = min(usage_frequency),
      frequency_max = max(usage_frequency),
      intensity_mean = mean(usage_intensity),
      intensity_sd = sd(usage_intensity),
      intensity_min = min(usage_intensity),
      intensity_max = max(usage_intensity),
      frequency_intensity_correlation = cor(
        usage_frequency,
        usage_intensity
      )
    ),
  width = Inf
)

saveRDS(
  participant_moderators,
  "data/processed/participant_moderators.rds"
)

write_csv(
  participant_moderators,
  "output/models/participant_moderators.csv"
)

# ============================================================
# 2. PREPARE OUTCOME DATA
# ============================================================

prepare_outcome_data <- function(path) {

  readRDS(path) %>%
    mutate(
      participant_id = as.character(participant_id),
      session_position_bin = factor(
        session_position_bin,
        levels = position_levels
      ),
      day_of_week = factor(day_of_week),
      hour_of_day = factor(hour_of_day)
    ) %>%
    left_join(
      participant_moderators %>%
        select(
          participant_id,
          usage_frequency,
          usage_intensity,
          usage_frequency_z,
          usage_intensity_z
        ),
      by = "participant_id"
    )
}

like_data <- prepare_outcome_data(
  "data/processed/like_analysis_position_bins.rds"
)

favorite_data <- prepare_outcome_data(
  "data/processed/favorite_analysis_position_bins.rds"
)

share_data <- prepare_outcome_data(
  "data/processed/share_analysis_position_bins.rds"
)

# ============================================================
# 3. VALIDATE MODERATORS ARE CONSTANT WITHIN PARTICIPANT
# ============================================================

moderator_validation <- bind_rows(
  like_data %>%
    distinct(
      participant_id,
      usage_frequency,
      usage_intensity
    ),
  favorite_data %>%
    distinct(
      participant_id,
      usage_frequency,
      usage_intensity
    ),
  share_data %>%
    distinct(
      participant_id,
      usage_frequency,
      usage_intensity
    )
) %>%
  distinct() %>%
  group_by(participant_id) %>%
  summarise(
    n_frequency_values = n_distinct(usage_frequency),
    n_intensity_values = n_distinct(usage_intensity),
    .groups = "drop"
  )

cat("\n--- MODERATOR VALIDATION ---\n")
print(moderator_validation, n = Inf)

# ============================================================
# 4. FIT MODERATION MODELS
# ============================================================

fit_moderation_models <- function(
    data,
    outcome_var,
    outcome_label) {

  frequency_formula <- as.formula(
    paste0(
      outcome_var,
      " ~ session_position_bin * usage_frequency_z + ",
      "day_of_week + hour_of_day + factor(participant_id)"
    )
  )

  intensity_formula <- as.formula(
    paste0(
      outcome_var,
      " ~ session_position_bin * usage_intensity_z + ",
      "day_of_week + hour_of_day + factor(participant_id)"
    )
  )

  frequency_model <- glm(
    frequency_formula,
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  intensity_model <- glm(
    intensity_formula,
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  frequency_reduced <- glm(
    update(
      frequency_formula,
      . ~ . - session_position_bin:usage_frequency_z
    ),
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  intensity_reduced <- glm(
    update(
      intensity_formula,
      . ~ . - session_position_bin:usage_intensity_z
    ),
    data = data,
    family = binomial(link = "logit"),
    model = TRUE
  )

  frequency_interactions <- broom::tidy(
    frequency_model,
    conf.int = TRUE,
    exponentiate = FALSE
  ) %>%
    filter(
      str_detect(
        term,
        ":usage_frequency_z$"
      )
    ) %>%
    mutate(
      outcome = outcome_label,
      moderator = "Usage frequency",
      .before = 1
    )

  intensity_interactions <- broom::tidy(
    intensity_model,
    conf.int = TRUE,
    exponentiate = FALSE
  ) %>%
    filter(
      str_detect(
        term,
        ":usage_intensity_z$"
      )
    ) %>%
    mutate(
      outcome = outcome_label,
      moderator = "Usage intensity",
      .before = 1
    )

  frequency_lrt <- anova(
    frequency_reduced,
    frequency_model,
    test = "LRT"
  )

  intensity_lrt <- anova(
    intensity_reduced,
    intensity_model,
    test = "LRT"
  )

  frequency_omnibus <- tibble(
    outcome = outcome_label,
    moderator = "Usage frequency",
    statistic = frequency_lrt$Deviance[2],
    df = frequency_lrt$Df[2],
    p_value = frequency_lrt$"Pr(>Chi)"[2],
    n = nobs(frequency_model)
  )

  intensity_omnibus <- tibble(
    outcome = outcome_label,
    moderator = "Usage intensity",
    statistic = intensity_lrt$Deviance[2],
    df = intensity_lrt$Df[2],
    p_value = intensity_lrt$"Pr(>Chi)"[2],
    n = nobs(intensity_model)
  )

  list(
    frequency_model = frequency_model,
    intensity_model = intensity_model,
    frequency_reduced = frequency_reduced,
    intensity_reduced = intensity_reduced,
    frequency_interactions = frequency_interactions,
    intensity_interactions = intensity_interactions,
    frequency_omnibus = frequency_omnibus,
    intensity_omnibus = intensity_omnibus
  )
}

like_results <- fit_moderation_models(
  like_data,
  "liked",
  "Like"
)

favorite_results <- fit_moderation_models(
  favorite_data,
  "favorited",
  "Favorite"
)

share_results <- fit_moderation_models(
  share_data,
  "shared",
  "Share"
)

# ============================================================
# 5. SAVE MODELS
# ============================================================

saveRDS(
  like_results$frequency_model,
  "data/processed/models/like_model_frequency.rds"
)
saveRDS(
  favorite_results$frequency_model,
  "data/processed/models/favorite_model_frequency.rds"
)
saveRDS(
  share_results$frequency_model,
  "data/processed/models/share_model_frequency.rds"
)

saveRDS(
  like_results$intensity_model,
  "data/processed/models/like_model_intensity.rds"
)
saveRDS(
  favorite_results$intensity_model,
  "data/processed/models/favorite_model_intensity.rds"
)
saveRDS(
  share_results$intensity_model,
  "data/processed/models/share_model_intensity.rds"
)

saveRDS(
  like_results$frequency_reduced,
  "data/processed/models/like_model_frequency_reduced.rds"
)
saveRDS(
  favorite_results$frequency_reduced,
  "data/processed/models/favorite_model_frequency_reduced.rds"
)
saveRDS(
  share_results$frequency_reduced,
  "data/processed/models/share_model_frequency_reduced.rds"
)

saveRDS(
  like_results$intensity_reduced,
  "data/processed/models/like_model_intensity_reduced.rds"
)
saveRDS(
  favorite_results$intensity_reduced,
  "data/processed/models/favorite_model_intensity_reduced.rds"
)
saveRDS(
  share_results$intensity_reduced,
  "data/processed/models/share_model_intensity_reduced.rds"
)

# ============================================================
# 6. SAVE RESULT TABLES
# ============================================================

interaction_results <- bind_rows(
  like_results$frequency_interactions,
  favorite_results$frequency_interactions,
  share_results$frequency_interactions,
  like_results$intensity_interactions,
  favorite_results$intensity_interactions,
  share_results$intensity_interactions
)

omnibus_results <- bind_rows(
  like_results$frequency_omnibus,
  favorite_results$frequency_omnibus,
  share_results$frequency_omnibus,
  like_results$intensity_omnibus,
  favorite_results$intensity_omnibus,
  share_results$intensity_omnibus
)

write_csv(
  interaction_results,
  "output/models/moderation_interaction_coefficients.csv"
)

write_csv(
  omnibus_results,
  "output/models/moderation_omnibus_tests.csv"
)

saveRDS(
  interaction_results,
  "data/processed/models/moderation_interaction_coefficients.rds"
)

saveRDS(
  omnibus_results,
  "data/processed/models/moderation_omnibus_tests.rds"
)

cat("\n--- H4 INTERACTION COEFFICIENTS ---\n")
print(
  interaction_results %>%
    select(
      outcome,
      moderator,
      term,
      estimate,
      std.error,
      statistic,
      p.value
    ),
  n = Inf
)

cat("\n--- H4 OMNIBUS TESTS ---\n")
print(omnibus_results, n = Inf)

cat("\n======================================\n")
cat("SCRIPT 11 COMPLETE: MODERATION MODELS\n")
cat("======================================\n")
