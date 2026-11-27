# 07_session_progression_descriptives.R
# Descriptive analysis of engagement across TikTok session progression

library(tidyverse)

# --------------------------------------------------
# 1. Load data
# --------------------------------------------------

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
)

like_analysis <- readRDS(
  "data/processed/like_analysis.rds"
)

favorite_analysis <- readRDS(
  "data/processed/favorite_analysis.rds"
)

share_analysis <- readRDS(
  "data/processed/share_analysis.rds"
)

cat("\n--- DATA LOADED ---\n")

cat(
  "Watch-session observations:",
  nrow(watch_sessions),
  "\n"
)

cat(
  "Like-analysis observations:",
  nrow(like_analysis),
  "\n"
)

cat(
  "Favorite-analysis observations:",
  nrow(favorite_analysis),
  "\n"
)

cat(
  "Share-analysis observations:",
  nrow(share_analysis),
  "\n"
)


# --------------------------------------------------
# 2. Select session variables
# --------------------------------------------------

session_variables <- watch_sessions %>%
  select(
    participant_id,
    timestamp,
    video_id,
    session_id,
    session_position,
    session_length,
    elapsed_seconds,
    session_duration_seconds,
    usage_frequency,
    usage_intensity,
    day_of_week,
    hour_of_day
  )


# --------------------------------------------------
# 3. Add session information to outcome datasets
# --------------------------------------------------

like_progression <- like_analysis %>%
  left_join(
    session_variables,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  )

favorite_progression <- favorite_analysis %>%
  left_join(
    session_variables,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  )

share_progression <- share_analysis %>%
  left_join(
    session_variables,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  )


# --------------------------------------------------
# 4. Check session linkage
# --------------------------------------------------

cat("\n--- SESSION LINKAGE CHECK ---\n")

cat(
  "Missing session ID - likes:",
  sum(is.na(like_progression$session_id)),
  "\n"
)

cat(
  "Missing session ID - favorites:",
  sum(is.na(favorite_progression$session_id)),
  "\n"
)

cat(
  "Missing session ID - shares:",
  sum(is.na(share_progression$session_id)),
  "\n"
)


# --------------------------------------------------
# 5. Construct relative session progression
# --------------------------------------------------

add_progression <- function(data) {
  
  data %>%
    mutate(
      
      relative_progression = case_when(
        session_length > 1 ~
          (session_position - 1) /
          (session_length - 1),
        
        TRUE ~ NA_real_
      ),
      
      progression_bin = cut(
        relative_progression,
        breaks = c(
          -Inf,
          0.20,
          0.40,
          0.60,
          0.80,
          Inf
        ),
        labels = c(
          "0–20%",
          "20–40%",
          "40–60%",
          "60–80%",
          "80–100%"
        ),
        include.lowest = TRUE,
        right = TRUE
      )
    )
}


like_progression <- add_progression(
  like_progression
)

favorite_progression <- add_progression(
  favorite_progression
)

share_progression <- add_progression(
  share_progression
)


# --------------------------------------------------
# 6. Check progression variable
# --------------------------------------------------

cat("\n--- PROGRESSION CHECK ---\n")

cat(
  "Like observations in single-video sessions:",
  sum(is.na(like_progression$relative_progression)),
  "\n"
)

cat(
  "Favorite observations in single-video sessions:",
  sum(is.na(favorite_progression$relative_progression)),
  "\n"
)

cat(
  "Share observations in single-video sessions:",
  sum(is.na(share_progression$relative_progression)),
  "\n"
)

cat(
  "Minimum relative progression:",
  min(
    share_progression$relative_progression,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Maximum relative progression:",
  max(
    share_progression$relative_progression,
    na.rm = TRUE
  ),
  "\n"
)


# --------------------------------------------------
# 7. Observation-level descriptive rates
# --------------------------------------------------

like_by_bin <- like_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(liked),
    engagement_rate = mean(liked),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Like"
  )


favorite_by_bin <- favorite_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(favorited),
    engagement_rate = mean(favorited),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Favorite"
  )


share_by_bin <- share_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(shared),
    engagement_rate = mean(shared),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Share"
  )


engagement_by_bin <- bind_rows(
  like_by_bin,
  favorite_by_bin,
  share_by_bin
)


cat("\n--- ENGAGEMENT BY SESSION PROGRESSION ---\n")

print(
  engagement_by_bin %>%
    mutate(
      engagement_percent =
        round(
          engagement_rate * 100,
          3
        )
    ) %>%
    select(
      outcome,
      progression_bin,
      observations,
      positive_events,
      engagement_percent
    )
)


# --------------------------------------------------
# 8. Participant-balanced descriptive rates
# --------------------------------------------------
# First calculate each participant's engagement
# rate in each progression bin.
#
# Then average these rates across participants.
#
# This prevents participants with very large viewing
# histories from completely dominating the descriptive
# pattern.

like_user_bin <- like_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    participant_id,
    progression_bin
  ) %>%
  summarise(
    user_rate = mean(liked),
    observations = n(),
    .groups = "drop"
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    engagement_rate = mean(user_rate),
    n_users = n(),
    sd_user_rate = sd(user_rate),
    se_user_rate =
      sd_user_rate / sqrt(n_users),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Like"
  )


favorite_user_bin <- favorite_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    participant_id,
    progression_bin
  ) %>%
  summarise(
    user_rate = mean(favorited),
    observations = n(),
    .groups = "drop"
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    engagement_rate = mean(user_rate),
    n_users = n(),
    sd_user_rate = sd(user_rate),
    se_user_rate =
      sd_user_rate / sqrt(n_users),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Favorite"
  )


share_user_bin <- share_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    participant_id,
    progression_bin
  ) %>%
  summarise(
    user_rate = mean(shared),
    observations = n(),
    .groups = "drop"
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    engagement_rate = mean(user_rate),
    n_users = n(),
    sd_user_rate = sd(user_rate),
    se_user_rate =
      sd_user_rate / sqrt(n_users),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Share"
  )


user_balanced_engagement <- bind_rows(
  like_user_bin,
  favorite_user_bin,
  share_user_bin
)


cat("\n--- PARTICIPANT-BALANCED ENGAGEMENT RATES ---\n")

print(
  user_balanced_engagement %>%
    mutate(
      engagement_percent =
        round(
          engagement_rate * 100,
          3
        )
    ) %>%
    select(
      outcome,
      progression_bin,
      n_users,
      engagement_percent
    )
)


# --------------------------------------------------
# 9. Create descriptive plots
# --------------------------------------------------

dir.create(
  "output/descriptives",
  showWarnings = FALSE,
  recursive = TRUE
)


# LIKE

like_plot <- like_by_bin %>%
  ggplot(
    aes(
      x = progression_bin,
      y = engagement_rate * 100,
      group = 1
    )
  ) +
  geom_line() +
  geom_point(size = 2.5) +
  labs(
    title = "Likelihood of Liking Across Session Progression",
    x = "Relative position within viewing session",
    y = "Like rate (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "output/descriptives/like_by_session_progression.png",
  like_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# FAVORITE

favorite_plot <- favorite_by_bin %>%
  ggplot(
    aes(
      x = progression_bin,
      y = engagement_rate * 100,
      group = 1
    )
  ) +
  geom_line() +
  geom_point(size = 2.5) +
  labs(
    title = "Likelihood of Favoriting Across Session Progression",
    x = "Relative position within viewing session",
    y = "Favorite rate (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "output/descriptives/favorite_by_session_progression.png",
  favorite_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# SHARE

share_plot <- share_by_bin %>%
  ggplot(
    aes(
      x = progression_bin,
      y = engagement_rate * 100,
      group = 1
    )
  ) +
  geom_line() +
  geom_point(size = 2.5) +
  labs(
    title = "Likelihood of Sharing Across Session Progression",
    x = "Relative position within viewing session",
    y = "Share rate (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "output/descriptives/share_by_session_progression.png",
  share_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# --------------------------------------------------
# 10. Combined descriptive figure
# --------------------------------------------------

combined_plot <- engagement_by_bin %>%
  mutate(
    engagement_percent =
      engagement_rate * 100
  ) %>%
  ggplot(
    aes(
      x = progression_bin,
      y = engagement_percent,
      group = outcome,
      linetype = outcome,
      shape = outcome
    )
  ) +
  geom_line() +
  geom_point(size = 2.5) +
  labs(
    title = "Engagement Across TikTok Session Progression",
    x = "Relative position within viewing session",
    y = "Engagement rate (%)",
    linetype = "Outcome",
    shape = "Outcome"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "output/descriptives/all_engagement_session_progression.png",
  combined_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# --------------------------------------------------
# 11. Save descriptive tables
# --------------------------------------------------

write_csv(
  engagement_by_bin,
  "output/descriptives/engagement_by_progression_bin.csv"
)

write_csv(
  user_balanced_engagement,
  "output/descriptives/user_balanced_engagement_by_progression_bin.csv"
)


# --------------------------------------------------
# 12. Save analysis-ready progression datasets
# --------------------------------------------------

saveRDS(
  like_progression,
  "data/processed/like_progression.rds"
)

saveRDS(
  favorite_progression,
  "data/processed/favorite_progression.rds"
)

saveRDS(
  share_progression,
  "data/processed/share_progression.rds"
)


cat("\n======================================\n")
cat("SESSION PROGRESSION DESCRIPTIVES COMPLETE\n")
cat("======================================\n")