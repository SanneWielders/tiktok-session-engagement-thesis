# 05_construct_sessions.R
# Examine inter-arrival times, compare session thresholds,
# reconstruct TikTok viewing sessions, and create
# session-level variables and user-activity moderators

library(tidyverse)
library(lubridate)

# --------------------------------------------------
# 1. Load cleaned viewing history
# --------------------------------------------------

watch_clean <- readRDS(
  "data/processed/watch_clean.rds"
)

cat("\n--- CLEANED WATCH HISTORY ---\n")

cat(
  "Viewing observations:",
  nrow(watch_clean),
  "\n"
)

cat(
  "Participants:",
  n_distinct(watch_clean$participant_id),
  "\n"
)

# --------------------------------------------------
# 2. Order viewing history chronologically
# --------------------------------------------------

watch_ordered <- watch_clean %>%
  arrange(
    participant_id,
    timestamp
  )

# --------------------------------------------------
# 3. Calculate inter-arrival times
# --------------------------------------------------

watch_gaps <- watch_ordered %>%
  group_by(participant_id) %>%
  mutate(
    previous_timestamp = lag(timestamp),
    
    gap_seconds = as.numeric(
      difftime(
        timestamp,
        previous_timestamp,
        units = "secs"
      )
    ),
    
    gap_minutes = gap_seconds / 60
  ) %>%
  ungroup()

# --------------------------------------------------
# 4. Basic gap checks
# --------------------------------------------------

cat("\n--- GAP CHECKS ---\n")

cat(
  "Missing gaps:",
  sum(is.na(watch_gaps$gap_seconds)),
  "\n"
)

cat(
  "Negative gaps:",
  sum(
    watch_gaps$gap_seconds < 0,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Zero-second gaps:",
  sum(
    watch_gaps$gap_seconds == 0,
    na.rm = TRUE
  ),
  "\n"
)

# --------------------------------------------------
# 5. Overall gap distribution
# --------------------------------------------------

gap_summary <- watch_gaps %>%
  filter(
    !is.na(gap_seconds)
  ) %>%
  summarise(
    n_gaps = n(),
    
    min_seconds = min(
      gap_seconds
    ),
    
    p25_seconds = quantile(
      gap_seconds,
      0.25
    ),
    
    median_seconds = median(
      gap_seconds
    ),
    
    p75_seconds = quantile(
      gap_seconds,
      0.75
    ),
    
    p90_seconds = quantile(
      gap_seconds,
      0.90
    ),
    
    p95_seconds = quantile(
      gap_seconds,
      0.95
    ),
    
    p99_seconds = quantile(
      gap_seconds,
      0.99
    ),
    
    max_seconds = max(
      gap_seconds
    )
  )

cat("\n--- OVERALL GAP DISTRIBUTION ---\n")

print(
  gap_summary,
  width = Inf
)

# --------------------------------------------------
# 6. Percentage of gaps below candidate thresholds
# --------------------------------------------------

gap_threshold_summary <- watch_gaps %>%
  filter(
    !is.na(gap_seconds)
  ) %>%
  summarise(
    within_30_sec = mean(
      gap_seconds <= 30
    ),
    
    within_60_sec = mean(
      gap_seconds <= 60
    ),
    
    within_90_sec = mean(
      gap_seconds <= 90
    ),
    
    within_105_sec = mean(
      gap_seconds <= 105
    ),
    
    within_120_sec = mean(
      gap_seconds <= 120
    ),
    
    within_180_sec = mean(
      gap_seconds <= 180
    ),
    
    within_300_sec = mean(
      gap_seconds <= 300
    ),
    
    within_600_sec = mean(
      gap_seconds <= 600
    ),
    
    within_1800_sec = mean(
      gap_seconds <= 1800
    )
  )

cat("\n--- GAP THRESHOLD SUMMARY ---\n")

print(
  gap_threshold_summary,
  width = Inf
)

# --------------------------------------------------
# 7. Gap distribution by participant
# --------------------------------------------------

gap_by_participant <- watch_gaps %>%
  filter(
    !is.na(gap_seconds)
  ) %>%
  group_by(participant_id) %>%
  summarise(
    n_gaps = n(),
    
    median_seconds = median(
      gap_seconds
    ),
    
    p75_seconds = quantile(
      gap_seconds,
      0.75
    ),
    
    p90_seconds = quantile(
      gap_seconds,
      0.90
    ),
    
    p95_seconds = quantile(
      gap_seconds,
      0.95
    ),
    
    .groups = "drop"
  )

cat("\n--- GAP DISTRIBUTION BY PARTICIPANT ---\n")

print(
  gap_by_participant,
  n = Inf,
  width = Inf
)

# --------------------------------------------------
# 8. Create interpretable gap categories
# --------------------------------------------------

gap_categories <- watch_gaps %>%
  filter(
    !is.na(gap_seconds)
  ) %>%
  mutate(
    gap_category = case_when(
      gap_seconds <= 30 ~ "0-30 sec",
      gap_seconds <= 60 ~ "31-60 sec",
      gap_seconds <= 120 ~ "61-120 sec",
      gap_seconds <= 300 ~ "2-5 min",
      gap_seconds <= 600 ~ "5-10 min",
      gap_seconds <= 1800 ~ "10-30 min",
      gap_seconds <= 3600 ~ "30-60 min",
      TRUE ~ ">60 min"
    ),
    
    gap_category = factor(
      gap_category,
      levels = c(
        "0-30 sec",
        "31-60 sec",
        "61-120 sec",
        "2-5 min",
        "5-10 min",
        "10-30 min",
        "30-60 min",
        ">60 min"
      )
    )
  ) %>%
  count(
    gap_category,
    .drop = FALSE
  ) %>%
  mutate(
    percentage = 100 * n / sum(n)
  )

cat("\n--- GAP CATEGORIES ---\n")

print(
  gap_categories,
  n = Inf
)

# --------------------------------------------------
# 9. Plot raw inter-arrival-time distribution
# --------------------------------------------------

gap_plot_data <- watch_gaps %>%
  filter(
    !is.na(gap_seconds),
    gap_seconds <= 1800
  )

gap_plot <- ggplot(
  gap_plot_data,
  aes(
    x = gap_seconds
  )
) +
  geom_histogram(
    bins = 100
  ) +
  labs(
    title = "Distribution of Inter-Arrival Times",
    subtitle = "Gaps up to 30 minutes",
    x = "Time between consecutive video views (seconds)",
    y = "Number of observations"
  ) +
  theme_minimal()

print(gap_plot)

# --------------------------------------------------
# 10. Plot log-transformed gap distribution
# --------------------------------------------------

gap_log_plot <- watch_gaps %>%
  filter(
    !is.na(gap_seconds),
    gap_seconds > 0
  ) %>%
  ggplot(
    aes(
      x = log10(gap_seconds)
    )
  ) +
  geom_histogram(
    bins = 100
  ) +
  labs(
    title = "Log Distribution of Inter-Arrival Times",
    x = "log10(gap in seconds)",
    y = "Number of observations"
  ) +
  theme_minimal()

print(gap_log_plot)

# --------------------------------------------------
# 11. Save gap plots
# --------------------------------------------------

ggsave(
  "output/gap_distribution_30min.png",
  plot = gap_plot,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "output/gap_distribution_log.png",
  plot = gap_log_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# --------------------------------------------------
# 12. Function to reconstruct sessions under
#     different candidate thresholds
# --------------------------------------------------

create_sessions <- function(
    data,
    threshold_seconds
) {
  
  data %>%
    arrange(
      participant_id,
      timestamp
    ) %>%
    group_by(participant_id) %>%
    mutate(
      new_session = case_when(
        is.na(gap_seconds) ~ 1L,
        gap_seconds > threshold_seconds ~ 1L,
        TRUE ~ 0L
      ),
      
      session_number = cumsum(
        new_session
      )
    ) %>%
    ungroup() %>%
    mutate(
      session_id = paste(
        participant_id,
        session_number,
        sep = "_"
      )
    )
}

# --------------------------------------------------
# 13. Function to summarise sessions under a threshold
# --------------------------------------------------

summarise_threshold <- function(
    data,
    threshold_seconds
) {
  
  temp <- create_sessions(
    data = data,
    threshold_seconds = threshold_seconds
  )
  
  session_summary_temp <- temp %>%
    group_by(
      participant_id,
      session_id
    ) %>%
    summarise(
      session_length = n(),
      
      session_start = min(timestamp),
      
      session_end = max(timestamp),
      
      session_duration_seconds =
        as.numeric(
          difftime(
            session_end,
            session_start,
            units = "secs"
          )
        ),
      
      .groups = "drop"
    )
  
  tibble(
    threshold_seconds = threshold_seconds,
    
    threshold_minutes =
      threshold_seconds / 60,
    
    n_sessions =
      nrow(session_summary_temp),
    
    median_session_length =
      median(
        session_summary_temp$session_length
      ),
    
    mean_session_length =
      mean(
        session_summary_temp$session_length
      ),
    
    p90_session_length =
      quantile(
        session_summary_temp$session_length,
        0.90
      ),
    
    single_video_sessions_pct =
      mean(
        session_summary_temp$session_length == 1
      ) * 100,
    
    median_session_duration_min =
      median(
        session_summary_temp$session_duration_seconds
      ) / 60,
    
    mean_session_duration_min =
      mean(
        session_summary_temp$session_duration_seconds
      ) / 60
  )
}

# --------------------------------------------------
# 14. Compare candidate session thresholds
# --------------------------------------------------

candidate_thresholds <- c(
  90,
  105,
  120,
  180,
  300
)

threshold_comparison <- map_dfr(
  candidate_thresholds,
  ~ summarise_threshold(
    data = watch_gaps,
    threshold_seconds = .x
  )
)

cat("\n--- SESSION THRESHOLD COMPARISON ---\n")

print(
  threshold_comparison,
  width = Inf
)

# --------------------------------------------------
# 15. Select primary session threshold
# --------------------------------------------------

# Primary threshold:
# 105 seconds.
#
# This threshold is close to the upper end of the
# dominant short-gap distribution in the current data.
# Alternative thresholds will remain available for
# later robustness checks.

session_threshold_seconds <- 105

cat(
  "\nPrimary session threshold:",
  session_threshold_seconds,
  "seconds\n"
)

# --------------------------------------------------
# 16. Construct final sessions
# --------------------------------------------------

watch_sessions <- create_sessions(
  data = watch_gaps,
  threshold_seconds =
    session_threshold_seconds
)

cat("\n--- SESSION CONSTRUCTION ---\n")

cat(
  "Total sessions:",
  n_distinct(
    watch_sessions$session_id
  ),
  "\n"
)

# --------------------------------------------------
# 17. Create within-session variables
# --------------------------------------------------

watch_sessions <- watch_sessions %>%
  group_by(
    participant_id,
    session_id
  ) %>%
  arrange(
    timestamp,
    .by_group = TRUE
  ) %>%
  mutate(
    # Absolute ordinal position in session
    session_position = row_number(),
    
    # Number of videos in session
    session_length = n(),
    
    # Session start timestamp
    session_start = min(timestamp),
    
    # Session end timestamp
    session_end = max(timestamp),
    
    # Time elapsed since session began
    elapsed_seconds = as.numeric(
      difftime(
        timestamp,
        session_start,
        units = "secs"
      )
    ),
    
    elapsed_minutes =
      elapsed_seconds / 60,
    
    # Total session duration
    session_duration_seconds =
      as.numeric(
        difftime(
          session_end,
          session_start,
          units = "secs"
        )
      ),
    
    session_duration_minutes =
      session_duration_seconds / 60
  ) %>%
  ungroup()

# --------------------------------------------------
# 18. Add calendar variables
# --------------------------------------------------

watch_sessions <- watch_sessions %>%
  mutate(
    date = as.Date(
      timestamp
    ),
    
    day_of_week = wday(
      timestamp,
      label = TRUE,
      abbr = FALSE,
      week_start = 1
    ),
    
    hour_of_day = hour(
      timestamp
    )
  )

# --------------------------------------------------
# 19. Create session-level dataset
# --------------------------------------------------

session_level <- watch_sessions %>%
  group_by(
    participant_id,
    session_id
  ) %>%
  summarise(
    session_start =
      first(session_start),
    
    session_end =
      first(session_end),
    
    date =
      first(date),
    
    session_length =
      first(session_length),
    
    session_duration_seconds =
      first(session_duration_seconds),
    
    session_duration_minutes =
      first(session_duration_minutes),
    
    .groups = "drop"
  )

# --------------------------------------------------
# 20. Overall session descriptives
# --------------------------------------------------

session_descriptives <- session_level %>%
  summarise(
    n_sessions = n(),
    
    median_session_length =
      median(session_length),
    
    mean_session_length =
      mean(session_length),
    
    p25_session_length =
      quantile(
        session_length,
        0.25
      ),
    
    p75_session_length =
      quantile(
        session_length,
        0.75
      ),
    
    p90_session_length =
      quantile(
        session_length,
        0.90
      ),
    
    max_session_length =
      max(session_length),
    
    median_duration_minutes =
      median(
        session_duration_minutes
      ),
    
    mean_duration_minutes =
      mean(
        session_duration_minutes
      ),
    
    p90_duration_minutes =
      quantile(
        session_duration_minutes,
        0.90
      )
  )

cat("\n--- SESSION DESCRIPTIVES ---\n")

print(
  session_descriptives,
  width = Inf
)

# --------------------------------------------------
# 21. Session descriptives by participant
# --------------------------------------------------

session_by_participant <- session_level %>%
  group_by(
    participant_id
  ) %>%
  summarise(
    n_sessions = n(),
    
    median_session_length =
      median(
        session_length
      ),
    
    mean_session_length =
      mean(
        session_length
      ),
    
    median_session_duration_min =
      median(
        session_duration_minutes
      ),
    
    mean_session_duration_min =
      mean(
        session_duration_minutes
      ),
    
    .groups = "drop"
  )

cat("\n--- SESSION DESCRIPTIVES BY PARTICIPANT ---\n")

print(
  session_by_participant,
  n = Inf,
  width = Inf
)

# --------------------------------------------------
# 22. Create participant-level activity measures
# --------------------------------------------------

# Active day = a calendar day containing at least
# one recorded TikTok viewing observation.

active_days <- watch_sessions %>%
  distinct(
    participant_id,
    date
  ) %>%
  count(
    participant_id,
    name = "n_active_days"
  )

# Number of sessions per participant
participant_sessions <- session_level %>%
  count(
    participant_id,
    name = "n_sessions"
  )

# Number of videos per participant
participant_videos <- watch_sessions %>%
  count(
    participant_id,
    name = "n_videos"
  )

# --------------------------------------------------
# 23. Construct usage frequency and usage intensity
# --------------------------------------------------

user_activity <- active_days %>%
  left_join(
    participant_sessions,
    by = "participant_id"
  ) %>%
  left_join(
    participant_videos,
    by = "participant_id"
  ) %>%
  mutate(
    # Usage frequency:
    # average number of reconstructed sessions
    # on days when the participant used TikTok
    usage_frequency =
      n_sessions / n_active_days,
    
    # Usage intensity:
    # average number of videos consumed
    # per reconstructed session
    usage_intensity =
      n_videos / n_sessions
  )

cat("\n--- USER ACTIVITY MEASURES ---\n")

print(
  user_activity,
  n = Inf,
  width = Inf
)

# --------------------------------------------------
# 24. Add moderators back to viewing-level data
# --------------------------------------------------

watch_sessions <- watch_sessions %>%
  left_join(
    user_activity %>%
      select(
        participant_id,
        usage_frequency,
        usage_intensity
      ),
    by = "participant_id"
  )

# --------------------------------------------------
# 25. Basic checks of constructed variables
# --------------------------------------------------

cat("\n--- FINAL VARIABLE CHECKS ---\n")

cat(
  "Missing session IDs:",
  sum(
    is.na(
      watch_sessions$session_id
    )
  ),
  "\n"
)

cat(
  "Minimum session position:",
  min(
    watch_sessions$session_position
  ),
  "\n"
)

cat(
  "Maximum session position:",
  max(
    watch_sessions$session_position
  ),
  "\n"
)

cat(
  "Minimum elapsed time:",
  min(
    watch_sessions$elapsed_seconds
  ),
  "seconds\n"
)

cat(
  "Missing usage frequency:",
  sum(
    is.na(
      watch_sessions$usage_frequency
    )
  ),
  "\n"
)

cat(
  "Missing usage intensity:",
  sum(
    is.na(
      watch_sessions$usage_intensity
    )
  ),
  "\n"
)

# --------------------------------------------------
# 26. Save datasets
# --------------------------------------------------

saveRDS(
  watch_gaps,
  "data/processed/watch_with_gaps.rds"
)

saveRDS(
  gap_summary,
  "data/processed/gap_summary.rds"
)

saveRDS(
  gap_threshold_summary,
  "data/processed/gap_threshold_summary.rds"
)

saveRDS(
  gap_by_participant,
  "data/processed/gap_by_participant.rds"
)

saveRDS(
  gap_categories,
  "data/processed/gap_categories.rds"
)

saveRDS(
  threshold_comparison,
  "data/processed/threshold_comparison.rds"
)

saveRDS(
  watch_sessions,
  "data/processed/watch_sessions.rds"
)

saveRDS(
  session_level,
  "data/processed/session_level.rds"
)

saveRDS(
  session_descriptives,
  "data/processed/session_descriptives.rds"
)

saveRDS(
  session_by_participant,
  "data/processed/session_by_participant.rds"
)

saveRDS(
  user_activity,
  "data/processed/user_activity.rds"
)

cat(
  "\nSession reconstruction and activity-variable construction completed successfully.\n"
)