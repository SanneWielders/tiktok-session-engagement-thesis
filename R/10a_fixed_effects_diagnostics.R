# check which sessions can contribute to the fixed effects models
library(tidyverse)

# session position uniquely identifies a view within a participant's session
keys <- c("participant_id", "session_id", "session_position")
session_info <- readRDS("data/processed/watch_sessions.rds") %>%
  select(all_of(keys), timestamp, video_id, session_length,
         session_duration_seconds, date, day_of_week, hour_of_day,
         usage_frequency, usage_intensity)

stopifnot(!anyDuplicated(session_info[keys]))

check_sessions <- function(path, outcome) {
  data <- readRDS(path)
  stopifnot(!anyDuplicated(data[keys]))
  n_before <- nrow(data)
  join_keys <- c(keys, "timestamp", "video_id")
  stopifnot(nrow(anti_join(data, session_info, by = join_keys)) == 0)
  data <- left_join(data, session_info, by = join_keys)
  stopifnot(nrow(data) == n_before)
  required <- c("participant_id", "session_id", "session_position_bin",
                "day_of_week", "hour_of_day", outcome)
  stopifnot(all(required %in% names(data)))
  stopifnot(!anyNA(data$session_id), !anyNA(data$participant_id))
  stopifnot(all(na.omit(data[[outcome]]) %in% c(0, 1)))

  # use the same complete observations as the main models
  complete <- data %>%
    filter(if_all(all_of(required), ~ !is.na(.x)))

  sessions <- complete %>%
    group_by(participant_id, session_id) %>%
    summarise(
      views = n(),
      events = sum(.data[[outcome]]),
      position_bins = n_distinct(session_position_bin),
      hours = n_distinct(hour_of_day),
      days = n_distinct(day_of_week),
      dates = n_distinct(date),
      .groups = "drop"
    )

  # sessions with only zeros or only ones do not identify the logit slopes
  retained <- sessions %>%
    filter(events > 0, events < views)

  tibble(
    outcome = outcome,
    observations = nrow(data),
    complete_observations = nrow(complete),
    participants = n_distinct(complete$participant_id),
    total_sessions = nrow(sessions),
    sessions_with_variation = nrow(retained),
    sessions_with_position_variation = sum(retained$position_bins > 1),
    retained_sessions_multiple_hours = sum(retained$hours > 1),
    retained_sessions_multiple_days = sum(retained$days > 1),
    retained_sessions_multiple_dates = sum(retained$dates > 1),
    retained_observations = sum(retained$views),
    retained_events = sum(retained$events),
    retained_participants = n_distinct(retained$participant_id),
    retained_pct = 100 * sum(retained$views) / nrow(complete),
    unique_session_ids = n_distinct(sessions$session_id) == nrow(sessions)
  )
}

diagnostics <- bind_rows(
  check_sessions("data/processed/like_analysis_position_bins.rds", "liked"),
  check_sessions("data/processed/favorite_analysis_position_bins.rds", "favorited"),
  check_sessions("data/processed/share_analysis_position_bins.rds", "shared")
)

print(diagnostics, width = Inf)

dir.create("output/models", recursive = TRUE, showWarnings = FALSE)
write_csv(diagnostics, "output/models/session_fe_diagnostics.csv")

packageVersion("fixest")
