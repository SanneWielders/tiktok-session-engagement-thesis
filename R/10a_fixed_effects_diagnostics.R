# check which sessions can contribute to the fixed effects models
library(tidyverse)

check_sessions <- function(path, outcome) {
  data <- readRDS(path)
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
    sessions = nrow(sessions),
    sessions_with_variation = nrow(retained),
    sessions_with_position_variation = sum(retained$position_bins > 1),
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
