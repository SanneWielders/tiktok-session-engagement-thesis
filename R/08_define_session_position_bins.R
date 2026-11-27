# 08_define_session_position_bins.R
# Inspect the distribution of absolute session positions
# and prepare candidate bins for the final analysis

library(tidyverse)

# --------------------------------------------------
# 1. Load session-level viewing data
# --------------------------------------------------

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
)

cat("\n--- SESSION POSITION DATA ---\n")

cat(
  "Viewing observations:",
  nrow(watch_sessions),
  "\n"
)

cat(
  "Sessions:",
  n_distinct(watch_sessions$session_id),
  "\n"
)

cat(
  "Participants:",
  n_distinct(watch_sessions$participant_id),
  "\n"
)

# --------------------------------------------------
# 2. Basic distribution of absolute session position
# --------------------------------------------------

position_summary <- watch_sessions %>%
  summarise(
    minimum_position =
      min(session_position),
    
    median_position =
      median(session_position),
    
    mean_position =
      mean(session_position),
    
    p25_position =
      quantile(
        session_position,
        0.25
      ),
    
    p50_position =
      quantile(
        session_position,
        0.50
      ),
    
    p75_position =
      quantile(
        session_position,
        0.75
      ),
    
    p90_position =
      quantile(
        session_position,
        0.90
      ),
    
    p95_position =
      quantile(
        session_position,
        0.95
      ),
    
    p99_position =
      quantile(
        session_position,
        0.99
      ),
    
    maximum_position =
      max(session_position)
  )

cat("\n--- ABSOLUTE POSITION SUMMARY ---\n")

print(
  position_summary,
  width = Inf
)

# --------------------------------------------------
# 3. Number of observations at each position
# --------------------------------------------------

position_counts <- watch_sessions %>%
  count(
    session_position,
    name = "observations"
  ) %>%
  arrange(
    session_position
  ) %>%
  mutate(
    percentage =
      100 *
      observations /
      sum(observations),
    
    cumulative_percentage =
      cumsum(percentage)
  )

cat("\n--- FIRST 50 SESSION POSITIONS ---\n")

print(
  position_counts %>%
    filter(
      session_position <= 50
    ),
  n = 50
)

# --------------------------------------------------
# 4. Selected position thresholds
# --------------------------------------------------

position_thresholds <- tibble(
  threshold = c(
    1,
    2,
    3,
    5,
    10,
    15,
    20,
    25,
    30,
    40,
    50,
    75,
    100,
    150,
    200
  )
) %>%
  mutate(
    observations_at_or_below =
      map_dbl(
        threshold,
        ~ sum(
          watch_sessions$session_position <= .x
        )
      ),
    
    percentage_at_or_below =
      100 *
      observations_at_or_below /
      nrow(watch_sessions),
    
    observations_above =
      nrow(watch_sessions) -
      observations_at_or_below,
    
    percentage_above =
      100 -
      percentage_at_or_below
  )

cat("\n--- POSITION THRESHOLD COVERAGE ---\n")

print(
  position_thresholds %>%
    mutate(
      across(
        contains("percentage"),
        ~ round(.x, 2)
      )
    ),
  n = Inf
)

# --------------------------------------------------
# 5. Session counts reaching selected positions
# --------------------------------------------------

session_max_position <- watch_sessions %>%
  group_by(
    participant_id,
    session_id
  ) %>%
  summarise(
    max_position =
      max(session_position),
    
    .groups = "drop"
  )

session_reach <- tibble(
  position = c(
    2,
    5,
    10,
    20,
    30,
    50,
    75,
    100
  )
) %>%
  mutate(
    sessions_reaching_position =
      map_dbl(
        position,
        ~ sum(
          session_max_position$max_position >= .x
        )
      ),
    
    percentage_sessions =
      100 *
      sessions_reaching_position /
      nrow(session_max_position)
  )

cat("\n--- SESSIONS REACHING SELECTED POSITIONS ---\n")

print(
  session_reach %>%
    mutate(
      percentage_sessions =
        round(
          percentage_sessions,
          2
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 6. Candidate absolute-position bins
# --------------------------------------------------
# These are exploratory candidate bins only.
# Final boundaries will be chosen after inspecting
# the empirical distribution.

candidate_position_bin <- case_when(
  watch_sessions$session_position <= 5 ~ "1-5",
  watch_sessions$session_position <= 10 ~ "6-10",
  watch_sessions$session_position <= 20 ~ "11-20",
  watch_sessions$session_position <= 40 ~ "21-40",
  watch_sessions$session_position <= 80 ~ "41-80",
  TRUE ~ "81+"
)

candidate_bin_summary <- watch_sessions %>%
  mutate(
    candidate_position_bin =
      factor(
        candidate_position_bin,
        levels = c(
          "1-5",
          "6-10",
          "11-20",
          "21-40",
          "41-80",
          "81+"
        )
      )
  ) %>%
  count(
    candidate_position_bin,
    name = "observations"
  ) %>%
  mutate(
    percentage =
      100 *
      observations /
      sum(observations)
  )

cat("\n--- CANDIDATE ABSOLUTE-POSITION BINS ---\n")

print(
  candidate_bin_summary %>%
    mutate(
      percentage =
        round(
          percentage,
          2
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 7. Candidate bins by participant
# --------------------------------------------------

candidate_bins_by_participant <- watch_sessions %>%
  mutate(
    candidate_position_bin =
      case_when(
        session_position <= 5 ~ "1-5",
        session_position <= 10 ~ "6-10",
        session_position <= 20 ~ "11-20",
        session_position <= 40 ~ "21-40",
        session_position <= 80 ~ "41-80",
        TRUE ~ "81+"
      ),
    
    candidate_position_bin =
      factor(
        candidate_position_bin,
        levels = c(
          "1-5",
          "6-10",
          "11-20",
          "21-40",
          "41-80",
          "81+"
        )
      )
  ) %>%
  count(
    participant_id,
    candidate_position_bin,
    name = "observations"
  ) %>%
  group_by(
    participant_id
  ) %>%
  mutate(
    percentage =
      100 *
      observations /
      sum(observations)
  ) %>%
  ungroup()

cat("\n--- CANDIDATE BINS BY PARTICIPANT ---\n")

print(
  candidate_bins_by_participant %>%
    mutate(
      percentage =
        round(
          percentage,
          2
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 8. Save diagnostic summaries
# --------------------------------------------------

saveRDS(
  position_summary,
  "data/processed/session_position_summary.rds"
)

saveRDS(
  position_counts,
  "data/processed/session_position_counts.rds"
)

saveRDS(
  position_thresholds,
  "data/processed/session_position_thresholds.rds"
)

saveRDS(
  session_reach,
  "data/processed/session_position_session_reach.rds"
)

saveRDS(
  candidate_bin_summary,
  "data/processed/session_position_candidate_bins.rds"
)

# --------------------------------------------------
# 9. Finish
# --------------------------------------------------

cat("\n======================================\n")
cat("SESSION POSITION DIAGNOSTICS COMPLETE\n")
cat("======================================\n")