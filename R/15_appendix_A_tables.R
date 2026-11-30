# 15_appendix_A_tables.R
# ============================================================
# APPENDIX A: DATA AND SAMPLE DETAILS
#
# Creates thesis-ready Appendix A tables:
# A1 Participant-level TikTok usage characteristics
# A2 Engagement-data availability by participant
# A3 Video metadata coverage by engagement outcome
# ============================================================

library(tidyverse)

output_directory <- "output/appendix_A"
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

# ============================================================
# TABLE A1: PARTICIPANT-LEVEL USAGE CHARACTERISTICS
# ============================================================

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
)

table_A1 <- watch_sessions %>%
  mutate(
    active_date = as.Date(timestamp)
  ) %>%
  group_by(participant_id) %>%
  summarise(
    viewing_observations = n(),
    active_days = n_distinct(active_date),
    reconstructed_sessions = n_distinct(session_id),
    sessions_per_active_day = reconstructed_sessions / active_days,
    videos_per_session = viewing_observations / reconstructed_sessions,
    .groups = "drop"
  ) %>%
  arrange(participant_id) %>%
  mutate(
    sessions_per_active_day = round(sessions_per_active_day, 2),
    videos_per_session = round(videos_per_session, 1)
  )

# ============================================================
# TABLE A2: ENGAGEMENT-DATA AVAILABILITY
# ============================================================

like_history <- readRDS(
  "data/processed/like_history.rds"
)

favorite_history <- readRDS(
  "data/processed/favorite_history.rds"
)

share_history <- readRDS(
  "data/processed/share_history.rds"
)

participants <- table_A1 %>%
  distinct(participant_id)

like_summary <- like_history %>%
  count(participant_id, name = "n_like_records")

favorite_summary <- favorite_history %>%
  count(participant_id, name = "n_favorite_records")

share_summary <- share_history %>%
  count(participant_id, name = "n_share_records")

table_A2 <- participants %>%
  left_join(like_summary, by = "participant_id") %>%
  left_join(favorite_summary, by = "participant_id") %>%
  left_join(share_summary, by = "participant_id") %>%
  mutate(
    like_history_available = if_else(!is.na(n_like_records), "Yes", "No"),
    like_truncation_detected = if_else(
      replace_na(n_like_records, 0L) == 6000L,
      "Yes",
      "No"
    ),
    favorite_history_available = if_else(
      !is.na(n_favorite_records),
      "Yes",
      "No"
    ),
    share_history_available = if_else(!is.na(n_share_records), "Yes", "No"),
    included_in_like_analysis = if_else(
      like_history_available == "Yes",
      "Yes",
      "No"
    ),
    included_in_favorite_analysis = if_else(
      favorite_history_available == "Yes",
      "Yes",
      "No"
    ),
    included_in_share_analysis = if_else(
      share_history_available == "Yes",
      "Yes",
      "No"
    )
  ) %>%
  select(
    participant_id,
    like_history_available,
    like_truncation_detected,
    favorite_history_available,
    share_history_available,
    included_in_like_analysis,
    included_in_favorite_analysis,
    included_in_share_analysis
  ) %>%
  arrange(participant_id)

# ============================================================
# TABLE A3: VIDEO METADATA COVERAGE
# ============================================================

outcome_metadata_coverage <- readRDS(
  "data/processed/outcome_metadata_coverage.rds"
)

table_A3 <- outcome_metadata_coverage %>%
  transmute(
    outcome,
    eligible_observations = observations,
    metadata_complete_observations = observations_with_both_controls,
    metadata_coverage_pct = round(
      100 * metadata_complete_observations / eligible_observations,
      1
    )
  )

# ============================================================
# VALIDATION AGAINST FINAL THESIS VALUES
# ============================================================

expected_A1 <- tribble(
  ~participant_id, ~viewing_observations, ~active_days, ~reconstructed_sessions, ~sessions_per_active_day, ~videos_per_session,
  "P001",  94124, 442, 5341, 12.10, 17.6,
  "P002",  41073, 183, 2039, 11.10, 20.1,
  "P003",  96508, 411, 2446,  5.95, 39.5,
  "P004",  62310, 422, 1466,  3.47, 42.5,
  "P005",  32821, 180, 3048, 16.90, 10.8,
  "P006", 247292, 450, 7629, 17.00, 32.4,
  "P007",  18878, 124,  824,  6.65, 22.9,
  "P008", 250715, 434, 5412, 12.50, 46.3,
  "P009",  82850, 434, 6406, 14.80, 12.9,
  "P010", 183048, 450, 9814, 21.80, 18.7,
  "P012", 137960, 433, 3956,  9.14, 34.9
)

stopifnot(
  identical(
    table_A1 %>%
      mutate(
        sessions_per_active_day = round(sessions_per_active_day, 2),
        videos_per_session = round(videos_per_session, 1)
      ),
    expected_A1
  )
)

expected_A3 <- tribble(
  ~outcome, ~eligible_observations, ~metadata_complete_observations, ~metadata_coverage_pct,
  "Like",      866378, 610531, 70.5,
  "Favorite", 1004580, 716355, 71.3,
  "Share",    1247579, 891624, 71.5
)

stopifnot(
  identical(
    table_A3,
    expected_A3
  )
)

# ============================================================
# SAVE THESIS-READY TABLES
# ============================================================

write_csv(
  table_A1,
  file.path(output_directory, "table_A1_participant_usage.csv")
)

write_csv(
  table_A2,
  file.path(output_directory, "table_A2_engagement_availability.csv")
)

write_csv(
  table_A3,
  file.path(output_directory, "table_A3_metadata_coverage.csv")
)

cat("\n========================================\n")
cat("APPENDIX A TABLES COMPLETE\n")
cat("========================================\n")
cat("Saved to:", output_directory, "\n")
