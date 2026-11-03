# 03_data_quality_and_coverage.R
# Check coverage periods and data quality of extracted TikTok histories

library(tidyverse)
library(lubridate)

# --------------------------------------------------
# 1. Load extracted histories
# --------------------------------------------------

watch_history <- readRDS(
  "data/processed/watch_history.rds"
)

like_history <- readRDS(
  "data/processed/like_history.rds"
)

favorite_history <- readRDS(
  "data/processed/favorite_history.rds"
)

share_history <- readRDS(
  "data/processed/share_history.rds"
)

cat("Histories loaded successfully.\n")

# --------------------------------------------------
# 2. Check total record counts
# --------------------------------------------------

cat("\n--- RECORD COUNTS ---\n")

cat(
  "Watch records:",
  nrow(watch_history),
  "\n"
)

cat(
  "Like records:",
  nrow(like_history),
  "\n"
)

cat(
  "Favorite records:",
  nrow(favorite_history),
  "\n"
)

cat(
  "Share records:",
  nrow(share_history),
  "\n"
)

# --------------------------------------------------
# 3. Check missing values
# --------------------------------------------------

cat("\n--- MISSING VALUES ---\n")

cat(
  "Missing watch timestamps:",
  sum(is.na(watch_history$timestamp)),
  "\n"
)

cat(
  "Missing like timestamps:",
  sum(is.na(like_history$timestamp)),
  "\n"
)

cat(
  "Missing favorite timestamps:",
  sum(is.na(favorite_history$timestamp)),
  "\n"
)

cat(
  "Missing share timestamps:",
  sum(is.na(share_history$timestamp)),
  "\n"
)

cat(
  "\nMissing watch video IDs:",
  sum(is.na(watch_history$video_id)),
  "\n"
)

cat(
  "Missing like video IDs:",
  sum(is.na(like_history$video_id)),
  "\n"
)

cat(
  "Missing favorite video IDs:",
  sum(is.na(favorite_history$video_id)),
  "\n"
)

cat(
  "Missing share video IDs:",
  sum(is.na(share_history$video_id)),
  "\n"
)

# --------------------------------------------------
# 4. Inspect share records without video ID
# --------------------------------------------------

shares_missing_id <- share_history %>%
  filter(is.na(video_id))

print(shares_missing_id)

# --------------------------------------------------
# 5. Create coverage summary
# --------------------------------------------------

watch_coverage <- watch_history %>%
  group_by(participant_id) %>%
  summarise(
    history = "watch",
    n_records = n(),
    first_date = min(timestamp, na.rm = TRUE),
    last_date = max(timestamp, na.rm = TRUE),
    .groups = "drop"
  )

like_coverage <- like_history %>%
  group_by(participant_id) %>%
  summarise(
    history = "like",
    n_records = n(),
    first_date = min(timestamp, na.rm = TRUE),
    last_date = max(timestamp, na.rm = TRUE),
    .groups = "drop"
  )

favorite_coverage <- favorite_history %>%
  group_by(participant_id) %>%
  summarise(
    history = "favorite",
    n_records = n(),
    first_date = min(timestamp, na.rm = TRUE),
    last_date = max(timestamp, na.rm = TRUE),
    .groups = "drop"
  )

share_coverage <- share_history %>%
  group_by(participant_id) %>%
  summarise(
    history = "share",
    n_records = n(),
    first_date = min(timestamp, na.rm = TRUE),
    last_date = max(timestamp, na.rm = TRUE),
    .groups = "drop"
  )

coverage_summary <- bind_rows(
  watch_coverage,
  like_coverage,
  favorite_coverage,
  share_coverage
)

print(coverage_summary)

# --------------------------------------------------
# 6. Create wide coverage table
# --------------------------------------------------

coverage_wide <- coverage_summary %>%
  pivot_wider(
    id_cols = participant_id,
    names_from = history,
    values_from = c(
      n_records,
      first_date,
      last_date
    )
  )

View(coverage_wide)

# --------------------------------------------------
# 7. Check participants with exactly 6000 likes
# --------------------------------------------------

like_counts <- like_history %>%
  count(
    participant_id,
    name = "n_likes"
  ) %>%
  arrange(desc(n_likes))

print(like_counts)

participants_6000_likes <- like_counts %>%
  filter(n_likes == 6000)

cat(
  "\nParticipants with exactly 6000 like records:",
  nrow(participants_6000_likes),
  "\n"
)

print(participants_6000_likes)

# --------------------------------------------------
# 8. Compare watch and like coverage
# --------------------------------------------------

watch_like_coverage <- coverage_wide %>%
  select(
    participant_id,
    n_records_watch,
    first_date_watch,
    last_date_watch,
    n_records_like,
    first_date_like,
    last_date_like
  )

View(watch_like_coverage)

# --------------------------------------------------
# 9. Calculate history duration in days
# --------------------------------------------------

coverage_duration <- coverage_summary %>%
  mutate(
    duration_days = as.numeric(
      difftime(
        last_date,
        first_date,
        units = "days"
      )
    )
  )

View(coverage_duration)

# --------------------------------------------------
# 10. Check duplicate records
# --------------------------------------------------

watch_duplicates <- watch_history %>%
  count(
    participant_id,
    timestamp,
    video_id
  ) %>%
  filter(n > 1)

like_duplicates <- like_history %>%
  count(
    participant_id,
    timestamp,
    video_id
  ) %>%
  filter(n > 1)

favorite_duplicates <- favorite_history %>%
  count(
    participant_id,
    timestamp,
    video_id
  ) %>%
  filter(n > 1)

share_duplicates <- share_history %>%
  count(
    participant_id,
    timestamp,
    video_id
  ) %>%
  filter(n > 1)

cat("\n--- EXACT DUPLICATES ---\n")

cat(
  "Watch duplicate combinations:",
  nrow(watch_duplicates),
  "\n"
)

cat(
  "Like duplicate combinations:",
  nrow(like_duplicates),
  "\n"
)

cat(
  "Favorite duplicate combinations:",
  nrow(favorite_duplicates),
  "\n"
)

cat(
  "Share duplicate combinations:",
  nrow(share_duplicates),
  "\n"
)

# --------------------------------------------------
# 11. Save coverage tables
# --------------------------------------------------

saveRDS(
  coverage_summary,
  "data/processed/coverage_summary.rds"
)

saveRDS(
  coverage_wide,
  "data/processed/coverage_wide.rds"
)

cat(
  "\nCoverage and data-quality checks completed successfully.\n"
)

# --------------------------------------------------
# 12. Further duplicate and empty-history checks
# --------------------------------------------------

# Number of excess duplicate watch rows
watch_duplicate_rows <- watch_history %>%
  count(
    participant_id,
    timestamp,
    video_id
  ) %>%
  summarise(
    duplicate_rows = sum(n - 1)
  )

print(watch_duplicate_rows)

# Exact full-row share duplicates
share_exact_duplicates <- share_history %>%
  count(
    participant_id,
    timestamp,
    video_url,
    shared_content,
    method,
    video_id
  ) %>%
  filter(n > 1)

cat(
  "Exact duplicate share combinations:",
  nrow(share_exact_duplicates),
  "\n"
)

share_duplicate_rows <- share_exact_duplicates %>%
  summarise(
    duplicate_rows = sum(n - 1)
  )

print(share_duplicate_rows)

# Participants without favorite records
participants_no_favorites <- c(
  "P002",
  "P007",
  "P010"
)

print(participants_no_favorites)

# --------------------------------------------------
# 13. Check favorite-history section for participants
#     with no favorite records
# --------------------------------------------------

check_favorite_section <- function(participant_id) {
  
  # Find original file
  json_files <- fs::dir_ls(
    "data/raw",
    recurse = TRUE,
    type = "file",
    glob = "*.json"
  )
  
  file_inventory <- tibble(
    participant_number = seq_along(json_files),
    participant_id = sprintf("P%03d", seq_along(json_files)),
    file_path = json_files
  )
  
  file <- file_inventory %>%
    filter(participant_id == !!participant_id) %>%
    pull(file_path)
  
  x <- jsonlite::fromJSON(
    file,
    simplifyVector = FALSE
  )
  
  section_names <- sapply(
    x,
    function(z) names(z)[1]
  )
  
  favorite_idx <- which(
    section_names == "tiktok_favorite_videos"
  )
  
  if (length(favorite_idx) == 0) {
    return("Favorite section absent")
  }
  
  n_favorites <- length(
    x[[favorite_idx]][["tiktok_favorite_videos"]]
  )
  
  paste("Favorite section present with", n_favorites, "records")
}

sapply(
  c("P002", "P007", "P010"),
  check_favorite_section
)