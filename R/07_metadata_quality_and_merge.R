# 07_metadata_quality_and_merge.R
# Audit scraped TikTok metadata, calculate coverage,
# construct final metadata controls, and merge them
# into the engagement-analysis datasets

library(tidyverse)
library(DBI)
library(RSQLite)

# --------------------------------------------------
# 1. File paths
# --------------------------------------------------

database_path <- "data/processed/tiktok_metadata.db"

cat("\n--- METADATA DATABASE ---\n")
cat("Database path:", database_path, "\n")

if (!file.exists(database_path)) {
  stop("Metadata database not found.")
}

# --------------------------------------------------
# 2. Connect to SQLite database
# --------------------------------------------------

con <- dbConnect(
  RSQLite::SQLite(),
  database_path
)

cat("Database connection established.\n")

# --------------------------------------------------
# 3. Inspect available tables
# --------------------------------------------------

database_tables <- dbListTables(con)

cat("\n--- DATABASE TABLES ---\n")
print(database_tables)

if (!"videos" %in% database_tables) {
  stop("Expected table 'videos' not found in database.")
}

# --------------------------------------------------
# 4. Read metadata without raw JSON
# --------------------------------------------------

metadata <- dbGetQuery(
  con,
  "
  SELECT
    video_id,
    canonical_url,
    status,
    blocks,
    create_time,
    description,
    duration,
    play_count,
    like_count,
    comment_count,
    share_count,
    favorite_count,
    author_id,
    author_username,
    author_name,
    author_verified,
    author_followers,
    author_following,
    author_hearts,
    author_video_count,
    music_id,
    music_title,
    music_author,
    hashtags,
    reason,
    updated_at
  FROM videos
  "
) %>%
  as_tibble() %>%
  mutate(
    video_id = as.character(video_id)
  )

cat("\nMetadata rows loaded:", nrow(metadata), "\n")

cat(
  "Unique video IDs:",
  n_distinct(metadata$video_id),
  "\n"
)

# --------------------------------------------------
# 5. Check metadata status counts
# --------------------------------------------------

status_summary <- metadata %>%
  count(
    status,
    name = "n_videos"
  ) %>%
  mutate(
    percentage =
      100 * n_videos / sum(n_videos)
  ) %>%
  arrange(
    desc(n_videos)
  )

cat("\n--- METADATA STATUS SUMMARY ---\n")

print(
  status_summary %>%
    mutate(
      percentage = round(
        percentage,
        2
      )
    ),
  n = Inf
)

# --------------------------------------------------
# 6. Check duplicate and missing video IDs
# --------------------------------------------------

cat("\n--- VIDEO ID CHECKS ---\n")

cat(
  "Duplicate video IDs:",
  sum(
    duplicated(metadata$video_id)
  ),
  "\n"
)

cat(
  "Missing video IDs:",
  sum(
    is.na(metadata$video_id)
  ),
  "\n"
)

# --------------------------------------------------
# 7. Restrict to successfully scraped videos
# --------------------------------------------------

metadata_ok <- metadata %>%
  filter(
    status == "ok"
  )

cat("\n--- SUCCESSFUL METADATA ---\n")

cat(
  "Successful metadata rows:",
  nrow(metadata_ok),
  "\n"
)

cat(
  "Successful metadata coverage of unique videos:",
  round(
    100 *
      nrow(metadata_ok) /
      nrow(metadata),
    2
  ),
  "%\n"
)

# --------------------------------------------------
# 8. Missingness among successful metadata records
# --------------------------------------------------

metadata_missingness <- tibble(
  variable = c(
    "create_time",
    "description",
    "duration",
    "play_count",
    "like_count",
    "comment_count",
    "share_count",
    "favorite_count",
    "author_id",
    "author_username",
    "author_name",
    "author_verified",
    "author_followers",
    "author_following",
    "author_hearts",
    "author_video_count",
    "music_id",
    "music_title",
    "music_author",
    "hashtags"
  ),
  
  missing_n = c(
    sum(is.na(metadata_ok$create_time)),
    sum(is.na(metadata_ok$description)),
    sum(is.na(metadata_ok$duration)),
    sum(is.na(metadata_ok$play_count)),
    sum(is.na(metadata_ok$like_count)),
    sum(is.na(metadata_ok$comment_count)),
    sum(is.na(metadata_ok$share_count)),
    sum(is.na(metadata_ok$favorite_count)),
    sum(is.na(metadata_ok$author_id)),
    sum(is.na(metadata_ok$author_username)),
    sum(is.na(metadata_ok$author_name)),
    sum(is.na(metadata_ok$author_verified)),
    sum(is.na(metadata_ok$author_followers)),
    sum(is.na(metadata_ok$author_following)),
    sum(is.na(metadata_ok$author_hearts)),
    sum(is.na(metadata_ok$author_video_count)),
    sum(is.na(metadata_ok$music_id)),
    sum(is.na(metadata_ok$music_title)),
    sum(is.na(metadata_ok$music_author)),
    sum(is.na(metadata_ok$hashtags))
  )
) %>%
  mutate(
    total_n = nrow(metadata_ok),
    
    missing_pct =
      100 * missing_n / total_n,
    
    available_pct =
      100 - missing_pct
  ) %>%
  arrange(
    desc(missing_pct)
  )

cat("\n--- METADATA MISSINGNESS ---\n")

print(
  metadata_missingness %>%
    mutate(
      missing_pct = round(
        missing_pct,
        2
      ),
      
      available_pct = round(
        available_pct,
        2
      )
    ),
  n = Inf
)

# --------------------------------------------------
# 9. Basic distributions of candidate metadata
# --------------------------------------------------

numeric_metadata_summary <- metadata_ok %>%
  summarise(
    median_duration =
      median(
        duration,
        na.rm = TRUE
      ),
    
    mean_duration =
      mean(
        duration,
        na.rm = TRUE
      ),
    
    p90_duration =
      quantile(
        duration,
        0.90,
        na.rm = TRUE
      ),
    
    p95_duration =
      quantile(
        duration,
        0.95,
        na.rm = TRUE
      ),
    
    median_play_count =
      median(
        play_count,
        na.rm = TRUE
      ),
    
    mean_play_count =
      mean(
        play_count,
        na.rm = TRUE
      ),
    
    p90_play_count =
      quantile(
        play_count,
        0.90,
        na.rm = TRUE
      ),
    
    p95_play_count =
      quantile(
        play_count,
        0.95,
        na.rm = TRUE
      )
  )

cat("\n--- CANDIDATE METADATA DISTRIBUTIONS ---\n")

print(
  numeric_metadata_summary,
  width = Inf
)

# --------------------------------------------------
# 10. Inspect empty caption and hashtag fields
# --------------------------------------------------

content_field_summary <- metadata_ok %>%
  summarise(
    empty_description =
      sum(
        is.na(description) |
          str_trim(description) == ""
      ),
    
    empty_hashtags =
      sum(
        is.na(hashtags) |
          hashtags == "[]" |
          str_trim(hashtags) == ""
      )
  ) %>%
  mutate(
    empty_description_pct =
      100 *
      empty_description /
      nrow(metadata_ok),
    
    empty_hashtags_pct =
      100 *
      empty_hashtags /
      nrow(metadata_ok)
  )

cat("\n--- CONTENT FIELD CHECKS ---\n")

print(
  content_field_summary,
  width = Inf
)

# --------------------------------------------------
# 11. Check invalid or zero candidate control values
# --------------------------------------------------

control_value_checks <- metadata_ok %>%
  summarise(
    missing_duration =
      sum(is.na(duration)),
    
    zero_or_negative_duration =
      sum(
        duration <= 0,
        na.rm = TRUE
      ),
    
    missing_play_count =
      sum(is.na(play_count)),
    
    zero_play_count =
      sum(
        play_count == 0,
        na.rm = TRUE
      )
  )

cat("\n--- CONTROL VALUE CHECKS ---\n")

print(
  control_value_checks,
  width = Inf
)

# --------------------------------------------------
# 12. Check correlations among popularity measures
# --------------------------------------------------

popularity_correlations <- metadata_ok %>%
  select(
    play_count,
    like_count,
    comment_count,
    share_count,
    favorite_count
  ) %>%
  mutate(
    across(
      everything(),
      log1p
    )
  ) %>%
  cor(
    use = "pairwise.complete.obs"
  )

cat("\n--- CORRELATIONS AMONG LOG-TRANSFORMED POPULARITY MEASURES ---\n")

print(
  round(
    popularity_correlations,
    3
  )
)

# --------------------------------------------------
# 13. Check unavailable-video reasons
# --------------------------------------------------

unavailable_reasons <- metadata %>%
  filter(
    status != "ok"
  ) %>%
  count(
    status,
    reason,
    sort = TRUE,
    name = "n_videos"
  )

cat("\n--- NON-SUCCESSFUL METADATA REASONS ---\n")

print(
  unavailable_reasons,
  n = 25
)

# --------------------------------------------------
# 14. Load viewing-level session data
# --------------------------------------------------

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
)

watch_sessions <- watch_sessions %>%
  mutate(
    video_id =
      as.character(video_id)
  )

cat("\n--- VIEWING DATA ---\n")

cat(
  "Viewing observations:",
  nrow(watch_sessions),
  "\n"
)

cat(
  "Unique viewed videos:",
  n_distinct(
    watch_sessions$video_id
  ),
  "\n"
)

# --------------------------------------------------
# 15. Calculate metadata coverage at view level
# --------------------------------------------------

view_metadata_coverage <- watch_sessions %>%
  select(
    participant_id,
    video_id
  ) %>%
  left_join(
    metadata %>%
      select(
        video_id,
        status
      ),
    by = "video_id"
  ) %>%
  mutate(
    metadata_available =
      status == "ok"
  )

view_coverage_summary <- view_metadata_coverage %>%
  summarise(
    total_views = n(),
    
    views_with_metadata =
      sum(
        metadata_available,
        na.rm = TRUE
      ),
    
    views_without_metadata =
      total_views -
      views_with_metadata,
    
    coverage_pct =
      100 *
      views_with_metadata /
      total_views
  )

cat("\n--- VIEW-LEVEL METADATA COVERAGE ---\n")

print(
  view_coverage_summary,
  width = Inf
)

# --------------------------------------------------
# 16. Metadata coverage by participant
# --------------------------------------------------

coverage_by_participant <- view_metadata_coverage %>%
  group_by(
    participant_id
  ) %>%
  summarise(
    total_views = n(),
    
    views_with_metadata =
      sum(
        metadata_available,
        na.rm = TRUE
      ),
    
    coverage_pct =
      100 *
      views_with_metadata /
      total_views,
    
    .groups = "drop"
  ) %>%
  arrange(
    participant_id
  )

cat("\n--- METADATA COVERAGE BY PARTICIPANT ---\n")

print(
  coverage_by_participant %>%
    mutate(
      coverage_pct = round(
        coverage_pct,
        2
      )
    ),
  n = Inf
)

# --------------------------------------------------
# 17. Construct final metadata control variables
# --------------------------------------------------

metadata_for_merge <- metadata_ok %>%
  transmute(
    video_id,
    
    # Video duration:
    # retain only strictly positive values
    video_duration = if_else(
      !is.na(duration) & duration > 0,
      as.numeric(duration),
      NA_real_
    ),
    
    # General video popularity:
    # retain only non-negative play counts,
    # then log-transform them
    video_popularity = log1p(
      if_else(
        !is.na(play_count) & play_count >= 0,
        as.numeric(play_count),
        NA_real_
      )
    ),
    
    # Keep raw valid play count for descriptive reporting
    play_count_raw = if_else(
      !is.na(play_count) & play_count >= 0,
      as.numeric(play_count),
      NA_real_
    )
  )

cat("\n--- FINAL METADATA CONTROLS ---\n")

cat(
  "Rows prepared for merge:",
  nrow(metadata_for_merge),
  "\n"
)

cat(
  "Missing or invalid video duration:",
  sum(is.na(metadata_for_merge$video_duration)),
  "\n"
)

cat(
  "Missing or invalid video popularity:",
  sum(is.na(metadata_for_merge$video_popularity)),
  "\n"
)

cat(
  "Median valid video duration:",
  median(
    metadata_for_merge$video_duration,
    na.rm = TRUE
  ),
  "seconds\n"
)

cat(
  "Mean valid video duration:",
  mean(
    metadata_for_merge$video_duration,
    na.rm = TRUE
  ),
  "seconds\n"
)

cat(
  "Median valid raw play count:",
  median(
    metadata_for_merge$play_count_raw,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Median log-transformed video popularity:",
  median(
    metadata_for_merge$video_popularity,
    na.rm = TRUE
  ),
  "\n"
)

# --------------------------------------------------
# 18. Load engagement-analysis datasets
# --------------------------------------------------

like_analysis <- readRDS(
  "data/processed/like_analysis.rds"
)

favorite_analysis <- readRDS(
  "data/processed/favorite_analysis.rds"
)

share_analysis <- readRDS(
  "data/processed/share_analysis.rds"
)

like_analysis <- like_analysis %>%
  mutate(
    video_id =
      as.character(video_id)
  )

favorite_analysis <- favorite_analysis %>%
  mutate(
    video_id =
      as.character(video_id)
  )

share_analysis <- share_analysis %>%
  mutate(
    video_id =
      as.character(video_id)
  )

# --------------------------------------------------
# 19. Merge final metadata controls
# --------------------------------------------------

like_metadata <- like_analysis %>%
  left_join(
    metadata_for_merge,
    by = "video_id"
  )

favorite_metadata <- favorite_analysis %>%
  left_join(
    metadata_for_merge,
    by = "video_id"
  )

share_metadata <- share_analysis %>%
  left_join(
    metadata_for_merge,
    by = "video_id"
  )

# --------------------------------------------------
# 20. Check outcome-specific metadata coverage
# --------------------------------------------------

outcome_metadata_coverage <- tibble(
  outcome = c(
    "Like",
    "Favorite",
    "Share"
  ),
  
  observations = c(
    nrow(like_metadata),
    nrow(favorite_metadata),
    nrow(share_metadata)
  ),
  
  observations_with_duration = c(
    sum(
      !is.na(
        like_metadata$video_duration
      )
    ),
    
    sum(
      !is.na(
        favorite_metadata$video_duration
      )
    ),
    
    sum(
      !is.na(
        share_metadata$video_duration
      )
    )
  ),
  
  observations_with_popularity = c(
    sum(
      !is.na(
        like_metadata$video_popularity
      )
    ),
    
    sum(
      !is.na(
        favorite_metadata$video_popularity
      )
    ),
    
    sum(
      !is.na(
        share_metadata$video_popularity
      )
    )
  ),
  
  observations_with_both_controls = c(
    sum(
      !is.na(
        like_metadata$video_duration
      ) &
        !is.na(
          like_metadata$video_popularity
        )
    ),
    
    sum(
      !is.na(
        favorite_metadata$video_duration
      ) &
        !is.na(
          favorite_metadata$video_popularity
        )
    ),
    
    sum(
      !is.na(
        share_metadata$video_duration
      ) &
        !is.na(
          share_metadata$video_popularity
        )
    )
  )
) %>%
  mutate(
    metadata_adjusted_coverage_pct =
      100 *
      observations_with_both_controls /
      observations
  )

cat("\n--- OUTCOME-SPECIFIC METADATA COVERAGE ---\n")

print(
  outcome_metadata_coverage %>%
    mutate(
      metadata_adjusted_coverage_pct =
        round(
          metadata_adjusted_coverage_pct,
          2
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 21. Create metadata-complete adjusted samples
# --------------------------------------------------

like_metadata_complete <- like_metadata %>%
  filter(
    !is.na(video_duration),
    !is.na(video_popularity)
  )

favorite_metadata_complete <- favorite_metadata %>%
  filter(
    !is.na(video_duration),
    !is.na(video_popularity)
  )

share_metadata_complete <- share_metadata %>%
  filter(
    !is.na(video_duration),
    !is.na(video_popularity)
  )

cat("\n--- METADATA-ADJUSTED SAMPLE SIZES ---\n")

cat(
  "Like:",
  nrow(like_metadata_complete),
  "\n"
)

cat(
  "Favorite:",
  nrow(favorite_metadata_complete),
  "\n"
)

cat(
  "Share:",
  nrow(share_metadata_complete),
  "\n"
)

# --------------------------------------------------
# 22. Save metadata audit outputs
# --------------------------------------------------

saveRDS(
  metadata_missingness,
  "data/processed/metadata_missingness.rds"
)

saveRDS(
  status_summary,
  "data/processed/metadata_status_summary.rds"
)

saveRDS(
  coverage_by_participant,
  "data/processed/metadata_coverage_by_participant.rds"
)

saveRDS(
  outcome_metadata_coverage,
  "data/processed/outcome_metadata_coverage.rds"
)

saveRDS(
  metadata_for_merge,
  "data/processed/tiktok_metadata_controls.rds"
)

# --------------------------------------------------
# 23. Save metadata-enriched datasets
# --------------------------------------------------

saveRDS(
  like_metadata,
  "data/processed/like_analysis_metadata.rds"
)

saveRDS(
  favorite_metadata,
  "data/processed/favorite_analysis_metadata.rds"
)

saveRDS(
  share_metadata,
  "data/processed/share_analysis_metadata.rds"
)

# --------------------------------------------------
# 24. Save metadata-complete adjusted samples
# --------------------------------------------------

saveRDS(
  like_metadata_complete,
  "data/processed/like_analysis_metadata_complete.rds"
)

saveRDS(
  favorite_metadata_complete,
  "data/processed/favorite_analysis_metadata_complete.rds"
)

saveRDS(
  share_metadata_complete,
  "data/processed/share_analysis_metadata_complete.rds"
)

# --------------------------------------------------
# 25. Save lightweight summary tables
# --------------------------------------------------

dir.create(
  "output/metadata",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  status_summary,
  "output/metadata/metadata_status_summary.csv"
)

write_csv(
  metadata_missingness,
  "output/metadata/metadata_missingness.csv"
)

write_csv(
  coverage_by_participant,
  "output/metadata/metadata_coverage_by_participant.csv"
)

write_csv(
  outcome_metadata_coverage,
  "output/metadata/outcome_metadata_coverage.csv"
)

# --------------------------------------------------
# 26. Disconnect database
# --------------------------------------------------

dbDisconnect(con)

cat("\nDatabase connection closed.\n")

# --------------------------------------------------
# 27. Finish
# --------------------------------------------------

cat("\n======================================\n")
cat("METADATA QUALITY AND MERGE COMPLETE\n")
cat("======================================\n")