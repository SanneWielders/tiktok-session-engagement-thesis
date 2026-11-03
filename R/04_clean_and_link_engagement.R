# 04_clean_and_link_engagement.R
# Clean TikTok behavioral histories, inspect linkage timing,
# and create binary engagement outcomes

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

# --------------------------------------------------
# 2. Remove exact duplicate watch records
# --------------------------------------------------

watch_clean <- watch_history %>%
  distinct(
    participant_id,
    timestamp,
    video_id,
    .keep_all = TRUE
  )

cat("\n--- WATCH CLEANING ---\n")

cat(
  "Watch rows before cleaning:",
  nrow(watch_history),
  "\n"
)

cat(
  "Watch rows after cleaning:",
  nrow(watch_clean),
  "\n"
)

cat(
  "Watch rows removed:",
  nrow(watch_history) - nrow(watch_clean),
  "\n"
)

# --------------------------------------------------
# 3. Clean share history
# --------------------------------------------------

# Keep only actual video shares and remove exact duplicates
share_clean <- share_history %>%
  filter(
    shared_content == "share_video",
    !is.na(video_id)
  ) %>%
  distinct()

cat("\n--- SHARE CLEANING ---\n")

cat(
  "Share rows before cleaning:",
  nrow(share_history),
  "\n"
)

cat(
  "Video-share rows after cleaning:",
  nrow(share_clean),
  "\n"
)

cat(
  "Share rows removed:",
  nrow(share_history) - nrow(share_clean),
  "\n"
)

# --------------------------------------------------
# 4. Like-history availability
# --------------------------------------------------

like_start_dates <- like_history %>%
  group_by(participant_id) %>%
  summarise(
    first_like_date = min(timestamp),
    last_like_date = max(timestamp),
    n_likes = n(),
    .groups = "drop"
  ) %>%
  mutate(
    potentially_capped = n_likes == 6000
  )

print(like_start_dates)

cat(
  "\nParticipants with potentially capped like histories:",
  sum(like_start_dates$potentially_capped),
  "\n"
)

# --------------------------------------------------
# 5. Create watch sample for like analysis
# --------------------------------------------------

# For participants with exactly 6000 exported likes,
# exclude watch observations before the earliest retained like.
#
# For participants with fewer than 6000 likes,
# retain the full available viewing history.

watch_like_sample <- watch_clean %>%
  left_join(
    like_start_dates,
    by = "participant_id"
  ) %>%
  filter(
    !potentially_capped |
      timestamp >= first_like_date
  )

cat("\n--- LIKE ANALYSIS SAMPLE ---\n")

cat(
  "Original cleaned watch observations:",
  nrow(watch_clean),
  "\n"
)

cat(
  "Watch observations retained for like analysis:",
  nrow(watch_like_sample),
  "\n"
)

cat(
  "Watch observations excluded because of possible like truncation:",
  nrow(watch_clean) - nrow(watch_like_sample),
  "\n"
)

# --------------------------------------------------
# 6. Create favorite-analysis sample
# --------------------------------------------------

# Favorite histories are available for only 8 participants.

favorite_participants <- favorite_history %>%
  distinct(participant_id) %>%
  pull(participant_id)

watch_favorite_sample <- watch_clean %>%
  filter(
    participant_id %in% favorite_participants
  )

cat("\n--- FAVORITE ANALYSIS SAMPLE ---\n")

cat(
  "Participants with available favorite history:",
  length(favorite_participants),
  "\n"
)

cat(
  "Watch observations retained for favorite analysis:",
  nrow(watch_favorite_sample),
  "\n"
)

# --------------------------------------------------
# 7. Create share-analysis sample
# --------------------------------------------------

watch_share_sample <- watch_clean

cat("\n--- SHARE ANALYSIS SAMPLE ---\n")

cat(
  "Watch observations retained for share analysis:",
  nrow(watch_share_sample),
  "\n"
)

# --------------------------------------------------
# 8. Function to inspect timing between engagement
#    and views of the same video
# --------------------------------------------------

get_linkage_diagnostics <- function(
    engagement_data,
    watch_data,
    engagement_name
) {
  
  candidates <- engagement_data %>%
    select(
      participant_id,
      video_id,
      engagement_time = timestamp
    ) %>%
    inner_join(
      watch_data %>%
        select(
          participant_id,
          video_id,
          watch_time = timestamp
        ),
      by = c(
        "participant_id",
        "video_id"
      ),
      relationship = "many-to-many"
    ) %>%
    mutate(
      time_difference_seconds = as.numeric(
        difftime(
          engagement_time,
          watch_time,
          units = "secs"
        )
      ),
      absolute_difference_seconds =
        abs(time_difference_seconds)
    )
  
  nearest_matches <- candidates %>%
    group_by(
      participant_id,
      video_id,
      engagement_time
    ) %>%
    slice_min(
      order_by = absolute_difference_seconds,
      n = 1,
      with_ties = FALSE
    ) %>%
    ungroup() %>%
    mutate(
      engagement = engagement_name
    )
  
  nearest_matches
}

# --------------------------------------------------
# 9. Create linkage diagnostics
# --------------------------------------------------

like_linkage <- get_linkage_diagnostics(
  engagement_data = like_history,
  watch_data = watch_like_sample,
  engagement_name = "like"
)

favorite_linkage <- get_linkage_diagnostics(
  engagement_data = favorite_history,
  watch_data = watch_favorite_sample,
  engagement_name = "favorite"
)

share_linkage <- get_linkage_diagnostics(
  engagement_data = share_clean,
  watch_data = watch_share_sample,
  engagement_name = "share"
)

# --------------------------------------------------
# 10. Summarise linkage timing
# --------------------------------------------------

summarise_linkage <- function(df) {
  
  df %>%
    summarise(
      matched_engagements = n(),
      
      median_abs_diff_seconds =
        median(
          absolute_difference_seconds,
          na.rm = TRUE
        ),
      
      p75_abs_diff_seconds =
        quantile(
          absolute_difference_seconds,
          0.75,
          na.rm = TRUE
        ),
      
      p90_abs_diff_seconds =
        quantile(
          absolute_difference_seconds,
          0.90,
          na.rm = TRUE
        ),
      
      p95_abs_diff_seconds =
        quantile(
          absolute_difference_seconds,
          0.95,
          na.rm = TRUE
        ),
      
      within_1_min =
        mean(
          absolute_difference_seconds <= 60,
          na.rm = TRUE
        ),
      
      within_5_min =
        mean(
          absolute_difference_seconds <= 300,
          na.rm = TRUE
        ),
      
      within_30_min =
        mean(
          absolute_difference_seconds <= 1800,
          na.rm = TRUE
        ),
      
      within_24_hours =
        mean(
          absolute_difference_seconds <= 86400,
          na.rm = TRUE
        )
    )
}

like_linkage_summary <- summarise_linkage(
  like_linkage
)

favorite_linkage_summary <- summarise_linkage(
  favorite_linkage
)

share_linkage_summary <- summarise_linkage(
  share_linkage
)

cat("\n--- LIKE LINKAGE ---\n")
print(like_linkage_summary, width = Inf)

cat("\n--- FAVORITE LINKAGE ---\n")
print(favorite_linkage_summary, width = Inf)

cat("\n--- SHARE LINKAGE ---\n")
print(share_linkage_summary, width = Inf)

# --------------------------------------------------
# 11. Check timing direction
# --------------------------------------------------

timing_direction <- function(df) {
  
  df %>%
    summarise(
      before_watch =
        mean(
          time_difference_seconds < 0,
          na.rm = TRUE
        ),
      
      same_time =
        mean(
          time_difference_seconds == 0,
          na.rm = TRUE
        ),
      
      after_watch =
        mean(
          time_difference_seconds > 0,
          na.rm = TRUE
        )
    )
}

cat("\n--- LIKE TIMING DIRECTION ---\n")
print(
  timing_direction(
    like_linkage
  )
)

cat("\n--- FAVORITE TIMING DIRECTION ---\n")
print(
  timing_direction(
    favorite_linkage
  )
)

cat("\n--- SHARE TIMING DIRECTION ---\n")
print(
  timing_direction(
    share_linkage
  )
)

# --------------------------------------------------
# 12. Final engagement-linkage rule
# --------------------------------------------------

# Final rule:
# Link an engagement event to the nearest view of the
# same video by the same participant if the timestamps
# are no more than 5 minutes apart.

link_window_seconds <- 300

like_links_final <- like_linkage %>%
  filter(
    absolute_difference_seconds <= link_window_seconds
  ) %>%
  distinct(
    participant_id,
    video_id,
    watch_time
  )

favorite_links_final <- favorite_linkage %>%
  filter(
    absolute_difference_seconds <= link_window_seconds
  ) %>%
  distinct(
    participant_id,
    video_id,
    watch_time
  )

share_links_final <- share_linkage %>%
  filter(
    absolute_difference_seconds <= link_window_seconds
  ) %>%
  distinct(
    participant_id,
    video_id,
    watch_time
  )

cat("\n--- FINAL LINKAGE COUNTS ---\n")

cat(
  "Likes linked within 5 minutes:",
  nrow(like_links_final),
  "\n"
)

cat(
  "Favorites linked within 5 minutes:",
  nrow(favorite_links_final),
  "\n"
)

cat(
  "Shares linked within 5 minutes:",
  nrow(share_links_final),
  "\n"
)

# --------------------------------------------------
# 13. Create binary like outcome
# --------------------------------------------------

like_analysis <- watch_like_sample %>%
  left_join(
    like_links_final %>%
      mutate(
        liked = 1L
      ),
    by = c(
      "participant_id",
      "video_id",
      "timestamp" = "watch_time"
    )
  ) %>%
  mutate(
    liked = replace_na(
      liked,
      0L
    )
  )

# --------------------------------------------------
# 14. Create binary favorite outcome
# --------------------------------------------------

favorite_analysis <- watch_favorite_sample %>%
  left_join(
    favorite_links_final %>%
      mutate(
        favorited = 1L
      ),
    by = c(
      "participant_id",
      "video_id",
      "timestamp" = "watch_time"
    )
  ) %>%
  mutate(
    favorited = replace_na(
      favorited,
      0L
    )
  )

# --------------------------------------------------
# 15. Create binary share outcome
# --------------------------------------------------

share_analysis <- watch_share_sample %>%
  left_join(
    share_links_final %>%
      mutate(
        shared = 1L
      ),
    by = c(
      "participant_id",
      "video_id",
      "timestamp" = "watch_time"
    )
  ) %>%
  mutate(
    shared = replace_na(
      shared,
      0L
    )
  )

# --------------------------------------------------
# 16. Check engagement outcomes
# --------------------------------------------------

cat("\n--- ENGAGEMENT OUTCOMES ---\n")

cat(
  "Like analysis observations:",
  nrow(like_analysis),
  "\n"
)

cat(
  "Liked observations:",
  sum(like_analysis$liked),
  "\n"
)

cat(
  "Like rate:",
  round(
    mean(like_analysis$liked) * 100,
    2
  ),
  "%\n"
)

cat(
  "\nFavorite analysis observations:",
  nrow(favorite_analysis),
  "\n"
)

cat(
  "Favorited observations:",
  sum(favorite_analysis$favorited),
  "\n"
)

cat(
  "Favorite rate:",
  round(
    mean(favorite_analysis$favorited) * 100,
    2
  ),
  "%\n"
)

cat(
  "\nShare analysis observations:",
  nrow(share_analysis),
  "\n"
)

cat(
  "Shared observations:",
  sum(share_analysis$shared),
  "\n"
)

cat(
  "Share rate:",
  round(
    mean(share_analysis$shared) * 100,
    2
  ),
  "%\n"
)

# --------------------------------------------------
# 17. Save cleaned histories and diagnostics
# --------------------------------------------------

saveRDS(
  watch_clean,
  "data/processed/watch_clean.rds"
)

saveRDS(
  share_clean,
  "data/processed/share_clean.rds"
)

saveRDS(
  watch_like_sample,
  "data/processed/watch_like_sample.rds"
)

saveRDS(
  watch_favorite_sample,
  "data/processed/watch_favorite_sample.rds"
)

saveRDS(
  watch_share_sample,
  "data/processed/watch_share_sample.rds"
)

saveRDS(
  like_linkage,
  "data/processed/like_linkage_diagnostics.rds"
)

saveRDS(
  favorite_linkage,
  "data/processed/favorite_linkage_diagnostics.rds"
)

saveRDS(
  share_linkage,
  "data/processed/share_linkage_diagnostics.rds"
)

# --------------------------------------------------
# 18. Save final linked engagement data
# --------------------------------------------------

saveRDS(
  like_links_final,
  "data/processed/like_links_final.rds"
)

saveRDS(
  favorite_links_final,
  "data/processed/favorite_links_final.rds"
)

saveRDS(
  share_links_final,
  "data/processed/share_links_final.rds"
)

saveRDS(
  like_analysis,
  "data/processed/like_analysis.rds"
)

saveRDS(
  favorite_analysis,
  "data/processed/favorite_analysis.rds"
)

saveRDS(
  share_analysis,
  "data/processed/share_analysis.rds"
)

cat(
  "\nCleaning, linkage, and engagement-variable construction completed successfully.\n"
)