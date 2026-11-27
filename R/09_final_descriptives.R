# 09_final_descriptives.R
# Final descriptive statistics for engagement outcomes
# across absolute session-position bins

library(tidyverse)

# --------------------------------------------------
# 1. Helper function for session-position bins
# --------------------------------------------------

add_position_bins <- function(data) {
  
  data %>%
    mutate(
      session_position_bin = case_when(
        session_position <= 5 ~ "1-5",
        session_position <= 10 ~ "6-10",
        session_position <= 20 ~ "11-20",
        session_position <= 40 ~ "21-40",
        session_position <= 80 ~ "41-80",
        TRUE ~ "81+"
      ),
      
      session_position_bin = factor(
        session_position_bin,
        levels = c(
          "1-5",
          "6-10",
          "11-20",
          "21-40",
          "41-80",
          "81+"
        )
      )
    )
}

# --------------------------------------------------
# 2. Load session data
# --------------------------------------------------

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
) %>%
  mutate(
    video_id = as.character(video_id)
  )

cat("\n--- SESSION DATA ---\n")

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
# 3. Inspect session-data variables
# --------------------------------------------------

cat("\n--- SESSION VARIABLE NAMES ---\n")

print(
  names(watch_sessions)
)

# --------------------------------------------------
# 4. Prepare session information for merge
# --------------------------------------------------

session_information <- watch_sessions %>%
  select(
    participant_id,
    timestamp,
    video_id,
    session_id,
    session_position
  )

cat("\nSession-information rows:", nrow(session_information), "\n")

# --------------------------------------------------
# 5. Load like outcome data and merge session info
# --------------------------------------------------

like_data <- readRDS(
  "data/processed/like_analysis.rds"
) %>%
  mutate(
    video_id = as.character(video_id)
  ) %>%
  left_join(
    session_information,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  ) %>%
  add_position_bins()

# --------------------------------------------------
# 6. Load favorite outcome data and merge session info
# --------------------------------------------------

favorite_data <- readRDS(
  "data/processed/favorite_analysis.rds"
) %>%
  mutate(
    video_id = as.character(video_id)
  ) %>%
  left_join(
    session_information,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  ) %>%
  add_position_bins()

# --------------------------------------------------
# 7. Load share outcome data and merge session info
# --------------------------------------------------

share_data <- readRDS(
  "data/processed/share_analysis.rds"
) %>%
  mutate(
    video_id = as.character(video_id)
  ) %>%
  left_join(
    session_information,
    by = c(
      "participant_id",
      "timestamp",
      "video_id"
    )
  ) %>%
  add_position_bins()

# --------------------------------------------------
# 8. Validate session merge
# --------------------------------------------------

cat("\n--- SESSION MERGE CHECK ---\n")

cat(
  "Like missing session positions:",
  sum(
    is.na(
      like_data$session_position
    )
  ),
  "\n"
)

cat(
  "Favorite missing session positions:",
  sum(
    is.na(
      favorite_data$session_position
    )
  ),
  "\n"
)

cat(
  "Share missing session positions:",
  sum(
    is.na(
      share_data$session_position
    )
  ),
  "\n"
)

# --------------------------------------------------
# 9. Check sample sizes
# --------------------------------------------------

cat("\n--- FINAL OUTCOME SAMPLE SIZES ---\n")

cat(
  "Like observations:",
  nrow(like_data),
  "\n"
)

cat(
  "Favorite observations:",
  nrow(favorite_data),
  "\n"
)

cat(
  "Share observations:",
  nrow(share_data),
  "\n"
)

# --------------------------------------------------
# 10. Inspect variable names
# --------------------------------------------------

cat("\n--- OUTCOME VARIABLE NAMES ---\n")

cat("\nLike dataset variables:\n")
print(names(like_data))

cat("\nFavorite dataset variables:\n")
print(names(favorite_data))

cat("\nShare dataset variables:\n")
print(names(share_data))

# --------------------------------------------------
# 11. Raw like rates by session-position bin
# --------------------------------------------------

like_by_position <- like_data %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    observations = n(),
    
    likes = sum(
      liked,
      na.rm = TRUE
    ),
    
    engagement_rate = mean(
      liked,
      na.rm = TRUE
    ),
    
    engagement_pct =
      100 * engagement_rate,
    
    .groups = "drop"
  )

cat("\n--- LIKE RATE BY SESSION POSITION ---\n")

print(
  like_by_position %>%
    mutate(
      engagement_pct =
        round(
          engagement_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 12. Raw favorite rates by session-position bin
# --------------------------------------------------

favorite_by_position <- favorite_data %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    observations = n(),
    
    favorites = sum(
      favorited,
      na.rm = TRUE
    ),
    
    engagement_rate = mean(
      favorited,
      na.rm = TRUE
    ),
    
    engagement_pct =
      100 * engagement_rate,
    
    .groups = "drop"
  )

cat("\n--- FAVORITE RATE BY SESSION POSITION ---\n")

print(
  favorite_by_position %>%
    mutate(
      engagement_pct =
        round(
          engagement_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 13. Raw share rates by session-position bin
# --------------------------------------------------

share_by_position <- share_data %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    observations = n(),
    
    shares = sum(
      shared,
      na.rm = TRUE
    ),
    
    engagement_rate = mean(
      shared,
      na.rm = TRUE
    ),
    
    engagement_pct =
      100 * engagement_rate,
    
    .groups = "drop"
  )

cat("\n--- SHARE RATE BY SESSION POSITION ---\n")

print(
  share_by_position %>%
    mutate(
      engagement_pct =
        round(
          engagement_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 14. Combine outcomes into one descriptive table
# --------------------------------------------------

combined_engagement <- bind_rows(
  
  like_by_position %>%
    transmute(
      outcome = "Like",
      session_position_bin,
      observations,
      events = likes,
      engagement_rate,
      engagement_pct
    ),
  
  favorite_by_position %>%
    transmute(
      outcome = "Favorite",
      session_position_bin,
      observations,
      events = favorites,
      engagement_rate,
      engagement_pct
    ),
  
  share_by_position %>%
    transmute(
      outcome = "Share",
      session_position_bin,
      observations,
      events = shares,
      engagement_rate,
      engagement_pct
    )
)

cat("\n--- COMBINED ENGAGEMENT TABLE ---\n")

print(
  combined_engagement %>%
    mutate(
      engagement_pct =
        round(
          engagement_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 15. Participant-balanced like rates
# --------------------------------------------------

participant_like <- like_data %>%
  group_by(
    participant_id,
    session_position_bin
  ) %>%
  summarise(
    participant_rate =
      mean(
        liked,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    engagement_rate =
      mean(
        participant_rate,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Like",
    engagement_pct =
      100 * engagement_rate
  )

# --------------------------------------------------
# 16. Participant-balanced favorite rates
# --------------------------------------------------

participant_favorite <- favorite_data %>%
  group_by(
    participant_id,
    session_position_bin
  ) %>%
  summarise(
    participant_rate =
      mean(
        favorited,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    engagement_rate =
      mean(
        participant_rate,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Favorite",
    engagement_pct =
      100 * engagement_rate
  )

# --------------------------------------------------
# 17. Participant-balanced share rates
# --------------------------------------------------

participant_share <- share_data %>%
  group_by(
    participant_id,
    session_position_bin
  ) %>%
  summarise(
    participant_rate =
      mean(
        shared,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  group_by(
    session_position_bin
  ) %>%
  summarise(
    engagement_rate =
      mean(
        participant_rate,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Share",
    engagement_pct =
      100 * engagement_rate
  )

# --------------------------------------------------
# 18. Combine participant-balanced rates
# --------------------------------------------------

participant_balanced <- bind_rows(
  participant_like,
  participant_favorite,
  participant_share
) %>%
  select(
    outcome,
    session_position_bin,
    engagement_rate,
    engagement_pct
  )

cat("\n--- PARTICIPANT-BALANCED ENGAGEMENT RATES ---\n")

print(
  participant_balanced %>%
    mutate(
      engagement_pct =
        round(
          engagement_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 19. Overall engagement rates
# --------------------------------------------------

event_totals <- tibble(
  outcome = c(
    "Like",
    "Favorite",
    "Share"
  ),
  
  observations = c(
    nrow(like_data),
    nrow(favorite_data),
    nrow(share_data)
  ),
  
  events = c(
    sum(
      like_data$liked,
      na.rm = TRUE
    ),
    
    sum(
      favorite_data$favorited,
      na.rm = TRUE
    ),
    
    sum(
      share_data$shared,
      na.rm = TRUE
    )
  )
) %>%
  mutate(
    overall_rate =
      events /
      observations,
    
    overall_pct =
      100 *
      overall_rate
  )

cat("\n--- OVERALL ENGAGEMENT RATES ---\n")

print(
  event_totals %>%
    mutate(
      overall_pct =
        round(
          overall_pct,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 20. Save analysis-ready datasets with position bins
# --------------------------------------------------

saveRDS(
  like_data,
  "data/processed/like_analysis_position_bins.rds"
)

saveRDS(
  favorite_data,
  "data/processed/favorite_analysis_position_bins.rds"
)

saveRDS(
  share_data,
  "data/processed/share_analysis_position_bins.rds"
)

# --------------------------------------------------
# 21. Save descriptive outputs
# --------------------------------------------------

dir.create(
  "output/descriptives",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  combined_engagement,
  "data/processed/final_engagement_descriptives.rds"
)

saveRDS(
  participant_balanced,
  "data/processed/final_participant_balanced_descriptives.rds"
)

saveRDS(
  event_totals,
  "data/processed/final_overall_engagement_rates.rds"
)

write_csv(
  combined_engagement,
  "output/descriptives/final_engagement_descriptives.csv"
)

write_csv(
  participant_balanced,
  "output/descriptives/final_participant_balanced_descriptives.csv"
)

write_csv(
  event_totals,
  "output/descriptives/final_overall_engagement_rates.csv"
)

# --------------------------------------------------
# 22. Finish
# --------------------------------------------------

cat("\n======================================\n")
cat("FINAL DESCRIPTIVE ANALYSIS COMPLETE\n")
cat("======================================\n")