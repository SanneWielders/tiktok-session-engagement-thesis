# 06_prepare_metadata_scrape_input.R
# Prepare the unique TikTok video list used for metadata scraping

library(tidyverse)

# --------------------------------------------------
# 1. Load session-level viewing data
# --------------------------------------------------

watch_sessions <- readRDS(
  "data/processed/watch_sessions.rds"
)

cat("\n--- VIEWING DATA ---\n")

cat(
  "Total viewing observations:",
  nrow(watch_sessions),
  "\n"
)

cat(
  "Participants:",
  n_distinct(watch_sessions$participant_id),
  "\n"
)

# --------------------------------------------------
# 2. Create unique-video list
# --------------------------------------------------

unique_videos <- watch_sessions %>%
  select(
    video_id,
    video_url
  ) %>%
  filter(
    !is.na(video_id),
    !is.na(video_url),
    video_url != ""
  ) %>%
  distinct(
    video_id,
    .keep_all = TRUE
  )

cat("\n--- UNIQUE VIDEOS ---\n")

cat(
  "Unique video IDs:",
  nrow(unique_videos),
  "\n"
)

# --------------------------------------------------
# 3. Standardize TikTok URLs
# --------------------------------------------------

unique_videos <- unique_videos %>%
  mutate(
    video_id = as.character(video_id),
    
    canonical_url = str_replace(
      video_url,
      "www\\.tiktokv\\.com",
      "www.tiktok.com"
    )
  )

# --------------------------------------------------
# 4. Check URL quality
# --------------------------------------------------

url_check <- unique_videos %>%
  mutate(
    valid_tiktok_url = str_detect(
      canonical_url,
      "^https://www\\.tiktok\\.com/share/video/\\d+"
    )
  )

cat("\n--- URL QUALITY ---\n")

cat(
  "Valid-looking TikTok URLs:",
  sum(
    url_check$valid_tiktok_url,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Invalid-looking TikTok URLs:",
  sum(
    !url_check$valid_tiktok_url,
    na.rm = TRUE
  ),
  "\n"
)

# Stop if invalid URLs are unexpectedly present
if (
  any(
    !url_check$valid_tiktok_url,
    na.rm = TRUE
  )
) {
  warning(
    "Some TikTok URLs do not match the expected format."
  )
}

# --------------------------------------------------
# 5. Create metadata scrape input
# --------------------------------------------------

metadata_scrape_input <- unique_videos %>%
  select(
    video_id,
    canonical_url
  ) %>%
  arrange(
    video_id
  )

# --------------------------------------------------
# 6. Final checks
# --------------------------------------------------

cat("\n--- SCRAPE INPUT CHECKS ---\n")

cat(
  "Rows in scrape input:",
  nrow(metadata_scrape_input),
  "\n"
)

cat(
  "Unique video IDs:",
  n_distinct(metadata_scrape_input$video_id),
  "\n"
)

cat(
  "Duplicate video IDs:",
  sum(
    duplicated(metadata_scrape_input$video_id)
  ),
  "\n"
)

cat(
  "Missing video IDs:",
  sum(
    is.na(metadata_scrape_input$video_id)
  ),
  "\n"
)

cat(
  "Missing URLs:",
  sum(
    is.na(metadata_scrape_input$canonical_url)
  ),
  "\n"
)

# --------------------------------------------------
# 7. Save scrape input
# --------------------------------------------------

write_csv(
  metadata_scrape_input,
  "data/processed/metadata_scrape_input.csv"
)

saveRDS(
  metadata_scrape_input,
  "data/processed/metadata_scrape_input.rds"
)

cat(
  "\nMetadata scrape input saved with",
  nrow(metadata_scrape_input),
  "unique videos.\n"
)

cat(
  "\n======================================\n"
)

cat(
  "METADATA SCRAPE INPUT PREPARATION COMPLETE\n"
)

cat(
  "======================================\n"
)