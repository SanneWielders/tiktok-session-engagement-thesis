# 06_pyktok_metadata.R
# Prepare TikTok video URLs for Pyktok scraping
# and process returned metadata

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
  sum(url_check$valid_tiktok_url),
  "\n"
)

cat(
  "Invalid-looking URLs:",
  sum(!url_check$valid_tiktok_url),
  "\n"
)

# --------------------------------------------------
# 5. Create scrape input file
# --------------------------------------------------

pyktok_scrape_input <- unique_videos %>%
  select(
    video_id,
    canonical_url
  )

write_csv(
  pyktok_scrape_input,
  "data/processed/pyktok_scrape_input.csv"
)

saveRDS(
  pyktok_scrape_input,
  "data/processed/pyktok_scrape_input.rds"
)

cat(
  "\nScrape input created with",
  nrow(pyktok_scrape_input),
  "unique videos.\n"
)

# --------------------------------------------------
# 6. Optional: inspect test metadata
# --------------------------------------------------

test_metadata_path <-
  "data/processed/pyktok_test_metadata.csv"

if (file.exists(test_metadata_path)) {
  
  pyktok_test_metadata <- read_csv(
    test_metadata_path,
    col_types = cols(
      video_id = col_character(),
      .default = col_guess()
    )
  )
  
  cat("\n--- PYKTOK TEST METADATA ---\n")
  
  cat(
    "Test rows:",
    nrow(pyktok_test_metadata),
    "\n"
  )
  
  print(
    names(pyktok_test_metadata)
  )
}

cat(
  "\nPyktok preparation completed successfully.\n"
)

# --------------------------------------------------
# 7. Inspect scraped Pyktok metadata
# --------------------------------------------------

metadata_path <- "data/processed/pyktok_metadata.csv"

if (file.exists(metadata_path)) {
  
  pyktok_metadata <- readr::read_csv(
    metadata_path,
    col_types = cols(
      video_id = col_character(),
      .default = col_guess()
    )
  )
  
  cat("\n--- PYKTOK METADATA QUALITY CHECK ---\n")
  
  cat(
    "Metadata rows:",
    nrow(pyktok_metadata),
    "\n"
  )
  
  cat(
    "Unique video IDs:",
    n_distinct(pyktok_metadata$video_id),
    "\n"
  )
  
  cat(
    "Duplicate video IDs:",
    sum(duplicated(pyktok_metadata$video_id)),
    "\n"
  )
  
  cat(
    "Missing video duration:",
    sum(is.na(pyktok_metadata$video_duration)),
    "\n"
  )
  
  cat(
    "Missing play count:",
    sum(is.na(pyktok_metadata$video_playcount)),
    "\n"
  )
  
  cat(
    "Missing like count:",
    sum(is.na(pyktok_metadata$video_diggcount)),
    "\n"
  )
  
  cat(
    "Missing creator:",
    sum(is.na(pyktok_metadata$author_username)),
    "\n"
  )
  
  cat(
    "Median video duration:",
    median(
      pyktok_metadata$video_duration,
      na.rm = TRUE
    ),
    "seconds\n"
  )
  
  cat(
    "Mean video duration:",
    mean(
      pyktok_metadata$video_duration,
      na.rm = TRUE
    ),
    "seconds\n"
  )
  
  print(
    dplyr::glimpse(pyktok_metadata)
  )
}

# --------------------------------------------------
# 8. Inspect incomplete Pyktok records
# --------------------------------------------------

incomplete_metadata <- pyktok_metadata %>%
  filter(
    is.na(video_duration) |
      is.na(video_playcount) |
      is.na(video_diggcount) |
      is.na(author_username)
  ) %>%
  select(
    video_id,
    video_duration,
    video_playcount,
    video_diggcount,
    video_commentcount,
    video_sharecount,
    author_username,
    video_description,
    video_is_ad
  )

cat(
  "\nIncomplete successful metadata records:",
  nrow(incomplete_metadata),
  "\n"
)

print(incomplete_metadata)