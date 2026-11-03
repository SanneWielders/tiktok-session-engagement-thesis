# 02_extract_histories.R
# Extract TikTok watch, like, favorite, and share histories
# from usable participant JSON files

library(tidyverse)
library(jsonlite)
library(fs)
library(lubridate)

# --------------------------------------------------
# 1. Locate raw JSON files
# --------------------------------------------------

json_files <- dir_ls(
  "data/raw",
  recurse = TRUE,
  type = "file",
  glob = "*.json"
)

file_inventory <- tibble(
  participant_number = seq_along(json_files),
  participant_id = sprintf("P%03d", seq_along(json_files)),
  file_path = json_files,
  file_name = path_file(json_files)
)

# --------------------------------------------------
# 2. Identify usable participants
# --------------------------------------------------

get_watch_count <- function(file) {
  
  x <- fromJSON(
    file,
    simplifyVector = FALSE
  )
  
  section_names <- sapply(
    x,
    function(z) names(z)[1]
  )
  
  idx <- which(
    section_names == "tiktok_video_browsing_history"
  )
  
  if (length(idx) == 0) {
    return(0)
  }
  
  length(
    x[[idx]][["tiktok_video_browsing_history"]]
  )
}

file_inventory <- file_inventory %>%
  mutate(
    n_watch_records = map_int(
      file_path,
      get_watch_count
    )
  )

usable_files <- file_inventory %>%
  filter(n_watch_records > 0)

cat(
  "Usable participant files:",
  nrow(usable_files),
  "\n"
)

# --------------------------------------------------
# 3. Helper function to extract video ID
# --------------------------------------------------

extract_video_id <- function(url) {
  
  str_extract(
    url,
    "(?<=video/)\\d+"
  )
}

# --------------------------------------------------
# 4. Function to extract main histories
# --------------------------------------------------

extract_histories <- function(file, participant_id) {
  
  x <- fromJSON(
    file,
    simplifyVector = FALSE
  )
  
  get_section <- function(section_name) {
    
    section_names <- sapply(
      x,
      function(z) names(z)[1]
    )
    
    idx <- which(
      section_names == section_name
    )
    
    if (length(idx) == 0) {
      return(NULL)
    }
    
    x[[idx]][[section_name]]
  }
  
  # Watch history
  watch_raw <- get_section(
    "tiktok_video_browsing_history"
  )
  
  watch <- if (!is.null(watch_raw)) {
    
    map_dfr(
      watch_raw,
      ~ tibble(
        participant_id = participant_id,
        timestamp = .x[["Time and Date"]],
        video_url = .x[["Video watched"]]
      )
    )
    
  } else {
    tibble()
  }
  
  # Like history
  like_raw <- get_section(
    "tiktok_like_list"
  )
  
  likes <- if (!is.null(like_raw)) {
    
    map_dfr(
      like_raw,
      ~ tibble(
        participant_id = participant_id,
        timestamp = .x[["Date"]],
        video_url = .x[["Video"]]
      )
    )
    
  } else {
    tibble()
  }
  
  # Favorite history
  favorite_raw <- get_section(
    "tiktok_favorite_videos"
  )
  
  favorites <- if (!is.null(favorite_raw)) {
    
    map_dfr(
      favorite_raw,
      ~ tibble(
        participant_id = participant_id,
        timestamp = .x[["Date"]],
        video_url = .x[["Video"]]
      )
    )
    
  } else {
    tibble()
  }
  
  # Share history
  share_raw <- get_section(
    "tiktok_share_history"
  )
  
  shares <- if (!is.null(share_raw)) {
    
    map_dfr(
      share_raw,
      ~ tibble(
        participant_id = participant_id,
        timestamp = .x[["Date"]],
        video_url = .x[["URL"]],
        shared_content = .x[["Shared Content"]],
        method = .x[["Method"]]
      )
    )
    
  } else {
    tibble()
  }
  
  list(
    watch = watch,
    likes = likes,
    favorites = favorites,
    shares = shares
  )
}

# --------------------------------------------------
# 5. Extract histories participant by participant
# --------------------------------------------------

watch_history <- tibble()
like_history <- tibble()
favorite_history <- tibble()
share_history <- tibble()

for (i in seq_len(nrow(usable_files))) {
  
  cat(
    "Processing",
    usable_files$participant_id[i],
    "of",
    nrow(usable_files),
    "\n"
  )
  
  temp <- extract_histories(
    usable_files$file_path[i],
    usable_files$participant_id[i]
  )
  
  watch_history <- bind_rows(
    watch_history,
    temp$watch
  )
  
  like_history <- bind_rows(
    like_history,
    temp$likes
  )
  
  favorite_history <- bind_rows(
    favorite_history,
    temp$favorites
  )
  
  share_history <- bind_rows(
    share_history,
    temp$shares
  )
  
  rm(temp)
  gc()
}

# --------------------------------------------------
# 6. Standardize timestamps and video IDs
# --------------------------------------------------

prepare_history <- function(df) {
  
  df %>%
    mutate(
      timestamp = ymd_hms(
        timestamp,
        tz = "UTC"
      ),
      video_id = extract_video_id(
        video_url
      )
    )
}

watch_history <- prepare_history(
  watch_history
)

like_history <- prepare_history(
  like_history
)

favorite_history <- prepare_history(
  favorite_history
)

share_history <- prepare_history(
  share_history
)

# --------------------------------------------------
# 7. Basic extraction checks
# --------------------------------------------------

cat(
  "\n--- EXTRACTION SUMMARY ---\n"
)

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

cat(
  "\nMissing video IDs:\n"
)

cat(
  "Watch:",
  sum(is.na(watch_history$video_id)),
  "\n"
)

cat(
  "Likes:",
  sum(is.na(like_history$video_id)),
  "\n"
)

cat(
  "Favorites:",
  sum(is.na(favorite_history$video_id)),
  "\n"
)

cat(
  "Shares:",
  sum(is.na(share_history$video_id)),
  "\n"
)

# --------------------------------------------------
# 8. Save extracted histories
# --------------------------------------------------

saveRDS(
  watch_history,
  "data/processed/watch_history.rds"
)

saveRDS(
  like_history,
  "data/processed/like_history.rds"
)

saveRDS(
  favorite_history,
  "data/processed/favorite_history.rds"
)

saveRDS(
  share_history,
  "data/processed/share_history.rds"
)

cat(
  "\nExtracted histories saved successfully.\n"
)