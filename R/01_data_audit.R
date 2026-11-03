# 01_data_audit.R
# Initial audit of TikTok data donation files

library(tidyverse)
library(jsonlite)
library(fs)

# --------------------------------------------------
# 1. Locate all raw JSON files
# --------------------------------------------------

json_files <- dir_ls(
  "data/raw",
  recurse = TRUE,
  type = "file",
  glob = "*.json"
)

cat("Number of JSON files:", length(json_files), "\n")

# --------------------------------------------------
# 2. Create file inventory
# --------------------------------------------------

file_inventory <- tibble(
  participant_number = seq_along(json_files),
  participant_id = sprintf("P%03d", seq_along(json_files)),
  file_path = json_files,
  file_name = path_file(json_files),
  size_mb = round(as.numeric(file_size(json_files)) / 1024^2, 2)
)

print(file_inventory)

cat("\nTotal files:", nrow(file_inventory), "\n")

summary(file_inventory$size_mb)

# --------------------------------------------------
# 3. Inspect structure of one example JSON file
# --------------------------------------------------

example_json <- fromJSON(
  json_files[1],
  simplifyVector = FALSE
)

section_names <- sapply(
  example_json,
  function(x) names(x)[1]
)

print(section_names)

str(example_json, max.level = 2)

# --------------------------------------------------
# 4. Count records in every section for each participant
# --------------------------------------------------

get_section_counts <- function(file, participant_id) {
  
  x <- fromJSON(
    file,
    simplifyVector = FALSE
  )
  
  tibble(
    participant_id = participant_id,
    section = sapply(x, function(z) names(z)[1]),
    n_records = sapply(x, function(z) length(z[[1]]))
  )
}

section_counts <- map2_dfr(
  file_inventory$file_path,
  file_inventory$participant_id,
  get_section_counts
)

# --------------------------------------------------
# 5. Create overview of histories relevant to thesis
# --------------------------------------------------

main_history_counts <- section_counts %>%
  filter(
    section %in% c(
      "tiktok_video_browsing_history",
      "tiktok_like_list",
      "tiktok_favorite_videos",
      "tiktok_share_history"
    )
  ) %>%
  pivot_wider(
    names_from = section,
    values_from = n_records,
    values_fill = 0
  )

# Ensure participants with missing histories are retained
main_history_counts_complete <- file_inventory %>%
  select(participant_id) %>%
  left_join(
    main_history_counts,
    by = "participant_id"
  ) %>%
  mutate(
    across(
      c(
        tiktok_video_browsing_history,
        tiktok_like_list,
        tiktok_favorite_videos,
        tiktok_share_history
      ),
      ~ replace_na(.x, 0)
    )
  )

print(main_history_counts_complete)

# --------------------------------------------------
# 6. Identify usable and excluded participants
# --------------------------------------------------

usable_participants <- main_history_counts_complete %>%
  filter(tiktok_video_browsing_history > 0)

excluded_participants <- main_history_counts_complete %>%
  filter(tiktok_video_browsing_history == 0)

cat(
  "\nUsable participants:",
  nrow(usable_participants),
  "\n"
)

cat(
  "Excluded participants:",
  nrow(excluded_participants),
  "\n"
)

print(excluded_participants)

# --------------------------------------------------
# 7. Inspect excluded participant files
# --------------------------------------------------

excluded_file_info <- file_inventory %>%
  filter(
    participant_id %in% excluded_participants$participant_id
  ) %>%
  select(
    participant_id,
    file_name,
    size_mb
  )

print(excluded_file_info)

# --------------------------------------------------
# 8. Inspect one record from each main history
# --------------------------------------------------

watch_example <- example_json[[1]][["tiktok_video_browsing_history"]][[1]]

favorite_example <- example_json[[2]][["tiktok_favorite_videos"]][[1]]

like_example <- example_json[[5]][["tiktok_like_list"]][[1]]

share_example <- example_json[[7]][["tiktok_share_history"]][[1]]

str(watch_example)
str(favorite_example)
str(like_example)
str(share_example)

# --------------------------------------------------
# 9. Final audit summary
# --------------------------------------------------

cat(
  "\n--- DATA AUDIT SUMMARY ---\n"
)

cat(
  "Total donation files:",
  nrow(file_inventory),
  "\n"
)

cat(
  "Usable participants:",
  nrow(usable_participants),
  "\n"
)

cat(
  "Excluded participants:",
  nrow(excluded_participants),
  "\n"
)

cat(
  "Total watch records among usable participants:",
  sum(
    usable_participants$tiktok_video_browsing_history
  ),
  "\n"
)

cat(
  "Total like records among usable participants:",
  sum(
    usable_participants$tiktok_like_list
  ),
  "\n"
)

cat(
  "Total favorite records among usable participants:",
  sum(
    usable_participants$tiktok_favorite_videos
  ),
  "\n"
)

cat(
  "Total share records among usable participants:",
  sum(
    usable_participants$tiktok_share_history
  ),
  "\n"
)