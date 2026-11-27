# 08_descriptive_visuals.R
# Create presentation-ready descriptive visuals
# using progression datasets created in Script 07

library(tidyverse)
library(scales)

# --------------------------------------------------
# 1. Create output folders
# --------------------------------------------------

dir.create(
  "output/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "output/tables",
  recursive = TRUE,
  showWarnings = FALSE
)


# --------------------------------------------------
# 2. Load progression datasets
# --------------------------------------------------

like_progression <- readRDS(
  "data/processed/like_progression.rds"
)

favorite_progression <- readRDS(
  "data/processed/favorite_progression.rds"
)

share_progression <- readRDS(
  "data/processed/share_progression.rds"
)

cat("\n--- DATA LOADED ---\n")

cat(
  "Like observations:",
  nrow(like_progression),
  "\n"
)

cat(
  "Favorite observations:",
  nrow(favorite_progression),
  "\n"
)

cat(
  "Share observations:",
  nrow(share_progression),
  "\n"
)


# --------------------------------------------------
# 3. Check required variables
# --------------------------------------------------

required_like <- c(
  "participant_id",
  "progression_bin",
  "relative_progression",
  "liked"
)

required_favorite <- c(
  "participant_id",
  "progression_bin",
  "relative_progression",
  "favorited"
)

required_share <- c(
  "participant_id",
  "progression_bin",
  "relative_progression",
  "shared"
)

stopifnot(
  all(required_like %in% names(like_progression))
)

stopifnot(
  all(required_favorite %in% names(favorite_progression))
)

stopifnot(
  all(required_share %in% names(share_progression))
)

cat(
  "Required progression variables found successfully.\n"
)


# --------------------------------------------------
# 4. Observation-level descriptive summaries
# --------------------------------------------------

like_summary <- like_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(
      liked,
      na.rm = TRUE
    ),
    engagement_rate = mean(
      liked,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Like"
  )


favorite_summary <- favorite_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(
      favorited,
      na.rm = TRUE
    ),
    engagement_rate = mean(
      favorited,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Favorite"
  )


share_summary <- share_progression %>%
  filter(
    !is.na(progression_bin)
  ) %>%
  group_by(
    progression_bin
  ) %>%
  summarise(
    observations = n(),
    positive_events = sum(
      shared,
      na.rm = TRUE
    ),
    engagement_rate = mean(
      shared,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    outcome = "Share"
  )


observation_summary <- bind_rows(
  like_summary,
  favorite_summary,
  share_summary
)


cat(
  "\n--- OBSERVATION-LEVEL ENGAGEMENT ---\n"
)

print(
  observation_summary %>%
    mutate(
      engagement_percent =
        round(
          engagement_rate * 100,
          3
        )
    ) %>%
    select(
      outcome,
      progression_bin,
      observations,
      positive_events,
      engagement_percent
    ),
  n = Inf
)


# --------------------------------------------------
# 5. Participant-balanced summaries
# --------------------------------------------------

make_balanced_summary <- function(
    data,
    outcome_variable,
    outcome_name
) {
  
  data %>%
    filter(
      !is.na(progression_bin)
    ) %>%
    group_by(
      participant_id,
      progression_bin
    ) %>%
    summarise(
      user_rate = mean(
        .data[[outcome_variable]],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    group_by(
      progression_bin
    ) %>%
    summarise(
      engagement_rate =
        mean(
          user_rate,
          na.rm = TRUE
        ),
      
      sd_user_rate =
        sd(
          user_rate,
          na.rm = TRUE
        ),
      
      n_users = n(),
      
      se_user_rate =
        sd_user_rate /
        sqrt(n_users),
      
      .groups = "drop"
    ) %>%
    mutate(
      outcome = outcome_name
    )
}


like_balanced <- make_balanced_summary(
  like_progression,
  "liked",
  "Like"
)

favorite_balanced <- make_balanced_summary(
  favorite_progression,
  "favorited",
  "Favorite"
)

share_balanced <- make_balanced_summary(
  share_progression,
  "shared",
  "Share"
)


balanced_summary <- bind_rows(
  like_balanced,
  favorite_balanced,
  share_balanced
)


cat(
  "\n--- PARTICIPANT-BALANCED ENGAGEMENT ---\n"
)

print(
  balanced_summary %>%
    mutate(
      engagement_percent =
        round(
          engagement_rate * 100,
          3
        )
    ) %>%
    select(
      outcome,
      progression_bin,
      n_users,
      engagement_percent
    ),
  n = Inf
)


# --------------------------------------------------
# 6. Save descriptive tables
# --------------------------------------------------

write_csv(
  observation_summary,
  "output/tables/observation_level_progression_summary.csv"
)

write_csv(
  balanced_summary,
  "output/tables/participant_balanced_progression_summary.csv"
)


# --------------------------------------------------
# 7. Presentation-ready plot function
# --------------------------------------------------

make_progression_plot <- function(
    data,
    outcome_name,
    file_name
) {
  
  plot_data <- data %>%
    mutate(
      engagement_percent =
        engagement_rate * 100
    )
  
  p <- ggplot(
    plot_data,
    aes(
      x = progression_bin,
      y = engagement_percent,
      group = 1
    )
  ) +
    geom_line(
      linewidth = 1
    ) +
    geom_point(
      size = 3
    ) +
    labs(
      title = paste0(
        outcome_name,
        " Rate Across Session Progression"
      ),
      x = "Relative position within session",
      y = paste0(
        outcome_name,
        " rate (%)"
      )
    ) +
    theme_minimal(
      base_size = 13
    ) +
    theme(
      plot.title = element_text(
        face = "bold"
      ),
      panel.grid.minor = element_blank()
    )
  
  print(p)
  
  ggsave(
    filename = paste0(
      "output/figures/",
      file_name
    ),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  return(p)
}


# --------------------------------------------------
# 8. Observation-level figures
# --------------------------------------------------

like_plot <- make_progression_plot(
  like_summary,
  "Like",
  "like_rate_progression.png"
)

favorite_plot <- make_progression_plot(
  favorite_summary,
  "Favorite",
  "favorite_rate_progression.png"
)

share_plot <- make_progression_plot(
  share_summary,
  "Share",
  "share_rate_progression.png"
)


# --------------------------------------------------
# 9. Participant-balanced plot function
# --------------------------------------------------

make_balanced_plot <- function(
    data,
    outcome_name,
    file_name
) {
  
  plot_data <- data %>%
    mutate(
      engagement_percent =
        engagement_rate * 100
    )
  
  p <- ggplot(
    plot_data,
    aes(
      x = progression_bin,
      y = engagement_percent,
      group = 1
    )
  ) +
    geom_line(
      linewidth = 1
    ) +
    geom_point(
      size = 3
    ) +
    labs(
      title = paste0(
        outcome_name,
        " Rate Across Session Progression"
      ),
      subtitle = "Participant-balanced averages",
      x = "Relative position within session",
      y = paste0(
        outcome_name,
        " rate (%)"
      )
    ) +
    theme_minimal(
      base_size = 13
    ) +
    theme(
      plot.title = element_text(
        face = "bold"
      ),
      panel.grid.minor = element_blank()
    )
  
  print(p)
  
  ggsave(
    filename = paste0(
      "output/figures/",
      file_name
    ),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )
  
  return(p)
}


# --------------------------------------------------
# 10. Participant-balanced figures
# --------------------------------------------------

like_balanced_plot <- make_balanced_plot(
  like_balanced,
  "Like",
  "like_rate_progression_balanced.png"
)

favorite_balanced_plot <- make_balanced_plot(
  favorite_balanced,
  "Favorite",
  "favorite_rate_progression_balanced.png"
)

share_balanced_plot <- make_balanced_plot(
  share_balanced,
  "Share",
  "share_rate_progression_balanced.png"
)


# --------------------------------------------------
# 11. Combined comparison figure
# --------------------------------------------------

combined_plot <- observation_summary %>%
  mutate(
    engagement_percent =
      engagement_rate * 100
  ) %>%
  ggplot(
    aes(
      x = progression_bin,
      y = engagement_percent,
      group = outcome,
      linetype = outcome,
      shape = outcome
    )
  ) +
  geom_line(
    linewidth = 1
  ) +
  geom_point(
    size = 3
  ) +
  labs(
    title = "Engagement Across TikTok Session Progression",
    x = "Relative position within session",
    y = "Engagement rate (%)",
    linetype = "Outcome",
    shape = "Outcome"
  ) +
  theme_minimal(
    base_size = 13
  ) +
  theme(
    plot.title = element_text(
      face = "bold"
    ),
    panel.grid.minor = element_blank()
  )


print(
  combined_plot
)


ggsave(
  "output/figures/all_engagement_progression.png",
  combined_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# --------------------------------------------------
# 12. Finish
# --------------------------------------------------

cat("\n======================================\n")
cat("DESCRIPTIVE VISUALS COMPLETE\n")
cat("======================================\n")

cat(
  "\nFigures saved in:",
  "output/figures/\n"
)

cat(
  "Tables saved in:",
  "output/tables/\n"
)