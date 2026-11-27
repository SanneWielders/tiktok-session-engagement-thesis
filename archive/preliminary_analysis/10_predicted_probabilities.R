# 10_predicted_probabilities.R
# Predicted engagement probabilities across session progression
# based on preliminary logistic regression models

library(tidyverse)

# --------------------------------------------------
# 1. Create output folders
# --------------------------------------------------

dir.create(
  "output/predictions",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "output/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# --------------------------------------------------
# 2. Load saved regression models
# --------------------------------------------------

like_model <- readRDS(
  "output/regressions/like_model_preliminary.rds"
)

favorite_model <- readRDS(
  "output/regressions/favorite_model_preliminary.rds"
)

share_model <- readRDS(
  "output/regressions/share_model_preliminary.rds"
)

# --------------------------------------------------
# 3. Load model datasets
# --------------------------------------------------

like_data <- readRDS(
  "data/processed/like_progression.rds"
)

favorite_data <- readRDS(
  "data/processed/favorite_progression.rds"
)

share_data <- readRDS(
  "data/processed/share_progression.rds"
)

# --------------------------------------------------
# 4. Prepare data exactly as in Script 09
# --------------------------------------------------

prepare_prediction_data <- function(data) {
  
  data %>%
    filter(
      !is.na(progression_bin)
    ) %>%
    mutate(
      progression_bin = relevel(
        factor(progression_bin),
        ref = "0–20%"
      ),
      
      participant_id = factor(
        participant_id
      ),
      
      day_of_week = factor(
        day_of_week
      ),
      
      hour_of_day = factor(
        hour_of_day
      ),
      
      log_session_length = log1p(
        session_length
      )
    )
}

like_data <- prepare_prediction_data(
  like_data
)

favorite_data <- prepare_prediction_data(
  favorite_data
)

share_data <- prepare_prediction_data(
  share_data
)

# --------------------------------------------------
# 5. Function for average predicted probabilities
# --------------------------------------------------
#
# For each progression bin, the function sets all
# observations to that bin while keeping their actual
# user, session length, day and hour values.
#
# Predicted probabilities are then averaged.
#
# This gives adjusted probabilities instead of
# probabilities for one arbitrary "typical" user.

progression_levels <- c(
  "0–20%",
  "20–40%",
  "40–60%",
  "60–80%",
  "80–100%"
)

calculate_predictions <- function(
    model,
    data,
    outcome_name
) {
  
  results <- map_dfr(
    progression_levels,
    function(bin) {
      
      prediction_data <- data
      
      prediction_data$progression_bin <- factor(
        bin,
        levels = levels(
          data$progression_bin
        )
      )
      
      predicted_probability <- predict(
        model,
        newdata = prediction_data,
        type = "response"
      )
      
      tibble(
        outcome = outcome_name,
        progression_bin = bin,
        predicted_probability =
          mean(
            predicted_probability,
            na.rm = TRUE
          )
      )
    }
  )
  
  results
}

# --------------------------------------------------
# 6. Calculate predicted probabilities
# --------------------------------------------------

cat("\nCalculating LIKE predictions...\n")

like_predictions <- calculate_predictions(
  like_model,
  like_data,
  "Like"
)

cat("Like predictions complete.\n")


cat("\nCalculating FAVORITE predictions...\n")

favorite_predictions <- calculate_predictions(
  favorite_model,
  favorite_data,
  "Favorite"
)

cat("Favorite predictions complete.\n")


cat("\nCalculating SHARE predictions...\n")

share_predictions <- calculate_predictions(
  share_model,
  share_data,
  "Share"
)

cat("Share predictions complete.\n")

# --------------------------------------------------
# 7. Combine results
# --------------------------------------------------

predicted_probabilities <- bind_rows(
  like_predictions,
  favorite_predictions,
  share_predictions
) %>%
  mutate(
    progression_bin = factor(
      progression_bin,
      levels = progression_levels
    ),
    
    predicted_percent =
      predicted_probability * 100
  )

cat(
  "\n--- ADJUSTED PREDICTED PROBABILITIES ---\n"
)

print(
  predicted_probabilities %>%
    select(
      outcome,
      progression_bin,
      predicted_percent
    ) %>%
    mutate(
      predicted_percent =
        round(
          predicted_percent,
          3
        )
    ),
  n = Inf
)

# --------------------------------------------------
# 8. Save numerical results
# --------------------------------------------------

write_csv(
  predicted_probabilities,
  "output/predictions/predicted_probabilities.csv"
)

# --------------------------------------------------
# 9. Plot function
# --------------------------------------------------

make_prediction_plot <- function(
    data,
    outcome_name,
    file_name
) {
  
  plot_data <- data %>%
    filter(
      outcome == outcome_name
    )
  
  p <- ggplot(
    plot_data,
    aes(
      x = progression_bin,
      y = predicted_percent,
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
        "Adjusted ",
        outcome_name,
        " Probability Across Session Progression"
      ),
      subtitle =
        "Preliminary logistic regression estimates",
      x = "Relative position within session",
      y = paste0(
        "Predicted ",
        tolower(outcome_name),
        " probability (%)"
      )
    ) +
    theme_minimal(
      base_size = 13
    ) +
    theme(
      plot.title = element_text(
        face = "bold"
      ),
      panel.grid.minor =
        element_blank()
    )
  
  print(p)
  
  ggsave(
    paste0(
      "output/figures/",
      file_name
    ),
    p,
    width = 8,
    height = 5,
    dpi = 300
  )
}

# --------------------------------------------------
# 10. Create figures
# --------------------------------------------------

make_prediction_plot(
  predicted_probabilities,
  "Like",
  "predicted_like_probability.png"
)

make_prediction_plot(
  predicted_probabilities,
  "Favorite",
  "predicted_favorite_probability.png"
)

make_prediction_plot(
  predicted_probabilities,
  "Share",
  "predicted_share_probability.png"
)

# --------------------------------------------------
# 11. Finish
# --------------------------------------------------

cat("\n======================================\n")
cat("PREDICTED PROBABILITIES COMPLETE\n")
cat("======================================\n")

cat(
  "\nResults saved to:",
  "output/predictions/predicted_probabilities.csv\n"
)

cat(
  "Figures saved to:",
  "output/figures/\n"
)