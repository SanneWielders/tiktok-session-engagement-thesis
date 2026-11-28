# 12_final_figures.R
# ============================================================
# FINAL THESIS FIGURES
#
# Central script for all thesis-ready figures.
#
# Hypotheses:
# H1  Session progression -> Liking
# H2  Session progression -> Favoriting
# H3  Session progression -> Sharing
# H4a Usage frequency moderation
# H4b Usage intensity moderation
#
# Output:
# output/figures_for_thesis/H1 ... H4b
# ============================================================

library(tidyverse)
library(scales)

# ============================================================
# OUTPUT STRUCTURE
# ============================================================

figure_directory <- "output/figures_for_thesis"

H1_directory <- file.path(figure_directory, "H1")
H2_directory <- file.path(figure_directory, "H2")
H3_directory <- file.path(figure_directory, "H3")
H4a_directory <- file.path(figure_directory, "H4a")
H4b_directory <- file.path(figure_directory, "H4b")

directories <- c(
  H1_directory,
  H2_directory,
  H3_directory,
  H4a_directory,
  H4b_directory
)

walk(
  directories,
  ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE)
)

# ============================================================
# VISUAL DESIGN SYSTEM
# ============================================================

purple_line <- "#9678BE"
purple_fill <- "#DED2EC"

yellow_line <- "#DDAE27"
yellow_fill <- "#F7E5A3"

pink_line <- "#DA78A5"
pink_fill <- "#F3C6DA"

moderator_colors <- c(
  "Low (-1 SD)" = purple_line,
  "Average" = yellow_line,
  "High (+1 SD)" = pink_line
)

moderator_fills <- c(
  "Low (-1 SD)" = purple_fill,
  "Average" = yellow_fill,
  "High (+1 SD)" = pink_fill
)

moderator_shapes <- c(
  "Low (-1 SD)" = 21,
  "Average" = 24,
  "High (+1 SD)" = 22
)

thesis_theme <-
  theme_minimal(
    base_size = 12,
    base_family = "serif"
  ) +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      color = "#EEEAF0",
      linewidth = 0.45
    ),
    plot.title = element_text(
      family = "serif",
      size = 15,
      face = "bold",
      color = "#302A33",
      lineheight = 1.05,
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      family = "serif",
      size = 10.5,
      color = "#6D6470",
      lineheight = 1.15,
      margin = margin(b = 14)
    ),
    axis.title.x = element_text(
      family = "serif",
      size = 11,
      face = "bold",
      color = "#403946",
      margin = margin(t = 10)
    ),
    axis.title.y = element_text(
      family = "serif",
      size = 11,
      face = "bold",
      color = "#403946",
      margin = margin(r = 10)
    ),
    axis.text.x = element_text(
      family = "serif",
      size = 10,
      color = "#4E4652",
      margin = margin(t = 4)
    ),
    axis.text.y = element_text(
      family = "serif",
      size = 10,
      color = "#4E4652"
    ),
    axis.ticks = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.title = element_blank(),
    legend.text = element_text(
      family = "serif",
      size = 9.5,
      color = "#453D48"
    ),
    legend.key.width = grid::unit(24, "pt"),
    legend.spacing.x = grid::unit(8, "pt"),
    plot.caption = element_text(
      family = "serif",
      size = 8.2,
      color = "#776F79",
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 12)
    ),
    plot.margin = margin(
      t = 18,
      r = 22,
      b = 16,
      l = 18
    )
  )

# ============================================================
# COMMON DEFINITIONS
# ============================================================

position_levels <- c(
  "1-5",
  "6-10",
  "11-20",
  "21-40",
  "41-80",
  "81+"
)

get_mode <- function(x) {
  valid_values <- x[!is.na(x)]
  unique_values <- unique(valid_values)

  unique_values[
    which.max(
      tabulate(
        match(valid_values, unique_values)
      )
    )
  ]
}

# ============================================================
# H1-H3: MAIN EFFECT FIGURES
# ============================================================

like_model_full <- readRDS(
  "data/processed/models/like_model_full.rds"
)

favorite_model_full <- readRDS(
  "data/processed/models/favorite_model_full.rds"
)

share_model_full <- readRDS(
  "data/processed/models/share_model_full.rds"
)

generate_main_predictions <- function(
    model,
    outcome_name) {

  model_frame <- model$model

  participant_levels <-
    model$xlevels[["factor(participant_id)"]]

  if (is.null(participant_levels)) {
    participant_levels <-
      levels(
        model_frame[["factor(participant_id)"]]
      )
  }

  day_levels <- model$xlevels[["day_of_week"]]
  hour_levels <- model$xlevels[["hour_of_day"]]

  modal_day <- as.character(
    get_mode(model_frame$day_of_week)
  )

  modal_hour <- as.character(
    get_mode(model_frame$hour_of_day)
  )

  beta <- coef(model)

  valid_coefficients <-
    names(beta)[!is.na(beta)]

  beta <- beta[valid_coefficients]

  covariance_matrix <-
    vcov(model)[
      valid_coefficients,
      valid_coefficients,
      drop = FALSE
    ]

  results <-
    map_dfr(
      position_levels,
      function(current_position) {

        new_data <- tibble(
          participant_id = factor(
            participant_levels,
            levels = participant_levels
          ),
          session_position_bin = factor(
            current_position,
            levels = position_levels
          ),
          day_of_week = factor(
            modal_day,
            levels = day_levels
          ),
          hour_of_day = factor(
            modal_hour,
            levels = hour_levels
          )
        )

        design_matrix <- model.matrix(
          delete.response(terms(model)),
          data = new_data,
          contrasts.arg = model$contrasts,
          xlev = model$xlevels
        )

        design_matrix <-
          design_matrix[
            ,
            valid_coefficients,
            drop = FALSE
          ]

        linear_predictor <- as.numeric(
          design_matrix %*% beta
        )

        probabilities <- plogis(linear_predictor)

        average_probability <- mean(probabilities)

        probability_derivative <-
          probabilities * (1 - probabilities)

        gradient_matrix <- sweep(
          design_matrix,
          1,
          probability_derivative,
          "*"
        )

        average_gradient <- colMeans(gradient_matrix)

        variance_probability <- as.numeric(
          t(average_gradient) %*%
            covariance_matrix %*%
            average_gradient
        )

        standard_error <- sqrt(
          max(variance_probability, 0)
        )

        ci_low <- max(
          0,
          average_probability - 1.96 * standard_error
        )

        ci_high <- min(
          1,
          average_probability + 1.96 * standard_error
        )

        tibble(
          outcome = outcome_name,
          session_position_bin = current_position,
          predicted_probability = average_probability,
          predicted_percentage = 100 * average_probability,
          ci_low = ci_low,
          ci_high = ci_high,
          ci_low_percentage = 100 * ci_low,
          ci_high_percentage = 100 * ci_high,
          modal_day = modal_day,
          modal_hour = modal_hour
        )
      }
    )

  results %>%
    mutate(
      session_position_bin = factor(
        session_position_bin,
        levels = position_levels
      )
    )
}

H1_predictions <- generate_main_predictions(
  like_model_full,
  "Like"
)

H2_predictions <- generate_main_predictions(
  favorite_model_full,
  "Favorite"
)

H3_predictions <- generate_main_predictions(
  share_model_full,
  "Share"
)

write_csv(
  H1_predictions,
  file.path(
    H1_directory,
    "H1_Liking_Figure_Data.csv"
  )
)

write_csv(
  H2_predictions,
  file.path(
    H2_directory,
    "H2_Favoriting_Figure_Data.csv"
  )
)

write_csv(
  H3_predictions,
  file.path(
    H3_directory,
    "H3_Sharing_Figure_Data.csv"
  )
)

get_y_accuracy <- function(outcome_name) {
  if (outcome_name == "Like") {
    return(0.1)
  }

  return(0.01)
}

create_main_effect_plot <- function(
    prediction_data,
    outcome_name,
    hypothesis_name,
    plot_title,
    line_color,
    ribbon_color) {

  accuracy_value <- get_y_accuracy(outcome_name)

  ggplot(
    prediction_data,
    aes(
      x = session_position_bin,
      y = predicted_percentage,
      group = 1
    )
  ) +
    geom_ribbon(
      aes(
        ymin = ci_low_percentage,
        ymax = ci_high_percentage,
        group = 1
      ),
      fill = ribbon_color,
      alpha = 0.38
    ) +
    geom_line(
      linewidth = 2.6,
      color = "#554B5A",
      alpha = 0.06
    ) +
    geom_line(
      linewidth = 1.5,
      color = line_color
    ) +
    geom_point(
      size = 5,
      color = line_color,
      alpha = 0.18
    ) +
    geom_point(
      size = 3.7,
      shape = 21,
      stroke = 0.9,
      color = line_color,
      fill = "white"
    ) +
    scale_y_continuous(
      labels = label_number(
        accuracy = accuracy_value,
        suffix = "%"
      ),
      expand = expansion(
        mult = c(0.07, 0.14)
      )
    ) +
    scale_x_discrete(drop = FALSE) +
    labs(
      title = plot_title,
      subtitle = paste0(
        "Adjusted probability of ",
        tolower(outcome_name),
        " across successive stages of the TikTok viewing session"
      ),
      x = "Position within viewing session",
      y = paste0(
        "Predicted probability of ",
        tolower(outcome_name)
      ),
      caption = paste0(
        hypothesis_name,
        ". Shaded area represents the conventional 95% model-based confidence interval. ",
        "Predictions average across participant fixed effects; time controls are held at their modal values."
      )
    ) +
    thesis_theme
}

figure_H1 <- create_main_effect_plot(
  prediction_data = H1_predictions,
  outcome_name = "Like",
  hypothesis_name = "H1",
  plot_title = "Liking Declines Across the Viewing Session",
  line_color = pink_line,
  ribbon_color = pink_fill
)

figure_H2 <- create_main_effect_plot(
  prediction_data = H2_predictions,
  outcome_name = "Favorite",
  hypothesis_name = "H2",
  plot_title = "Favoriting Across the Viewing Session",
  line_color = purple_line,
  ribbon_color = purple_fill
)

figure_H3 <- create_main_effect_plot(
  prediction_data = H3_predictions,
  outcome_name = "Share",
  hypothesis_name = "H3",
  plot_title = "Sharing Across the Viewing Session",
  line_color = yellow_line,
  ribbon_color = yellow_fill
)

# ============================================================
# H4A-H4B: MODERATION FIGURES
# ============================================================

like_model_frequency <- readRDS(
  "data/processed/models/like_model_frequency.rds"
)

favorite_model_frequency <- readRDS(
  "data/processed/models/favorite_model_frequency.rds"
)

share_model_frequency <- readRDS(
  "data/processed/models/share_model_frequency.rds"
)

like_model_intensity <- readRDS(
  "data/processed/models/like_model_intensity.rds"
)

favorite_model_intensity <- readRDS(
  "data/processed/models/favorite_model_intensity.rds"
)

share_model_intensity <- readRDS(
  "data/processed/models/share_model_intensity.rds"
)

participant_moderators <- readRDS(
  "data/processed/participant_moderators.rds"
)

moderator_levels <- tibble(
  moderator_z = c(-1, 0, 1),
  moderator_level = factor(
    c(
      "Low (-1 SD)",
      "Average",
      "High (+1 SD)"
    ),
    levels = c(
      "Low (-1 SD)",
      "Average",
      "High (+1 SD)"
    )
  )
)

get_coefficient <- function(model, term_name) {
  coefficients <- coef(model)

  if (term_name %in% names(coefficients)) {
    value <- coefficients[term_name]

    if (is.na(value)) {
      return(0)
    }

    return(as.numeric(value))
  }

  0
}

get_baseline_probability <- function(model) {
  model_frame <- model$model

  reference_rows <-
    model_frame$session_position_bin == "1-5"

  fitted_values <- fitted(model)

  mean(
    fitted_values[reference_rows],
    na.rm = TRUE
  )
}

generate_moderation_predictions <- function(
    model,
    moderator_variable,
    moderator_label,
    outcome_label) {

  baseline_probability <-
    get_baseline_probability(model)

  baseline_logit <- qlogis(
    baseline_probability
  )

  prediction_grid <- crossing(
    session_position_bin = position_levels,
    moderator_levels
  )

  prediction_grid %>%
    rowwise() %>%
    mutate(
      position_effect = if_else(
        session_position_bin == "1-5",
        0,
        get_coefficient(
          model,
          paste0(
            "session_position_bin",
            session_position_bin
          )
        )
      ),
      interaction_effect = if_else(
        session_position_bin == "1-5",
        0,
        get_coefficient(
          model,
          paste0(
            "session_position_bin",
            session_position_bin,
            ":",
            moderator_variable
          )
        )
      ),
      predicted_logit =
        baseline_logit +
        position_effect +
        interaction_effect * moderator_z,
      predicted_probability =
        plogis(predicted_logit),
      predicted_percentage =
        100 * predicted_probability
    ) %>%
    ungroup() %>%
    mutate(
      session_position_bin = factor(
        session_position_bin,
        levels = position_levels
      ),
      outcome = outcome_label,
      moderator = moderator_label
    )
}

like_frequency_predictions <- generate_moderation_predictions(
  like_model_frequency,
  "usage_frequency_z",
  "Usage frequency",
  "Like"
)

favorite_frequency_predictions <- generate_moderation_predictions(
  favorite_model_frequency,
  "usage_frequency_z",
  "Usage frequency",
  "Favorite"
)

share_frequency_predictions <- generate_moderation_predictions(
  share_model_frequency,
  "usage_frequency_z",
  "Usage frequency",
  "Share"
)

frequency_predictions <- bind_rows(
  like_frequency_predictions,
  favorite_frequency_predictions,
  share_frequency_predictions
)

like_intensity_predictions <- generate_moderation_predictions(
  like_model_intensity,
  "usage_intensity_z",
  "Usage intensity",
  "Like"
)

favorite_intensity_predictions <- generate_moderation_predictions(
  favorite_model_intensity,
  "usage_intensity_z",
  "Usage intensity",
  "Favorite"
)

share_intensity_predictions <- generate_moderation_predictions(
  share_model_intensity,
  "usage_intensity_z",
  "Usage intensity",
  "Share"
)

intensity_predictions <- bind_rows(
  like_intensity_predictions,
  favorite_intensity_predictions,
  share_intensity_predictions
)

moderation_predictions <- bind_rows(
  frequency_predictions,
  intensity_predictions
)

write_csv(
  frequency_predictions,
  file.path(
    H4a_directory,
    "H4a_Frequency_Figure_Data.csv"
  )
)

write_csv(
  intensity_predictions,
  file.path(
    H4b_directory,
    "H4b_Intensity_Figure_Data.csv"
  )
)

create_moderation_plot <- function(
    prediction_data,
    outcome_name,
    moderator_name,
    title_text) {

  figure_data <- prediction_data %>%
    filter(
      outcome == outcome_name,
      moderator == moderator_name
    )

  accuracy_value <- get_y_accuracy(outcome_name)

  ggplot(
    figure_data,
    aes(
      x = session_position_bin,
      y = predicted_percentage,
      group = moderator_level,
      color = moderator_level,
      fill = moderator_level,
      shape = moderator_level
    )
  ) +
    geom_line(
      linewidth = 2.4,
      alpha = 0.06,
      color = "#554B5A"
    ) +
    geom_line(
      linewidth = 1.35,
      alpha = 0.97
    ) +
    geom_point(
      size = 4.6,
      stroke = 0,
      alpha = 0.20
    ) +
    geom_point(
      size = 3.5,
      stroke = 0.85
    ) +
    scale_color_manual(values = moderator_colors) +
    scale_fill_manual(values = moderator_fills) +
    scale_shape_manual(values = moderator_shapes) +
    scale_y_continuous(
      labels = label_number(
        accuracy = accuracy_value,
        suffix = "%"
      ),
      expand = expansion(
        mult = c(0.07, 0.14)
      )
    ) +
    scale_x_discrete(drop = FALSE) +
    labs(
      title = title_text,
      subtitle =
        "Adjusted engagement probability across successive stages of the TikTok viewing session",
      x = "Position within viewing session",
      y = paste0(
        "Predicted probability of ",
        tolower(outcome_name)
      ),
      caption = paste0(
        "Low and high usage represent -1 SD and +1 SD from the participant mean. ",
        "All curves share the same reference probability at positions 1-5; ",
        "later separation reflects the session-position x ",
        tolower(moderator_name),
        " interaction."
      )
    ) +
    guides(
      color = guide_legend(
        nrow = 1,
        override.aes = list(
          linewidth = 1.5,
          size = 3.5
        )
      ),
      fill = guide_legend(nrow = 1),
      shape = guide_legend(nrow = 1)
    ) +
    thesis_theme
}

figure_H4a_like <- create_moderation_plot(
  moderation_predictions,
  "Like",
  "Usage frequency",
  "Usage Frequency and Liking Across the Viewing Session"
)

figure_H4a_favorite <- create_moderation_plot(
  moderation_predictions,
  "Favorite",
  "Usage frequency",
  "Usage Frequency and Favoriting Across the Viewing Session"
)

figure_H4a_share <- create_moderation_plot(
  moderation_predictions,
  "Share",
  "Usage frequency",
  "Usage Frequency and Sharing Across the Viewing Session"
)

figure_H4b_like <- create_moderation_plot(
  moderation_predictions,
  "Like",
  "Usage intensity",
  "Usage Intensity and Liking Across the Viewing Session"
)

figure_H4b_favorite <- create_moderation_plot(
  moderation_predictions,
  "Favorite",
  "Usage intensity",
  "Usage Intensity and Favoriting Across the Viewing Session"
)

figure_H4b_share <- create_moderation_plot(
  moderation_predictions,
  "Share",
  "Usage intensity",
  "Usage Intensity and Sharing Across the Viewing Session"
)

print(figure_H1)
print(figure_H2)
print(figure_H3)
print(figure_H4a_like)
print(figure_H4a_favorite)
print(figure_H4a_share)
print(figure_H4b_like)
print(figure_H4b_favorite)
print(figure_H4b_share)

save_thesis_figure <- function(
    figure,
    directory,
    filename) {

  ggsave(
    filename = file.path(
      directory,
      paste0(filename, ".png")
    ),
    plot = figure,
    width = 7.4,
    height = 5.1,
    units = "in",
    dpi = 600,
    bg = "white"
  )

  ggsave(
    filename = file.path(
      directory,
      paste0(filename, ".pdf")
    ),
    plot = figure,
    width = 7.4,
    height = 5.1,
    units = "in",
    bg = "white"
  )
}

save_thesis_figure(
  figure_H1,
  H1_directory,
  "Figure_H1_Liking"
)

save_thesis_figure(
  figure_H2,
  H2_directory,
  "Figure_H2_Favoriting"
)

save_thesis_figure(
  figure_H3,
  H3_directory,
  "Figure_H3_Sharing"
)

save_thesis_figure(
  figure_H4a_like,
  H4a_directory,
  "Figure_H4a_Frequency_Like"
)

save_thesis_figure(
  figure_H4a_favorite,
  H4a_directory,
  "Figure_H4a_Frequency_Favorite"
)

save_thesis_figure(
  figure_H4a_share,
  H4a_directory,
  "Figure_H4a_Frequency_Share"
)

save_thesis_figure(
  figure_H4b_like,
  H4b_directory,
  "Figure_H4b_Intensity_Like"
)

save_thesis_figure(
  figure_H4b_favorite,
  H4b_directory,
  "Figure_H4b_Intensity_Favorite"
)

save_thesis_figure(
  figure_H4b_share,
  H4b_directory,
  "Figure_H4b_Intensity_Share"
)

saveRDS(
  figure_H1,
  file.path(
    H1_directory,
    "Figure_H1_Liking.rds"
  )
)

saveRDS(
  figure_H2,
  file.path(
    H2_directory,
    "Figure_H2_Favoriting.rds"
  )
)

saveRDS(
  figure_H3,
  file.path(
    H3_directory,
    "Figure_H3_Sharing.rds"
  )
)

saveRDS(
  figure_H4a_like,
  file.path(
    H4a_directory,
    "Figure_H4a_Frequency_Like.rds"
  )
)

saveRDS(
  figure_H4a_favorite,
  file.path(
    H4a_directory,
    "Figure_H4a_Frequency_Favorite.rds"
  )
)

saveRDS(
  figure_H4a_share,
  file.path(
    H4a_directory,
    "Figure_H4a_Frequency_Share.rds"
  )
)

saveRDS(
  figure_H4b_like,
  file.path(
    H4b_directory,
    "Figure_H4b_Intensity_Like.rds"
  )
)

saveRDS(
  figure_H4b_favorite,
  file.path(
    H4b_directory,
    "Figure_H4b_Intensity_Favorite.rds"
  )
)

saveRDS(
  figure_H4b_share,
  file.path(
    H4b_directory,
    "Figure_H4b_Intensity_Share.rds"
  )
)

figure_check <- tibble(
  hypothesis = c(
    "H1",
    "H2",
    "H3",
    "H4a",
    "H4a",
    "H4a",
    "H4b",
    "H4b",
    "H4b"
  ),
  file = c(
    file.path(
      H1_directory,
      "Figure_H1_Liking.png"
    ),
    file.path(
      H2_directory,
      "Figure_H2_Favoriting.png"
    ),
    file.path(
      H3_directory,
      "Figure_H3_Sharing.png"
    ),
    file.path(
      H4a_directory,
      "Figure_H4a_Frequency_Like.png"
    ),
    file.path(
      H4a_directory,
      "Figure_H4a_Frequency_Favorite.png"
    ),
    file.path(
      H4a_directory,
      "Figure_H4a_Frequency_Share.png"
    ),
    file.path(
      H4b_directory,
      "Figure_H4b_Intensity_Like.png"
    ),
    file.path(
      H4b_directory,
      "Figure_H4b_Intensity_Favorite.png"
    ),
    file.path(
      H4b_directory,
      "Figure_H4b_Intensity_Share.png"
    )
  )
) %>%
  mutate(
    exists = file.exists(file)
  )

cat("\n========================================\n")
cat("FINAL FIGURE EXPORT CHECK\n")
cat("========================================\n")
print(figure_check, n = Inf)

cat("\n========================================\n")
cat("FINAL THESIS FIGURE SCRIPT COMPLETE\n")
cat("========================================\n")
cat("\nFigures are organized by hypothesis in:\n")
cat(figure_directory, "\n")
cat("\nExpected number of PNG figures: 9\n")
cat(
  "Successfully created:",
  sum(figure_check$exists),
  "\n"
)
