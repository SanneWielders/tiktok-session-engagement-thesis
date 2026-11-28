# 14_robustness_checks.R
# ============================================================
# ROBUSTNESS AND SENSITIVITY CHECKS
#
# Tests whether primary findings remain substantively similar
# under:
# 1. Alternative Early / Middle / Late session coding
# 2. Leave-one-participant-out sensitivity analysis
#
# The goal is not to create new hypotheses, but to assess
# dependence on binning choices and individual participants.
# ============================================================

library(tidyverse)

if (!requireNamespace("fixest", quietly = TRUE)) {
  install.packages("fixest")
}

library(fixest)

output_directory <- "output/robustness_checks"
model_output_directory <- "data/processed/models/robustness"

dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
dir.create(model_output_directory, recursive = TRUE, showWarnings = FALSE)

final_ssc <- fixest::ssc(
  K.adj = TRUE,
  K.fixef = "nonnested",
  G.adj = TRUE,
  G.df = "min",
  t.df = "min"
)

safe_print <- function(x) {
  print(as.data.frame(x), row.names = FALSE)
}

like_model_path <- "data/processed/models/like_model_full.rds"
favorite_model_path <- "data/processed/models/favorite_model_full.rds"
share_model_path <- "data/processed/models/share_model_full.rds"
intensity_like_model_path <- "data/processed/models/like_model_intensity.rds"

find_participant_column <- function(model_frame) {
  possible_names <- c("factor(participant_id)", "participant_id")
  participant_column <- possible_names[possible_names %in% names(model_frame)]

  if (length(participant_column) == 0) {
    stop(
      paste0(
        "Could not identify participant variable. Available columns: ",
        paste(names(model_frame), collapse = ", ")
      )
    )
  }

  participant_column[1]
}

prepare_model_data <- function(model) {
  model_frame <- as_tibble(model$model)
  participant_column <- find_participant_column(model_frame)
  outcome_column <- names(model_frame)[1]

  data <- model_frame
  data$participant_id <- factor(data[[participant_column]])
  data$y <- data[[outcome_column]]

  data$session_position_bin <- factor(
    data$session_position_bin,
    levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")
  )

  data
}

create_three_stage_progression <- function(data) {
  data %>%
    mutate(
      session_stage = case_when(
        session_position_bin %in% c("1-5", "6-10") ~ "Early",
        session_position_bin %in% c("11-20", "21-40") ~ "Middle",
        session_position_bin %in% c("41-80", "81+") ~ "Late",
        TRUE ~ NA_character_
      ),
      session_stage = factor(
        session_stage,
        levels = c("Early", "Middle", "Late")
      )
    )
}

small_cluster_table <- function(model, n_clusters) {
  raw_table <- fixest::coeftable(
    model,
    vcov = ~ participant_id,
    ssc = final_ssc
  )

  result <- as.data.frame(raw_table) %>%
    rownames_to_column("term")

  names(result)[2:5] <- c(
    "estimate", "std_error", "t_value", "p_value"
  )

  cluster_df <- n_clusters - 1

  result %>%
    mutate(
      cluster_df = cluster_df,
      t_value = estimate / std_error,
      p_value = 2 * pt(-abs(t_value), df = cluster_df),
      critical_t = qt(0.975, df = cluster_df),
      ci_low = estimate - critical_t * std_error,
      ci_high = estimate + critical_t * std_error,
      odds_ratio = exp(estimate),
      or_ci_low = exp(ci_low),
      or_ci_high = exp(ci_high)
    )
}

# ============================================================
# PART A: ALTERNATIVE THREE-STAGE SESSION PROGRESSION
# ============================================================

run_three_stage_main_model <- function(
    glm_path,
    hypothesis,
    outcome) {

  cat("\n\n========================================\n")
  cat("THREE-STAGE ROBUSTNESS:", hypothesis, outcome, "\n")
  cat("========================================\n")

  original_model <- readRDS(glm_path)

  data <- prepare_model_data(original_model) %>%
    create_three_stage_progression()

  n_clusters <- n_distinct(data$participant_id)

  robustness_model <- fixest::feglm(
    y ~ session_stage + day_of_week + hour_of_day | participant_id,
    data = data,
    family = binomial(link = "logit"),
    vcov = ~ participant_id,
    ssc = final_ssc,
    notes = FALSE
  )

  coefficient_results <- small_cluster_table(
    robustness_model,
    n_clusters
  ) %>%
    filter(str_detect(term, "^session_stage")) %>%
    mutate(
      hypothesis = hypothesis,
      outcome = outcome,
      robustness_check = "Three-stage progression",
      n_observations = nobs(robustness_model),
      n_clusters = n_clusters,
      .before = 1
    )

  wald_result <- fixest::wald(
    robustness_model,
    keep = "^session_stage",
    print = FALSE,
    vcov = ~ participant_id,
    ssc = final_ssc
  )

  omnibus_result <- tibble(
    hypothesis = hypothesis,
    outcome = outcome,
    robustness_check = "Three-stage progression",
    wald_statistic = as.numeric(wald_result["stat"]),
    p_value = as.numeric(wald_result["p"]),
    df1 = as.numeric(wald_result["df1"]),
    df2 = as.numeric(wald_result["df2"]),
    n_observations = nobs(robustness_model),
    n_clusters = n_clusters
  )

  cat("\nThree-stage coefficients:\n")
  safe_print(
    coefficient_results %>%
      select(
        hypothesis, outcome, term, estimate, std_error,
        p_value, odds_ratio, or_ci_low, or_ci_high
      )
  )

  cat("\nThree-stage omnibus test:\n")
  safe_print(omnibus_result)

  saveRDS(
    robustness_model,
    file.path(
      model_output_directory,
      paste0(hypothesis, "_", outcome, "_three_stage.rds")
    )
  )

  rm(original_model, robustness_model, data)
  invisible(gc())

  list(
    coefficients = coefficient_results,
    omnibus = omnibus_result
  )
}

three_stage_H1 <- run_three_stage_main_model(
  glm_path = like_model_path,
  hypothesis = "H1",
  outcome = "Like"
)

three_stage_H2 <- run_three_stage_main_model(
  glm_path = favorite_model_path,
  hypothesis = "H2",
  outcome = "Favorite"
)

three_stage_H3 <- run_three_stage_main_model(
  glm_path = share_model_path,
  hypothesis = "H3",
  outcome = "Share"
)

three_stage_coefficients <- bind_rows(
  three_stage_H1$coefficients,
  three_stage_H2$coefficients,
  three_stage_H3$coefficients
)

three_stage_omnibus <- bind_rows(
  three_stage_H1$omnibus,
  three_stage_H2$omnibus,
  three_stage_H3$omnibus
)

# ============================================================
# PART B: THREE-STAGE H4B LIKING MODERATION
# ============================================================

cat("\n\n========================================\n")
cat("THREE-STAGE ROBUSTNESS: H4B LIKE\n")
cat("========================================\n")

intensity_original_model <- readRDS(intensity_like_model_path)

intensity_data <- prepare_model_data(intensity_original_model) %>%
  create_three_stage_progression()

n_intensity_clusters <- n_distinct(intensity_data$participant_id)

three_stage_H4b_model <- fixest::feglm(
  y ~ session_stage * usage_intensity_z +
    day_of_week + hour_of_day | participant_id,
  data = intensity_data,
  family = binomial(link = "logit"),
  vcov = ~ participant_id,
  ssc = final_ssc,
  notes = FALSE
)

three_stage_H4b_coefficients <- small_cluster_table(
  three_stage_H4b_model,
  n_intensity_clusters
) %>%
  filter(str_detect(term, ":usage_intensity_z$")) %>%
  mutate(
    hypothesis = "H4b",
    outcome = "Like",
    robustness_check = "Three-stage progression",
    n_observations = nobs(three_stage_H4b_model),
    n_clusters = n_intensity_clusters,
    .before = 1
  )

H4b_wald <- fixest::wald(
  three_stage_H4b_model,
  keep = ":usage_intensity_z$",
  print = FALSE,
  vcov = ~ participant_id,
  ssc = final_ssc
)

three_stage_H4b_omnibus <- tibble(
  hypothesis = "H4b",
  outcome = "Like",
  robustness_check = "Three-stage progression",
  wald_statistic = as.numeric(H4b_wald["stat"]),
  p_value = as.numeric(H4b_wald["p"]),
  df1 = as.numeric(H4b_wald["df1"]),
  df2 = as.numeric(H4b_wald["df2"]),
  n_observations = nobs(three_stage_H4b_model),
  n_clusters = n_intensity_clusters
)

cat("\nH4b three-stage interactions:\n")
safe_print(
  three_stage_H4b_coefficients %>%
    select(
      hypothesis, outcome, term, estimate, std_error,
      p_value, odds_ratio, or_ci_low, or_ci_high
    )
)

cat("\nH4b three-stage omnibus test:\n")
safe_print(three_stage_H4b_omnibus)

saveRDS(
  three_stage_H4b_model,
  file.path(
    model_output_directory,
    "H4b_Like_three_stage.rds"
  )
)

rm(
  intensity_original_model,
  intensity_data,
  three_stage_H4b_model
)

invisible(gc())

# ============================================================
# PART C: LEAVE-ONE-PARTICIPANT-OUT SENSITIVITY
# ============================================================

run_lopo_main <- function(
    glm_path,
    hypothesis,
    outcome,
    target_term) {

  original_model <- readRDS(glm_path)
  full_data <- prepare_model_data(original_model)
  participants <- levels(full_data$participant_id)
  results <- vector("list", length(participants))

  for (i in seq_along(participants)) {
    excluded_participant <- participants[i]

    cat(
      "\n",
      hypothesis,
      outcome,
      "- excluding",
      excluded_participant,
      "\n"
    )

    reduced_data <- full_data %>%
      filter(participant_id != excluded_participant) %>%
      droplevels()

    n_clusters <- n_distinct(reduced_data$participant_id)

    model <- fixest::feglm(
      y ~ session_position_bin +
        day_of_week + hour_of_day | participant_id,
      data = reduced_data,
      family = binomial(link = "logit"),
      vcov = ~ participant_id,
      ssc = final_ssc,
      notes = FALSE
    )

    coefficient_table <- small_cluster_table(
      model,
      n_clusters
    )

    target_result <- coefficient_table %>%
      filter(term == target_term)

    if (nrow(target_result) != 1) {
      stop(paste0("Target term not found: ", target_term))
    }

    results[[i]] <- target_result %>%
      transmute(
        hypothesis = hypothesis,
        outcome = outcome,
        excluded_participant = excluded_participant,
        term = term,
        estimate = estimate,
        std_error = std_error,
        p_value = p_value,
        odds_ratio = odds_ratio,
        or_ci_low = or_ci_low,
        or_ci_high = or_ci_high,
        n_clusters = n_clusters
      )

    rm(
      reduced_data,
      model,
      coefficient_table,
      target_result
    )

    invisible(gc())
  }

  rm(original_model, full_data)
  invisible(gc())

  bind_rows(results)
}

LOPO_H1 <- run_lopo_main(
  glm_path = like_model_path,
  hypothesis = "H1",
  outcome = "Like",
  target_term = "session_position_bin81+"
)

LOPO_H2 <- run_lopo_main(
  glm_path = favorite_model_path,
  hypothesis = "H2",
  outcome = "Favorite",
  target_term = "session_position_bin81+"
)

LOPO_H3 <- run_lopo_main(
  glm_path = share_model_path,
  hypothesis = "H3",
  outcome = "Share",
  target_term = "session_position_bin81+"
)

run_lopo_H4b_like <- function() {
  original_model <- readRDS(intensity_like_model_path)
  full_data <- prepare_model_data(original_model)
  participants <- levels(full_data$participant_id)
  results <- vector("list", length(participants))
  target_term <- "session_position_bin81+:usage_intensity_z"

  for (i in seq_along(participants)) {
    excluded_participant <- participants[i]

    cat(
      "\nH4b Like - excluding",
      excluded_participant,
      "\n"
    )

    reduced_data <- full_data %>%
      filter(participant_id != excluded_participant) %>%
      droplevels()

    n_clusters <- n_distinct(reduced_data$participant_id)

    model <- fixest::feglm(
      y ~ session_position_bin * usage_intensity_z +
        day_of_week + hour_of_day | participant_id,
      data = reduced_data,
      family = binomial(link = "logit"),
      vcov = ~ participant_id,
      ssc = final_ssc,
      notes = FALSE
    )

    coefficient_table <- small_cluster_table(
      model,
      n_clusters
    )

    target_result <- coefficient_table %>%
      filter(term == target_term)

    if (nrow(target_result) != 1) {
      stop(
        paste0(
          "H4b target interaction not found: ",
          target_term
        )
      )
    }

    results[[i]] <- target_result %>%
      transmute(
        hypothesis = "H4b",
        outcome = "Like",
        excluded_participant = excluded_participant,
        term = term,
        estimate = estimate,
        std_error = std_error,
        p_value = p_value,
        odds_ratio = odds_ratio,
        or_ci_low = or_ci_low,
        or_ci_high = or_ci_high,
        n_clusters = n_clusters
      )

    rm(
      reduced_data,
      model,
      coefficient_table,
      target_result
    )

    invisible(gc())
  }

  rm(original_model, full_data)
  invisible(gc())

  bind_rows(results)
}

LOPO_H4b <- run_lopo_H4b_like()

LOPO_results <- bind_rows(
  LOPO_H1,
  LOPO_H2,
  LOPO_H3,
  LOPO_H4b
)

LOPO_summary <- LOPO_results %>%
  group_by(
    hypothesis,
    outcome,
    term
  ) %>%
  summarise(
    n_leave_one_out_models = n(),
    minimum_estimate = min(estimate, na.rm = TRUE),
    maximum_estimate = max(estimate, na.rm = TRUE),
    minimum_odds_ratio = min(odds_ratio, na.rm = TRUE),
    maximum_odds_ratio = max(odds_ratio, na.rm = TRUE),
    proportion_p_below_05 = mean(
      p_value < 0.05,
      na.rm = TRUE
    ),
    all_positive = all(estimate > 0),
    all_negative = all(estimate < 0),
    direction_consistent = all_positive | all_negative,
    .groups = "drop"
  )

cat("\n\n========================================\n")
cat("LEAVE-ONE-PARTICIPANT-OUT SUMMARY\n")
cat("========================================\n")
safe_print(LOPO_summary)

three_stage_summary <- bind_rows(
  three_stage_omnibus,
  three_stage_H4b_omnibus
) %>%
  mutate(
    significance = case_when(
      p_value < 0.001 ~ "p < .001",
      p_value < 0.01 ~ "p < .01",
      p_value < 0.05 ~ "p < .05",
      p_value < 0.10 ~ "p < .10",
      TRUE ~ "n.s."
    )
  )

cat("\n\n========================================\n")
cat("THREE-STAGE ROBUSTNESS SUMMARY\n")
cat("========================================\n")
safe_print(three_stage_summary)

write_csv(
  three_stage_coefficients,
  file.path(
    output_directory,
    "Three_Stage_Main_Effect_Coefficients.csv"
  )
)

write_csv(
  three_stage_H4b_coefficients,
  file.path(
    output_directory,
    "Three_Stage_H4b_Like_Interactions.csv"
  )
)

write_csv(
  three_stage_summary,
  file.path(
    output_directory,
    "Three_Stage_Robustness_Summary.csv"
  )
)

write_csv(
  LOPO_results,
  file.path(
    output_directory,
    "Leave_One_Participant_Out_Results.csv"
  )
)

write_csv(
  LOPO_summary,
  file.path(
    output_directory,
    "Leave_One_Participant_Out_Summary.csv"
  )
)

saveRDS(
  three_stage_summary,
  file.path(
    output_directory,
    "Three_Stage_Robustness_Summary.rds"
  )
)

saveRDS(
  LOPO_results,
  file.path(
    output_directory,
    "Leave_One_Participant_Out_Results.rds"
  )
)

saveRDS(
  LOPO_summary,
  file.path(
    output_directory,
    "Leave_One_Participant_Out_Summary.rds"
  )
)

expected_files <- c(
  "Three_Stage_Main_Effect_Coefficients.csv",
  "Three_Stage_H4b_Like_Interactions.csv",
  "Three_Stage_Robustness_Summary.csv",
  "Leave_One_Participant_Out_Results.csv",
  "Leave_One_Participant_Out_Summary.csv"
)

output_check <- tibble(
  file = expected_files,
  exists = file.exists(
    file.path(
      output_directory,
      expected_files
    )
  )
)

cat("\n\n========================================\n")
cat("FINAL ROBUSTNESS OUTPUT CHECK\n")
cat("========================================\n")
safe_print(output_check)

cat("\n\n========================================\n")
cat("SCRIPT 14 COMPLETE\n")
cat("========================================\n")

cat("\nRobustness checks completed:\n")
cat("- Alternative Early / Middle / Late session coding\n")
cat("- H1-H3 three-stage main-effect models\n")
cat("- H4b liking three-stage moderation model\n")
cat("- Leave-one-participant-out H1\n")
cat("- Leave-one-participant-out H2\n")
cat("- Leave-one-participant-out H3\n")
cat("- Leave-one-participant-out H4b liking\n")

cat("\nResults saved to:\n")
cat(output_directory, "\n")
