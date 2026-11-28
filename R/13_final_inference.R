# 13_final_inference.R
# ============================================================
# FINAL INFERENCE STRATEGY
#
# Re-estimates H1-H4 models with memory-efficient participant
# fixed-effects logistic regression (fixest), participant-
# clustered standard errors, finite-cluster correction, and
# cluster-based t degrees of freedom.
# ============================================================

library(tidyverse)

if (!requireNamespace("fixest", quietly = TRUE)) {
  install.packages("fixest")
}

library(fixest)

output_directory <- "output/final_inference"
model_output_directory <- "data/processed/models/final_inference"

dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
dir.create(model_output_directory, recursive = TRUE, showWarnings = FALSE)

final_ssc <- fixest::ssc(
  K.adj = TRUE,
  K.fixef = "nonnested",
  G.adj = TRUE,
  G.df = "min",
  t.df = "min"
)

model_specs <- tribble(
  ~hypothesis, ~outcome, ~model_name, ~glm_path, ~moderator, ~effect_regex,
  "H1", "Like", "H1_Like",
  "data/processed/models/like_model_full.rds",
  NA_character_, "^session_position_bin",

  "H2", "Favorite", "H2_Favorite",
  "data/processed/models/favorite_model_full.rds",
  NA_character_, "^session_position_bin",

  "H3", "Share", "H3_Share",
  "data/processed/models/share_model_full.rds",
  NA_character_, "^session_position_bin",

  "H4a", "Like", "H4a_Like_Frequency",
  "data/processed/models/like_model_frequency.rds",
  "usage_frequency_z", ":usage_frequency_z$",

  "H4a", "Favorite", "H4a_Favorite_Frequency",
  "data/processed/models/favorite_model_frequency.rds",
  "usage_frequency_z", ":usage_frequency_z$",

  "H4a", "Share", "H4a_Share_Frequency",
  "data/processed/models/share_model_frequency.rds",
  "usage_frequency_z", ":usage_frequency_z$",

  "H4b", "Like", "H4b_Like_Intensity",
  "data/processed/models/like_model_intensity.rds",
  "usage_intensity_z", ":usage_intensity_z$",

  "H4b", "Favorite", "H4b_Favorite_Intensity",
  "data/processed/models/favorite_model_intensity.rds",
  "usage_intensity_z", ":usage_intensity_z$",

  "H4b", "Share", "H4b_Share_Intensity",
  "data/processed/models/share_model_intensity.rds",
  "usage_intensity_z", ":usage_intensity_z$"
)

safe_print <- function(x) {
  print(as.data.frame(x), row.names = FALSE)
}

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

prepare_fixest_data <- function(glm_model, moderator = NA_character_) {
  model_frame <- as_tibble(glm_model$model)
  participant_column <- find_participant_column(model_frame)
  outcome_column <- names(model_frame)[1]

  analysis_data <- model_frame
  analysis_data$participant_id <- factor(analysis_data[[participant_column]])
  analysis_data$y <- analysis_data[[outcome_column]]

  analysis_data$session_position_bin <- factor(
    analysis_data$session_position_bin,
    levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")
  )

  if (!is.na(moderator) && !moderator %in% names(analysis_data)) {
    stop(paste0("Moderator ", moderator, " is missing from the original model frame."))
  }

  analysis_data
}

build_fixest_formula <- function(moderator = NA_character_) {
  if (is.na(moderator)) {
    formula_text <- paste0(
      "y ~ session_position_bin + day_of_week + hour_of_day | participant_id"
    )
  } else {
    formula_text <- paste0(
      "y ~ session_position_bin * ", moderator,
      " + day_of_week + hour_of_day | participant_id"
    )
  }

  as.formula(formula_text)
}

extract_clustered_coefficients <- function(
    fixest_model,
    hypothesis,
    outcome,
    model_name,
    moderator = NA_character_) {

  coefficient_table <- fixest::coeftable(
    fixest_model,
    vcov = ~ participant_id,
    ssc = final_ssc
  )

  coefficient_df <- as.data.frame(coefficient_table) %>%
    rownames_to_column("term")

  names(coefficient_df)[2:5] <- c(
    "estimate", "std_error", "t_value", "p_value"
  )

  confidence_intervals <- confint(
    fixest_model,
    vcov = ~ participant_id,
    ssc = final_ssc,
    level = 0.95
  )

  confidence_df <- as.data.frame(confidence_intervals) %>%
    rownames_to_column("term")

  names(confidence_df)[2:3] <- c("ci_low", "ci_high")

  coefficient_df %>%
    left_join(confidence_df, by = "term") %>%
    mutate(
      odds_ratio = exp(estimate),
      or_ci_low = exp(ci_low),
      or_ci_high = exp(ci_high),
      hypothesis = hypothesis,
      outcome = outcome,
      model_name = model_name,
      moderator = moderator,
      .before = 1
    )
}

extract_hypothesis_terms <- function(
    coefficient_df,
    hypothesis,
    moderator = NA_character_) {

  if (hypothesis %in% c("H1", "H2", "H3")) {
    coefficient_df %>%
      filter(str_detect(term, "^session_position_bin"))
  } else {
    interaction_pattern <- paste0(":", moderator, "$")
    coefficient_df %>%
      filter(str_detect(term, interaction_pattern))
  }
}

extract_wald_test <- function(
    fixest_model,
    hypothesis,
    outcome,
    model_name,
    effect_regex) {

  wald_result <- fixest::wald(
    fixest_model,
    keep = effect_regex,
    print = FALSE,
    vcov = ~ participant_id,
    ssc = final_ssc
  )

  if (length(wald_result) == 1 && is.na(wald_result)) {
    stop(
      paste0(
        "No coefficients found for Wald test in ",
        model_name,
        ". Pattern used: ",
        effect_regex
      )
    )
  }

  tibble(
    hypothesis = hypothesis,
    outcome = outcome,
    model_name = model_name,
    wald_statistic = as.numeric(wald_result["stat"]),
    p_value = as.numeric(wald_result["p"]),
    df1 = as.numeric(wald_result["df1"]),
    df2 = as.numeric(wald_result["df2"])
  )
}

compare_point_estimates <- function(glm_model, fixest_model, model_name) {
  old_coefficients <- coef(glm_model)
  new_coefficients <- coef(fixest_model)

  common_terms <- intersect(
    names(old_coefficients),
    names(new_coefficients)
  )

  tibble(
    model_name = model_name,
    term = common_terms,
    original_glm = as.numeric(old_coefficients[common_terms]),
    fixest = as.numeric(new_coefficients[common_terms])
  ) %>%
    mutate(
      difference = fixest - original_glm,
      absolute_difference = abs(difference)
    )
}

run_final_inference <- function(
    hypothesis,
    outcome,
    model_name,
    glm_path,
    moderator,
    effect_regex) {

  cat("\n\n========================================\n")
  cat("RUNNING:", model_name, "\n")
  cat("========================================\n")

  glm_model <- readRDS(glm_path)
  original_n <- nobs(glm_model)

  analysis_data <- prepare_fixest_data(glm_model, moderator)
  cluster_count <- n_distinct(analysis_data$participant_id)

  cat("Original observations:", format(original_n, big.mark = ","), "\n")
  cat("Participant clusters:", cluster_count, "\n")

  fixest_formula <- build_fixest_formula(moderator)
  cat("Formula:", deparse(fixest_formula), "\n")

  fixest_model <- fixest::feglm(
    fml = fixest_formula,
    data = analysis_data,
    family = binomial(link = "logit"),
    vcov = ~ participant_id,
    ssc = final_ssc,
    notes = FALSE
  )

  fixest_n <- nobs(fixest_model)
  cat("Fixest observations:", format(fixest_n, big.mark = ","), "\n")

  if (fixest_n != original_n) {
    warning(
      paste0(
        model_name,
        ": fixest used ", fixest_n,
        " observations versus ", original_n,
        " in the original glm model."
      )
    )
  }

  coefficient_comparison <- compare_point_estimates(
    glm_model,
    fixest_model,
    model_name
  )

  max_difference <- max(
    coefficient_comparison$absolute_difference,
    na.rm = TRUE
  )

  cat(
    "Maximum absolute coefficient difference:",
    format(max_difference, scientific = TRUE, digits = 4),
    "\n"
  )

  all_coefficients <- extract_clustered_coefficients(
    fixest_model = fixest_model,
    hypothesis = hypothesis,
    outcome = outcome,
    model_name = model_name,
    moderator = moderator
  )

  hypothesis_coefficients <- extract_hypothesis_terms(
    coefficient_df = all_coefficients,
    hypothesis = hypothesis,
    moderator = moderator
  )

  omnibus_result <- extract_wald_test(
    fixest_model = fixest_model,
    hypothesis = hypothesis,
    outcome = outcome,
    model_name = model_name,
    effect_regex = effect_regex
  ) %>%
    mutate(
      n_observations = fixest_n,
      n_clusters = cluster_count
    )

  saveRDS(
    fixest_model,
    file.path(
      model_output_directory,
      paste0(model_name, "_fixest.rds")
    )
  )

  cat("\nHypothesis-relevant coefficients:\n")
  safe_print(
    hypothesis_coefficients %>%
      select(
        hypothesis, outcome, term, estimate, std_error,
        t_value, p_value, odds_ratio, or_ci_low, or_ci_high
      )
  )

  cat("\nOmnibus Wald test:\n")
  safe_print(omnibus_result)

  rm(analysis_data, fixest_model, glm_model)
  invisible(gc())

  list(
    coefficient_results = hypothesis_coefficients,
    omnibus_results = omnibus_result,
    coefficient_comparison = coefficient_comparison
  )
}

# ============================================================
# RUN ALL NINE MODELS
# ============================================================

all_results <- vector("list", nrow(model_specs))

for (i in seq_len(nrow(model_specs))) {
  current_spec <- model_specs[i, ]

  all_results[[i]] <- run_final_inference(
    hypothesis = current_spec$hypothesis,
    outcome = current_spec$outcome,
    model_name = current_spec$model_name,
    glm_path = current_spec$glm_path,
    moderator = current_spec$moderator,
    effect_regex = current_spec$effect_regex
  )
}

final_coefficient_results <- map_dfr(
  all_results,
  "coefficient_results"
)

final_omnibus_results <- map_dfr(
  all_results,
  "omnibus_results"
)

coefficient_validation <- map_dfr(
  all_results,
  "coefficient_comparison"
)

# ============================================================
# SMALL-CLUSTER CORRECTION FOR INDIVIDUAL COEFFICIENTS
# ============================================================
# Recalculate individual coefficient p-values and 95% CIs using
# cluster-based t degrees of freedom: df = number of clusters - 1.

cluster_df_lookup <- final_omnibus_results %>%
  select(
    hypothesis,
    outcome,
    model_name,
    n_clusters
  ) %>%
  distinct() %>%
  mutate(
    cluster_df = n_clusters - 1
  )

final_coefficient_results <- final_coefficient_results %>%
  left_join(
    cluster_df_lookup,
    by = c("hypothesis", "outcome", "model_name")
  ) %>%
  mutate(
    t_value = estimate / std_error,
    p_value = 2 * pt(-abs(t_value), df = cluster_df),
    critical_t = qt(0.975, df = cluster_df),
    ci_low = estimate - critical_t * std_error,
    ci_high = estimate + critical_t * std_error,
    odds_ratio = exp(estimate),
    or_ci_low = exp(ci_low),
    or_ci_high = exp(ci_high)
  )

validation_summary <- coefficient_validation %>%
  group_by(model_name) %>%
  summarise(
    n_common_coefficients = n(),
    max_absolute_difference = max(absolute_difference, na.rm = TRUE),
    mean_absolute_difference = mean(absolute_difference, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n\n========================================\n")
cat("POINT-ESTIMATE VALIDATION\n")
cat("========================================\n")
safe_print(validation_summary)

H1_H3_results <- final_coefficient_results %>%
  filter(hypothesis %in% c("H1", "H2", "H3")) %>%
  select(
    hypothesis, outcome, term, estimate, std_error,
    t_value, p_value, odds_ratio, or_ci_low, or_ci_high
  )

cat("\n\n========================================\n")
cat("FINAL H1-H3 CLUSTERED COEFFICIENT TESTS\n")
cat("========================================\n")
safe_print(H1_H3_results)

H4a_results <- final_coefficient_results %>%
  filter(hypothesis == "H4a") %>%
  select(
    hypothesis, outcome, term, estimate, std_error,
    t_value, p_value, odds_ratio, or_ci_low, or_ci_high
  )

cat("\n\n========================================\n")
cat("FINAL H4A FREQUENCY MODERATION TESTS\n")
cat("========================================\n")
safe_print(H4a_results)

H4b_results <- final_coefficient_results %>%
  filter(hypothesis == "H4b") %>%
  select(
    hypothesis, outcome, term, estimate, std_error,
    t_value, p_value, odds_ratio, or_ci_low, or_ci_high
  )

cat("\n\n========================================\n")
cat("FINAL H4B INTENSITY MODERATION TESTS\n")
cat("========================================\n")
safe_print(H4b_results)

final_omnibus_results <- final_omnibus_results %>%
  mutate(
    significance = case_when(
      p_value < 0.001 ~ "p < .001",
      p_value < 0.01 ~ "p < .01",
      p_value < 0.05 ~ "p < .05",
      p_value < 0.10 ~ "p < .10",
      TRUE ~ "n.s."
    )
  ) %>%
  arrange(hypothesis, outcome)

cat("\n\n========================================\n")
cat("FINAL PARTICIPANT-CLUSTERED OMNIBUS TESTS\n")
cat("========================================\n")
safe_print(final_omnibus_results)

cluster_summary <- final_omnibus_results %>%
  select(
    hypothesis,
    outcome,
    model_name,
    n_observations,
    n_clusters,
    df2
  )

cat("\n\n========================================\n")
cat("INFERENCE SAMPLE / CLUSTER SUMMARY\n")
cat("========================================\n")
safe_print(cluster_summary)

write_csv(
  final_coefficient_results,
  file.path(
    output_directory,
    "Final_Clustered_Coefficient_Tests.csv"
  )
)

write_csv(
  final_omnibus_results,
  file.path(
    output_directory,
    "Final_Clustered_Omnibus_Tests.csv"
  )
)

write_csv(
  coefficient_validation,
  file.path(
    output_directory,
    "Fixest_vs_Original_GLM_Coefficient_Validation.csv"
  )
)

write_csv(
  validation_summary,
  file.path(
    output_directory,
    "Fixest_vs_Original_GLM_Validation_Summary.csv"
  )
)

write_csv(
  cluster_summary,
  file.path(
    output_directory,
    "Inference_Cluster_Summary.csv"
  )
)

saveRDS(
  final_coefficient_results,
  file.path(
    output_directory,
    "Final_Clustered_Coefficient_Tests.rds"
  )
)

saveRDS(
  final_omnibus_results,
  file.path(
    output_directory,
    "Final_Clustered_Omnibus_Tests.rds"
  )
)

saveRDS(
  validation_summary,
  file.path(
    output_directory,
    "Fixest_vs_Original_GLM_Validation_Summary.rds"
  )
)

expected_output_files <- c(
  "Final_Clustered_Coefficient_Tests.csv",
  "Final_Clustered_Omnibus_Tests.csv",
  "Fixest_vs_Original_GLM_Coefficient_Validation.csv",
  "Fixest_vs_Original_GLM_Validation_Summary.csv",
  "Inference_Cluster_Summary.csv"
)

output_check <- tibble(
  file = expected_output_files,
  exists = file.exists(
    file.path(
      output_directory,
      expected_output_files
    )
  )
)

cat("\n\n========================================\n")
cat("FINAL OUTPUT CHECK\n")
cat("========================================\n")
safe_print(output_check)

cat("\n\n========================================\n")
cat("SCRIPT 13 COMPLETE\n")
cat("========================================\n")

cat("\nFinal inference uses:\n")
cat("- Logistic participant fixed-effects models\n")
cat("- Participant-clustered standard errors\n")
cat("- Finite-cluster small-sample correction\n")
cat("- Cluster-based t degrees of freedom\n")
cat("- Participant-clustered Wald tests for omnibus inference\n")

cat("\nResults saved to:\n")
cat(output_directory, "\n")
