# 17_appendix_C_tables.R
# ============================================================
# APPENDIX C: ROBUSTNESS AND SENSITIVITY ANALYSES
#
# Formats existing Script 14 outputs into thesis-ready tables:
# C1 Main effects using broader session stages
# C2 Omnibus tests using broader session stages
# C3 Leave-one-participant-out sensitivity summary
#
# IMPORTANT:
# Script 14 stores ci_low and ci_high on the log-odds scale.
# This script exponentiates those bounds before reporting CIs.
# No models are re-estimated here.
# ============================================================

library(tidyverse)

output_directory <- "output/appendix_C"
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

format_p <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "< .001",
    TRUE ~ sprintf("%.3f", p) %>%
      str_replace("^0", "")
  )
}

format_ci <- function(low, high) {
  paste0(
    "[",
    sprintf("%.2f", low),
    ", ",
    sprintf("%.2f", high),
    "]"
  )
}

# ============================================================
# LOAD SCRIPT 14 OUTPUTS
# ============================================================

three_stage_coefficients <- read_csv(
  "output/robustness_checks/Three_Stage_Main_Effect_Coefficients.csv",
  show_col_types = FALSE
)

three_stage_summary <- read_csv(
  "output/robustness_checks/Three_Stage_Robustness_Summary.csv",
  show_col_types = FALSE
)

lopo_summary <- read_csv(
  "output/robustness_checks/Leave_One_Participant_Out_Summary.csv",
  show_col_types = FALSE
)

# ============================================================
# TABLE C1: BROADER SESSION-STAGE MAIN EFFECTS
# ============================================================

stage_rows <- three_stage_coefficients %>%
  filter(hypothesis %in% c("H1", "H2", "H3")) %>%
  mutate(
    session_stage = case_when(
      term == "session_stageMiddle" ~ "Middle",
      term == "session_stageLate" ~ "Late",
      TRUE ~ term
    ),
    OR = round(odds_ratio, 2),
    # Correct CI conversion: Script 14 ci_low/ci_high are log-odds.
    OR_ci_low = exp(ci_low),
    OR_ci_high = exp(ci_high),
    CI = format_ci(OR_ci_low, OR_ci_high),
    p = format_p(p_value)
  ) %>%
  select(
    hypothesis,
    outcome,
    session_stage,
    OR,
    CI,
    p
  )

reference_rows <- tribble(
  ~hypothesis, ~outcome, ~session_stage, ~OR, ~CI, ~p,
  "H1", "Like", "Early", NA_real_, "—", "—",
  "H2", "Favorite", "Early", NA_real_, "—", "—",
  "H3", "Share", "Early", NA_real_, "—", "—"
)

table_C1 <- bind_rows(
  reference_rows,
  stage_rows
) %>%
  mutate(
    session_stage = factor(
      session_stage,
      levels = c("Early", "Middle", "Late")
    ),
    OR_display = if_else(
      session_stage == "Early",
      "Reference",
      sprintf("%.2f", OR)
    )
  ) %>%
  arrange(
    factor(hypothesis, levels = c("H1", "H2", "H3")),
    session_stage
  ) %>%
  select(
    outcome,
    session_stage,
    OR = OR_display,
    `95% CI` = CI,
    p
  )

# ============================================================
# TABLE C2: BROADER SESSION-STAGE OMNIBUS TESTS
# ============================================================

table_C2 <- three_stage_summary %>%
  filter(hypothesis %in% c("H1", "H2", "H3")) %>%
  arrange(factor(hypothesis, levels = c("H1", "H2", "H3"))) %>%
  transmute(
    hypothesis,
    outcome,
    wald_statistic = round(wald_statistic, 2),
    df1,
    df2,
    p = format_p(p_value),
    observations = n_observations,
    participant_clusters = n_clusters
  )

# ============================================================
# TABLE C3: LEAVE-ONE-PARTICIPANT-OUT SENSITIVITY
# ============================================================

table_C3 <- lopo_summary %>%
  filter(hypothesis %in% c("H1", "H2", "H3")) %>%
  arrange(factor(hypothesis, levels = c("H1", "H2", "H3"))) %>%
  transmute(
    hypothesis,
    outcome,
    focal_effect = "Positions 81+",
    number_of_models = n_leave_one_out_models,
    OR_range = paste0(
      "[",
      sprintf("%.2f", minimum_odds_ratio),
      ", ",
      sprintf("%.2f", maximum_odds_ratio),
      "]"
    ),
    proportion_p_below_05 = paste0(
      sprintf("%.1f", 100 * proportion_p_below_05),
      "%"
    ),
    direction_consistent = if_else(
      direction_consistent,
      "Yes",
      "No"
    )
  )

# ============================================================
# VALIDATION AGAINST FINAL THESIS VALUES
# ============================================================

stopifnot(
  table_C1 %>%
    filter(outcome == "Like", session_stage == "Middle") %>%
    pull(OR) == "0.78",
  table_C1 %>%
    filter(outcome == "Like", session_stage == "Late") %>%
    pull(OR) == "0.62",
  table_C1 %>%
    filter(outcome == "Favorite", session_stage == "Middle") %>%
    pull(OR) == "0.91",
  table_C1 %>%
    filter(outcome == "Favorite", session_stage == "Late") %>%
    pull(OR) == "0.88",
  table_C1 %>%
    filter(outcome == "Share", session_stage == "Middle") %>%
    pull(OR) == "0.95",
  table_C1 %>%
    filter(outcome == "Share", session_stage == "Late") %>%
    pull(OR) == "0.73"
)

# ============================================================
# SAVE TABLES
# ============================================================

write_csv(table_C1, file.path(output_directory, "table_C1.csv"))
write_csv(table_C2, file.path(output_directory, "table_C2.csv"))
write_csv(table_C3, file.path(output_directory, "table_C3.csv"))

cat("\n========================================\n")
cat("APPENDIX C TABLES COMPLETE\n")
cat("========================================\n")
cat("Saved to:", output_directory, "\n")
