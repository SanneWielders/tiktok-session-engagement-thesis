# 16_appendix_B_tables.R
# ============================================================
# APPENDIX B: SUPPLEMENTARY REGRESSION RESULTS
#
# Formats existing final model outputs into thesis-ready tables:
# B1 Main effects of session progression
# B2 Usage-frequency moderation
# B3 Usage-intensity moderation
# B4 Omnibus Wald tests
# B5 Comparison across model specifications
#
# This script does not re-estimate models.
# ============================================================

library(tidyverse)

output_directory <- "output/appendix_B"
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

position_levels <- c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")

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

extract_position <- function(term) {
  term %>%
    str_remove("^session_position_bin") %>%
    str_remove(":usage_frequency_z$") %>%
    str_remove(":usage_intensity_z$")
}

# ============================================================
# LOAD FINAL PARTICIPANT-CLUSTERED INFERENCE
# ============================================================

coefficient_results <- read_csv(
  "output/final_inference/Final_Clustered_Coefficient_Tests.csv",
  show_col_types = FALSE
)

omnibus_results <- read_csv(
  "output/final_inference/Final_Clustered_Omnibus_Tests.csv",
  show_col_types = FALSE
)

# ============================================================
# TABLE B1: MAIN EFFECTS
# ============================================================

main_effects <- coefficient_results %>%
  filter(hypothesis %in% c("H1", "H2", "H3")) %>%
  mutate(
    session_position = extract_position(term),
    session_position = factor(session_position, levels = position_levels),
    OR = round(odds_ratio, 2),
    CI = format_ci(or_ci_low, or_ci_high),
    p = format_p(p_value)
  ) %>%
  select(outcome, session_position, OR, CI, p)

reference_rows <- tibble(
  outcome = c("Like", "Favorite", "Share"),
  session_position = factor("1-5", levels = position_levels),
  OR = NA_real_,
  CI = "—",
  p = "—"
)

table_B1_long <- bind_rows(
  reference_rows,
  main_effects
) %>%
  arrange(outcome, session_position)

table_B1 <- table_B1_long %>%
  mutate(
    OR_display = if_else(
      as.character(session_position) == "1-5",
      "Reference",
      sprintf("%.2f", OR)
    )
  ) %>%
  select(outcome, session_position, OR_display, CI, p) %>%
  pivot_wider(
    names_from = outcome,
    values_from = c(OR_display, CI, p),
    names_glue = "{outcome}_{.value}"
  ) %>%
  arrange(session_position) %>%
  select(
    session_position,
    Like_OR_display, Like_CI, Like_p,
    Favorite_OR_display, Favorite_CI, Favorite_p,
    Share_OR_display, Share_CI, Share_p
  ) %>%
  rename(
    like_OR = Like_OR_display,
    like_95_CI = Like_CI,
    like_p = Like_p,
    favorite_OR = Favorite_OR_display,
    favorite_95_CI = Favorite_CI,
    favorite_p = Favorite_p,
    share_OR = Share_OR_display,
    share_95_CI = Share_CI,
    share_p = Share_p
  )

# ============================================================
# TABLE B2: USAGE-FREQUENCY MODERATION
# ============================================================

table_B2 <- coefficient_results %>%
  filter(hypothesis == "H4a") %>%
  mutate(
    session_position = extract_position(term),
    session_position = factor(session_position, levels = position_levels),
    OR = sprintf("%.2f", odds_ratio),
    CI = format_ci(or_ci_low, or_ci_high),
    p = format_p(p_value)
  ) %>%
  select(outcome, session_position, OR, CI, p) %>%
  pivot_wider(
    names_from = outcome,
    values_from = c(OR, CI, p),
    names_glue = "{outcome}_{.value}"
  ) %>%
  arrange(session_position) %>%
  select(
    session_position,
    Like_OR, Like_CI, Like_p,
    Favorite_OR, Favorite_CI, Favorite_p,
    Share_OR, Share_CI, Share_p
  ) %>%
  rename(
    like_OR = Like_OR,
    like_95_CI = Like_CI,
    like_p = Like_p,
    favorite_OR = Favorite_OR,
    favorite_95_CI = Favorite_CI,
    favorite_p = Favorite_p,
    share_OR = Share_OR,
    share_95_CI = Share_CI,
    share_p = Share_p
  )

# ============================================================
# TABLE B3: USAGE-INTENSITY MODERATION
# ============================================================

table_B3 <- coefficient_results %>%
  filter(hypothesis == "H4b") %>%
  mutate(
    session_position = extract_position(term),
    session_position = factor(session_position, levels = position_levels),
    OR = sprintf("%.2f", odds_ratio),
    CI = format_ci(or_ci_low, or_ci_high),
    p = format_p(p_value)
  ) %>%
  select(outcome, session_position, OR, CI, p) %>%
  pivot_wider(
    names_from = outcome,
    values_from = c(OR, CI, p),
    names_glue = "{outcome}_{.value}"
  ) %>%
  arrange(session_position) %>%
  select(
    session_position,
    Like_OR, Like_CI, Like_p,
    Favorite_OR, Favorite_CI, Favorite_p,
    Share_OR, Share_CI, Share_p
  ) %>%
  rename(
    like_OR = Like_OR,
    like_95_CI = Like_CI,
    like_p = Like_p,
    favorite_OR = Favorite_OR,
    favorite_95_CI = Favorite_CI,
    favorite_p = Favorite_p,
    share_OR = Share_OR,
    share_95_CI = Share_CI,
    share_p = Share_p
  )

# ============================================================
# TABLE B4: OMNIBUS WALD TESTS
# ============================================================

table_B4 <- omnibus_results %>%
  arrange(hypothesis, outcome) %>%
  transmute(
    hypothesis,
    effect = case_when(
      hypothesis == "H1" ~ "Session progression -> Like",
      hypothesis == "H2" ~ "Session progression -> Favorite",
      hypothesis == "H3" ~ "Session progression -> Share",
      hypothesis == "H4a" ~ paste0(
        "Session position x Usage frequency -> ",
        outcome
      ),
      hypothesis == "H4b" ~ paste0(
        "Session position x Usage intensity -> ",
        outcome
      ),
      TRUE ~ model_name
    ),
    wald_statistic = round(wald_statistic, 2),
    df1,
    df2,
    p = format_p(p_value),
    observations = n_observations,
    participant_clusters = n_clusters
  )

# ============================================================
# TABLE B5: MODEL-SPECIFICATION COMPARISON
# ============================================================

main_model_effects <- read_csv(
  "output/models/main_model_position_effects.csv",
  show_col_types = FALSE
)

table_B5 <- main_model_effects %>%
  mutate(
    session_position = term %>%
      str_remove("^session_position_bin"),
    session_position = factor(session_position, levels = position_levels),
    specification = recode(
      specification,
      "Full sample" = "Full-sample OR",
      "Metadata-complete base" = "Metadata-complete base OR",
      "Metadata-adjusted" = "Metadata-adjusted OR"
    ),
    OR = round(estimate, 2)
  ) %>%
  select(outcome, session_position, specification, OR) %>%
  pivot_wider(
    names_from = specification,
    values_from = OR
  ) %>%
  arrange(
    factor(outcome, levels = c("Like", "Favorite", "Share")),
    session_position
  ) %>%
  rename(
    full_sample_OR = `Full-sample OR`,
    metadata_complete_base_OR = `Metadata-complete base OR`,
    metadata_adjusted_OR = `Metadata-adjusted OR`
  )

# ============================================================
# SAVE TABLES
# ============================================================

write_csv(table_B1, file.path(output_directory, "table_B1_main_effects.csv"))
write_csv(table_B2, file.path(output_directory, "table_B2_frequency_moderation.csv"))
write_csv(table_B3, file.path(output_directory, "table_B3_intensity_moderation.csv"))
write_csv(table_B4, file.path(output_directory, "table_B4_omnibus_tests.csv"))
write_csv(table_B5, file.path(output_directory, "table_B5_model_comparison.csv"))

cat("\n========================================\n")
cat("APPENDIX B TABLES COMPLETE\n")
cat("========================================\n")
cat("Saved to:", output_directory, "\n")
