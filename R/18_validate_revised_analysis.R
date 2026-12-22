library(tidyverse)

out_dir <- "output/models/revised"
read_result <- function(file) read_csv(file.path(out_dir, file), show_col_types = FALSE)
main <- read_result("main_inference.csv")
omnibus <- read_result("main_omnibus_tests.csv")
mod <- read_result("moderation_omnibus.csv")
meta <- read_result("metadata_summary.csv")
conditional <- read_result("conditional_logit_comparison.csv")
loo <- read_result("loo_joint_summary.csv")
broad <- read_result("alternative_bins_summary.csv")
combined <- read_result("combined_moderation_summary.csv")

main_models <- main %>% distinct(outcome, model, observations, participants, sessions, converged)
conditional_models <- conditional %>% distinct(outcome, observations, finite_coefficients)
combined_models <- combined %>% distinct(outcome, observations, same_sample, converged)
checks <- tibble(
  check = c("main models", "main joint tests", "moderation models",
            "metadata models", "conditional models", "participant omissions",
            "alternative bins", "combined moderation"),
  expected = c(24, 24, 12, 12, 3, 90, 9, 3),
  completed = c(sum(main_models$converged),
                sum(is.finite(omnibus$p_value)),
                sum(mod$converged), sum(meta$converged),
                sum(conditional_models$finite_coefficients),
                sum(loo$converged_runs), sum(broad$converged),
                sum(combined_models$converged)))
checks <- checks %>% mutate(passed = expected == completed)
print(checks, n = Inf)

# check the saved samples against the main model
base <- main_models %>% filter(model == "M6") %>%
  select(outcome, main_n = observations, main_users = participants, main_sessions = sessions)
sample_check <- bind_rows(
  mod %>% filter(specification == "session") %>% mutate(analysis = paste0("moderation_", moderator)),
  broad %>% mutate(analysis = paste0("broad_", specification)),
  combined %>% mutate(analysis = paste0("combined_", moderator))
) %>% left_join(base, by = "outcome") %>%
  transmute(outcome, analysis, observations, participants, sessions,
            passed = observations == main_n & participants == main_users & sessions == main_sessions)
print(sample_check, n = Inf)

# descriptive checks from the reconstructed viewing history
watch <- readRDS("data/processed/watch_sessions.rds")
sessions <- watch %>% count(participant_id, session_id, name = "videos")
videos <- watch %>% count(video_id, name = "views")
session_summary <- sessions %>% summarise(
  sessions = n(), mean_length = mean(videos), median_length = median(videos),
  singleton_sessions = sum(videos == 1), sessions_over_80 = sum(videos > 80))
video_summary <- videos %>% summarise(
  unique_videos = n(), repeated_videos = sum(views > 1),
  single_view_videos = sum(views == 1),
  observations_repeated_videos = sum(views[views > 1]))
print(session_summary, width = Inf)
print(video_summary, width = Inf)

# compare stored moderator definitions with the reconstructed history
stored <- watch %>% distinct(participant_id, usage_frequency, usage_intensity)
stopifnot(!anyDuplicated(stored$participant_id))
recalculated <- watch %>% group_by(participant_id) %>%
  summarise(frequency = n_distinct(session_id) / n_distinct(date),
            intensity = n() / n_distinct(session_id), .groups = "drop")
moderator_check <- stored %>% left_join(recalculated, by = "participant_id") %>%
  summarise(participants = n(),
    max_frequency_difference = max(abs(usage_frequency - frequency)),
    max_intensity_difference = max(abs(usage_intensity - intensity)))
print(moderator_check, width = Inf)

write_csv(checks, file.path(out_dir, "validation_checks.csv"))
write_csv(sample_check, file.path(out_dir, "validation_samples.csv"))
write_csv(session_summary, file.path(out_dir, "session_diagnostics.csv"))
write_csv(video_summary, file.path(out_dir, "video_diagnostics.csv"))
write_csv(moderator_check, file.path(out_dir, "moderator_validation.csv"))
stopifnot(all(checks$passed), all(sample_check$passed),
          all(broad$same_sample), all(combined$same_sample),
          moderator_check$max_frequency_difference < 1e-8,
          moderator_check$max_intensity_difference < 1e-8)
