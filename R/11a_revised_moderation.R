library(tidyverse)
library(fixest)

out_dir <- "output/models/revised"
model_dir <- "data/processed/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

keys <- c("participant_id", "session_id", "session_position", "timestamp", "video_id")
watch <- readRDS("data/processed/watch_sessions.rds")
moderators <- watch %>%
  distinct(participant_id, usage_frequency, usage_intensity)
stopifnot(!anyDuplicated(moderators$participant_id),
          !anyNA(moderators),
          sd(moderators$usage_frequency) > 0,
          sd(moderators$usage_intensity) > 0)
# standardize across people, not across views
moderators <- moderators %>%
  mutate(frequency_z = as.numeric(scale(usage_frequency)),
         intensity_z = as.numeric(scale(usage_intensity)))
session_info <- watch %>%
  select(all_of(keys), day_of_week, hour_of_day)
stopifnot(!anyDuplicated(session_info[keys]))
rm(watch)

small_sample <- ssc(K.adj = TRUE, K.fixef = "nonnested",
                    G.adj = TRUE, G.df = "min", t.df = "min")

fit_moderation <- function(name, outcome) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds"))
  n <- nrow(d)
  stopifnot(!anyDuplicated(d[keys]),
            nrow(anti_join(d, session_info, by = keys)) == 0)
  d <- d %>%
    left_join(session_info, by = keys) %>%
    left_join(moderators, by = "participant_id") %>%
    mutate(session_position_bin = factor(as.character(session_position_bin),
      levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")))
  stopifnot(nrow(d) == n, !anyNA(d[c(outcome, "session_position_bin",
    "frequency_z", "intensity_z", "day_of_week", "hour_of_day")]))
  crossing(moderator = c("frequency_z", "intensity_z"),
           specification = c("participant", "session")) %>%
    pmap_dfr(function(moderator, specification) {
      message(name, ": ", moderator, " / ", specification)
      fe <- if (specification == "participant")
        "participant_id + day_of_week + hour_of_day" else "session_id"
      # moderator levels are absorbed by the fixed effects
      f <- as.formula(paste0(outcome,
        " ~ i(session_position_bin, ref = '1-5') + i(session_position_bin, ",
        moderator, ", ref = '1-5') | ", fe))
      m <- feglm(f, data = d, family = binomial(),
                 vcov = ~participant_id, ssc = small_sample)
      saveRDS(m, file.path(model_dir, paste(name, moderator, specification, "rds", sep = ".")))
      used <- d[fixest::obs(m), , drop = FALSE]
      G <- n_distinct(used$participant_id)
      ct <- coeftable(m)
      b <- coef(m)
      se <- ct[names(b), 2]
      terms <- names(b)[grepl(paste0(":", moderator, "$"), names(b))]
      q <- length(terms)
      F_stat <- NA_real_
      rank <- NA_integer_
      condition <- NA_real_
      if (q > 0) {
        V <- vcov(m)[terms, terms, drop = FALSE]
        rank <- qr(V)$rank
        condition <- kappa(V, exact = TRUE)
        if (rank == q && G > q &&
            all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0)) {
          F_stat <- as.numeric(crossprod(b[terms], solve(V, b[terms]))) / q
        }
      }
      tibble(outcome = name, moderator = moderator, specification = specification,
             term = names(b), estimate = unname(b), se = unname(se),
             p_adjusted = 2 * pt(-abs(b / se), G - 1),
             lower = b - qt(.975, G - 1) * se,
             upper = b + qt(.975, G - 1) * se,
             odds_ratio = exp(b), observations = nobs(m),
             participants = G, sessions = n_distinct(used$session_id),
             converged = isTRUE(m$convStatus), interaction_terms = q,
             covariance_rank = rank, condition_number = condition,
             joint_F = F_stat, joint_p = if (q > 0) pf(F_stat, q, G - 1,
               lower.tail = FALSE) else NA_real_)
    })
}

moderation_results <- bind_rows(
  fit_moderation("like", "liked"),
  fit_moderation("favorite", "favorited"),
  fit_moderation("share", "shared"))
write_csv(moderation_results, file.path(out_dir, "moderation_inference.csv"))
moderation_summary <- moderation_results %>%
  distinct(outcome, moderator, specification, observations, participants,
           sessions, converged, interaction_terms, covariance_rank,
           condition_number, joint_F, joint_p)
write_csv(moderation_summary, file.path(out_dir, "moderation_omnibus.csv"))
print(moderation_summary, n = Inf, width = Inf)
