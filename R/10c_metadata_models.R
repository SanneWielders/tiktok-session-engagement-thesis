library(tidyverse)
library(fixest)

out_dir <- "output/models/revised"
model_dir <- "data/processed/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
keys <- c("participant_id", "session_id", "session_position", "timestamp", "video_id")
session_info <- readRDS("data/processed/watch_sessions.rds") %>%
  select(all_of(keys), day_of_week, hour_of_day)
stopifnot(!anyDuplicated(session_info[keys]))
metadata <- readRDS("data/processed/tiktok_metadata_controls.rds") %>%
  select(video_id, video_duration, video_popularity) %>%
  mutate(video_id = as.character(video_id))
stopifnot(!anyDuplicated(metadata$video_id))
small_sample <- ssc(K.adj = TRUE, K.fixef = "nonnested",
                    G.adj = TRUE, G.df = "min", t.df = "min")

fit_metadata <- function(name, outcome) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds"))
  stopifnot(!anyDuplicated(d[keys]),
            nrow(anti_join(d, session_info, by = keys)) == 0)
  n <- nrow(d)
  d <- d %>%
    select(-any_of(c("video_duration", "video_popularity"))) %>%
    left_join(session_info, by = keys) %>%
    mutate(video_id = as.character(video_id),
           session_position_bin = factor(as.character(session_position_bin),
             levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+"))) %>%
    left_join(metadata, by = "video_id")
  stopifnot(nrow(d) == n)
  # keep the original position bins, even when metadata is missing
  d <- d %>% filter(is.finite(video_duration), video_duration > 0,
                    is.finite(video_popularity), video_popularity >= 0) %>%
    mutate(log_video_duration = log1p(video_duration))
  stopifnot(nrow(d) > 0, !anyNA(d[c(outcome, "session_position_bin",
    "participant_id", "session_id", "day_of_week", "hour_of_day")]))
  position <- paste0(outcome, " ~ i(session_position_bin, ref = '1-5')")
  controls <- " + log_video_duration + video_popularity"
  specs <- c(M10 = paste0(position, " | participant_id + day_of_week + hour_of_day"),
             M11 = paste0(position, controls, " | participant_id + day_of_week + hour_of_day"),
             M12 = paste0(position, " | session_id"),
             M13 = paste0(position, controls, " | session_id"))
  models <- imap(specs, function(f, id) {
    message(name, ": ", id)
    m <- feglm(as.formula(f), data = d, family = binomial(),
               vcov = ~participant_id, ssc = small_sample)
    saveRDS(m, file.path(model_dir, paste0(name, "_", id, ".rds")))
    m
  })
  stopifnot(identical(fixest::obs(models$M10), fixest::obs(models$M11)),
            identical(fixest::obs(models$M12), fixest::obs(models$M13)))
  imap_dfr(models, function(m, id) {
    used <- d[fixest::obs(m), , drop = FALSE]
    G <- n_distinct(used$participant_id)
    b <- coef(m)
    se <- coeftable(m)[names(b), 2]
    terms <- grep("^session_position_bin::", names(b), value = TRUE)
    q <- length(terms)
    V <- vcov(m)[terms, terms, drop = FALSE]
    rank <- qr(V)$rank
    valid <- q > 0 && rank == q && G > q &&
      all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0)
    F_stat <- if (valid) as.numeric(crossprod(b[terms], solve(V, b[terms]))) / q else NA_real_
    event_count <- sum(used[[outcome]])
    tibble(outcome = name, model = id, term = names(b),
           estimate = unname(b), se = unname(se),
           p_adjusted = 2 * pt(-abs(b / se), G - 1),
           odds_ratio = exp(b),
           or_lower = exp(b - qt(.975, G - 1) * se),
           or_upper = exp(b + qt(.975, G - 1) * se),
           full_observations = n, metadata_observations = nrow(d),
           observations = nobs(m), participants = G,
           sessions = n_distinct(used$session_id),
           events = event_count,
           converged = isTRUE(m$convStatus), covariance_rank = rank,
           condition_number = kappa(V, exact = TRUE),
           joint_F = F_stat, joint_p = pf(F_stat, q, G - 1, lower.tail = FALSE))
  })
}
metadata_results <- bind_rows(fit_metadata("like", "liked"),
                              fit_metadata("favorite", "favorited"),
                              fit_metadata("share", "shared"))
write_csv(metadata_results, file.path(out_dir, "metadata_inference.csv"))
metadata_summary <- metadata_results %>%
  distinct(outcome, model, full_observations, metadata_observations,
           observations, participants, sessions, events, converged,
           covariance_rank, condition_number, joint_F, joint_p)
write_csv(metadata_summary, file.path(out_dir, "metadata_summary.csv"))
print(metadata_summary, n = Inf, width = Inf)
print(metadata_results %>% select(outcome, model, term, odds_ratio, p_adjusted),
      n = Inf, width = Inf)
