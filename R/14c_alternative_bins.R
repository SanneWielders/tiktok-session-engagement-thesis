library(tidyverse)
library(fixest)

out_dir <- "output/models/revised"
model_dir <- "data/processed/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

moderators <- readRDS("data/processed/watch_sessions.rds") %>%
  distinct(participant_id, usage_frequency, usage_intensity) %>%
  mutate(frequency_z = as.numeric(scale(usage_frequency)),
         intensity_z = as.numeric(scale(usage_intensity)))
stopifnot(!anyDuplicated(moderators$participant_id), !anyNA(moderators))

small_sample <- ssc(K.adj = TRUE, K.fixef = "nonnested",
                    G.adj = TRUE, G.df = "min", t.df = "min")

fit_alternative <- function(name, outcome_var) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds")) %>%
    left_join(moderators, by = "participant_id") %>%
    mutate(position_group = factor(case_when(
      session_position >= 1 & session_position <= 10 ~ "early",
      session_position <= 40 & session_position > 10 ~ "middle",
      session_position > 40 ~ "late"),
      levels = c("early", "middle", "late")))
  stopifnot(!anyNA(d[c(outcome_var, "participant_id", "session_id",
                       "position_group", "frequency_z", "intensity_z")]))

  base <- readRDS(file.path(model_dir, paste0(name, "_M6.rds")))
  original_obs <- fixest::obs(base)
  rm(base)
  map_dfr(c("main", "frequency_z", "intensity_z"), function(spec) {
    message(name, ": ", spec)
    rhs <- "i(position_group, ref = 'early')"
    if (spec != "main")
      rhs <- paste0(rhs, " + i(position_group, ", spec, ", ref = 'early')")
    f <- as.formula(paste0(outcome_var, " ~ ", rhs, " | session_id"))
    m <- feglm(f, data = d, family = binomial(),
               vcov = ~participant_id, ssc = small_sample)
    used_obs <- fixest::obs(m)
    used <- d[used_obs, , drop = FALSE]
    same_sample <- identical(as.integer(used_obs), as.integer(original_obs))
    G <- n_distinct(used$participant_id)
    b <- coef(m)
    se <- coeftable(m)[names(b), 2]
    tested <- if (spec == "main") names(b) else
      grep(paste0(":", spec, "$"), names(b), value = TRUE)
    q <- length(tested)
    joint_F <- NA_real_
    rank <- NA_integer_
    condition <- NA_real_
    if (q > 0) {
      V <- vcov(m)[tested, tested, drop = FALSE]
      rank <- qr(V)$rank
      condition <- kappa(V, exact = TRUE)
      if (q == 2 && rank == q && G > q &&
          all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0))
        joint_F <- as.numeric(crossprod(b[tested], solve(V, b[tested]))) / q
    }
    event_count <- sum(used[[outcome_var]])
    saveRDS(m, file.path(model_dir, paste0(name, "_broad_", spec, ".rds")))
    tibble(outcome = name, specification = spec, term = names(b),
           estimate = unname(b), se = unname(se),
           odds_ratio = exp(b), p_adjusted = 2 * pt(-abs(b / se), G - 1),
           or_lower = exp(b - qt(.975, G - 1) * se),
           or_upper = exp(b + qt(.975, G - 1) * se),
           observations = nobs(m), participants = G,
           sessions = n_distinct(used$session_id), events = event_count,
           same_sample = same_sample, converged = isTRUE(m$convStatus),
           tested_terms = q, covariance_rank = rank,
           condition_number = condition, joint_F = joint_F,
           joint_p = if (q > 0) pf(joint_F, q, G - 1, lower.tail = FALSE) else NA_real_)
  })
}

alternative_results <- bind_rows(fit_alternative("like", "liked"),
                                 fit_alternative("favorite", "favorited"),
                                 fit_alternative("share", "shared"))
write_csv(alternative_results, file.path(out_dir, "alternative_bins_inference.csv"))
alternative_summary <- alternative_results %>%
  distinct(outcome, specification, observations, participants, sessions,
           events, same_sample, converged, tested_terms, covariance_rank,
           condition_number, joint_F, joint_p)
write_csv(alternative_summary, file.path(out_dir, "alternative_bins_summary.csv"))
print(alternative_summary, n = Inf, width = Inf)
print(alternative_results %>%
        filter(specification == "main" | str_detect(term, ":(frequency_z|intensity_z)$")) %>%
        select(outcome, specification, term, estimate, odds_ratio, p_adjusted),
      n = Inf, width = Inf)
