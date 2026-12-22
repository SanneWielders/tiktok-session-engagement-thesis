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

fit_combined <- function(name, outcome_var) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds")) %>%
    left_join(moderators, by = "participant_id") %>%
    mutate(session_position_bin = factor(as.character(session_position_bin),
      levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")))
  stopifnot(!anyNA(d[c(outcome_var, "participant_id", "session_id",
                       "session_position_bin", "frequency_z", "intensity_z")]))
  message(name, ": combined moderation")
  f <- as.formula(paste0(outcome_var,
    " ~ i(session_position_bin, ref = '1-5')",
    " + i(session_position_bin, frequency_z, ref = '1-5')",
    " + i(session_position_bin, intensity_z, ref = '1-5') | session_id"))
  m <- feglm(f, data = d, family = binomial(),
             vcov = ~participant_id, ssc = small_sample)
  saveRDS(m, file.path(model_dir, paste0(name, "_combined_moderation.rds")))
  used_obs <- fixest::obs(m)
  base <- readRDS(file.path(model_dir, paste0(name, "_M6.rds")))
  same_sample <- identical(as.integer(used_obs), as.integer(fixest::obs(base)))
  rm(base)
  used <- d[used_obs, , drop = FALSE]
  G <- n_distinct(used$participant_id)
  correlation <- moderators %>% filter(participant_id %in% used$participant_id) %>%
    summarise(r = cor(frequency_z, intensity_z)) %>% pull(r)
  b <- coef(m)
  se <- coeftable(m)[names(b), 2]
  coefficients <- tibble(outcome = name, term = names(b),
    estimate = unname(b), se = unname(se),
    p_adjusted = 2 * pt(-abs(b / se), G - 1),
    odds_ratio = exp(b),
    or_lower = exp(b - qt(.975, G - 1) * se),
    or_upper = exp(b + qt(.975, G - 1) * se))
  tests <- map_dfr(c("frequency_z", "intensity_z"), function(spec) {
    terms <- grep(paste0(":", spec, "$"), names(b), value = TRUE)
    q <- length(terms)
    rank <- NA_integer_
    condition <- NA_real_
    F_stat <- NA_real_
    if (q > 0) {
      V <- vcov(m)[terms, terms, drop = FALSE]
      rank <- qr(V)$rank
      condition <- kappa(V, exact = TRUE)
      if (q == 5 && rank == q && G > q &&
          all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0))
        F_stat <- as.numeric(crossprod(b[terms], solve(V, b[terms]))) / q
    }
    tibble(outcome = name, moderator = spec, observations = nobs(m),
      participants = G, sessions = n_distinct(used$session_id),
      same_sample = same_sample, converged = isTRUE(m$convStatus),
      moderator_correlation = correlation, tested_terms = q,
      covariance_rank = rank, condition_number = condition,
      joint_F = F_stat,
      joint_p = if (q > 0) pf(F_stat, q, G - 1, lower.tail = FALSE) else NA_real_)
  })
  list(coefficients = coefficients, tests = tests)
}

combined <- list(fit_combined("like", "liked"),
                 fit_combined("favorite", "favorited"),
                 fit_combined("share", "shared"))
combined_coefficients <- map_dfr(combined, "coefficients")
combined_tests <- map_dfr(combined, "tests")
write_csv(combined_coefficients, file.path(out_dir, "combined_moderation_inference.csv"))
write_csv(combined_tests, file.path(out_dir, "combined_moderation_summary.csv"))
print(combined_tests, n = Inf, width = Inf)
print(combined_coefficients %>% filter(str_detect(term, ":(frequency_z|intensity_z)$")),
      n = Inf, width = Inf)
