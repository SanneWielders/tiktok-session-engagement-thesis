library(tidyverse)
library(fixest)

out_dir <- "output/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
moderators <- readRDS("data/processed/watch_sessions.rds") %>%
  distinct(participant_id, usage_frequency, usage_intensity) %>%
  mutate(frequency_z = as.numeric(scale(usage_frequency)),
         intensity_z = as.numeric(scale(usage_intensity)))
stopifnot(!anyDuplicated(moderators$participant_id), !anyNA(moderators))
main_ref <- read_csv(file.path(out_dir, "main_inference.csv"), show_col_types = FALSE) %>%
  filter(model == "M6") %>%
  transmute(outcome, specification = "main", term, full_estimate = estimate)
mod_ref <- read_csv(file.path(out_dir, "moderation_inference.csv"), show_col_types = FALSE) %>%
  filter(specification == "session") %>%
  transmute(outcome, specification = moderator, term, full_estimate = estimate)
reference <- bind_rows(main_ref, mod_ref)
small_sample <- ssc(K.adj = TRUE, K.fixef = "nonnested",
                    G.adj = TRUE, G.df = "min", t.df = "min")

fit_loo <- function(name, outcome_var) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds")) %>%
    left_join(moderators, by = "participant_id") %>%
    mutate(session_position_bin = factor(as.character(session_position_bin),
      levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")))
  stopifnot(!anyNA(d[c(outcome_var, "session_id", "participant_id",
                         "session_position_bin", "frequency_z", "intensity_z")]))
  ids <- unique(d$participant_id)
  # keep moderator scaling fixed to make coefficients comparable
  rows <- map_dfr(seq_along(ids), function(i) {
    sub <- d[d$participant_id != ids[i], , drop = FALSE]
    map_dfr(c("main", "frequency_z", "intensity_z"), function(spec) {
      message(name, ": omit ", i, "/", length(ids), " / ", spec)
      rhs <- "i(session_position_bin, ref = '1-5')"
      if (spec != "main")
        rhs <- paste0(rhs, " + i(session_position_bin, ", spec, ", ref = '1-5')")
      f <- as.formula(paste0(outcome_var, " ~ ", rhs, " | session_id"))
      expected <- reference %>% filter(outcome == name, specification == spec)
      tryCatch({
        m <- feglm(f, data = sub, family = binomial(), vcov = ~participant_id,
                   ssc = small_sample, notes = FALSE)
        b <- coef(m)
        used <- sub[fixest::obs(m), , drop = FALSE]
        G <- n_distinct(used$participant_id)
        se <- coeftable(m)[names(b), 2]
        tested <- if (spec == "main") names(b) else
          grep(paste0(":", spec, "$"), names(b), value = TRUE)
        q <- length(tested)
        F_stat <- NA_real_
        rank <- NA_integer_
        condition <- NA_real_
        if (q > 0) {
          V <- vcov(m)[tested, tested, drop = FALSE]
          rank <- qr(V)$rank
          condition <- kappa(V, exact = TRUE)
          if (q == 5 && rank == q && G > q &&
              all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0))
            F_stat <- as.numeric(crossprod(b[tested], solve(V, b[tested]))) / q
        }
        expected %>% left_join(tibble(term = names(b), estimate = unname(b),
                   se = unname(se), p_adjusted = 2 * pt(-abs(b / se), G - 1)),
                   by = "term") %>%
          mutate(omission = i, observations = nobs(m), participants = G,
                 converged = isTRUE(m$convStatus), covariance_rank = rank,
                 condition_number = condition,
                 joint_p = if (q > 0) pf(F_stat, q, G - 1, lower.tail = FALSE) else NA_real_,
                 error = NA_character_)
      }, error = function(e) {
        expected %>% mutate(omission = i, estimate = NA_real_, se = NA_real_,
          p_adjusted = NA_real_, observations = NA_integer_, participants = NA_integer_,
          converged = FALSE, covariance_rank = NA_integer_, condition_number = NA_real_,
          joint_p = NA_real_, error = conditionMessage(e))
      })
    })
  })
  write_csv(rows, file.path(out_dir, paste0(name, "_loo.csv")))
  rows
}
# reuse saved estimates when only the summary needs to be regenerated
if (isTRUE(getOption("thesis.loo.reuse", FALSE))) {
  loo_results <- read_csv(file.path(out_dir, "loo_inference.csv"),
                          show_col_types = FALSE,
                          col_types = cols(error = col_character()))
  stopifnot(nrow(distinct(loo_results, outcome, specification, omission)) == 90)
} else {
  loo_results <- bind_rows(fit_loo("like", "liked"),
                           fit_loo("favorite", "favorited"),
                           fit_loo("share", "shared"))
  write_csv(loo_results, file.path(out_dir, "loo_inference.csv"))
}
# show stability of point estimates across omissions
safe_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
safe_max <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
loo_summary <- loo_results %>%
  filter(specification == "main" | str_detect(term, ":(frequency_z|intensity_z)$")) %>%
  group_by(outcome, specification, term) %>%
  summarise(full_estimate = first(full_estimate), runs = n(),
            valid_runs = sum(converged & is.finite(estimate)),
            min_estimate = safe_min(if_else(converged, estimate, NA_real_)),
            max_estimate = safe_max(if_else(converged, estimate, NA_real_)),
            sign_changes = sum(converged & sign(estimate) != sign(full_estimate), na.rm = TRUE),
            .groups = "drop")
loo_joint <- loo_results %>%
  distinct(outcome, specification, omission, converged, joint_p, error) %>%
  group_by(outcome, specification) %>%
  summarise(runs = n(), converged_runs = sum(converged),
            valid_tests = sum(converged & is.finite(joint_p)),
            significant_tests = sum(converged & joint_p < .05, na.rm = TRUE),
            min_p = safe_min(if_else(converged, joint_p, NA_real_)),
            max_p = safe_max(if_else(converged, joint_p, NA_real_)),
            .groups = "drop")
write_csv(loo_summary, file.path(out_dir, "loo_summary.csv"))
write_csv(loo_joint, file.path(out_dir, "loo_joint_summary.csv"))
print(loo_summary, n = Inf, width = Inf)
print(loo_joint, n = Inf, width = Inf)
print(loo_results %>% filter(!is.na(error)) %>%
        distinct(outcome, specification, omission, error), n = Inf, width = Inf)
