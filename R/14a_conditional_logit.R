library(tidyverse)
library(fixest)
library(survival)

out_dir <- "output/models/revised"
model_dir <- "data/processed/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
main <- read_csv(file.path(out_dir, "main_inference.csv"), show_col_types = FALSE)

fit_conditional <- function(name, outcome) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds"))
  base <- readRDS(file.path(model_dir, paste0(name, "_M6.rds")))
  used <- fixest::obs(base)
  stopifnot(length(used) == nobs(base))
  d <- d[used, , drop = FALSE] %>%
    mutate(session_position_bin = factor(as.character(session_position_bin),
      levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")))
  stopifnot(!anyNA(d[c(outcome, "session_id", "session_position_bin")]))
  # use the same observations as the session fixed effects model
  f <- as.formula(paste0(outcome,
    " ~ session_position_bin + strata(session_id)"))
  message(name, ": conditional logit")
  m <- clogit(f, data = d, method = "exact",
              control = coxph.control(iter.max = 50),
              model = FALSE, x = FALSE, y = FALSE)
  saveRDS(m, file.path(model_dir, paste0(name, "_M9.rds")))
  stopifnot(m$n == nrow(d))
  b <- coef(m)
  result <- tibble(outcome = name, model = "M9",
         term = sub("^session_position_bin", "session_position_bin::", names(b)),
         estimate = unname(b), odds_ratio = exp(b),
         observations = m$n, participants = n_distinct(d$participant_id),
         sessions = n_distinct(d$session_id),
         events = m$nevent, iterations = m$iter,
         finite_coefficients = all(is.finite(b)))
  result %>% left_join(main %>% filter(model == "M6") %>%
    select(outcome, term, M6_estimate = estimate, M6_odds_ratio = odds_ratio),
    by = c("outcome", "term"))
}

# exact conditional likelihood does not supply participant-clustered inference
# compare point estimates only; keep clustered inference from the main models
conditional_results <- bind_rows(
  fit_conditional("like", "liked"),
  fit_conditional("favorite", "favorited"),
  fit_conditional("share", "shared"))
write_csv(conditional_results, file.path(out_dir, "conditional_logit_comparison.csv"))
print(conditional_results, n = Inf, width = Inf)
