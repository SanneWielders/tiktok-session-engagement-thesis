library(tidyverse)
library(fixest)

out_dir <- "output/models/revised"
results <- read_csv(file.path(out_dir, "main_model_comparison.csv"),
                    show_col_types = FALSE)

# use participant clusters for the reference distribution
results_checked <- results %>%
  mutate(df = participants - 1,
         statistic = estimate / se,
         p_adjusted = 2 * pt(-abs(statistic), df),
         lower_adjusted = estimate - qt(0.975, df) * se,
         upper_adjusted = estimate + qt(0.975, df) * se,
         or_lower = if_else(model == "M8", NA_real_, exp(lower_adjusted)),
         or_upper = if_else(model == "M8", NA_real_, exp(upper_adjusted)))

write_csv(results_checked, file.path(out_dir, "main_inference.csv"))

# test the position coefficients together
test_position <- function(outcome, spec) {
  m <- readRDS(file.path("data/processed/models/revised",
                        paste0(outcome, "_", spec, ".rds")))
  terms <- grep("^session_position_bin::", names(coef(m)), value = TRUE)
  b <- coef(m)[terms]
  V <- vcov(m)[terms, terms, drop = FALSE]
  G <- results %>%
    filter(.data$outcome == .env$outcome, model == spec) %>%
    pull(participants) %>% unique()
  q <- length(b)
  stopifnot(length(G) == 1, q > 0)
  rank <- qr(V)$rank
  condition <- kappa(V, exact = TRUE)
  valid <- rank == q && G > q &&
    all(eigen(V, symmetric = TRUE, only.values = TRUE)$values > 0)
  F_stat <- if (valid) as.numeric(crossprod(b, solve(V, b))) / q else NA_real_
  tibble(outcome = outcome, model = spec, F_statistic = F_stat,
         df1 = q, df2 = G - 1, covariance_rank = rank,
         condition_number = condition,
         p_value = pf(F_stat, q, G - 1, lower.tail = FALSE))
}

omnibus_results <- crossing(outcome = c("like", "favorite", "share"),
                            spec = paste0("M", 1:8)) %>%
  pmap_dfr(test_position)

write_csv(omnibus_results, file.path(out_dir, "main_omnibus_tests.csv"))
print(omnibus_results %>% filter(model == "M6"), width = Inf)
