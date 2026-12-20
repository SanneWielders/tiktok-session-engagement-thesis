library(tidyverse)
library(fixest)

# keep the original model files separate from the revised results
out_dir <- "data/processed/models/revised"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create("output/models/revised", recursive = TRUE, showWarnings = FALSE)

keys <- c("participant_id", "session_id", "session_position", "timestamp", "video_id")
session_info <- readRDS("data/processed/watch_sessions.rds") %>%
  select(all_of(keys), session_length, day_of_week, hour_of_day,
         usage_frequency, usage_intensity)
stopifnot(!anyDuplicated(session_info[keys]))

small_sample <- ssc(K.adj = TRUE, K.fixef = "nonnested",
                    G.adj = TRUE, G.df = "min", t.df = "min")

load_outcome <- function(name, outcome) {
  d <- readRDS(paste0("data/processed/", name, "_analysis_position_bins.rds"))
  stopifnot(!anyDuplicated(d[keys]))
  stopifnot(nrow(anti_join(d, session_info, by = keys)) == 0)
  n <- nrow(d)
  d <- left_join(d, session_info, by = keys) %>%
    mutate(session_position_bin = factor(as.character(session_position_bin),
      levels = c("1-5", "6-10", "11-20", "21-40", "41-80", "81+")))
  stopifnot(nrow(d) == n, !anyNA(d[c(outcome, "session_position_bin",
    "participant_id", "session_id", "session_length", "day_of_week", "hour_of_day")]))
  d
}

fit_outcome <- function(name, outcome) {
  d <- load_outcome(name, outcome)
  position <- paste0(outcome, " ~ i(session_position_bin, ref = '1-5')")
  specs <- c(
    M1 = position,
    M2 = paste0(position, " | day_of_week + hour_of_day"),
    M3 = paste0(position, " | participant_id + day_of_week + hour_of_day"),
    M4 = paste0(position, " + log(session_length) | participant_id + day_of_week + hour_of_day"),
    M6 = paste0(position, " | session_id"),
    M7 = paste0(position, " | session_id + hour_of_day"),
    M8 = paste0(position, " | session_id")
  )
  models <- list()
  fit <- function(formula, data, linear = FALSE) {
    if (linear) {
      feols(as.formula(formula), data = data, vcov = ~participant_id,
            ssc = small_sample)
    } else {
      feglm(as.formula(formula), data = data, family = binomial(),
            vcov = ~participant_id, ssc = small_sample)
    }
  }
  for (id in names(specs)) {
    message(name, ": ", id)
    models[[id]] <- fit(specs[[id]], d, linear = id == "M8")
    saveRDS(models[[id]], file.path(out_dir, paste0(name, "_", id, ".rds")))
  }
  # compare participant and session fixed effects on the exact same observations
  same <- d[fixest::obs(models$M6), , drop = FALSE]
  stopifnot(nrow(same) == nobs(models$M6))
  models$M5 <- fit(specs[["M3"]], same)
  saveRDS(models$M5, file.path(out_dir, paste0(name, "_M5.rds")))

  # save coefficients and sample sizes for comparison
  rows <- imap_dfr(models, function(m, id) {
    ct <- as.data.frame(coeftable(m))
    ci <- confint(m)
    used <- d
    if (id == "M5") used <- same
    used <- used[fixest::obs(m), , drop = FALSE]
    tibble(outcome = name, model = id, term = rownames(ct),
           estimate = ct[[1]], se = ct[[2]], p = ct[[4]],
           lower = ci[rownames(ct), 1], upper = ci[rownames(ct), 2],
           odds_ratio = if (id == "M8") NA_real_ else exp(ct[[1]]),
           observations = nobs(m), participants = n_distinct(used$participant_id),
           sessions = n_distinct(used$session_id),
           converged = if (id == "M8") TRUE else isTRUE(m$convStatus))
  })
  write_csv(rows, file.path("output/models/revised", paste0(name, "_main.csv")))
  print(rows %>% distinct(model, observations, participants, sessions, converged), n = Inf)
  rows
}

results <- bind_rows(
  fit_outcome("like", "liked"),
  fit_outcome("favorite", "favorited"),
  fit_outcome("share", "shared")
)
write_csv(results, "output/models/revised/main_model_comparison.csv")
print(results %>% filter(str_detect(term, "session_position_bin")) %>%
  select(outcome, model, term, estimate, se, p, observations), n = Inf)
