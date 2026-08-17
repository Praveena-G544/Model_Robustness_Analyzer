# ==============================================================================
# robustness_engine.R
# Turns the stress-test results (baseline vs stressed predictions) into a
# single 0-100 robustness score.
#
# METHOD (documented, not random):
# Each stress test either: (a) kept the prediction unchanged = fully stable,
# (b) changed the prediction = unstable, or (c) errored out = worst case
# (the model could not even handle that condition).
# Score = 100 * (stable tests / total tests), with errored tests counted
# as unstable. 100 = every stress test left the prediction unchanged.
# 0 = every stress test changed or broke the prediction.
# ==============================================================================

calculate_robustness_score <- function(stress_results) {
  # stress_results: list of list(stress_name=, changed=TRUE/FALSE, errored=TRUE/FALSE)
  total <- length(stress_results)
  if (total == 0) return(list(score = NA, explanation = "No stress results available."))

  stable_count <- sum(sapply(stress_results, function(r) !r$changed && !r$errored))
  score <- round(100 * stable_count / total, 1)

  explanation <- paste0(
    stable_count, " out of ", total,
    " stress conditions left the prediction unchanged. ",
    "Score = 100 x (stable / total)."
  )

  list(score = score, explanation = explanation)
}
