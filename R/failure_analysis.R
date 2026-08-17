# ==============================================================================
# failure_analysis.R
# Identifies which stress condition hurt the model most, for a single
# manually-entered input row.
# ==============================================================================

analyze_failures <- function(stress_results) {
  # stress_results: list of list(stress_name=, changed=, errored=)
  if (length(stress_results) == 0) {
    return(list(worst = "N/A", severity = "N/A"))
  }

  # Errors are worse than a changed prediction, which is worse than stable.
  severity_rank <- function(r) {
    if (r$errored) return(3)
    if (r$changed) return(2)
    return(1)
  }

  ranks <- sapply(stress_results, severity_rank)
  worst_idx <- which.max(ranks)
  worst <- stress_results[[worst_idx]]

  severity <- if (worst$errored) {
    "Severe — the model could not produce a prediction at all under this condition."
  } else if (worst$changed) {
    "Moderate — the model's prediction changed under this condition."
  } else {
    "None — the model was stable across all stress conditions."
  }

  list(worst = worst$stress_name, severity = severity)
}
