# ==============================================================================
# Model Robustness Analyzer — Package Installation Script
# ==============================================================================
# Run this ONCE (or whenever a new package is added in a later phase).
# Keeping installation separate from app.R means the app never tries to
# reinstall packages every time it launches.
# ==============================================================================

required_packages <- c(
  "shiny",       # core web app framework
  "shinydashboard", # dashboard layout (sidebar + boxes) used from Phase 9 onward
  "DT",          # interactive tables for model/dataset inspection
  "ggplot2",     # charts for stress-test / robustness visualizations
  "ranger"       # needed to load/predict with ranger-trained models
)

installed <- rownames(installed.packages())
to_install <- setdiff(required_packages, installed)

if (length(to_install) > 0) {
  message("Installing missing packages: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
} else {
  message("All required packages for Phase 1 are already installed.")
}
