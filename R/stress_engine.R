# ==============================================================================
# stress_engine.R
# Generates "stressed" versions of a single user-entered input row:
# noise, outlier, and missing-value variants. Generic — works with
# whatever predictor columns the model happens to need.
# ==============================================================================

# Adds random noise to numeric columns (categorical columns are left alone).
# seed makes this reproducible.
apply_noise_stress <- function(row_df, seed = 42) {
  set.seed(seed)
  stressed <- row_df
  numeric_cols <- names(row_df)[sapply(row_df, is.numeric)]
  for (col in numeric_cols) {
    original <- stressed[[col]]
    noise <- original * runif(1, min = 0.10, max = 0.25) * sample(c(-1, 1), 1)
    stressed[[col]] <- original + noise
  }
  stressed
}

# Pushes ONE randomly chosen numeric column to an extreme value
# (3x its original value) to simulate an outlier / data-entry error.
apply_outlier_stress <- function(row_df, seed = 42) {
  set.seed(seed)
  stressed <- row_df
  numeric_cols <- names(row_df)[sapply(row_df, is.numeric)]
  if (length(numeric_cols) > 0) {
    col <- sample(numeric_cols, 1)
    stressed[[col]] <- stressed[[col]] * 3
  }
  stressed
}

# Sets ONE randomly chosen column to NA to simulate missing data.
# Note: many R models will error out on NA input — that's expected and
# useful information (it shows the model is NOT robust to missing data).
apply_missing_stress <- function(row_df, seed = 42) {
  set.seed(seed)
  stressed <- row_df
  col <- sample(names(row_df), 1)
  stressed[[col]] <- NA
  stressed
}

# Runs all three stress types and returns the stressed data.frames
# labeled, ready to be predicted on and compared to the baseline.
generate_all_stress_variants <- function(row_df, seed = 42) {
  list(
    "Noise Stress"   = apply_noise_stress(row_df, seed),
    "Outlier Stress" = apply_outlier_stress(row_df, seed),
    "Missing Data Stress" = apply_missing_stress(row_df, seed)
  )
}
