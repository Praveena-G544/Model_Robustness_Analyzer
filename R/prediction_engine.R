# ==============================================================================
# prediction_engine.R
# Builds a dynamic input form from the model's predictors (no hard-coded
# variable names anywhere), and collects the user's typed values into a
# properly-typed one-row data.frame ready for predict_model_generic().
# ==============================================================================

# Try to detect categorical predictors and their factor levels.
# Different model classes store this in different places, so we try
# several known spots and fall back to "unknown / treat as numeric".
get_predictor_levels <- function(model, predictors) {
  levels_list <- tryCatch({
    if (!is.null(model$forest$xlevels)) {
      model$forest$xlevels                      # randomForest
    } else if (!is.null(model$xlevels)) {
      model$xlevels                              # glm / lm
    } else {
      list()
    }
  }, error = function(e) list())

  # Ensure every predictor has an entry (even if empty = numeric)
  out <- setNames(vector("list", length(predictors)), predictors)
  for (p in predictors) {
    out[[p]] <- if (!is.null(levels_list[[p]])) levels_list[[p]] else character(0)
  }
  out
}

# Builds the actual Shiny UI elements for each predictor: a dropdown for
# categorical variables (when levels are known), otherwise a numeric box.
build_predictor_inputs <- function(predictors, levels_list) {
  lapply(predictors, function(p) {
    input_id <- paste0("pred_", p)
    lv <- levels_list[[p]]
    if (!is.null(lv) && length(lv) > 0) {
      selectInput(input_id, p, choices = lv)
    } else {
      numericInput(input_id, p, value = 0)
    }
  })
}

# Reads the current values out of Shiny's `input` object and assembles
# them into a single-row data.frame with the correct types, ready to
# hand to predict_model_generic().
collect_predictor_values <- function(input, predictors, levels_list) {
  values <- lapply(predictors, function(p) {
    input_id <- paste0("pred_", p)
    val <- input[[input_id]]
    lv <- levels_list[[p]]
    if (!is.null(lv) && length(lv) > 0) {
      factor(val, levels = lv)
    } else {
      as.numeric(val)
    }
  })
  names(values) <- predictors
  as.data.frame(values, stringsAsFactors = FALSE)
}
