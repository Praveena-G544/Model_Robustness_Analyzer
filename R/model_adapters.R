# ==============================================================================
# model_adapters.R
# Generic prediction interface. The rest of the app calls ONLY the functions
# below — it never calls predict() directly on a specific model type.
# ==============================================================================

# Runs a plain prediction (class/value) for one row of newdata.
# Works for rpart, randomForest, glm, lm, and most standard R models
# because they all implement a predict() method for their class.
predict_model_generic <- function(model, newdata) {
  tryCatch({
    if (inherits(model, "ranger")) {
      # ranger's predict() returns a special object; the actual
      # predictions live inside $predictions, not the object itself.
      raw <- predict(model, data = newdata)
      pred <- raw$predictions
    } else {
      pred <- predict(model, newdata = newdata)
    }
    list(success = TRUE, prediction = pred, error = NULL)
  }, error = function(e) {
    list(success = FALSE, prediction = NULL,
         error = paste("Prediction failed:", conditionMessage(e)))
  })
}

# Attempts to get class probabilities, where the model type supports it
# (e.g. randomForest, glm with type="response", rpart with type="prob").
# Not every model supports this — failure here is expected and handled
# gracefully, not treated as an application error.
predict_model_prob <- function(model, newdata) {
  tryCatch({
    prob <- predict(model, newdata = newdata, type = "prob")
    list(success = TRUE, prob = prob, error = NULL)
  }, error = function(e) {
    tryCatch({
      prob <- predict(model, newdata = newdata, type = "response")
      list(success = TRUE, prob = prob, error = NULL)
    }, error = function(e2) {
      list(success = FALSE, prob = NULL, error = "Probability output not available for this model.")
    })
  })
}
