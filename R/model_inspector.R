# ==============================================================================
# model_inspector.R
# Phase 2: Model upload and inspection.
#
# This file contains ONLY generic, model-agnostic logic. It never assumes
# a specific model class (no Cardio/rpart-specific code). Every function
# is wrapped in tryCatch so a strange or unsupported model object can
# never crash the app — it just returns "not detected" for that piece
# of information.
# ==============================================================================

# Safely load an uploaded .rds file.
# Returns a list: list(success = TRUE/FALSE, model = ..., error = ...)
load_uploaded_model <- function(filepath) {
  result <- tryCatch({
    obj <- readRDS(filepath)
    list(success = TRUE, model = obj, error = NULL)
  }, error = function(e) {
    list(success = FALSE, model = NULL,
         error = paste("Could not read this .rds file. It may be corrupted",
                        "or not an R object at all. Details:", conditionMessage(e)))
  })
  result
}

# Try to determine the model's class (e.g. "rpart", "randomForest", "glm", "lm")
get_model_class <- function(model) {
  tryCatch({
    paste(class(model), collapse = ", ")
  }, error = function(e) "Unknown")
}

# Try to guess whether the model is for classification or regression.
# This is best-effort: different model classes store this differently.
get_model_task_type <- function(model) {
  tryCatch({
    cls <- class(model)

    # rpart stores method "class" or "anova"
    if ("rpart" %in% cls && !is.null(model$method)) {
      if (model$method == "class") return("Classification")
      if (model$method == "anova") return("Regression")
    }

    # glm stores a family (binomial = classification, gaussian = regression, etc.)
    if (inherits(model, "glm")) {
      fam <- tryCatch(model$family$family, error = function(e) NULL)
      if (!is.null(fam)) {
        if (fam %in% c("binomial", "quasibinomial")) return("Classification")
        return("Regression")
      }
    }

    # lm is always regression
    if (inherits(model, "lm") && !inherits(model, "glm")) return("Regression")

    # randomForest stores model$type as "classification" or "regression"
    if (inherits(model, "randomForest") && !is.null(model$type)) {
      return(tools::toTitleCase(model$type))
    }

    # ranger stores model$treetype as "Classification" or "Regression"
    if (inherits(model, "ranger") && !is.null(model$treetype)) {
      return(model$treetype)
    }

    "Not detected (unknown model class)"
  }, error = function(e) "Not detected (error during inspection)")
}

# Try to extract the predictor (feature) variable names the model expects.
get_model_predictors <- function(model) {
  tryCatch({
    # Most formula-based models (rpart, lm, glm) store terms/variables
    if (!is.null(attr(model, "terms"))) {
      vars <- all.vars(attr(model, "terms"))
      target <- vars[1]
      predictors <- setdiff(vars, target)
      return(predictors)
    }
    if (!is.null(model$terms)) {
      vars <- all.vars(model$terms)
      target <- vars[1]
      predictors <- setdiff(vars, target)
      return(predictors)
    }
    # randomForest keeps predictor names here
    if (!is.null(model$forest) && !is.null(model$forest$xlevels)) {
      return(names(model$forest$xlevels))
    }
    if (!is.null(model$xNames)) {
      return(model$xNames)
    }
    # ranger stores predictor names here
    if (!is.null(model$forest) && !is.null(model$forest$independent.variable.names)) {
      return(model$forest$independent.variable.names)
    }
    if (!is.null(model$independent.variable.names)) {
      return(model$independent.variable.names)
    }
    character(0)
  }, error = function(e) character(0))
}

# Try to extract the target/response variable name.
get_model_target <- function(model) {
  tryCatch({
    if (!is.null(attr(model, "terms"))) {
      return(all.vars(attr(model, "terms"))[1])
    }
    if (!is.null(model$terms)) {
      return(all.vars(model$terms)[1])
    }
    "Not detected"
  }, error = function(e) "Not detected")
}

# Check whether a usable predict() interface exists for this model.
has_predict_method <- function(model) {
  tryCatch({
    if (inherits(model, "ranger")) return(TRUE)
    cls <- class(model)[1]
    method_exists <- existsMethod("predict", cls) ||
      exists(paste0("predict.", cls), mode = "function") ||
      exists("predict.default", mode = "function")
    isTRUE(method_exists)
  }, error = function(e) FALSE)
}

# Master function: runs all the above safely and returns one summary list.
# This is the function app.R will actually call.
inspect_model <- function(model) {
  list(
    class          = get_model_class(model),
    task_type      = get_model_task_type(model),
    predictors     = get_model_predictors(model),
    n_predictors   = length(get_model_predictors(model)),
    target         = get_model_target(model),
    has_predict    = has_predict_method(model)
  )
}
