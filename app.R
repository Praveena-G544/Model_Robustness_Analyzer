# ==============================================================================
# Model Robustness Analyzer — app.R
#
# Focus: upload a trained model, then interactively test how stable its
# predictions are when YOU type in normal vs. deliberately "stressed" input
# values. No CSV dataset required — everything is driven by manual input.
# ==============================================================================

library(shiny)

# Needed so predict() knows how to handle ranger-trained models.
# If not installed yet, run install.R first.
if (requireNamespace("ranger", quietly = TRUE)) {
  library(ranger)
}

# Shiny's default upload limit is 5MB, too small for many trained models.
options(shiny.maxRequestSize = 200 * 1024^2)

source_if_exists <- function(path) {
  if (file.exists(path)) source(path, local = FALSE)
}

r_files <- c(
  "R/model_inspector.R",
  "R/model_adapters.R",
  "R/prediction_engine.R",
  "R/stress_engine.R",
  "R/robustness_engine.R",
  "R/failure_analysis.R"
)
invisible(lapply(r_files, source_if_exists))

# ---- UI ----------------------------------------------------------------
ui <- fluidPage(
  title = "Model Robustness Analyzer",
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),

  titlePanel("An R-Based Model-Agnostic System for Automated Model Robustness and Failure Analysis"),

  sidebarLayout(
    sidebarPanel(
      h4("1. Upload Model"),
      fileInput("model_file", "Choose a trained R model (.rds file)",
                accept = c(".rds")),
      tags$hr(),
      h4("2. Enter Input Values"),
      uiOutput("predictor_inputs"),
      tags$hr(),
      actionButton("predict_btn", "PREDICT", class = "btn-primary"),
      tags$br(), tags$br(),
      actionButton("stress_btn", "RUN STRESS TEST ON THIS INPUT", class = "btn-warning")
    ),

    mainPanel(
      h4("Model Information"),
      uiOutput("model_status"),
      tableOutput("model_info_table"),

      tags$hr(),

      h4("Normal Prediction"),
      uiOutput("prediction_result"),

      tags$hr(),

      h4("Stress Test Results"),
      p("Click 'RUN STRESS TEST ON THIS INPUT' after making a normal prediction to see how the model reacts to noisy, extreme, and missing values."),
      tableOutput("stress_result_table"),

      tags$hr(),

      h4("Robustness Score"),
      uiOutput("robustness_score_ui"),

      tags$hr(),

      h4("Failure Analysis"),
      uiOutput("failure_analysis_ui")
    )
  )
)

# ---- Server --------------------------------------------------------------
server <- function(input, output, session) {

  # ---- Model upload & inspection ----
  uploaded_model <- reactiveVal(NULL)

  observeEvent(input$model_file, {
    req(input$model_file)
    load_result <- load_uploaded_model(input$model_file$datapath)
    if (load_result$success) {
      uploaded_model(load_result$model)
    } else {
      uploaded_model(NULL)
      showNotification(load_result$error, type = "error", duration = 10)
    }
  })

  output$model_status <- renderUI({
    if (is.null(input$model_file)) {
      return(p("No model uploaded yet. Use the sidebar to choose a .rds file."))
    }
    if (is.null(uploaded_model())) {
      return(p(style = "color:red;", "The uploaded file could not be used as a model."))
    }
    p(style = "color:green;", "Model uploaded and inspected successfully.")
  })

  model_info <- reactive({
    req(uploaded_model())
    inspect_model(uploaded_model())
  })

  output$model_info_table <- renderTable({
    info <- model_info()
    predictors_display <- if (length(info$predictors) == 0) "Not detected" else paste(info$predictors, collapse = ", ")
    data.frame(
      Field = c("Model class", "Task type", "Target/response variable",
                "Number of predictors", "Predictor variables", "Prediction method available"),
      Value = c(info$class, info$task_type, info$target,
                as.character(info$n_predictors), predictors_display,
                ifelse(info$has_predict, "Yes", "No / not detected")),
      stringsAsFactors = FALSE
    )
  })

  # ---- Dynamic predictor input form ----
  predictor_levels <- reactive({
    req(uploaded_model())
    info <- model_info()
    get_predictor_levels(uploaded_model(), info$predictors)
  })

  output$predictor_inputs <- renderUI({
    info <- tryCatch(model_info(), error = function(e) NULL)
    if (is.null(info) || length(info$predictors) == 0) {
      return(p("Upload a model with detectable predictors to see input fields here."))
    }
    build_predictor_inputs(info$predictors, predictor_levels())
  })

  # ---- Normal prediction ----
  baseline_input <- reactiveVal(NULL)
  baseline_prediction <- reactiveVal(NULL)

  observeEvent(input$predict_btn, {
    req(uploaded_model())
    info <- model_info()
    validate(need(length(info$predictors) > 0, "This model's predictors could not be detected, so a form cannot be built."))

    row_df <- collect_predictor_values(input, info$predictors, predictor_levels())
    result <- predict_model_generic(uploaded_model(), row_df)

    if (!result$success) {
      showNotification(result$error, type = "error", duration = 10)
      baseline_input(NULL)
      baseline_prediction(NULL)
      return()
    }

    baseline_input(row_df)
    baseline_prediction(result$prediction)
  })

  output$prediction_result <- renderUI({
    if (is.null(baseline_prediction())) {
      return(p("Enter values and click PREDICT to see a result here."))
    }
    p(style = "color:green; font-weight:bold;",
      paste("Prediction:", paste(as.character(baseline_prediction()), collapse = ", ")))
  })

  # ---- Stress testing on the manual input ----
  stress_results <- eventReactive(input$stress_btn, {
    req(baseline_input(), baseline_prediction())

    row_df <- baseline_input()
    base_pred <- baseline_prediction()

    variants <- generate_all_stress_variants(row_df, seed = 42)

    lapply(names(variants), function(stress_name) {
      stressed_row <- variants[[stress_name]]
      result <- predict_model_generic(uploaded_model(), stressed_row)

      if (!result$success) {
        list(stress_name = stress_name, changed = TRUE, errored = TRUE,
             display_pred = paste("ERROR:", result$error))
      } else {
        changed <- !identical(as.character(base_pred), as.character(result$prediction))
        list(stress_name = stress_name, changed = changed, errored = FALSE,
             display_pred = paste(as.character(result$prediction), collapse = ", "))
      }
    })
  })

  output$stress_result_table <- renderTable({
    results <- stress_results()
    rows <- lapply(results, function(r) {
      data.frame(
        `Stress Type` = r$stress_name,
        `Stressed Prediction` = r$display_pred,
        `Changed From Baseline?` = ifelse(r$errored, "N/A (prediction failed)",
                                    ifelse(r$changed, "YES — prediction shifted", "No — prediction stable")),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    do.call(rbind, rows)
  }, bordered = TRUE)

  output$robustness_score_ui <- renderUI({
    if (input$stress_btn == 0) return(p("Run the stress test to see a robustness score."))
    result <- calculate_robustness_score(stress_results())
    tagList(
      p(style = "font-size:20px; font-weight:bold;", paste0("Score: ", result$score, " / 100")),
      p(result$explanation)
    )
  })

  output$failure_analysis_ui <- renderUI({
    if (input$stress_btn == 0) return(p("Run the stress test to see failure analysis."))
    result <- analyze_failures(stress_results())
    tagList(
      p(strong("Worst stress condition: "), result$worst),
      p(strong("Severity: "), result$severity)
    )
  })
}

# ---- Run app ---------------------------------------------------------------
shinyApp(ui = ui, server = server)
