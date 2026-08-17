# Model Robustness Analyzer

An R Shiny web application for testing how robust a trained machine learning
model is to imperfect input data — missing values, noise, and outliers —
without needing to retrain the model or upload a full test dataset.

## What it does

1. **Upload a trained R model** (`.rds` file) — supports models with a
   standard `predict()` interface (e.g. `randomForest`, `rpart`, `glm`, `lm`).
2. **Automatic inspection** — the app detects the model's class, task type
   (classification/regression), and required predictor variables.
3. **Dynamic input form** — number/dropdown fields are generated automatically
   based on the model's predictors. No hard-coded variable names.
4. **Normal prediction** — enter values, click PREDICT, see the model's output.
5. **Stress testing** — one click runs 3 automated stress conditions on your
   input (noise, outlier, missing value) using the *same trained model*
   (no retraining), and compares each stressed prediction to the baseline.
6. **Robustness score (0–100)** — calculated from how many stress conditions
   left the prediction unchanged. Fully documented, not random.
7. **Failure analysis** — identifies the worst stress condition and its
   severity.

## Project structure

```
Model_Robustness_Analyzer/
├── app.R                    # UI + server logic
├── install.R                # one-time package installer
├── R/
│   ├── model_inspector.R    # reads and inspects the uploaded .rds model
│   ├── model_adapters.R     # generic predict() interface
│   ├── prediction_engine.R  # builds the dynamic input form
│   ├── stress_engine.R      # generates noise/outlier/missing variants
│   ├── robustness_engine.R  # 0-100 robustness scoring
│   └── failure_analysis.R   # identifies worst stress condition
└── www/
    └── styles.css           # basic styling
```

## How to run

1. Install R and RStudio.
2. Open `app.R` in RStudio.
3. Set the working directory to this project folder.
4. Run once: `source("install.R")`
5. Click **Run App** (or run `shiny::runApp()`).

## Model compatibility

This app is model-agnostic but **not every R model is guaranteed to work** —
it supports models that expose a standard `predict()` method and detectable
predictor names (tested with `randomForest`, `rpart`, `glm`, `lm`). Models
with unusual or custom prediction interfaces may not be fully supported;
the app will show an error rather than crash.

## Robustness scoring methodology

For a given input row, 3 stress conditions are applied one at a time:
- **Noise stress**: numeric fields perturbed by ±10–25%
- **Outlier stress**: one numeric field tripled
- **Missing data stress**: one field set to NA

Score = `100 × (number of stress conditions where the prediction did not
change) / (total stress conditions)`. A model that predicts the same
outcome regardless of these perturbations scores 100 (highly robust); a
model whose prediction flips or errors under every condition scores 0.
