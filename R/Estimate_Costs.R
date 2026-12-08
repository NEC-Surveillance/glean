# Copyright 2026 Bassett Healthcare Network (NYCAMH/NEC)
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# =============================================================================
# Estimate_Costs.R
# ISS and mechanism-based cost estimation for states without charge data
#
# Approach:
#   Fit a log-linear model on NY SEDD data where actual charges are available.
#   Validate model performance on NY holdout sample.
#   Apply model to predict costs for states without charge data.
#
# Functions:
#   build_cost_model()      -- fits log-linear model on NY data
#   validate_cost_model()   -- compares predicted vs actual for NY
#   estimate_costs()        -- applies model to any state dataset
#   summarise_cost_model()  -- prints model diagnostics
#
# Model predictors (available in all states):
#   riss          -- Injury Severity Score
#   mech_1        -- injury mechanism
#   age_group_ag  -- age group (agriculture-compatible grouping)
#   AYEAR         -- calendar year (inflation trend)
#   sector_label  -- agriculture vs fishing
#   mxaisbr_H     -- head AIS score
#   mxaisbr_E     -- extremity AIS score
#
# Dependencies: dplyr, stats
# =============================================================================

library(dplyr)
library(stats)


# -----------------------------------------------------------------------------
# build_cost_model()
#
# Fits log-linear regression model on NY target cases with valid charges.
# Uses 80% training / 20% holdout split for validation.
#
# Args:
#   df_ny      : NY analytic dataset (sedd_ny)
#   seed       : random seed for train/test split (default 42)
#   min_charge : minimum charge to include -- excludes $0 visits (default 1)
#
# Returns:
#   list with elements:
#     model      : fitted lm object
#     train      : training data
#     test       : holdout test data
#     predictors : character vector of predictor names used
# -----------------------------------------------------------------------------
build_cost_model <- function(df_ny,
                             seed       = 42,
                             min_charge = 1) {
  
  message("Building cost estimation model from NY data...")
  
  # Analytic sample: target cases with valid charges and ISS
  model_df <- df_ny %>%
    
    filter(
      flag_target    == 1,
      !is.na(TOTCHG_2022),
      TOTCHG_2022    >= min_charge,
      !is.na(riss),
      !is.na(AGE_HARMONIZED),
      !is.na(mech_1),
      sector_label %in% c("Agriculture", "Fishing", "Forestry")
    ) %>%
    mutate(
      log_charge = log(TOTCHG_2022),
      # Ensure factors are set correctly
      mech_1       = factor(mech_1),
      age_group_ag = factor(age_group_ag,
                            levels = c("20 or less", "21-40",
                                       "41-60", "61-80", "81+")),
      sector_label = factor(sector_label,
                            levels = c("Agriculture",
                                       "Fishing",
                                       "Forestry")),
      AYEAR        = as.numeric(AYEAR),
      PAY1         = factor(PAY1)
    )
  
  # Collapse rare mechanisms (< 10 cases) to prevent
  # unseen level errors when predicting on test set 
  # This is standard practice before train/test splitting
  mech_counts <- table(model_df$mech_1)
  rare_mechs   <- names(mech_counts[mech_counts < 10])
  
  if (length(rare_mechs) > 0) {
    message("  Collapsing ", length(rare_mechs),
            " rare mechanism(s) into 'Other/Rare': ",
            paste(rare_mechs, collapse = ", "))
    model_df <- model_df %>%
      mutate(
        mech_1 = factor(
          if_else(as.character(mech_1) %in% rare_mechs,
                  "Other/Rare",
                  as.character(mech_1))
        )
      )
  }
  
  message("  Model sample: ", nrow(model_df), " cases")
  message("  Charge range: $",
          format(round(min(model_df$TOTCHG_2022)), big.mark = ","),
          " - $",
          format(round(max(model_df$TOTCHG_2022)), big.mark = ","))
  
  # Train/test split
  set.seed(seed)
  train_idx <- sample(seq_len(nrow(model_df)),
                      size  = floor(0.8 * nrow(model_df)),
                      replace = FALSE)
  
  train <- model_df[ train_idx, ]
  test  <- model_df[-train_idx, ]
  
  message("  Training n: ", nrow(train),
          " | Test n: ", nrow(test))
  
  # Fit log-linear model with sector-ISS interaction
  # Interaction captures differential cost-severity relationship
  # between agriculture and fishing
  model <- lm(
    log_charge ~ riss + mech_1 + age_group_ag 
                 + AYEAR + sector_label + mxaisbr_H 
                 + mxaisbr_E + PAY1,
    data = train
  )
  
  predictors = c("riss", "mech_1", "age_group_ag",
                 "AYEAR", "sector_label",
                 "mxaisbr_H", "mxaisbr_E", "PAY1")
  
  message("  Model R-squared: ",
          round(summary(model)$r.squared, 3))
  message("  Model adj R-squared: ",
          round(summary(model)$adj.r.squared, 3))
  
  return( list(
    model      = model,
    train      = train,
    test       = test,
    predictors = predictors,
    train_mechs   = levels(train$mech_1),
    train_ages    = levels(train$age_group_ag),
    train_sectors = levels(train$sector_label),
    train_payers  = levels(train$PAY1)
  ))
}


# -----------------------------------------------------------------------------
# validate_cost_model()
#
# Evaluates model performance on holdout test data.
# Reports correlation, RMSE, mean absolute error, and bias.
#
# Args:
#   model_obj : output from build_cost_model()
#
# Returns:
#   tibble of validation metrics
# -----------------------------------------------------------------------------

validate_cost_model <- function(model_obj) {
  
  message("Validating cost model on holdout test data...")
  
  test <- model_obj$test
  
  # Align test set factor levels to training set:
  # Handles any levels present in test but not training
  # (can occur despite rare-level-collapsing if split is unlucky)
  test <- model_obj$test %>%
    mutate(
      mech_1 = factor(
        if_else(
          as.character(mech_1) %in% levels(model_obj$train$mech_1),
          as.character(mech_1),
          "Other/Rare"
        ),
        levels = levels(model_obj$train$mech_1)
      ),
      PAY1 = factor(
        if_else(
          as.character(PAY1) %in% levels(model_obj$train$PAY1),
          as.character(PAY1),
          NA_character_
        ),
        levels = levels(model_obj$train$PAY1)
      )
    )
  
  # Predict on test set
  test <- test %>%
    mutate(
      log_pred     = suppressWarnings(
        predict(model_obj$model, newdata = .)
      ),
      charge_pred  = exp(log_pred),
      # Smearing correction for retransformation bias
      # (Duan 1983 -- multiply by mean of exponentiated residuals)
      smear_factor   = mean(exp(model_obj$model$residuals)),
      charge_pred_sm = exp(log_pred) * smear_factor,
      error          = charge_pred_sm - TOTCHG_2022,
      abs_error      = abs(error),
      pct_error      = abs(error) / TOTCHG_2022 * 100
    )
  
  # Drop cases where prediction failed due to unseen factor levels
  n_total   <- nrow(test)
  test      <- test %>% filter(!is.na(log_pred))
  n_dropped <- n_total - nrow(test)
  
  if (n_dropped > 0) {
    message("  Note: ", n_dropped,
            " test cases dropped due to unseen factor levels")
  }
  
  metrics <- test %>%
    summarise(
      n                = n(),
      correlation      = round(cor(TOTCHG_2022,
                                   charge_pred_sm), 3),
      mean_actual      = round(mean(TOTCHG_2022),       0),
      mean_predicted   = round(mean(charge_pred_sm),    0),
      bias_pct         = round((mean(charge_pred_sm) /
                                  mean(TOTCHG_2022) - 1) * 100, 1),
      rmse             = round(sqrt(mean(error^2)),     0),
      mae              = round(mean(abs_error),         0),
      median_pct_error = round(median(pct_error),       1),
      smear_factor     = round(unique(smear_factor),    4)
    )
  
  cat("\n=== COST MODEL VALIDATION (holdout test set) ===\n")
  cat("N test cases:         ", metrics$n,              "\n")
  cat("Correlation:          ", metrics$correlation,    "\n")
  cat("Mean actual charge:   $",
      format(metrics$mean_actual,    big.mark = ","),   "\n")
  cat("Mean predicted:       $",
      format(metrics$mean_predicted, big.mark = ","),   "\n")
  cat("Bias:                 ", metrics$bias_pct, "%",  "\n")
  cat("RMSE:                 $",
      format(metrics$rmse, big.mark = ","),             "\n")
  cat("MAE:                  $",
      format(metrics$mae,  big.mark = ","),             "\n")
  cat("Median % error:       ",
      metrics$median_pct_error, "%",                    "\n")
  cat("Smearing factor:      ", metrics$smear_factor,  "\n")
  cat("================================================\n\n")
  
  invisible(metrics)
}

# -----------------------------------------------------------------------------
# summarise_cost_model()
#
# Prints model coefficients and key diagnostics in readable format.
#
# Args:
#   model_obj : output from build_cost_model()
# -----------------------------------------------------------------------------

summarise_cost_model <- function(model_obj) {
  
  cat("\n=== COST MODEL SUMMARY ===\n")
  cat("Outcome: log(ED charge in 2022 dollars)\n")
  cat("Training sample: ", nrow(model_obj$train), " cases\n\n")
  
  sm <- summary(model_obj$model)
  
  cat("R-squared:     ", round(sm$r.squared,     3), "\n")
  cat("Adj R-squared: ", round(sm$adj.r.squared, 3), "\n")
  cat("F-statistic:   ",
      round(sm$fstatistic["value"], 1),
      " (df ", sm$fstatistic["numdf"],
      ", ", sm$fstatistic["dendf"], ")\n\n")
  
  # Key coefficients -- ISS and sector effects
  coefs <- as.data.frame(sm$coefficients) %>%
    tibble::rownames_to_column("term") %>%
    filter(grepl("riss|sector|AYEAR", term)) %>%
    mutate(
      estimate  = round(Estimate,   4),
      std_error = round(`Std. Error`, 4),
      p_value   = round(`Pr(>|t|)`,  4),
      pct_effect = round((exp(Estimate) - 1) * 100, 1)
    ) %>%
    select(term, estimate, std_error, p_value, pct_effect)
  
  cat("Key coefficients (% effect on charges):\n")
  print(coefs)
  cat("\nNote: pct_effect = (exp(estimate)-1)*100\n")
  cat("      i.e. % change in charges per unit increase in predictor\n")
  cat("==========================\n\n")
  
  invisible(sm)
}


# -----------------------------------------------------------------------------
# estimate_costs()
#
# Applies fitted NY cost model to predict charges for any state dataset.
# Adds estimated cost columns alongside existing charge columns.
#
# Args:
#   df          : analytic dataset for target state
#   model_obj   : output from build_cost_model()
#   ref_year    : reference year for year adjustment (default 2022)
#
# Returns:
#   df with additional columns:
#     TOTCHG_estimated   : smearing-corrected predicted charge (2022$)
#     TOTCHG_log_pred    : raw log-scale prediction
#     cost_source        : "Actual" or "Estimated (NY model)"
#     cost_for_analysis  : TOTCHG_2022 if available, else TOTCHG_estimated
# -----------------------------------------------------------------------------

estimate_costs <- function(df, model_obj, ref_year = 2022) {
  
  message("Estimating costs...")
  
  smear <- mean(exp(model_obj$model$residuals))
  
  # Prepare prediction frame
  pred_frame <- df %>%
    mutate(
      mech_1 = factor(
        if_else(
          as.character(mech_1) %in% levels(model_obj$train$mech_1),
          as.character(mech_1),
          "Other/Rare"
        ),
        levels = levels(model_obj$train$mech_1)
      ),
      age_group_ag = factor(
        if_else(
          as.character(age_group_ag) %in%
            levels(model_obj$train$age_group_ag),
          as.character(age_group_ag),
          NA_character_
        ),
        levels = levels(model_obj$train$age_group_ag)
      ),
      sector_label = factor(
        if_else(
          as.character(sector_label) %in%
            levels(model_obj$train$sector_label),
          as.character(sector_label),
          NA_character_
        ),
        levels = levels(model_obj$train$sector_label)
      ),
      PAY1 = factor(
        if_else(
          as.character(PAY1) %in% levels(model_obj$train$PAY1),
          as.character(PAY1),
          NA_character_
        ),
        levels = levels(model_obj$train$PAY1)
      ),
      AYEAR = as.numeric(AYEAR)
    ) %>%
    select(riss, mech_1, age_group_ag, AYEAR,
           sector_label, mxaisbr_H, mxaisbr_E, PAY1)
  
  # Predict
  log_preds <- suppressWarnings(
    predict(model_obj$model,
            newdata = pred_frame,
            type    = "response")
  )
  
  # Add TOTCHG_2022 as NA column if not present (states without charges)
  if (!"TOTCHG_2022" %in% names(df)) {
    df <- df %>% mutate(TOTCHG_2022 = NA_real_)
  }
  
  # Add estimated costs
  df <- df %>%
    mutate(
      TOTCHG_log_pred  = log_preds,
      TOTCHG_estimated = exp(log_preds) * smear,
      
      cost_source = case_when(
        !is.na(TOTCHG_2022)      ~ "Actual charges",
        !is.na(TOTCHG_estimated) ~ "Estimated (NY model)",
        TRUE                     ~ "Unavailable"
      ),
      
      cost_for_analysis = case_when(
        !is.na(TOTCHG_2022)      ~ TOTCHG_2022,
        !is.na(TOTCHG_estimated) ~ TOTCHG_estimated,
        TRUE                     ~ NA_real_
      )
    )
  
  n_actual    <- sum(!is.na(df$TOTCHG_2022),
                     na.rm = TRUE)
  n_estimated <- sum(is.na(df$TOTCHG_2022) &
                       !is.na(df$TOTCHG_estimated),
                     na.rm = TRUE)
  n_missing   <- sum(is.na(df$cost_for_analysis),
                     na.rm = TRUE)
  
  message("  Actual charges available:        ", n_actual)
  message("  Estimated (no actual charges):   ", n_estimated)
  
  message("  Estimated also computed for all: ",
          sum(!is.na(df$TOTCHG_estimated), na.rm = TRUE))
  
  message("  Cost unavailable (missing preds):", n_missing)
  message("  Mean estimated cost: $",
          format(round(mean(df$TOTCHG_estimated,
                            na.rm = TRUE)), big.mark = ","))
  
  message("  Mean cost for analysis: $",
          format(round(mean(df$cost_for_analysis,
                            na.rm = TRUE)), big.mark = ","))
  
  return(df)
}


