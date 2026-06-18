#' icarm: Interpretable, Accountable and Responsible Machine Learning
#'
#' @description
#' A general-purpose framework for Interpretable, Accountable and
#' Responsible Machine Learning (ICARM) that works with any clean
#' tabular data across any application domain.
#'
#' ## Quickstart
#' ```r
#' library(icarm)
#' m    <- icarm_fit(outcome ~ ., data = your_data)
#' ex   <- icarm_explain(m, data = your_data)
#' fair <- icarm_fairness(m, your_data, "outcome", "protected_col")
#' icarm_scorecard(m, test_data, outcome = "outcome")
#' ```
#'
#' ## Key differences from civic.icarm
#' - Extended model family: random forest, XGBoost, SVM
#' - Domain-neutral: no civic/political framing
#' - Three datasets spanning social science, healthcare, finance
#'
#' @references
#' Awe OO (2025) civic.icarm: A Unified R Framework for
#' Interpretable, Civic-Accountable and Responsible Machine Learning.
#' <https://cran.r-project.org/package=civic.icarm>
#'
#' Breiman L (2001) Random Forests.
#' <doi:10.1023/A:1010933404324>
#'
#' Chen T, Guestrin C (2016) XGBoost.
#' <doi:10.1145/2939672.2939785>
#'
#' @keywords internal
#' @name icarm-package
"_PACKAGE"

utils::globalVariables(c(
  "grp", "y", "y_hat", "ppos", "group",
  "acc", "acc_gap", "tpr", "tpr_gap", "fpr", "fpr_gap",
  "fnr", "tnr", "ppv", "rate_pos", "mean_prob",
  "dp_ratio", "eo_gap", "reference_group",
  "err", "se", "mae", "rmse", "mae_gap", "rmse_gap",
  "feature", "importance", "importance_scaled",
  "coefficient", "contribution", "variable",
  "model_name", "interpretability", "metric",
  "metric_label", "value", "accuracy", "balanced_acc",
  "f1", "precision", "recall", "auc", "r2",
  "max_acc_gap", "max_tpr_gap", "max_fpr_gap",
  "min_dp_ratio", "max_eo_gap", "di_pass", "eo_pass",
  "n_train", "threshold", "rate_positive",
  "mean_pred", "obs_freq", "bin", "bin_lower", "bin_upper",
  "Actual", "Predicted", "Freq", "n", "where", ".data"
))
