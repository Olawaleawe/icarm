# ============================================================
# icarm: Cross-validation
# ============================================================

#' Stratified k-fold cross-validation
#'
#' @description
#' Performs stratified (for classification) or random (for regression)
#' k-fold cross-validation and returns per-fold metrics together with
#' mean and standard deviation. Useful for stable model evaluation without
#' a held-out test set.
#'
#' @param formula A model formula.
#' @param data A data frame.
#' @param model Character model type (default `"auto"`).
#' @param folds Integer. Number of folds (default 5).
#' @param seed Integer seed (default 2025).
#' @param ... Additional arguments forwarded to [icarm_fit()].
#'
#' @return An `icarm_cv` object with elements `fold_metrics` (per-fold
#'   tibble), `summary` (mean ± SD tibble), `task`, and `model`.
#'
#' @export
#'
#' @examples
#' cv <- icarm_cv(Species ~ ., iris, model = "cart", folds = 5L)
#' print(cv)
icarm_cv <- function(formula, data, model = "auto", folds = 5L,
                     seed = 2025L, ...) {
  set.seed(seed)
  n       <- nrow(data)
  outcome <- all.vars(formula)[1L]
  folds   <- as.integer(folds)
  y       <- data[[outcome]]
  task    <- .detect_task(y)

  ## Create fold indices
  if (task %in% c("binary", "multiclass")) {
    ## Stratified
    fold_ids <- rep(NA_integer_, n)
    for (lv in unique(y)) {
      idx <- which(y == lv)
      idx <- sample(idx)
      fold_ids[idx] <- ((seq_along(idx) - 1L) %% folds) + 1L
    }
  } else {
    fold_ids <- sample(rep(seq_len(folds), length.out = n))
  }

  fold_results <- purrr::map_dfr(seq_len(folds), function(k) {
    tr_idx <- which(fold_ids != k)
    va_idx <- which(fold_ids == k)
    m <- tryCatch(
      icarm_fit(formula, data[tr_idx, , drop = FALSE],
                model = model, seed = seed + k, ...),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)

    y_true <- data[[outcome]][va_idx]
    va_dat <- data[va_idx, , drop = FALSE]

    met <- tryCatch({
      if (task == "regression") {
        yh <- predict.icarm_model(m, va_dat)
        tibble::tibble(
          fold = k, mae  = mean(abs(as.numeric(y_true) - yh), na.rm=TRUE),
          rmse = sqrt(mean((as.numeric(y_true) - yh)^2, na.rm=TRUE)),
          r2   = 1 - sum((as.numeric(y_true)-yh)^2) /
                     sum((as.numeric(y_true)-mean(as.numeric(y_true)))^2))
      } else {
        yh   <- predict.icarm_model(m, va_dat, type = "class")
        yp   <- tryCatch(predict.icarm_model(m, va_dat, type = "prob"),
                         error = function(e) NULL)
        auc_val <- if (!is.null(yp) && task == "binary" &&
                       requireNamespace("pROC", quietly=TRUE)) {
          pos <- m$positive
          pROC::auc(pROC::roc(as.integer(y_true == pos),
                               yp[, pos], quiet = TRUE))[[1L]]
        } else NA_real_
        acc <- mean(yh == y_true, na.rm = TRUE)
        tibble::tibble(fold = k, accuracy = acc,
                       balanced_acc = .balanced_acc(y_true, yh),
                       f1 = .macro_f1(y_true, yh), auc = auc_val)
      }
    }, error = function(e) NULL)
    met
  })

  ## Summary
  metric_cols <- setdiff(names(fold_results), "fold")
  cv_summary <- purrr::map_dfr(metric_cols, function(mc) {
    vals <- fold_results[[mc]]
    tibble::tibble(metric = mc,
                   mean   = mean(vals, na.rm = TRUE),
                   sd     = stats::sd(vals, na.rm = TRUE))
  })

  structure(
    list(fold_metrics = fold_results, summary = cv_summary,
         task = task, model = model, folds = folds),
    class = "icarm_cv"
  )
}

#' @export
print.icarm_cv <- function(x, ...) {
  cat(.icarm_rule("icarm_cv"), "\n")
  cat(sprintf("  Model  : %s  |  Task: %s  |  Folds: %d\n",
              x$model, x$task, x$folds))
  cat("\n  Mean (SD) across folds:\n")
  for (i in seq_len(nrow(x$summary))) {
    r <- x$summary[i, ]
    cat(sprintf("    %-18s %.4f  (SD %.4f)\n",
                r$metric, r$mean, r$sd))
  }
  invisible(x)
}

## Internal helpers
.balanced_acc <- function(y_true, y_pred) {
  levs <- levels(factor(y_true))
  tprs <- purrr::map_dbl(levs, function(lv) {
    idx <- y_true == lv
    if (sum(idx) == 0L) return(NA_real_)
    mean(y_pred[idx] == lv, na.rm = TRUE)
  })
  mean(tprs, na.rm = TRUE)
}

.macro_f1 <- function(y_true, y_pred) {
  levs <- levels(factor(y_true))
  f1s  <- purrr::map_dbl(levs, function(lv) {
    tp <- sum(y_pred == lv & y_true == lv)
    fp <- sum(y_pred == lv & y_true != lv)
    fn <- sum(y_pred != lv & y_true == lv)
    if (tp == 0L) return(0)
    2 * tp / (2 * tp + fp + fn)
  })
  mean(f1s, na.rm = TRUE)
}
