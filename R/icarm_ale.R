# ============================================================
# icarm: Accumulated Local Effects (ALE) profiles
# ============================================================

#' Accumulated Local Effects profile
#'
#' @description
#' Computes an Accumulated Local Effects (ALE) profile for a single feature.
#' ALE measures the main effect of a feature on predictions by accumulating
#' local differences in predictions within narrow intervals, making it
#' unbiased for correlated predictors (unlike PDPs).
#'
#' @param object An `icarm_model` from [icarm_fit()].
#' @param data A data frame used for computation.
#' @param feature Character. Name of the feature to profile.
#' @param n_intervals Integer. Number of intervals for numeric features
#'   (default 20).
#' @param seed Integer seed (default 2025).
#'
#' @return An `icarm_ale` object with element `ale` (a tibble with columns
#'   `feature_value`, `ale_effect`, `n`).
#'
#' @export
#'
#' @examples
#' m   <- icarm_fit(Sepal.Length ~ ., iris, model = "linear")
#' ale <- icarm_ale(m, iris, feature = "Petal.Length")
#' print(ale)
icarm_ale <- function(object, data, feature, n_intervals = 20L, seed = 2025L) {
  .check_icarm(object)
  if (!feature %in% object$feature_names)
    rlang::abort(paste0("'", feature, "' is not a model feature."))

  set.seed(seed)
  vals       <- data[[feature]]
  is_numeric <- is.numeric(vals)
  pred_fn    <- .make_pred_fn(object)

  if (is_numeric) {
    breaks <- unique(stats::quantile(vals,
               probs = seq(0, 1, length.out = as.integer(n_intervals) + 1L),
               na.rm = TRUE))
    k      <- length(breaks) - 1L
    ale_df <- purrr::map_dfr(seq_len(k), function(j) {
      idx <- which(vals >= breaks[j] & vals <= breaks[j + 1L])
      if (length(idx) < 2L) return(NULL)
      sub <- data[idx, , drop = FALSE]

      sub_lo           <- sub
      sub_lo[[feature]] <- breaks[j]
      sub_hi           <- sub
      sub_hi[[feature]] <- breaks[j + 1L]

      delta <- mean(pred_fn(sub_hi) - pred_fn(sub_lo), na.rm = TRUE)
      tibble::tibble(
        feature_value = (breaks[j] + breaks[j + 1L]) / 2,
        delta         = delta,
        n             = length(idx)
      )
    })
    ale_df <- ale_df |>
      dplyr::mutate(ale_effect = cumsum(delta) - mean(cumsum(delta)))
  } else {
    levs   <- levels(factor(vals))
    ref    <- levs[1L]
    ale_df <- purrr::map_dfr(levs[-1L], function(lv) {
      idx <- which(as.character(vals) %in% c(ref, lv))
      if (length(idx) < 2L) return(NULL)
      sub <- data[idx, , drop = FALSE]
      sub_ref       <- sub; sub_ref[[feature]] <- ref
      sub_lv        <- sub; sub_lv[[feature]]  <- lv
      delta <- mean(pred_fn(sub_lv) - pred_fn(sub_ref), na.rm = TRUE)
      tibble::tibble(feature_value = lv, delta = delta, n = length(idx))
    })
    if (!is.null(ale_df) && nrow(ale_df) > 0L) {
      ale_df <- ale_df |>
        dplyr::mutate(ale_effect = delta - mean(delta))
    }
  }

  structure(
    list(ale = ale_df, feature = feature, model = object,
         is_numeric = is_numeric),
    class = "icarm_ale"
  )
}

#' @export
print.icarm_ale <- function(x, ...) {
  cat(.icarm_rule("icarm_ale"), "\n")
  cat(sprintf("  Feature : %s (%s)\n", x$feature,
              if (x$is_numeric) "numeric" else "categorical"))
  cat(sprintf("  Model   : %s / %s\n", x$model$task, x$model$model))
  cat(sprintf("  Intervals: %d\n", nrow(x$ale)))
  cat(sprintf("  ALE range: [%.4f, %.4f]\n",
              min(x$ale$ale_effect, na.rm = TRUE),
              max(x$ale$ale_effect, na.rm = TRUE)))
  invisible(x)
}
