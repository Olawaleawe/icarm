# ============================================================
# icarm: Data drift detection
# ============================================================

#' Detect data drift between training and new data
#'
#' @description
#' Detects covariate drift between a training dataset and new (deployment)
#' data using the Population Stability Index (PSI) for numeric features and
#' chi-square tests for categorical features. PSI > 0.2 indicates significant
#' drift; 0.1-0.2 indicates moderate drift; < 0.1 indicates no significant
#' drift.
#'
#' @param object An `icarm_model` from [icarm_fit()].
#' @param train_data Training data frame (reference distribution).
#' @param new_data New data frame (deployment distribution).
#' @param n_bins Integer. Number of bins for PSI computation (default 10).
#'
#' @return An `icarm_drift` object with a tibble containing columns
#'   `feature`, `method`, `statistic`, `psi_flag` (none/moderate/high).
#'
#' @export
#'
#' @examples
#' sp    <- icarm_split(iris, seed = 2025)
#' m     <- icarm_fit(Sepal.Length ~ ., sp$train, model = "linear")
#' drift <- icarm_drift(m, sp$train, sp$test)
#' print(drift)
icarm_drift <- function(object, train_data, new_data, n_bins = 10L) {
  .check_icarm(object)
  features <- object$feature_names
  n_bins   <- as.integer(n_bins)

  drift_tbl <- purrr::map_dfr(features, function(feat) {
    tr <- train_data[[feat]]
    nw <- new_data[[feat]]
    if (is.null(tr) || is.null(nw)) return(NULL)

    if (is.numeric(tr)) {
      ## PSI for numeric features
      breaks <- unique(stats::quantile(tr,
                 probs = seq(0, 1, length.out = n_bins + 1L), na.rm = TRUE))
      if (length(breaks) < 3L) return(NULL)
      breaks[1L]           <- -Inf
      breaks[length(breaks)] <-  Inf
      p_tr <- as.numeric(table(cut(tr, breaks, include.lowest = TRUE))) /
                length(tr)
      p_nw <- as.numeric(table(cut(nw, breaks, include.lowest = TRUE))) /
                length(nw)
      p_tr[p_tr == 0] <- 1e-4; p_nw[p_nw == 0] <- 1e-4
      psi  <- sum((p_nw - p_tr) * log(p_nw / p_tr))
      tibble::tibble(
        feature   = feat,
        method    = "PSI",
        statistic = round(psi, 4L),
        psi_flag  = dplyr::case_when(
          psi < 0.1  ~ "none",
          psi < 0.2  ~ "moderate",
          TRUE       ~ "high")
      )
    } else {
      ## Chi-square for categorical features
      lvs <- union(levels(factor(tr)), levels(factor(nw)))
      f_tr <- table(factor(tr, levels = lvs))
      f_nw <- table(factor(nw, levels = lvs))
      tryCatch({
        ct <- rbind(f_tr, f_nw)
        cs <- suppressWarnings(stats::chisq.test(ct))
        tibble::tibble(
          feature   = feat,
          method    = "chi-square",
          statistic = round(cs$statistic, 4L),
          psi_flag  = dplyr::case_when(
            cs$p.value > 0.05 ~ "none",
            cs$p.value > 0.01 ~ "moderate",
            TRUE              ~ "high")
        )
      }, error = function(e) NULL)
    }
  })

  structure(
    list(drift = drift_tbl, model = object,
         n_train = nrow(train_data), n_new = nrow(new_data)),
    class = "icarm_drift"
  )
}

#' @export
print.icarm_drift <- function(x, ...) {
  cat(.icarm_rule("icarm_drift"), "\n")
  cat(sprintf("  Reference: %d obs  |  New: %d obs\n",
              x$n_train, x$n_new))
  cat(sprintf("  Features checked: %d\n", nrow(x$drift)))
  high <- sum(x$drift$psi_flag == "high",   na.rm = TRUE)
  mod  <- sum(x$drift$psi_flag == "moderate", na.rm = TRUE)
  cat(sprintf("  High drift: %d  |  Moderate: %d  |  None: %d\n",
              high, mod, nrow(x$drift) - high - mod))
  if (high > 0L) {
    cat("\n  High-drift features:\n")
    hi_feats <- x$drift[x$drift$psi_flag == "high", ]
    for (i in seq_len(nrow(hi_feats)))
      cat(sprintf("    %-22s %s = %.4f\n",
                  hi_feats$feature[i], hi_feats$method[i],
                  hi_feats$statistic[i]))
  }
  invisible(x)
}
