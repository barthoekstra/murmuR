#' Convert seconds to hh:mm:ss string
#'
#' @param seconds An numeric number of seconds
#' @return A character vector of the time formatted as "hh:mm:ss"
#' @keywords internal
hms <- function(seconds) {
  seconds <- round(seconds)
  h <- seconds %/% 3600
  m <- seconds %/% 60 %% 60
  s <- seconds %% 60
  sprintf("%02d:%02d:%02d", h, m, s)
}

#' Read a compressed RDS file in parallel using pigz
#'
#' A faster alternative to [readRDS()] for pigz-compressed RDS files. Uses
#' multiple CPU cores for decompression via `pigz`.
#'
#' @param file Character string. Path to the compressed RDS file.
#' @param mc.cores Integer. Number of cores to use for decompression.
#'   Defaults to `min(parallel::detectCores(), 4)`.
#'
#' @return The R object stored in the file.
#' @keywords internal
mcreadRDS <- function(file, mc.cores = min(parallel::detectCores(), 4)) {
  con <- pipe(paste0("pigz -d -c -p", mc.cores, " ", file))
  object <- readRDS(file = con)
  close(con)
  return(object)
}

#' Coefficient of variation
#'
#' @param x Numeric vector.
#' @param na.rm Logical; if `TRUE`, NAs are removed before computation.
#'   Defaults to `FALSE`.
#'
#' @return A single numeric value: `sd(x) / mean(x)`.
#' @keywords internal
cv <- function(x, na.rm = FALSE) {
  sd(x, na.rm = na.rm) / mean(x, na.rm = na.rm)
}

#' Coefficient of determination (R-squared)
#'
#' @param x Numeric vector of observed values.
#' @param y Numeric vector of predicted values.
#'
#' @return A single numeric value: `cor(x, y)^2`.
#' @keywords internal
rsq <- function(x, y) cor(x, y)^2

#' Identify dominated solutions in a multi-objective matrix
#'
#' Returns a logical vector indicating which rows of `mat` are dominated
#' by at least one other row, given the direction (minimize/maximize) implied
#' by each column's metric name.
#'
#' Metrics named in `minimize_metrics` are assumed to be minimised (lower is
#' better); those in `maximize_metrics` are maximised (higher is better).
#'
#' @param mat A numeric matrix whose columns are metric scores and whose rows
#'   are solutions. Column names must match known metric names.
#'
#' @return A logical vector of length `nrow(mat)`. `TRUE` means the row is
#'   dominated by at least one other row.
#'
#' @keywords internal
is_dominated <- function(mat) {
  minimize_metrics <- c(
    "regr.rmse",
    "regr.nightsneeded", "regr.nightsneededlowalt"
  )
  maximize_metrics <- c(
    "regr.rsq",
    "regr.peaknights", "regr.peaknightslowalt",
    "regr.propmig", "regr.propmiglowalt",
    "regr.propmigrtt", "regr.propmiglowaltrtt",
    "regr.peakhours", "regr.peakhourslowalt",
    "regr.nightsneededrtt", "regr.nightsneededlowaltrtt"
  )

  colnames_mat <- colnames(mat)
  maximize <- colnames_mat %in% maximize_metrics
  minimize <- colnames_mat %in% minimize_metrics

  if (!all(maximize | minimize)) {
    unknown <- colnames_mat[!(maximize | minimize)]
    stop("Unknown metric direction for: ", paste(unknown, collapse = ", "))
  }

  n <- nrow(mat)
  dominated <- logical(n)

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i != j) {
        better_equal  <- logical(ncol(mat))
        strictly_better <- logical(ncol(mat))

        for (k in seq_len(ncol(mat))) {
          if (maximize[k]) {
            better_equal[k]    <- mat[j, k] >= mat[i, k]
            strictly_better[k] <- mat[j, k] >  mat[i, k]
          } else {
            better_equal[k]    <- mat[j, k] <= mat[i, k]
            strictly_better[k] <- mat[j, k] <  mat[i, k]
          }
        }

        if (all(better_equal) && any(strictly_better)) {
          dominated[i] <- TRUE
          break
        }
      }
    }
  }

  return(dominated)
}
