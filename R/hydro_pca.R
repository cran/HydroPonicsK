#' Principal Component Analysis for Hydroponic Data
#'
#' Performs principal component analysis on hydroponic crop data.
#'
#' @param data A numeric data frame or matrix.
#' @return A PCA object produced by prcomp().
#' @importFrom stats prcomp
#' @export
hydro_pca <- function(data){

  # Select numeric columns
  num <- data[sapply(data, is.numeric)]

  # Remove zero variance columns (CRITICAL FIX)
  sds <- sapply(num, function(x) stats::sd(x, na.rm = TRUE))
  num <- num[, sds > 0, drop = FALSE]

  # Validation check
  if (ncol(num) < 2) {
    stop("At least two numeric variables with variation are required for PCA.")
  }

  stats::prcomp(num, scale. = TRUE)
}
