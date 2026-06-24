#' Correlation Matrix
#'
#' Computes a correlation matrix for numeric variables in a dataset.
#'
#' @param data A data frame containing numeric variables.
#'
#' @return A correlation matrix.
#' @export
#'
#' @examples
#' hydro_correlation(lettuce_data)

hydro_correlation <- function(data){

  # Select numeric columns
  num <- data[sapply(data, is.numeric)]

  # Validation checks
  if (ncol(num) < 2) {
    stop("At least two numeric variables are required for correlation analysis.")
  }

  # Correlation matrix
  stats::cor(
    num,
    use = "complete.obs"
  )
}
