#' Relative Growth Rate
#'
#' Computes the relative growth rate (RGR) based on initial and final
#' weight and time measurements.
#'
#' @param W1 Numeric. Initial weight (> 0).
#' @param W2 Numeric. Final weight (> 0).
#' @param T1 Numeric. Initial time.
#' @param T2 Numeric. Final time.
#'
#' @return Numeric value of relative growth rate.
#' @export
#'
#' @examples
#' relative_growth_rate(10, 20, 1, 5)

relative_growth_rate <- function(W1, W2, T1, T2) {

  # Convert safely to numeric
  W1 <- as.numeric(W1)
  W2 <- as.numeric(W2)
  T1 <- as.numeric(T1)
  T2 <- as.numeric(T2)

  # Validation checks
  if (any(c(W1, W2) <= 0, na.rm = TRUE)) {
    stop("W1 and W2 must be > 0 for log transformation.")
  }

  if (T1 == T2) {
    stop("T1 and T2 must not be equal (division by zero).")
  }

  (log(W2) - log(W1)) / (T2 - T1)
}
