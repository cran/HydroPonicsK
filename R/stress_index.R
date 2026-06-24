#' Stress Tolerance Index
#'
#' Computes the Stress Tolerance Index (STI) for yield under stress
#' and non-stress conditions.
#'
#' @param Ys Numeric vector. Yield under stress condition.
#' @param Yp Numeric vector. Yield under non-stress (optimal) condition.
#'
#' @return Numeric vector of STI values.
#' @export
#'
#' @examples
#' stress_tolerance_index(c(10, 12, 9), c(15, 18, 14))

stress_tolerance_index <- function(Ys, Yp){

  # Convert safely
  Ys <- as.numeric(Ys)
  Yp <- as.numeric(Yp)

  # Check equal length
  if (length(Ys) != length(Yp)) {
    stop("Ys and Yp must have the same length.")
  }

  # Remove NA pairs
  valid <- stats::complete.cases(Ys, Yp)
  Ys <- Ys[valid]
  Yp <- Yp[valid]

  # Check positive values
  if (any(Yp <= 0)) {
    stop("Yp must contain only positive values.")
  }

  # STI formula (standard form)
  (Ys * Yp) / (mean(Yp)^2)
}
