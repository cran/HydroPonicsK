#' Water Use Efficiency
#'
#' Computes Water Use Efficiency (WUE) as Yield per unit of water consumed.
#'
#' @param Yield Numeric vector. Crop yield values.
#' @param Water Numeric vector. Water consumption values.
#'
#' @return Numeric vector of WUE values.
#' @export
#'
#' @examples
#' water_use_efficiency(c(10, 12, 15), c(2, 3, 5))

water_use_efficiency <- function(Yield, Water){

  # Convert safely
  Yield <- as.numeric(Yield)
  Water <- as.numeric(Water)

  # Check equal length
  if (length(Yield) != length(Water)) {
    stop("Yield and Water must have the same length.")
  }

  # Remove NA pairs
  valid <- stats::complete.cases(Yield, Water)
  Yield <- Yield[valid]
  Water <- Water[valid]

  # Check for zero or negative water
  if (any(Water <= 0)) {
    stop("Water must be greater than 0 to compute WUE.")
  }

  Yield / Water
}
