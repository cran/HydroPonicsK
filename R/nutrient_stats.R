#' Nutrient Solution Statistics
#'
#' Computes summary statistics for hydroponic nutrient solution parameters.
#'
#' @param data A data frame containing pH, EC_mScm, and Temp_C variables.
#'
#' @return A data frame with mean and standard deviation values.
#' @export
#'
#' @examples
#' nutrient_stats(lettuce_data)

nutrient_stats <- function(data){

  required_vars <- c("pH", "EC_mScm", "Temp_C")

  # Check required columns exist
  if (!all(required_vars %in% names(data))) {
    stop("Data must contain pH, EC_mScm, and Temp_C columns.")
  }

  # Extract variables
  pH <- data$pH
  EC <- data$EC_mScm
  Temp <- data$Temp_C

  # Check numeric
  if (!all(sapply(list(pH, EC, Temp), is.numeric))) {
    stop("All nutrient variables must be numeric.")
  }

  data.frame(
    Mean_pH   = mean(pH, na.rm = TRUE),
    SD_pH     = stats::sd(pH, na.rm = TRUE),

    Mean_EC   = mean(EC, na.rm = TRUE),
    SD_EC     = stats::sd(EC, na.rm = TRUE),

    Mean_Temp = mean(Temp, na.rm = TRUE),
    SD_Temp   = stats::sd(Temp, na.rm = TRUE)
  )
}
