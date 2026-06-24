#' Hydroponic Summary Statistics
#'
#' @param data Data frame
#' @param variable Variable name
#'
#' @return Summary statistics
#' @export
#' @importFrom stats sd
hydro_summary <- function(data, variable){

  x <- data[[variable]]

  data.frame(
    Mean = mean(x, na.rm = TRUE),
    SD   = stats::sd(x, na.rm = TRUE),
    Min  = min(x, na.rm = TRUE),
    Max  = max(x, na.rm = TRUE),
    CV   = (sd(x, na.rm=TRUE) /
              mean(x, na.rm=TRUE))*100
  )
}
