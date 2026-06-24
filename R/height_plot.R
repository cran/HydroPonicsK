utils::globalVariables(c("Treatment", "Height_cm"))
#' Plant Height Plot
#'
#' @param data Data frame
#' @return Plot
#' @export

height_plot <- function(data){

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = Treatment,
      y = Height_cm,
      fill = Treatment
    )
  ) +
    ggplot2::geom_boxplot() +
    ggplot2::theme_bw()
}
