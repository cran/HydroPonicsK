#' Cluster Analysis
#'
#' Performs hierarchical clustering using Ward's method on scaled numeric variables.
#'
#' @param data A data frame containing numeric variables.
#'
#' @return An object of class "hclust".
#' @export
#'
#' @examples
#' hydro_cluster(lettuce_data)

hydro_cluster <- function(data){

  num <- data[sapply(data, is.numeric)]

  if (ncol(num) < 2) {
    stop("At least two numeric variables are required for clustering.")
  }

  dist_matrix <- stats::dist(scale(num))

  stats::hclust(
    dist_matrix,
    method = "ward.D2"
  )
}
