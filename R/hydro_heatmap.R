#' Hydroponic Heatmap Visualization
#'
#' Creates a heatmap for hydroponic crop data.
#'
#' @param data A numeric matrix or data frame.
#' @return A heatmap plot.
#' @importFrom pheatmap pheatmap
#' @export
hydro_heatmap <- function(data){

  num <- data[sapply(data, is.numeric)]

  # remove zero variance columns (VERY IMPORTANT)
  sds <- sapply(num, stats::sd, na.rm = TRUE)
  num <- num[, sds > 0, drop = FALSE]

  if (ncol(num) < 2) {
    stop("Not enough variable variation for heatmap.")
  }

  corr <- stats::cor(num, use = "pairwise.complete.obs")

  # replace NA safely
  corr[is.na(corr)] <- 0

  pheatmap::pheatmap(corr)
}
