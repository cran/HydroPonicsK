#' One-Way ANOVA
#'
#' Performs one-way analysis of variance (ANOVA) for a response variable
#' across treatment groups.
#'
#' @param data A data frame.
#' @param response Character. Name of response variable.
#' @param treatment Character. Name of treatment/grouping variable.
#'
#' @return An object of class "aov".
#' @export
#'
#' @examples
#' hydro_anova(lettuce_data, "Height_cm", "Treatment")

hydro_anova <- function(data, response, treatment){

  # Check columns exist
  if (!all(c(response, treatment) %in% names(data))) {
    stop("Response or treatment variable not found in data.")
  }

  fml <- stats::as.formula(
    paste(response, "~", treatment)
  )

  stats::aov(fml, data = data)
}
