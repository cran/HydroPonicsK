#' Tukey HSD Test
#'
#' Performs Tukey Honest Significant Difference post-hoc test
#' on an ANOVA model.
#'
#' @param model An object of class "aov".
#'
#' @return A TukeyHSD object.
#' @export
#'
#' @examples
#' model <- hydro_anova(lettuce_data, "Height_cm", "Treatment")
#' hydro_tukey(model)

hydro_tukey <- function(model){

  # Check model class
  if (!inherits(model, "aov")) {
    stop("Input must be an ANOVA model of class 'aov'.")
  }

  stats::TukeyHSD(model)
}
