#' ANOVA table (type II tests) of a linear model or gls model
#'
#' For an lm object, the table shows F tests; for a gls object (a model
#' with a separate variance in each group), Wald chi-square tests.
#'
#' @param fit lm or gls object
#' @param caption table caption
#' @return kable table
anova_table <- function(fit, caption) {
  results <- car::Anova(fit, type = 2) |>
    data.frame() |>
    dplyr::mutate(
      dplyr::across(
        dplyr::starts_with("Pr.."),
        ~ format_p(.x)
      )
    )

  names(results) <- dplyr::recode(
    names(results),
    "Sum.Sq" = "Sum Sq",
    "F.value" = "F value",
    "Chisq" = "Chi-square",
    "Pr..F." = "P-value",
    "Pr..Chisq." = "P-value"
  )

  results |>
    kableExtra::kable(
      caption = caption,
      digits = 3
    ) |>
    kableExtra::kable_styling()
}
