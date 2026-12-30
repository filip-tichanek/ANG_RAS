#' Twelve planned post-hoc contrasts after ANOVA, in males and in females
#'
#' The contrasts are the comparisons marked in the figures of the
#' investigator: every genotype against HanSD within the same surgery
#' (`*`), TGR/TG7371 against TGR within the same surgery (`#`), and 5/6 NX
#' + ACF against sham operation within each genotype (`@`). All contrasts
#' are calculated separately in males and in females. The table shows the
#' estimate with its unadjusted 95% CI in one column, and the P-value of
#' each comparison both unadjusted and after Holm correction for the
#' twelve comparisons of that sex. For models of log2-transformed
#' outcomes, estimates are back-transformed to ratios of geometric means.
#'
#' @param fit lm or gls object with formula
#'   `outcome ~ genotype * surgery * sex`
#' @param caption table caption
#' @return kable table
contrast_table <- function(fit, caption) {
  contr <- contrast(
    emmeans(fit, ~ genotype * surgery | sex),
    method = planned_contrasts()
  )

  p_holm <- summary(contr, adjust = "holm")$p.value

  results <- summary(
    contr,
    infer = TRUE,
    adjust = "none",
    type = "response"
  ) |>
    data.frame()

  ### log2 outcomes are back-transformed to ratios of geometric means,
  ### the other outcomes stay as differences
  if ("ratio" %in% names(results)) {
    estimate <- results$ratio
    estimate_name <- "Ratio [95% CI]"
  } else {
    estimate <- results$estimate
    estimate_name <- "Estimate [95% CI]"
  }

  ### rounded first, so that a tiny negative value does not print as -0.00
  results_table <- data.frame(
    results$contrast,
    results$sex,
    sprintf(
      "%.2f [%.2f, %.2f]",
      round(estimate, 2) + 0,
      round(results$lower.CL, 2) + 0,
      round(results$upper.CL, 2) + 0
    ),
    format_p(results$p.value),
    format_p(p_holm)
  )

  names(results_table) <- c(
    "Comparison", "Sex", estimate_name,
    "P-value (unadj.)", "P-value (adj.)"
  )

  results_table |>
    kableExtra::kable(caption = caption) |>
    kableExtra::kable_styling()
}
