#' Diagnostic plots for an ANOVA (linear model or gls model)
#'
#' Panel A shows residuals against fitted values: the points should be
#' spread evenly around zero, with a similar spread in all groups (equal
#' variances). Panel B is a normal QQ plot of the residuals: the points
#' should lie close to the line (normally distributed residuals).
#' Pearson residuals are used: for an lm object they are the ordinary
#' residuals, for a gls object with a separate variance in each group they
#' are the residuals divided by the standard deviation of their group.
#'
#' @param fit lm or gls object
#' @return two-panel figure (ggarrange object)
plot_diagnostics <- function(fit) {
  diag_data <- data.frame(
    fitted = fitted(fit),
    residual = residuals(fit, type = "pearson")
  )

  plot_residuals <- ggplot(
    diag_data,
    aes(
      x = fitted,
      y = residual
    )
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    geom_point(alpha = 0.6) +
    labs(
      x = "Fitted values",
      y = "Residuals"
    )

  plot_qq <- ggplot(
    diag_data,
    aes(sample = residual)
  ) +
    stat_qq(alpha = 0.6) +
    stat_qq_line() +
    labs(
      x = "Theoretical quantiles",
      y = "Residuals"
    )

  ggpubr::ggarrange(
    plot_residuals,
    plot_qq,
    labels = c("A", "B"),
    ncol = 2
  )
}
