#' Format a P-value for a results table
#'
#' Values below 0.001 are shown as "<0.001", the others with three
#' decimals. This replaces format.pval(), which prints a P-value of
#' 0.0026 as "0.00" when the same column also holds values below 0.001.
#'
#' @param p vector of P-values
#' @return character vector
format_p <- function(p) {
  dplyr::if_else(
    p < 0.001,
    "<0.001",
    formatC(p, format = "f", digits = 3)
  )
}
