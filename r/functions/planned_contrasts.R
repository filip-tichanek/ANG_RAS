#' The twelve planned comparisons of the design, as contrast vectors
#'
#' The comparisons are the ones marked in the figures of the investigator:
#' every genotype against HanSD within the same surgery (`*`), TGR/TG7371
#' against TGR within the same surgery (`#`), and 5/6 NX + ACF against the
#' sham operation within each genotype (`@`). The eight cells are the four
#' genotypes in sham-operated animals followed by the four genotypes in
#' 5/6 NX + ACF animals, which is the order used by `emmeans`.
#'
#' @return named list of contrast vectors of length eight
planned_contrasts <- function() {
  list(
    "TGR vs HanSD, sham-operated" = c(-1, 1, 0, 0, 0, 0, 0, 0),
    "TG7371 vs HanSD, sham-operated" = c(-1, 0, 1, 0, 0, 0, 0, 0),
    "TGR/TG7371 vs HanSD, sham-operated" = c(-1, 0, 0, 1, 0, 0, 0, 0),
    "TGR/TG7371 vs TGR, sham-operated" = c(0, -1, 0, 1, 0, 0, 0, 0),
    "TGR vs HanSD, 5/6 NX + ACF" = c(0, 0, 0, 0, -1, 1, 0, 0),
    "TG7371 vs HanSD, 5/6 NX + ACF" = c(0, 0, 0, 0, -1, 0, 1, 0),
    "TGR/TG7371 vs HanSD, 5/6 NX + ACF" = c(0, 0, 0, 0, -1, 0, 0, 1),
    "TGR/TG7371 vs TGR, 5/6 NX + ACF" = c(0, 0, 0, 0, 0, -1, 0, 1),
    "5/6 NX + ACF vs sham, HanSD" = c(-1, 0, 0, 0, 1, 0, 0, 0),
    "5/6 NX + ACF vs sham, TGR" = c(0, -1, 0, 0, 0, 1, 0, 0),
    "5/6 NX + ACF vs sham, TG7371" = c(0, 0, -1, 0, 0, 0, 1, 0),
    "5/6 NX + ACF vs sham, TGR/TG7371" = c(0, 0, 0, -1, 0, 0, 0, 1)
  )
}
