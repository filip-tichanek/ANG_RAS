#' Significance symbols of the planned comparisons, for the figures
#'
#' The symbols are the ones used in the figures of the investigator: `*`
#' for the difference from HanSD within the same surgery, `#` for
#' TGR/TG7371 against TGR within the same surgery and `@` for 5/6 NX + ACF
#' against the sham operation of the same genotype. A symbol is given when
#' the Holm-adjusted P-value of that comparison, corrected within the sex,
#' is below 0.05. The symbol is placed on the group that is being compared,
#' not on the reference group.
#'
#' @param fit lm or gls object with formula
#'   `outcome ~ genotype * surgery * sex`
#' @return data frame with `genotype`, `surgery`, `sex` and `symbol`
group_symbols <- function(fit) {
  ### the group each comparison is marked on, and its symbol
  marks <- data.frame(
    contrast = names(planned_contrasts()),
    genotype = c(
      "tgr", "tg7371", "tgr_tg7371", "tgr_tg7371",
      "tgr", "tg7371", "tgr_tg7371", "tgr_tg7371",
      "han_sd", "tgr", "tg7371", "tgr_tg7371"
    ),
    surgery = c(
      rep("sham", 4),
      rep("nx_acf", 4),
      rep("nx_acf", 4)
    ),
    symbol = c("*", "*", "*", "#", "*", "*", "*", "#", "@", "@", "@", "@")
  )

  contr <- contrast(
    emmeans(fit, ~ genotype * surgery | sex),
    method = planned_contrasts()
  )

  summary(contr, adjust = "holm") |>
    data.frame() |>
    dplyr::filter(p.value < 0.05) |>
    dplyr::left_join(marks, by = "contrast") |>
    dplyr::group_by(genotype, surgery, sex) |>
    dplyr::summarise(
      symbol = paste(symbol, collapse = ""),
      .groups = "drop"
    ) |>
    data.frame()
}
