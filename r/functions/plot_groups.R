#' Boxplot with individual animals (beeswarm) for the experimental groups
#'
#' Boxes (no fill, semi-transparent outline in the group colour) show
#' median and interquartile range, whiskers extend to the most extreme
#' values within 1.5 IQR, and each point is one animal (transparent fill,
#' opaque outline). Points that would spread wider than 0.9 of the space
#' of one group are wrapped back inside it (`corral = "wrap"`), so they
#' never leave the plot or overlap the neighbouring group. The genotype is
#' given on the x axis and the surgery (or the day) by the two panels, so
#' the plot needs no legend. Significance symbols of the planned
#' comparisons can be printed above the groups.
#'
#' @param data data frame of one variable and one sex, with columns
#'   `genotype`, `group`, `value` and the panel variable
#' @param y_label y-axis label
#' @param colors named vector of colours for the groups (names = group codes)
#' @param log_scale if TRUE, the y-axis uses log2 scale
#' @param sqrt_scale if TRUE, the y-axis uses a square-root scale with
#'   breaks 0, 0.5, 1, 2, 4, 6, 8 and 10, so that both the low scores of
#'   day +12 and the high scores of day +19 stay readable
#' @param facet name of the column shown by the panels, `surgery` or `day`
#' @param symbols data frame of the sex plotted here, with `genotype`, the
#'   panel column and `symbol`; NULL prints no symbols
#' @return ggplot object
plot_groups <- function(data, y_label, colors, log_scale = FALSE,
                        sqrt_scale = FALSE, facet = "surgery",
                        symbols = NULL) {
  myplot <- data |>
    ggplot(
      aes(
        x = genotype,
        y = value,
        colour = group
      )
    ) +
    geom_boxplot(
      aes(
        colour = stage(
          group,
          after_scale = scales::alpha(colour, 0.75)
        )
      ),
      fill = NA,
      width = 0.6,
      linewidth = 0.4,
      outlier.shape = NA
    ) +
    ggbeeswarm::geom_beeswarm(
      aes(fill = group),
      shape = 21,
      size = 1.4,
      stroke = 0.25,
      cex = 2.6,
      corral = "wrap",
      corral.width = 0.9
    ) +
    facet_wrap(
      as.formula(paste("~", facet)),
      nrow = 1,
      labeller = as_labeller(
        c(
          sham = "Sham-operated",
          nx_acf = "5/6 NX + ACF",
          `+12` = "Day +12",
          `+19` = "Day +19"
        )
      )
    ) +
    scale_colour_manual(values = colors) +
    scale_fill_manual(values = scales::alpha(colors, 0.25)) +
    scale_x_discrete(
      labels = c(
        han_sd = "HanSD",
        tgr = "TGR",
        tg7371 = "TG7371",
        tgr_tg7371 = "TGR/TG7371"
      )
    ) +
    labs(
      x = NULL,
      y = y_label
    ) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(
        size = 9,
        angle = 45,
        hjust = 1,
        vjust = 1
      ),
      axis.text.y = element_text(size = 10),
      axis.title.y = element_text(size = 11),
      strip.text = element_text(size = 10),
      panel.spacing.x = unit(8, "pt"),
      plot.margin = margin(16, 5, 5, 5)
    )

  if (log_scale) {
    myplot <- myplot +
      scale_y_continuous(
        transform = "log2",
        breaks = scales::breaks_extended(n = 6),
        expand = expansion(mult = c(0.05, 0.15))
      )
  } else if (sqrt_scale) {
    myplot <- myplot +
      scale_y_continuous(
        transform = "sqrt",
        breaks = c(0, 0.5, 1, 2, 4, 6, 8, 10),
        expand = expansion(mult = c(0.05, 0.15))
      )
  } else {
    myplot <- myplot +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.15)))
  }

  ### the symbols are placed just above the highest animal of the group
  if (!is.null(symbols)) {
    ### the same factor levels as the data, so that the symbols do not
    ### change the order of the panels
    symbols$genotype <- factor(
      symbols$genotype,
      levels = levels(data$genotype)
    )
    symbols[[facet]] <- factor(
      symbols[[facet]],
      levels = levels(data[[facet]])
    )

    ### the plain asterisk is drawn small and high in the line, so the
    ### heavy asterisk is used instead: it sits at the same height as #
    ### and @ and is the only asterisk that stays legible at this size
    symbol_positions <- data |>
      dplyr::group_by(genotype, .data[[facet]]) |>
      dplyr::summarise(value = max(value), .groups = "drop") |>
      dplyr::inner_join(symbols, by = c("genotype", facet)) |>
      dplyr::mutate(
        symbol = gsub("*", "\u2731", symbol, fixed = TRUE)
      ) |>
      data.frame()

    myplot <- myplot +
      geom_text(
        data = symbol_positions,
        aes(x = genotype, y = value, label = symbol),
        colour = "black",
        size = 2.8,
        vjust = -0.6,
        inherit.aes = FALSE
      )
  }

  myplot
}
