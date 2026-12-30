#' Save a ggplot to gitignore/figures as PDF (never overwrites)
#'
#' The figure is saved only when the PDF does not exist yet. To regenerate
#' a figure, delete the PDF manually first.
#'
#' @param plot_obj ggplot object
#' @param plot_name file name without extension (e.g. "fig_x01")
#' @param width,height figure size in inches (same as in the chunk)
#' @return the plot object (so it is printed in the report)
save_plot <- function(plot_obj, plot_name, width, height) {
  figure_path <- paste0("gitignore/figures/", plot_name, ".pdf")
  if (!file.exists(figure_path)) {
    ggsave(
      figure_path,
      plot = plot_obj,
      device = cairo_pdf,
      width = width, height = height,
      units = "in")
  }
  return(plot_obj)
}
