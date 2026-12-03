#' Chart theme used in the notebooks and the report
#'
#' Large type for screens and projectors, legend at the bottom.
#'
#' @param base_size Base font size in points.
#' @return A ggplot2 theme.
fs_theme <- function(base_size = 13) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = base_size),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.caption = ggplot2::element_text(size = base_size - 2, hjust = 0),
                   axis.line = ggplot2::element_line(linewidth = 0.4))
}

#' Okabe-Ito colours
#' @return A character vector of eight colours.
fs_colours <- function() {
  c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")
}
