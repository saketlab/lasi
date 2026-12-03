#' Ranked horizontal bar chart, one bar for each category
#'
#' Shows horizontal bars sorted by value, matching the figure style of
#' `nfhs1_plot_ranked_bar()` through `nfhs5_plot_ranked_bar()`. If `df` has
#' `<value>_low` and `<value>_high` columns (as from [lasi_svyby()]) and
#' `text = FALSE`, the chart draws 95% error bars automatically.
#'
#' @param df Data frame, usually the output of [lasi_svyby()] decoded with
#'   [lasi_decode()], or state-level output from [lasi_factsheet()].
#' @param value Column to plot (bare name).
#' @param category Column with the name of each bar. Default `stateid_label`.
#' @param fill Bar colour. Default `lasi_colours[["Urban"]]`.
#' @param text If `TRUE`, label each bar with `"12%"` and omit error bars.
#'   Default `FALSE`.
#' @return A `ggplot` object.
#' @seealso [theme_lasi()], [lasi_svyby()], [lasi_factsheet()]
#' @export
#'
#' @examples
#' df <- data.frame(state = c("Kerala", "Punjab", "Bihar", "Odisha"), pct = c(43, 38, 21, 24))
#' df$pct_low <- df$pct - 3
#' df$pct_high <- df$pct + 3
#' lasi_plot_ranked_bar(df, pct, category = state) + scale_y_percent()
lasi_plot_ranked_bar <- function(df, value, category = stateid_label,
                                 fill = lasi_colours[["Urban"]], text = FALSE) {
  v <- rlang::as_name(rlang::enquo(value))
  low <- paste0(v, "_low")
  high <- paste0(v, "_high")

  p <- ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder({{ category }}, {{ value }}), y = {{ value }})) +
    ggplot2::geom_col(fill = fill, width = 0.7)
  if (isTRUE(text)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.0f%%", {{ value }})),
      hjust = -0.15, size = 2.8
    )
  } else if (all(c(low, high) %in% names(df))) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data[[low]], ymax = .data[[high]]),
      width = 0.4, linewidth = 0.5
    )
  }
  p + ggplot2::coord_flip() + ggplot2::labs(x = NULL) + theme_lasi(base_size = 10)
}
