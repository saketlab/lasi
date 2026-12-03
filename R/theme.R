#' Named colours for LASI aging study plots
#'
#' A named character vector from the Wong (2011) colorblind-safe palette
#' covering common demographic groups, age bands, chronic conditions, and
#' MPCE quintiles in LASI analyses.
#'
#' @format A named character vector.
#' @return A named character vector of hex colour codes.
#' @seealso [lasi_palettes], [scale_fill_lasi()], [scale_colour_lasi()]
#' @export
#'
#' @examples
#' lasi_colours["Urban"]
#' lasi_colours[c("Poorest", "Richest")]
lasi_colours <- c(
  Urban = "#0072B2",
  Rural = "#009E73",
  Male = "#0072B2",
  Female = "#D55E00",
  "45-49" = "#EFF3FF",
  "50-54" = "#BDD7E7",
  "55-59" = "#6BAED6",
  "60-64" = "#3182BD",
  "65-69" = "#08519C",
  "70-74" = "#062A5E",
  "75-79" = "#041B3F",
  "80+" = "#021020",
  Hypertension = "#D55E00",
  Diabetes = "#0072B2",
  "Heart disease" = "#CC79A7",
  Stroke = "#E69F00",
  Arthritis = "#009E73",
  Cancer = "#F0E442",
  Poorest = "#1A9850",
  Poorer = "#91CF60",
  Middle = "#FEE08B",
  Richer = "#FC8D59",
  Richest = "#D73027"
)


#' Curated palettes for LASI visualisations
#'
#' A named list of character vectors matching the palette family shared across
#' `nfhs1` through `nfhs5` and `lasi`.
#'
#' @format A named list of character vectors.
#' @return A named list of character vectors of hex colour codes.
#' @seealso [lasi_colours], [scale_fill_lasi()], [scale_fill_lasi_c()]
#' @export
#'
#' @examples
#' lasi_palettes$qualitative
#' lasi_palettes$diverging_spectral
lasi_palettes <- list(
  qualitative = c(
    "#E69F00", "#56B4E9", "#009E73", "#F0E442",
    "#0072B2", "#D55E00", "#CC79A7", "#000000"
  ),
  sequential_blue = c("#EFF3FF", "#BDD7E7", "#6BAED6", "#3182BD", "#08519C"),
  sequential_warm = c("#FFFFB2", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
  sequential_green = c("#EDF8E9", "#BAE4B3", "#74C476", "#31A354", "#006D2C"),
  diverging = c(
    "#2166AC", "#4393C3", "#92C5DE", "#F7F7F7",
    "#F4A582", "#D6604D", "#B2182B"
  ),
  diverging_spectral = c(
    "#D53E4F", "#F46D43", "#FDAE61", "#FFFFBF",
    "#E6F598", "#ABDDA4", "#3288BD"
  ),
  diverging_rdylbu = c(
    "#D73027", "#F46D43", "#FDAE61", "#FFFFBF",
    "#ABD9E9", "#74ADD1", "#4575B4"
  ),
  diverging_piyg = c(
    "#C51B7D", "#DE77AE", "#F1B6DA", "#F7F7F7",
    "#B8E186", "#7FBC41", "#4D9221"
  ),
  diverging_prgn = c(
    "#762A83", "#9970AB", "#C2A5CF", "#F7F7F7",
    "#ACD39E", "#5AAE61", "#1B7837"
  ),
  diverging_brbg = c(
    "#8C510A", "#BF812D", "#DFC27D", "#F5F5F5",
    "#80CDC1", "#35978F", "#01665E"
  )
)


.lasi_pal <- function(palette) {
  if (is.character(palette) && length(palette) == 1L &&
    palette %in% names(lasi_palettes)) {
    lasi_palettes[[palette]]
  } else if (is.character(palette) && length(palette) > 1L) {
    palette
  } else {
    cli::cli_abort(c(
      "!" = paste0(
        "{.arg palette} must be a name in {.fn lasi_palettes} ",
        "or a character vector of colours."
      ),
      "i" = "Available names: {.val {names(lasi_palettes)}}"
    ))
  }
}


#' Discrete fill scale for LASI plots
#'
#' @param palette Name from [lasi_palettes] or a character vector of colours.
#'   Default `"qualitative"`.
#' @param ... Passed to [ggplot2::scale_fill_manual()].
#' @return A ggplot2 scale.
#' @seealso [scale_colour_lasi()], [scale_fill_lasi_c()], [lasi_palettes]
#' @export
scale_fill_lasi <- function(palette = "qualitative", ...) {
  ggplot2::scale_fill_manual(values = .lasi_pal(palette), ...)
}


#' Discrete colour scale for LASI plots
#'
#' @inheritParams scale_fill_lasi
#' @return A ggplot2 scale.
#' @export
scale_colour_lasi <- function(palette = "qualitative", ...) {
  ggplot2::scale_colour_manual(values = .lasi_pal(palette), ...)
}


#' Continuous fill scale for LASI plots
#'
#' @param palette Name from [lasi_palettes] or a character vector of colours.
#'   Default `"sequential_blue"`.
#' @param ... Passed to [ggplot2::scale_fill_gradientn()].
#' @return A ggplot2 scale.
#' @seealso [scale_fill_lasi()], [scale_colour_lasi_c()], [lasi_palettes]
#' @export
scale_fill_lasi_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_fill_gradientn(colours = .lasi_pal(palette), ...)
}


#' Continuous colour scale for LASI plots
#'
#' @inheritParams scale_fill_lasi_c
#' @return A ggplot2 scale.
#' @export
scale_colour_lasi_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_colour_gradientn(colours = .lasi_pal(palette), ...)
}


#' Diverging fill scale centered at a midpoint
#'
#' @param midpoint Data value mapped to the neutral colour (`"#F7F7F7"`).
#'   Default `0`.
#' @param ... Passed to [ggplot2::scale_fill_gradient2()].
#' @return A ggplot2 scale.
#' @seealso [scale_fill_lasi_c()], [lasi_palettes]
#' @export
scale_fill_lasi_diverging <- function(midpoint = 0, ...) {
  pal <- lasi_palettes$diverging
  ggplot2::scale_fill_gradient2(
    low      = pal[[1L]],
    mid      = pal[[4L]],
    high     = pal[[7L]],
    midpoint = midpoint,
    ...
  )
}


#' Percentage-formatted x axis
#'
#' @param ... Passed to [ggplot2::scale_x_continuous()].
#' @return A ggplot2 scale.
#' @seealso [scale_y_percent()]
#' @export
scale_x_percent <- function(...) {
  ggplot2::scale_x_continuous(
    labels = scales::label_number(suffix = "%"), ...
  )
}


#' Percentage-formatted y axis
#'
#' @param ... Passed to [ggplot2::scale_y_continuous()].
#' @return A ggplot2 scale.
#' @seealso [scale_x_percent()]
#' @export
scale_y_percent <- function(...) {
  ggplot2::scale_y_continuous(
    labels = scales::label_number(suffix = "%"), ...
  )
}


#' ggplot2 theme for LASI plots
#'
#' Built on [ggplot2::theme_minimal()], matching the visual style of
#' `theme_nfhs1()` through `theme_nfhs5()`. Left-aligned bold titles, muted
#' subtitles and captions, light major gridlines, and no minor gridlines.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `""`, the default of the
#'   graphics device.
#' @return A [ggplot2::theme] object.
#' @seealso [theme_lasi_map()], [lasi_plot_ranked_bar()]
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   labs(title = "Example") +
#'   theme_lasi()
#' @export
theme_lasi <- function(base_size = 12, base_family = "") {
  ggplot2::theme_minimal(
    base_size = base_size,
    base_family = base_family
  ) %+replace%
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.1),
        hjust = 0, margin = ggplot2::margin(b = 6)
      ),
      plot.subtitle = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#555555",
        hjust = 0, margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        size = ggplot2::rel(0.75), colour = "#888888",
        hjust = 1, margin = ggplot2::margin(t = 8)
      ),
      axis.title = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#333333"
      ),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.85), colour = "#444444"
      ),
      panel.grid.major = ggplot2::element_line(
        colour = "#e8e8e8", linewidth = 0.4, inherit.blank = TRUE
      ),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(1.6, "lines"),
      legend.text = ggplot2::element_text(
        size = ggplot2::rel(0.88)
      ),
      strip.text = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(0.9)
      ),
      plot.margin = ggplot2::margin(12, 14, 10, 10)
    )
}


#' ggplot2 theme for LASI choropleth maps
#'
#' [theme_lasi()] without axis text, axis titles, or gridlines. Matches
#' `theme_nfhs5_map()`.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `""`, the default of the
#'   graphics device.
#' @param legend_position Passed to `theme(legend.position = ...)`. Default
#'   `"top"`.
#' @return A [ggplot2::theme] object.
#' @seealso [theme_lasi()]
#'
#' @examples
#' library(ggplot2)
#' grid <- expand.grid(x = 1:5, y = 1:5)
#' grid$value <- grid$x + grid$y
#' ggplot(grid, aes(x, y, fill = value)) +
#'   geom_tile() +
#'   scale_fill_lasi_c("sequential_warm") +
#'   theme_lasi_map()
#' @export
theme_lasi_map <- function(base_size = 12, base_family = "", legend_position = "top") {
  theme_lasi(base_size = base_size, base_family = base_family) %+replace%
    ggplot2::theme(
      axis.text       = ggplot2::element_blank(),
      axis.title      = ggplot2::element_blank(),
      panel.grid      = ggplot2::element_blank(),
      legend.position = legend_position
    )
}
