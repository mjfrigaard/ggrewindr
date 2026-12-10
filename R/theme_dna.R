#' 90s DNA evidence theme
#'
#' A `ggplot2` theme built from 90s forensic DNA typing, as described in the
#' National Research Council report *The Evaluation of Forensic DNA Evidence*
#' (1996):
#'
#' * `"autorad"`: the RFLP autoradiograph in Figure 2.4 of the report: pale
#'   gray x-ray film, dark gray bands, a band gray frame and strips, gray
#'   marks, and a bold Arimo title like the figure's lane labels.
#'
#' Every variant has a dark and a light mode. The autorad defaults to light.
#'
#' @param variant One of `"autorad"` (the default).
#' @param mode `"dark"` or `"light"`. Defaults to the variant's own look.
#' @param base_size Base font size. Defaults to `15`.
#' @param base_family Base font family. Defaults to Arimo, which
#'     ships with `ggrewindr`.
#' @param title_family Title font family. Defaults to the variant's title
#'     font when it's available, otherwise `"sans"`.
#'
#' @return A `ggplot2` theme object.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#' p <- ggplot(data.frame(x = c("a", "b", "b")), aes(x = x, fill = x)) +
#'   geom_bar() +
#'   labs(title = "Autorad")
#' p + theme_dna("autorad", base_family = "sans", title_family = "sans")
#' p + theme_dna("autorad", mode = "dark", base_family = "sans",
#'               title_family = "sans")
theme_dna <- function(variant = c("autorad"),
                      mode = NULL,
                      base_size = 15,
                      base_family = NULL,
                      title_family = NULL) {
  variant <- match.arg(variant)
  spec <- dna_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
  if (is.null(base_family)) {
    base_family <- register_font("Arimo")
  }
  if (is.null(title_family)) {
    title_family <- register_font(spec$title_font, weight = spec$title_weight)
  }
  pal <- spec[[mode]]
  cols <- pal$cols
  ggplot2::theme_bw(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = cols[["text"]]),
      plot.background = ggplot2::element_rect(fill = cols[["bg"]],
                                              colour = cols[["frame"]],
                                              linewidth = base_size / 2),
      plot.margin = ggplot2::margin(base_size, base_size, base_size, base_size),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(family = title_family,
                                         face = spec$title_face,
                                         colour = cols[["title"]],
                                         size = ggplot2::rel(spec$title_size)),
      plot.subtitle = ggplot2::element_text(colour = cols[["text"]],
                                            margin = ggplot2::margin(2, 0, 8, 0)),
      panel.background = ggplot2::element_rect(fill = cols[["panel"]]),
      panel.border = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = cols[["grid"]],
                                               linewidth = spec$grid_width),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = cols[["text"]]),
      axis.ticks = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = cols[["strip"]], colour = NA),
      strip.text = ggplot2::element_text(colour = cols[["strip_text"]], face = "bold"),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_rect(fill = cols[["key"]], colour = NA),
      # discrete fills and colours
      palette.fill.discrete = pal$discrete,
      palette.colour.discrete = pal$discrete,
      # default marks
      geom = ggplot2::element_geom(ink = cols[["ink"]],
                                   paper = cols[["panel"]],
                                   accent = cols[["accent"]],
                                   colour = cols[["colour"]],
                                   fill = cols[["fill"]],
                                   family = base_family)
    )
}

# Each variant: title font, face, and size, grid line width, default mode,
# and a dark and light palette. The palettes share role names so
# theme_dna() can use one theme body. `key` fills the legend keys and `ink`
# is the default ink for marks.
dna_specs <- list(
  # NRC (1996) Figure 2.4, an autorad at the D1S7 locus. The print is
  # grayscale: film #D7D7D7, band core #3F3F3F, band edge #5C5C5C, smear
  # #8C8C8C. Fewer than four grays pass mark contrast on the film.
  autorad = list(
    title_font = "Arimo", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#ECECEC", frame = "#3F3F3F", panel = "#D7D7D7",
               grid = "#C4C4C4", text = "#3F3F3F", title = "#262626",
               strip = "#3F3F3F", strip_text = "#ECECEC", key = "#D7D7D7",
               ink = "#3F3F3F", accent = "#5C5C5C", colour = "#3F3F3F",
               fill = "#3F3F3F"),
      # dense band, band core, band edge
      discrete = c("#1E1E1E", "#3F3F3F", "#5C5C5C")
    ),
    # the film on a darkroom bench
    dark = list(
      cols = c(bg = "#1E1E1E", frame = "#D7D7D7", panel = "#2B2B2B",
               grid = "#3F3F3F", text = "#D7D7D7", title = "#ECECEC",
               strip = "#D7D7D7", strip_text = "#1E1E1E", key = "#2B2B2B",
               ink = "#D7D7D7", accent = "#8C8C8C", colour = "#D7D7D7",
               fill = "#D7D7D7"),
      # clear film, light film, smear
      discrete = c("#ECECEC", "#B5B5B5", "#8C8C8C")
    )
  )
)
