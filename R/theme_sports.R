#' 90s sports theme
#'
#' A `ggplot2` theme built from 90s sports:
#'
#' * `"dreamteam"`: the 1992 United States Olympic basketball team in
#'   Barcelona: road jersey navy, a red frame and strips, red, white, maple
#'   floor, and blue marks, and a white Russo One title. Light mode has a pale
#'   maple background, a navy frame and strips, and a red title, with navy
#'   marks for white.
#'
#' Every variant has a dark and a light mode. The Dream Team defaults to dark.
#'
#' @param variant `"dreamteam"` (the default).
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
#' p <- ggplot(data.frame(x = c("a", "b", "b", "c")), aes(x = x, fill = x)) +
#'   geom_bar() +
#'   labs(title = "Dream Team")
#' p + theme_sports("dreamteam", base_family = "sans", title_family = "sans")
#' p + theme_sports("dreamteam", mode = "light", base_family = "sans",
#'                  title_family = "sans")
theme_sports <- function(variant = "dreamteam",
                         mode = NULL,
                         base_size = 15,
                         base_family = NULL,
                         title_family = NULL) {
  variant <- match.arg(variant, names(sports_specs))
  spec <- sports_specs[[variant]]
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
# theme_sports() can use one theme body. `key` fills the legend keys and `ink`
# is the default ink for marks.
sports_specs <- list(
  # Dream Team against Puerto Rico, 1992 (Ken Hackman, U.S. Air Force, public
  # domain): road jersey navy #181510 to #242537, red trim #92261D, trim white
  # #F7F6EA, maple floor #F6C68B to #DFA66F, painted key #902021. Navy, red,
  # and the blue of the jersey stars are brighter than the dim arena photo.
  dreamteam = list(
    title_font = "Russo One", title_weight = 400, title_face = NULL,
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    # the road jersey
    dark = list(
      cols = c(bg = "#12152B", frame = "#C8202C", panel = "#1C2140",
               grid = "#363C62", text = "#F7F6EA", title = "#FFFFFF",
               strip = "#C8202C", strip_text = "#FFFFFF", key = "#1C2140",
               ink = "#F7F6EA", accent = "#E0A458", colour = "#E8474A",
               fill = "#E8474A"),
      # trim red, white, maple floor, star blue
      discrete = c("#E8474A", "#F7F6EA", "#E0A458", "#5B8BE0")
    ),
    # the home jersey on the maple floor
    light = list(
      cols = c(bg = "#F8E3C2", frame = "#1B2550", panel = "#FFFFFF",
               grid = "#EBDDC8", text = "#171C40", title = "#B3202A",
               strip = "#1B2550", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#171C40", accent = "#BD833F", colour = "#B3202A",
               fill = "#B3202A"),
      # trim red, navy, maple floor, star blue
      discrete = c("#B3202A", "#1B2550", "#BD833F", "#4A86D8")
    )
  )
)
