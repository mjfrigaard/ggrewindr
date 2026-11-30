#' 90s internet theme
#'
#' A `ggplot2` theme built from three corners of the 90s internet:
#'
#' * `"aim"`: the AOL Instant Messenger sign on window: a gray window, an
#'   AOL blue frame and title, a white chat panel, blue, sky, running man
#'   yellow, and slate marks, and a Varela Round title.
#' * `"geocities"`: a GeoCities home page: a black background, a web gray
#'   frame, a dark navy panel, lime green text, a yellow Comic Neue title,
#'   web safe marks, and a blue to yellow continuous scale.
#' * `"netscape"`: the Netscape Navigator logo: a night sky background, a
#'   teal frame, teal, aurora green, sea glass, and deep teal marks, and a
#'   glowing teal Tinos title.
#'
#' Every variant has a dark and a light mode. AIM defaults to light (the
#' gray window), the others default to dark.
#'
#' @param variant One of `"aim"` (the default), `"geocities"`, or
#'     `"netscape"`.
#' @param mode `"dark"` or `"light"`. Defaults to the variant's own look.
#' @param base_size Base font size. Defaults to `15`.
#' @param base_family Base font family. Defaults to Arimo, which ships with
#'     `ggrewindr`, or `"sans"` when the font file can't be found.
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
#'   labs(title = "GeoCities")
#' p + theme_internet("geocities", base_family = "sans", title_family = "sans")
#' p + theme_internet("aim", mode = "dark", base_family = "sans",
#'                    title_family = "sans")
theme_internet <- function(variant = c("aim", "geocities", "netscape"),
                           mode = NULL,
                           base_size = 15,
                           base_family = NULL,
                           title_family = NULL) {
  variant <- match.arg(variant)
  spec <- internet_specs[[variant]]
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
  thm <- ggplot2::theme_bw(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = cols[["text"]]),
      plot.background = ggplot2::element_rect(fill = cols[["bg"]],
                                              colour = cols[["frame"]],
                                              linewidth = base_size / 2),
      plot.margin = ggplot2::margin(base_size, base_size, base_size, base_size),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(family = title_family,
                                         colour = cols[["title"]],
                                         size = ggplot2::rel(spec$title_size)),
      plot.subtitle = ggplot2::element_text(colour = cols[["text"]],
                                            margin = ggplot2::margin(2, 0, 8, 0)),
      panel.background = ggplot2::element_rect(fill = cols[["panel"]]),
      panel.border = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = cols[["grid"]],
                                               linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = cols[["text"]]),
      axis.ticks = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = cols[["strip"]], colour = NA),
      strip.text = ggplot2::element_text(colour = cols[["strip_text"]], face = "bold"),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_rect(fill = cols[["bg"]], colour = NA),
      # discrete fills and colours
      palette.fill.discrete = pal$discrete,
      palette.colour.discrete = pal$discrete,
      # default marks
      geom = ggplot2::element_geom(ink = cols[["text"]],
                                   paper = cols[["panel"]],
                                   accent = cols[["accent"]],
                                   colour = cols[["colour"]],
                                   fill = cols[["fill"]],
                                   family = base_family)
    )
  if (!is.null(pal$continuous)) {
    # continuous fills and colours
    thm <- thm + ggplot2::theme(palette.fill.continuous = pal$continuous,
                                palette.colour.continuous = pal$continuous)
  }
  thm
}

# Each variant: title font, default mode, and a dark and light palette. The
# palettes share role names so theme_internet() can use one theme body.
internet_specs <- list(
  # the AIM sign on window: gray chrome, AOL blue, and the running man
  aim = list(
    title_font = "Varela Round", title_weight = 400, title_size = 1.4,
    mode = "light",
    light = list(
      cols = c(bg = "#CBCBCC", frame = "#021BA1", panel = "#FFFFFF",
               grid = "#E1E8F5", text = "#13151D", title = "#021BA1",
               strip = "#021BA1", strip_text = "#F1D359",
               accent = "#021BA1", colour = "#021BA1", fill = "#396AE1"),
      # blue, sky, gold, slate
      discrete = c("#021BA1", "#396AE1", "#D3B62A", "#525F71")
    ),
    # a night chat window: the AOL blue deepens into the background
    dark = list(
      cols = c(bg = "#0A0E2A", frame = "#396AE1", panel = "#121838",
               grid = "#26305A", text = "#EEF1F8", title = "#F1D359",
               strip = "#F1D359", strip_text = "#0A0E2A",
               accent = "#A9C1FF", colour = "#EEF1F8", fill = "#5B86F0"),
      # blue, sky, gold, slate
      discrete = c("#5B86F0", "#A9C1FF", "#D3B62A", "#6E7A8E")
    )
  ),
  # web safe colors and the visitor counter
  geocities = list(
    title_font = "Comic Neue", title_weight = 700, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#000000", frame = "#C0C0C0", panel = "#000033",
               grid = "#1A1A4D", text = "#00FF00", title = "#FFFF00",
               strip = "#C0C0C0", strip_text = "#000000",
               accent = "#E600E6", colour = "#00FF00", fill = "#00FF00"),
      # lime, yellow, cyan, magenta, red, link
      discrete = c("#00FF00", "#FFFF00", "#00FFFF", "#E600E6", "#FF3333",
                   "#3366FF"),
      continuous = c("#3366FF", "#FFFF00")
    ),
    light = list(
      cols = c(bg = "#ECECE1", frame = "#6A6A6A", panel = "#FBFBF7",
               grid = "#D8D8CB", text = "#005B00", title = "#6D6D00",
               strip = "#6A6A6A", strip_text = "#ECECE1",
               accent = "#E300E3", colour = "#005B00", fill = "#005B00"),
      discrete = c("#005B00", "#6D6D00", "#00A2A2", "#E300E3", "#FF3333",
                   "#3366FF"),
      continuous = c("#3366FF", "#6D6D00")
    )
  ),
  # the Netscape Navigator logo: a teal N over a night sky
  netscape = list(
    title_font = "Tinos", title_weight = 700, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#19171F", frame = "#38AAB0", panel = "#163040",
               grid = "#2C4A4F", text = "#EFF6F5", title = "#5EC0AF",
               strip = "#38AAB0", strip_text = "#19171F",
               accent = "#5EC0AF", colour = "#EFF6F5", fill = "#38AAB0"),
      # teal, aurora, sea, deep
      discrete = c("#38AAB0", "#17986F", "#90B3A9", "#1F7275")
    ),
    light = list(
      cols = c(bg = "#DFEEEB", frame = "#006267", panel = "#F6FCFB",
               grid = "#C9DBD7", text = "#00342C", title = "#007767",
               strip = "#006267", strip_text = "#DFEEEB",
               accent = "#007767", colour = "#00342C", fill = "#006267"),
      discrete = c("#006267", "#17986F", "#75988E", "#1F7275")
    )
  )
)
