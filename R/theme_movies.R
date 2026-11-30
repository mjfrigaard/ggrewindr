#' 90s movie theme
#'
#' A `ggplot2` theme built from three 90s movies:
#'
#' * `"batman"`: Batman (1989): a black background, a gold bat signal frame
#'   and title, orange, gold, gray, and rust marks, and a Barlow Condensed
#'   title.
#' * `"jurassic"`: the Jurassic Park (1993) Post Office souvenir stamp: a
#'   black background, a red frame and strip, a yellow Macondo title, and
#'   red, yellow, orange, cream, and tan marks.
#' * `"titanic"`: Titanic (1997), using the Vallejo Titanic Colors paint set:
#'   a hull black background, a hull stripe gold frame and title, a canvas
#'   panel, anti-fouling red, faded yellow, funnel, and mast marks, and a
#'   Libre Caslon Display title.
#'
#' Every variant has a dark and a light mode. All three default to dark.
#'
#' @param variant One of `"batman"` (the default), `"jurassic"`, or
#'     `"titanic"`.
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
#'   labs(title = "Jurassic Park")
#' p + theme_movies("jurassic", base_family = "sans", title_family = "sans")
#' p + theme_movies("titanic", mode = "light", base_family = "sans",
#'                  title_family = "sans")
theme_movies <- function(variant = c("batman", "jurassic", "titanic"),
                         mode = NULL,
                         base_size = 15,
                         base_family = NULL,
                         title_family = NULL) {
  variant <- match.arg(variant)
  spec <- movies_specs[[variant]]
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
      geom = ggplot2::element_geom(ink = cols[["ink"]],
                                   paper = cols[["panel"]],
                                   accent = cols[["accent"]],
                                   colour = cols[["colour"]],
                                   fill = cols[["fill"]],
                                   family = base_family)
    )
}

# Each variant: title font, default mode, and a dark and light palette. The
# palettes share role names so theme_movies() can use one theme body. `ink`
# is the default mark ink, which can differ from the axis `text`.
movies_specs <- list(
  # the Batman (1989) palette swatches
  batman = list(
    title_font = "Barlow Condensed", title_weight = 700, title_size = 1.5,
    mode = "dark",
    dark = list(
      cols = c(bg = "#050203", frame = "#F9BB2C", panel = "#2E2017",
               grid = "#5A4B44", text = "#E9EBE8", title = "#F9BB2C",
               strip = "#F9BB2C", strip_text = "#050203", ink = "#E9EBE8",
               accent = "#F9BB2C", colour = "#050203", fill = "#E96A23"),
      discrete = c("#E96A23", "#F9BB2C", "#8C939B", "#A95B2B", "#F3D07F",
                   "#F48E20")
    ),
    light = list(
      cols = c(bg = "#F1EAE2", frame = "#925E00", panel = "#FDFAF7",
               grid = "#DED6CD", text = "#392A0D", title = "#925E00",
               strip = "#925E00", strip_text = "#F1EAE2", ink = "#392A0D",
               accent = "#925E00", colour = "#F1EAE2", fill = "#D75A00"),
      discrete = c("#D75A00", "#512100", "#596068", "#B7683C", "#765700",
                   "#7C2500")
    )
  ),
  # the Jurassic Park (1993) souvenir stamp
  jurassic = list(
    title_font = "Macondo", title_weight = 400, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#101011", frame = "#B3142A", panel = "#1F1A17",
               grid = "#431F14", text = "#F2E7D8", title = "#F2D900",
               strip = "#B3142A", strip_text = "#F2E7D8", ink = "#F2E7D8",
               accent = "#F2D900", colour = "#F2E7D8", fill = "#B3142A"),
      # red, yellow, orange, cream, tan
      discrete = c("#B3142A", "#F2D900", "#C38F32", "#F2E7D8", "#D0BC94")
    ),
    light = list(
      cols = c(bg = "#EEEBE1", frame = "#B3142A", panel = "#FCFBF7",
               grid = "#DAD7CC", text = "#322C07", title = "#7C6700",
               strip = "#B3142A", strip_text = "#EEEBE1", ink = "#322C07",
               accent = "#7C6700", colour = "#322C07", fill = "#B3142A"),
      discrete = c("#B3142A", "#7C6700", "#BB8724", "#322C07", "#A28F65")
    )
  ),
  # the Vallejo Titanic Colors set: anti-fouling red (71.442), faded yellow
  # (71.443), yellow (71.078), wood deck (71.444), black (71.057), and stone,
  # plus a canvas plot area
  titanic = list(
    title_font = "Libre Caslon Display", title_weight = 400, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#2A2C2B", frame = "#D59E2D", panel = "#F3EFE3",
               grid = "#DDCBA1", text = "#F3EFE3", title = "#D59E2D",
               strip = "#D59E2D", strip_text = "#2A2C2B", ink = "#2A2C2B",
               accent = "#D59E2D", colour = "#2A2C2B", fill = "#CC9552"),
      # anti-fouling, faded yellow, funnel, masts
      discrete = c("#A0625E", "#CC9552", "#B5B08E", "#9D7254")
    ),
    # a canvas deck with hull black text and darker paint marks
    light = list(
      cols = c(bg = "#E8E1D0", frame = "#2A2C2B", panel = "#FBF8F0",
               grid = "#DDCBA1", text = "#2A2C2B", title = "#8A5A0B",
               strip = "#2A2C2B", strip_text = "#F3EFE3", ink = "#2A2C2B",
               accent = "#8A5A0B", colour = "#2A2C2B", fill = "#B8862E"),
      # anti-fouling, faded yellow, funnel, masts
      discrete = c("#9E4E48", "#B8862E", "#56706A", "#3E2E24")
    )
  )
)
