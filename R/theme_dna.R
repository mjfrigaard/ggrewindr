#' 90s DNA and biotech theme
#'
#' A `ggplot2` theme built from 90s forensic DNA typing, as described in the
#' National Research Council report *The Evaluation of Forensic DNA Evidence*
#' (1996), and from 90s biotech:
#'
#' * `"autorad"`: an RFLP autoradiograph held up to a light box (National
#'   Cancer Institute photo 2488): a pale cyan glow, blue film, navy chrome,
#'   band dark and film blue marks, and a bold Arimo title.
#' * `"str"`: an STR electropherogram (NIST): a white panel, gray locus box
#'   strips, blue, green, black, and red dye channel marks, and a bold Arimo
#'   title.
#' * `"flavrsavr"`: the Flavr Savr tomato (1994), the first genetically
#'   engineered whole food sold in the United States, from a USDA photo of
#'   transgenic crops: cream paper, a vine green frame, tomato red strips and
#'   title, tomato red, vine green, cloth blue, and stem brown (cream in dark
#'   mode) marks, and a Varela Round title.
#'
#' Every variant has a dark and a light mode. All default to light.
#'
#' @param variant One of `"autorad"` (the default), `"str"`, or `"flavrsavr"`.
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
#' p + theme_dna("str", base_family = "sans", title_family = "sans")
#' p + theme_dna("flavrsavr", base_family = "sans", title_family = "sans")
theme_dna <- function(variant = c("autorad", "str", "flavrsavr"),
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
  # NCI photo 2488 (John Crawford, public domain): sequencing films held up
  # to a light box. Glow #EDFEFE, film #C9EAF5 to #A6D0E9, band smear
  # #7BA4C5, band core #3C3740. Chrome is the film blue, deepened.
  autorad = list(
    title_font = "Arimo", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#EDFEFE", frame = "#2F5D86", panel = "#C9EAF5",
               grid = "#A6D0E9", text = "#3C3740", title = "#2F5D86",
               strip = "#2F5D86", strip_text = "#EDFEFE", key = "#C9EAF5",
               ink = "#3C3740", accent = "#5B87AD", colour = "#3C3740",
               fill = "#2F5D86"),
      # band core, deep film blue, band smear
      discrete = c("#3C3740", "#2F5D86", "#5B87AD")
    ),
    # the light box in a dark room
    dark = list(
      cols = c(bg = "#0F1A24", frame = "#A6D0E9", panel = "#182A38",
               grid = "#2B4255", text = "#C9EAF5", title = "#EDFEFE",
               strip = "#A6D0E9", strip_text = "#0F1A24", key = "#182A38",
               ink = "#C9EAF5", accent = "#6C97BD", colour = "#C9EAF5",
               fill = "#A6D0E9"),
      # glow, film, band smear
      discrete = c("#EDFEFE", "#A6D0E9", "#6C97BD")
    )
  ),
  # NIST STR electropherogram of a three person mixture (Identifiler, public
  # domain): white panel, locus boxes #C6C9C4, dye traces blue #4A4AF8, green
  # #43C143, black #3B3B4A, red #BF2A29. Green and red are shifted in
  # lightness so they stay apart for red-green colour blindness.
  str = list(
    title_font = "Arimo", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#FFFFFF", frame = "#7E7E7E", panel = "#FFFFFF",
               grid = "#E2E4E4", text = "#1E1E1E", title = "#1E1E1E",
               strip = "#C6C9C4", strip_text = "#1E1E1E", key = "#FFFFFF",
               ink = "#1E1E1E", accent = "#3A3AE6", colour = "#3A3AE6",
               fill = "#3A3AE6"),
      # blue, green, black, and red dyes
      discrete = c("#3A3AE6", "#2E9A2E", "#1E1E1E", "#B01E1E")
    ),
    # the traces on a black screen
    dark = list(
      cols = c(bg = "#000000", frame = "#C6C9C4", panel = "#141414",
               grid = "#3B3B3B", text = "#E2E4E4", title = "#FFFFFF",
               strip = "#C6C9C4", strip_text = "#141414", key = "#141414",
               ink = "#E2E4E4", accent = "#8080FF", colour = "#8080FF",
               fill = "#8080FF"),
      # blue, green, white, and red dyes
      discrete = c("#8080FF", "#5AD15A", "#E2E4E4", "#D8383A")
    )
  ),
  # USDA photo K11432-1 of transgenic crops (Stephen Ausmus, public domain):
  # tomato red #CD2F12 to #E85737, shadow #971B0E, highlight #F1DECA, green
  # #728436 to #B3C96C, blue cloth #423BAB. No free photo of a Flavr Savr
  # tomato was found. Green is kept lighter than red for red-green colour
  # blindness.
  flavrsavr = list(
    title_font = "Varela Round", title_weight = 400, title_face = NULL,
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#FBEFE0", frame = "#5F7A24", panel = "#FFFDF8",
               grid = "#EFE3D2", text = "#3A2A18", title = "#B3260E",
               strip = "#B3260E", strip_text = "#FFFFFF", key = "#FFFDF8",
               ink = "#3A2A18", accent = "#7C9A35", colour = "#CD2F12",
               fill = "#CD2F12"),
      # tomato red, vine green, cloth blue, stem brown
      discrete = c("#CD2F12", "#7C9A35", "#423BAB", "#3A2A18")
    ),
    # the vine
    dark = list(
      cols = c(bg = "#141D0D", frame = "#F05A3C", panel = "#1E2A14",
               grid = "#384728", text = "#F6E7D3", title = "#FF7A5C",
               strip = "#A9CC4E", strip_text = "#141D0D", key = "#1E2A14",
               ink = "#F6E7D3", accent = "#A9CC4E", colour = "#F05A3C",
               fill = "#F05A3C"),
      # tomato red, vine green, cloth blue, highlight cream
      discrete = c("#F05A3C", "#A9CC4E", "#8C8CF0", "#F6E7D3")
    )
  )
)
