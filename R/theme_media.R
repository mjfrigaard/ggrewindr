#' 90s media culture theme
#'
#' A `ggplot2` theme built from four pieces of 90s media culture:
#'
#' * `"wired"`: the WIRED (US) November/December 2024 "Big Interview"
#'   cover: a black background, a white frame and a bold white Arimo title,
#'   and the cover's red, blue, pink, gray, and steel blue marks.
#' * `"y2k"`: the Y2K countdown: a black terminal background, a red LED
#'   frame and title, red, amber, green, silver, and blue screen marks, and
#'   a PT Mono title.
#' * `"blockbuster"`: a Blockbuster Video store: a royal blue background,
#'   yellow ticket stub marks, white Arimo text, and an Anton title.
#' * `"goosebumps"`: the Goosebumps books: a black background, a slime
#'   green frame and title, a dark purple plot area, slime green, purple,
#'   pale green, orchid, and moss marks, and an Uncial Antiqua title.
#'
#' Every variant has a dark and a light mode, and every variant defaults to
#' dark.
#'
#' @param variant One of `"wired"` (the default), `"y2k"`, `"blockbuster"`,
#'     or `"goosebumps"`.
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
#'   labs(title = "Blockbuster")
#' p + theme_media("blockbuster", base_family = "sans", title_family = "sans")
#' p + theme_media("y2k", mode = "light", base_family = "sans",
#'                 title_family = "sans")
theme_media <- function(variant = c("wired", "y2k", "blockbuster", "goosebumps"),
                        mode = NULL,
                        base_size = 15,
                        base_family = NULL,
                        title_family = NULL) {
  variant <- match.arg(variant)
  spec <- media_specs[[variant]]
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
                                              linewidth = base_size / spec$frame_div),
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
  if (!is.na(cols[["strip"]])) {
    # facet strips (Blockbuster keeps the theme_bw() strips)
    thm <- thm + ggplot2::theme(
      strip.background = ggplot2::element_rect(fill = cols[["strip"]], colour = NA),
      strip.text = ggplot2::element_text(colour = cols[["strip_text"]], face = "bold")
    )
  }
  thm
}

# Each variant: title font and style, frame and grid widths, default mode,
# and a dark and light palette. The palettes share role names so
# theme_media() can use one theme body. `strip` is NA to keep the
# theme_bw() facet strips.
media_specs <- list(
  # the WIRED November/December 2024 cover: a black and white checkered
  # masthead over red, blue, pink, gray, and steel blue shapes
  wired = list(
    title_font = "Arimo", title_weight = 400, title_face = "bold",
    title_size = 1.5, frame_div = 2, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#040404", frame = "#FFFFFF", panel = "#141414",
               grid = "#2C2B28", text = "#FFFFFF", title = "#FFFFFF",
               strip = "#FFFFFF", strip_text = "#040404",
               accent = "#0490E2", colour = "#FFFFFF", fill = "#E4180A"),
      discrete = c("#E4180A", "#0490E2", "#DA618C", "#ADACAA", "#529AB1")
    ),
    light = list(
      cols = c(bg = "#ECECEB", frame = "#040404", panel = "#FFFFFF",
               grid = "#D9D8D7", text = "#040404", title = "#040404",
               strip = "#040404", strip_text = "#FFFFFF",
               accent = "#0490E2", colour = "#040404", fill = "#E4180A"),
      discrete = c("#E4180A", "#0490E2", "#DA618C", "#05174F", "#767574")
    )
  ),
  # LED countdown red, terminal amber and green, and the blue screen
  y2k = list(
    title_font = "PT Mono", title_weight = 400, title_face = "plain",
    title_size = 1.4, frame_div = 2, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#000000", frame = "#FF2A2A", panel = "#0C0C0C",
               grid = "#262626", text = "#C8C8C8", title = "#FF2A2A",
               strip = "#FF2A2A", strip_text = "#000000",
               accent = "#FFB000", colour = "#000000", fill = "#FF2A2A"),
      # red, amber, green, silver, blue
      discrete = c("#FF2A2A", "#FFB000", "#00E05A", "#C8C8C8", "#3D7BFF")
    ),
    light = list(
      cols = c(bg = "#F6E8E8", frame = "#D60000", panel = "#FFFAFA",
               grid = "#E4D3D3", text = "#422323", title = "#D60000",
               strip = "#D60000", strip_text = "#F6E8E8",
               accent = "#CA8000", colour = "#F6E8E8", fill = "#D60000"),
      discrete = c("#D60000", "#CA8000", "#00A800", "#422323", "#3D7BFF")
    )
  ),
  # a Blockbuster Video store: royal blue and the yellow ticket stub
  blockbuster = list(
    title_font = "Anton", title_weight = 400, title_face = "plain",
    title_size = 1.4, frame_div = 3, grid_width = 0.3, mode = "dark",
    dark = list(
      cols = c(bg = "#0B3A8C", frame = "#FFD200", panel = "#072A6B",
               grid = "#2F5BA8", text = "#FFFFFF", title = "#FFD200",
               strip = NA, strip_text = NA,
               accent = "#FFD200", colour = "#FFD200", fill = "#FFD200"),
      # yellow, white, sky
      discrete = c("#FFD200", "#FFFFFF", "#7FB2FF")
    ),
    light = list(
      cols = c(bg = "#E7EAFB", frame = "#896300", panel = "#F9FAFF",
               grid = "#D3D6EA", text = "#252B44", title = "#896300",
               strip = NA, strip_text = NA,
               accent = "#896300", colour = "#896300", fill = "#896300"),
      discrete = c("#896300", "#252B44", "#5992DF")
    )
  ),
  # the Goosebumps covers: slime green dripping over night purple
  goosebumps = list(
    title_font = "Uncial Antiqua", title_weight = 400, title_face = "plain",
    title_size = 1.4, frame_div = 2, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#040304", frame = "#46A664", panel = "#2A1A2B",
               grid = "#492A48", text = "#F2E8CF", title = "#46A664",
               strip = "#46A664", strip_text = "#040304",
               accent = "#46A664", colour = "#F2E8CF", fill = "#46A664"),
      # slime, purple, pale, orchid, moss
      discrete = c("#46A664", "#965491", "#99C661", "#BD6CA7", "#22664E")
    ),
    light = list(
      cols = c(bg = "#E2EEE5", frame = "#007A34", panel = "#F8FCF8",
               grid = "#CDDBD0", text = "#0E331A", title = "#007A34",
               strip = "#007A34", strip_text = "#E2EEE5",
               accent = "#007A34", colour = "#0E331A", fill = "#007A34"),
      discrete = c("#007A34", "#965491", "#719D2B", "#BD6CA7", "#22664E")
    )
  )
)
