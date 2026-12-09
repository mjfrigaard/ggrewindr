#' 90s game console theme
#'
#' A `ggplot2` theme built from five 90s game consoles:
#'
#' * `"consolewars"`: the Sega vs. Nintendo console wars: a charcoal
#'   background, a Sega blue frame, Sega blue, Nintendo red, Super Nintendo
#'   purple, gray, and gold marks, and a Nintendo red Russo One title.
#' * `"genesis"`: the Sega Genesis, sampled from the *Sonic the Hedgehog*
#'   (1991) box art: the black grid background, a white frame, Sonic blue,
#'   peach, pink, green, and gold marks, and a pink Anton title.
#' * `"n64"`: the Nintendo 64: a controller gray background, and the blue,
#'   green, yellow, and red buttons as the frame, panel border, strips, and
#'   title. The marks use all four, and the title is Archivo Black.
#' * `"nes"`: the Nintendo Entertainment System: a console gray background,
#'   a controller charcoal frame, red button, charcoal, and gray marks,
#'   and a Nintendo logo red title in the pixel font Press Start 2P.
#' * `"rzone"`: the Tiger R-Zone headset (1995): black plastic, a red frame
#'   and title, red LCD, purple logo, and pink marks, a pale blue visor text
#'   color, and an Archivo Narrow title.
#'
#' Every variant has a dark and a light mode. The Nintendo 64 defaults to
#' light (the controller gray) and the NES to light (the console gray); the
#' others default to dark.
#'
#' @param variant One of `"consolewars"` (the default), `"genesis"`,
#'     `"n64"`, `"nes"`, or `"rzone"`.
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
#'   labs(title = "Nintendo 64")
#' p + theme_consoles("n64", base_family = "sans", title_family = "sans")
#' p + theme_consoles("rzone", mode = "light", base_family = "sans",
#'                    title_family = "sans")
theme_consoles <- function(variant = c("consolewars", "genesis", "n64", "nes",
                                       "rzone"),
                           mode = NULL,
                           base_size = 15,
                           base_family = register_font("Arimo"),
                           title_family = NULL) {
  variant <- match.arg(variant)
  spec <- consoles_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
  if (is.null(title_family)) {
    title_family <- if (spec$title_font == "Press Start 2P") {
      gameboy_font()
    } else {
      register_font(spec$title_font, weight = spec$title_weight)
    }
  }
  pal <- spec[[mode]]
  cols <- pal$cols
  panel_border <- if (is.na(cols[["border"]])) {
    ggplot2::element_blank()
  } else {
    ggplot2::element_rect(colour = cols[["border"]], fill = NA, linewidth = 1)
  }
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
      plot.subtitle = ggplot2::element_text(colour = cols[["subtitle"]],
                                            margin = ggplot2::margin(2, 0, 8, 0)),
      panel.background = ggplot2::element_rect(fill = cols[["panel"]]),
      panel.border = panel_border,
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
}

# Each variant: title font, default mode, and a dark and light palette. The
# palettes share role names so theme_consoles() can use one theme body.
# `border` is the panel border colour, or NA for none.
consoles_specs <- list(
  # Sega blue, Nintendo red, and the Super Nintendo buttons
  consolewars = list(
    title_font = "Russo One", title_weight = 400, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#1C1C1C", frame = "#427EFF", panel = "#2A2A2A",
               grid = "#444444", border = NA, text = "#EEEEEE",
               subtitle = "#EEEEEE", title = "#E60012", strip = "#427EFF",
               strip_text = "#1C1C1C", accent = "#E60012",
               colour = "#427EFF", fill = "#427EFF"),
      # sega, nintendo, snes, gray, gold
      discrete = c("#427EFF", "#E60012", "#9B8CF2", "#B0B0B0", "#FFD700")
    ),
    light = list(
      cols = c(bg = "#F6E8E8", frame = "#0061EA", panel = "#FFFAFA",
               grid = "#E4D3D4", border = NA, text = "#422324",
               subtitle = "#422324", title = "#D40000", strip = "#0061EA",
               strip_text = "#FFFAFA", accent = "#D40000",
               colour = "#0061EA", fill = "#0061EA"),
      discrete = c("#0061EA", "#D40000", "#9384EA", "#909090", "#B28E00")
    )
  ),
  # the Sega Genesis Sonic the Hedgehog box art: black grid, white band,
  # Sonic blue, his peach belly, the pink title, the leaves, and the sand
  genesis = list(
    title_font = "Anton", title_weight = 400, title_size = 1.5,
    mode = "dark",
    dark = list(
      cols = c(bg = "#151A1C", frame = "#F6FAF7", panel = "#23272A",
               grid = "#34393C", border = NA, text = "#F6FAF7",
               subtitle = "#78C0E7", title = "#F0466A", strip = "#5E97DA",
               strip_text = "#151A1C", accent = "#E62951",
               colour = "#F6FAF7", fill = "#5E97DA"),
      # blue, peach, pink, green, gold
      discrete = c("#5E97DA", "#F4A663", "#E62951", "#84B476", "#F8D482")
    ),
    # the white band becomes the background, the black grid the frame
    light = list(
      cols = c(bg = "#EEF2EF", frame = "#151A1C", panel = "#FFFFFF",
               grid = "#DCE1DE", border = NA, text = "#151A1C",
               subtitle = "#29539A", title = "#C81E42", strip = "#29539A",
               strip_text = "#FFFFFF", accent = "#C81E42",
               colour = "#151A1C", fill = "#29539A"),
      # blue, pink, sky, gold, black
      discrete = c("#29539A", "#C81E42", "#2F86B8", "#8A6A00", "#151A1C")
    )
  ),
  # the Nintendo 64 console and controller, and the four logo colors
  n64 = list(
    title_font = "Archivo Black", title_weight = 400, title_size = 1.2,
    mode = "light",
    light = list(
      cols = c(bg = "#D3D3D3", frame = "#0047AB", panel = "#FFFFFF",
               grid = "#D3D3D3", border = "#009E3C", text = "#2B2B2B",
               subtitle = "#0047AB", title = "#E4000F", strip = "#FFC300",
               strip_text = "#2B2B2B", accent = "#E4000F",
               colour = "#2B2B2B", fill = "#0047AB"),
      # blue, red, green, yellow
      discrete = c("#0047AB", "#E4000F", "#009E3C", "#FFC300")
    ),
    # the charcoal console body becomes the background
    dark = list(
      cols = c(bg = "#2B2B2B", frame = "#4F86F7", panel = "#1E1E1E",
               grid = "#3E3E3E", border = "#2BC46B", text = "#E8E8E8",
               subtitle = "#7FA8FF", title = "#FF4D4D", strip = "#FFC300",
               strip_text = "#2B2B2B", accent = "#FF4D4D",
               colour = "#E8E8E8", fill = "#4F86F7"),
      # blue, red, green, yellow
      discrete = c("#4F86F7", "#FF4D4D", "#2BC46B", "#FFC300")
    )
  ),
  # the NES console and controller: gray plastic, charcoal face, red buttons
  nes = list(
    title_font = "Press Start 2P", title_weight = 400, title_size = 1.1,
    mode = "light",
    light = list(
      cols = c(bg = "#CBCAC6", frame = "#383835", panel = "#D7D6D0",
               grid = "#BCBCB5", border = NA, text = "#383835",
               subtitle = "#383835", title = "#A50E0F", strip = "#383835",
               strip_text = "#D7D6D0", accent = "#C70D02",
               colour = "#383835", fill = "#C70D02"),
      # red buttons, charcoal face, lower body gray
      discrete = c("#C70D02", "#383835", "#72706F")
    ),
    # the charcoal controller face becomes the background
    dark = list(
      cols = c(bg = "#383835", frame = "#CBCAC6", panel = "#1F1F1F",
               grid = "#4D4C4C", border = NA, text = "#D7D6D0",
               subtitle = "#D7D6D0", title = "#FF7B6E", strip = "#CBCAC6",
               strip_text = "#383835", accent = "#FF5A4A",
               colour = "#D7D6D0", fill = "#FF5A4A"),
      # red, console gray, mid gray
      discrete = c("#FF5A4A", "#CBCAC6", "#8E8C88")
    )
  ),
  # the Tiger R-Zone headset and controller
  rzone = list(
    title_font = "Archivo Narrow", title_weight = 700, title_size = 1.6,
    mode = "dark",
    dark = list(
      cols = c(bg = "#1D1D1E", frame = "#F0382A", panel = "#2F2E2F",
               grid = "#454345", border = NA, text = "#D7E4F4",
               subtitle = "#D7E4F4", title = "#F0382A", strip = "#9B73C0",
               strip_text = "#000000", accent = "#9B73C0",
               colour = "#D7E4F4", fill = "#F0382A"),
      # red, purple, pink, plum, rose, gray
      discrete = c("#F0382A", "#9B73C0", "#F9938A", "#7F4E7D", "#BF3A40",
                   "#848186")
    ),
    light = list(
      cols = c(bg = "#F6E8E7", frame = "#D31000", panel = "#FFFAF9",
               grid = "#E4D4D3", border = NA, text = "#422423",
               subtitle = "#422423", title = "#D31000", strip = "#8056A5",
               strip_text = "#FFFAF9", accent = "#8056A5",
               colour = "#422423", fill = "#D31000"),
      discrete = c("#D31000", "#8056A5", "#D9756C", "#7F4E7D", "#BF3A40",
                   "#848186")
    )
  )
)
