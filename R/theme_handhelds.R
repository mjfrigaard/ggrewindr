#' 90s handheld theme
#'
#' A `ggplot2` theme built from 90s handheld consoles and their games:
#'
#' * `"gameboy"`: the original Game Boy screen: the four shade green
#'   palette, a dark green frame, and the pixel font Press Start 2P (bundled
#'   with the package).
#' * `"gamegear"`: the Sega Game Gear (1990): a black bezel, a charcoal
#'   frame, the red, green, and blue logo dots as marks, a blue Start button
#'   strip, and a white Russo One title.
#' * `"tetris"`: Tetris: a black well, a cyan frame, the seven tetromino
#'   colors (cyan, yellow, purple, green, red, blue, and orange) as marks,
#'   and a yellow title in the pixel font Press Start 2P (bundled with the
#'   package).
#'
#' Every variant has a dark and a light mode. The Game Boy defaults to light
#' (the green screen), the Game Gear and Tetris default to dark.
#'
#' @param variant One of `"gameboy"` (the default), `"gamegear"`, or
#'     `"tetris"`.
#' @param mode `"dark"` or `"light"`. Defaults to the variant's own look.
#' @param base_size Base font size. Defaults to `15`.
#' @param base_family Base font family. Defaults to Press Start 2P for the
#'     Game Boy and Arimo for the others (both ship with `ggrewindr`),
#'     or `"sans"` when the font file can't be found.
#' @param title_family Title font family. Defaults to the base family for
#'     the Game Boy, Russo One for the Game Gear, and Press Start 2P for
#'     Tetris.
#'
#' @return A `ggplot2` theme object.
#'
#' @export
#'
#' @examples
#' library(ggplot2)
#' p <- ggplot(data.frame(x = c("a", "b", "b", "c")), aes(x = x, fill = x)) +
#'   geom_bar() +
#'   labs(title = "Game Gear")
#' p + theme_handhelds("gamegear", base_family = "sans", title_family = "sans")
#' p + theme_handhelds("gameboy", mode = "dark", base_family = "sans")
#' p + theme_handhelds("tetris", base_family = "sans", title_family = "sans")
theme_handhelds <- function(variant = c("gameboy", "gamegear", "tetris"),
                            mode = NULL,
                            base_size = 15,
                            base_family = NULL,
                            title_family = NULL) {
  variant <- match.arg(variant)
  spec <- handhelds_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
  if (is.null(base_family)) {
    base_family <- if (variant == "gameboy") gameboy_font() else register_font("Arimo")
  }
  if (is.null(title_family)) {
    title_family <- switch(variant,
                           gameboy = base_family,
                           gamegear = register_font("Russo One"),
                           tetris = gameboy_font())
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
                                         size = ggplot2::rel(spec$title_size),
                                         margin = ggplot2::margin(0, 0, 6, 0)),
      plot.subtitle = ggplot2::element_text(colour = cols[["subtitle"]],
                                            margin = ggplot2::margin(0, 0, 8, 0)),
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

# Each variant: title size, default mode, and a dark and light palette. The
# palettes share role names so theme_handhelds() can use one theme body.
# `border` is the panel border colour, or NA for none.
handhelds_specs <- list(
  # the original Game Boy screen: four shades of green
  gameboy = list(
    title_size = 1.5, mode = "light",
    light = list(
      cols = c(bg = "#9BBC0F", frame = "#0F380F", panel = "#9BBC0F",
               grid = "#8BAC0F", border = "#306230", text = "#0F380F",
               subtitle = "#0F380F", title = "#0F380F", strip = "#0F380F",
               strip_text = "#9BBC0F", accent = "#306230",
               colour = "#0F380F", fill = "#0F380F"),
      # darkest, dark, light
      discrete = c("#0F380F", "#306230", "#8BAC0F")
    ),
    # the shades flip: the darkest green becomes the screen
    dark = list(
      cols = c(bg = "#0F380F", frame = "#9BBC0F", panel = "#0F380F",
               grid = "#306230", border = "#8BAC0F", text = "#9BBC0F",
               subtitle = "#9BBC0F", title = "#9BBC0F", strip = "#9BBC0F",
               strip_text = "#0F380F", accent = "#8BAC0F",
               colour = "#9BBC0F", fill = "#9BBC0F"),
      # lightest, light, dark
      discrete = c("#9BBC0F", "#8BAC0F", "#306230")
    )
  ),
  # the Sega Game Gear: black bezel, charcoal body, red, green, and blue dots
  gamegear = list(
    title_size = 1.5, mode = "dark",
    dark = list(
      cols = c(bg = "#0B0B0D", frame = "#3A3A3D", panel = "#1E1F21",
               grid = "#36373A", border = NA, text = "#E6E6E6",
               subtitle = "#2FBF9C", title = "#FFFFFF", strip = "#3461B6",
               strip_text = "#FFFFFF", accent = "#E8453C",
               colour = "#E6E6E6", fill = "#4F86E8"),
      # blue, red, green, gray
      discrete = c("#4F86E8", "#E8453C", "#2FBF9C", "#B5B5B8")
    ),
    light = list(
      cols = c(bg = "#E4E4E6", frame = "#28282A", panel = "#FAFAFA",
               grid = "#D2D2D5", border = NA, text = "#1E1E20",
               subtitle = "#166956", title = "#0B0B0D", strip = "#28282A",
               strip_text = "#FAFAFA", accent = "#B3141C",
               colour = "#FAFAFA", fill = "#004EA4"),
      # blue, red, green, gray
      discrete = c("#004EA4", "#B3141C", "#1FA27F", "#8A8A90")
    )
  ),
  # the seven tetromino colors
  tetris = list(
    title_size = 1.5, mode = "dark",
    dark = list(
      cols = c(bg = "#000000", frame = "#00F0F0", panel = "#0B0B0B",
               grid = "#333333", border = NA, text = "#F5F5F5",
               subtitle = "#F5F5F5", title = "#F0F000", strip = "#00F0F0",
               strip_text = "#000000", accent = "#00F0F0",
               colour = "#F5F5F5", fill = "#00F0F0"),
      # cyan, yellow, purple, green, red, blue, orange
      discrete = c("#00F0F0", "#F0F000", "#A000F0", "#00F000", "#F00000",
                   "#0000F0", "#F0A000")
    ),
    light = list(
      cols = c(bg = "#EDEDED", frame = "#00A0A0", panel = "#FBFBFB",
               grid = "#D9D9D9", border = NA, text = "#1A1A1A",
               subtitle = "#1A1A1A", title = "#0000F0", strip = "#00A0A0",
               strip_text = "#1A1A1A", accent = "#00A0A0",
               colour = "#1A1A1A", fill = "#00A0A0"),
      discrete = c("#00A0A0", "#959500", "#A000F0", "#00A700", "#F00000",
                   "#0000F0", "#CD8000")
    )
  )
)

# Press Start 2P ships in inst/assets; fall back to sans when it's missing
gameboy_font <- function(path = file.path(font_path(), "PressStart2P",
                                          "PressStart2P-Regular.ttf")) {
  if (file.exists(path)) {
    sysfonts::font_add(family = "Press Start 2P", regular = path)
    "Press Start 2P"
  } else {
    "sans"
  }
}
