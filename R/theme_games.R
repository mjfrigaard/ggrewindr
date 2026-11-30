#' 90s computer game theme
#'
#' A `ggplot2` theme built from three 90s computer games:
#'
#' * `"oregontrail"`: The Oregon Trail on an Apple II emulator: a gray
#'   window frame, a black screen, phosphor green text and marks in three
#'   shades, and a Fira Mono title.
#' * `"tetris"`: Tetris: a black well, a cyan frame, the seven tetromino
#'   colors (cyan, yellow, purple, green, red, blue, and orange) as marks,
#'   and a yellow title in the pixel font Press Start 2P (bundled with the
#'   package).
#' * `"doom"`: Doom (1993): a scorched brown background, a hellfire red
#'   frame and title, red, orange, gunmetal, armor green, blue key, and
#'   yellow key marks, and an Anton title.
#'
#' Every variant has a dark and a light mode, and all three default to dark.
#'
#' @param variant One of `"oregontrail"` (the default), `"tetris"`, or
#'     `"doom"`.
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
#'   labs(title = "Tetris")
#' p + theme_games("tetris", base_family = "sans", title_family = "sans")
#' p + theme_games("doom", mode = "light", base_family = "sans",
#'                 title_family = "sans")
theme_games <- function(variant = c("oregontrail", "tetris", "doom"),
                        mode = NULL,
                        base_size = 15,
                        base_family = NULL,
                        title_family = NULL) {
  variant <- match.arg(variant)
  spec <- games_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
  if (is.null(base_family)) {
    base_family <- register_font("Arimo")
  }
  if (is.null(title_family)) {
    title_family <- if (spec$title_font == "Press Start 2P") {
      gameboy_font()
    } else {
      register_font(spec$title_font, weight = spec$title_weight)
    }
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
      geom = ggplot2::element_geom(ink = cols[["text"]],
                                   paper = cols[["panel"]],
                                   accent = cols[["accent"]],
                                   colour = cols[["colour"]],
                                   fill = cols[["fill"]],
                                   family = base_family)
    )
}

# Each variant: title font, default mode, and a dark and light palette. The
# palettes share role names so theme_games() can use one theme body.
games_specs <- list(
  # an Apple II screen in a gray emulator window
  oregontrail = list(
    title_font = "Fira Mono", title_weight = 400, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#010201", frame = "#B9B9B9", panel = "#143913",
               grid = "#1D5E1D", text = "#32FE33", title = "#32FE33",
               strip = "#32FE33", strip_text = "#010201",
               accent = "#33A233", colour = "#32FE33", fill = "#278027"),
      # green, mid, pale
      discrete = c("#32FE33", "#33A233", "#4CDF4C")
    ),
    light = list(
      cols = c(bg = "#E4EEE4", frame = "#919191", panel = "#F8FCF8",
               grid = "#CFDACF", text = "#005900", title = "#005900",
               strip = "#005900", strip_text = "#E4EEE4",
               accent = "#2B8A2B", colour = "#005900", fill = "#278027"),
      discrete = c("#005900", "#2B8A2B", "#45B545")
    )
  ),
  # the seven tetromino colors
  tetris = list(
    title_font = "Press Start 2P", title_weight = 400, title_size = 1.5,
    mode = "dark",
    dark = list(
      cols = c(bg = "#000000", frame = "#00F0F0", panel = "#0B0B0B",
               grid = "#333333", text = "#F5F5F5", title = "#F0F000",
               strip = "#00F0F0", strip_text = "#000000",
               accent = "#00F0F0", colour = "#F5F5F5", fill = "#00F0F0"),
      # cyan, yellow, purple, green, red, blue, orange
      discrete = c("#00F0F0", "#F0F000", "#A000F0", "#00F000", "#F00000",
                   "#0000F0", "#F0A000")
    ),
    light = list(
      cols = c(bg = "#EDEDED", frame = "#00A0A0", panel = "#FBFBFB",
               grid = "#D9D9D9", text = "#1A1A1A", title = "#0000F0",
               strip = "#00A0A0", strip_text = "#1A1A1A",
               accent = "#00A0A0", colour = "#1A1A1A", fill = "#00A0A0"),
      discrete = c("#00A0A0", "#959500", "#A000F0", "#00A700", "#F00000",
                   "#0000F0", "#CD8000")
    )
  ),
  # the hell textures, the status bar, and the keycards
  doom = list(
    title_font = "Anton", title_weight = 400, title_size = 1.5,
    mode = "dark",
    dark = list(
      cols = c(bg = "#1A0F0A", frame = "#E1452D", panel = "#2B1A12",
               grid = "#4A2E20", text = "#E8D5B5", title = "#E1452D",
               strip = "#E1452D", strip_text = "#1A0F0A",
               accent = "#E1452D", colour = "#F28C28", fill = "#F28C28"),
      # orange, red, gunmetal, armor, blue key, yellow key
      discrete = c("#F28C28", "#E1452D", "#8A8D8F", "#4CAF50", "#2E6FD8",
                   "#F2C14E")
    ),
    light = list(
      cols = c(bg = "#FBE7E0", frame = "#CA2D01", panel = "#FFF9F7",
               grid = "#E9D3CB", text = "#3F2619", title = "#CA2D01",
               strip = "#CA2D01", strip_text = "#FFF9F7",
               accent = "#CA2D01", colour = "#C26200", fill = "#C26200"),
      discrete = c("#C26200", "#CA2D01", "#8A8D8F", "#3FA443", "#2E6FD8",
                   "#B68900")
    )
  )
)
