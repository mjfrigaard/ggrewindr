#' 90s toys theme
#'
#' A `ggplot2` theme built from five 90s toys:
#'
#' * `"bopit"`: the Bop It toy: a deep purple background, a yellow frame and
#'   title, yellow, blue, green, orange, and pink marks, a purple to yellow
#'   continuous scale, and an Arvo title.
#' * `"koosh"`: a tri color Koosh ball: a white background, an orange frame,
#'   orange, purple, and black filament marks, peach and lilac accents, and a
#'   Varela Round title.
#' * `"pogs"`: Pogs: a cardboard milk cap background, a navy frame and title,
#'   red, sky blue, yellow, teal, purple, and rust prints, and a Caveat title.
#' * `"supersoaker"`: a Super Soaker: neon orange plastic, a water blue plot
#'   area, neon green, purple, and blue marks, and an Archivo Black title.
#' * `"tamagotchi"`: a Tamagotchi: a lilac egg shell, a gray green LCD screen
#'   plot area, pink, teal, and yellow shell colors, and a Jost title.
#'
#' Every variant has a dark and a light mode. Bop It defaults to dark, the
#' others default to light.
#'
#' @param variant One of `"bopit"` (the default), `"koosh"`, `"pogs"`,
#'     `"supersoaker"`, or `"tamagotchi"`.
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
#'   labs(title = "Koosh")
#' p + theme_toys("koosh", base_family = "sans", title_family = "sans")
#' p + theme_toys("bopit", mode = "light", base_family = "sans",
#'                title_family = "sans")
theme_toys <- function(variant = c("bopit", "koosh", "pogs", "supersoaker",
                                   "tamagotchi"),
                       mode = NULL,
                       base_size = 15,
                       base_family = NULL,
                       title_family = NULL) {
  variant <- match.arg(variant)
  spec <- toys_specs[[variant]]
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
# palettes share role names so theme_toys() can use one theme body.
toys_specs <- list(
  # the Bop It body and handles
  bopit = list(
    title_font = "Arvo", title_weight = 400, title_size = 1.5, mode = "dark",
    dark = list(
      cols = c(bg = "#23123F", frame = "#FFD400", panel = "#2E1A52",
               grid = "#4A3473", text = "#FFF6D6", title = "#FFD400",
               strip = "#FFD400", strip_text = "#23123F",
               accent = "#FF8C00", colour = "#FFD400", fill = "#FFD400"),
      # yellow, blue, green, orange, pink
      discrete = c("#FFD400", "#1E90FF", "#3CB043", "#FF8C00", "#FF5FA2"),
      continuous = c("#5B2A9A", "#FFD400")
    ),
    light = list(
      cols = c(bg = "#EDE8FB", frame = "#866300", panel = "#FBFAFF",
               grid = "#DAD4E9", text = "#302743", title = "#866300",
               strip = "#866300", strip_text = "#EDE8FB",
               accent = "#E07200", colour = "#866300", fill = "#866300"),
      discrete = c("#866300", "#1E90FF", "#2CA534", "#E07200", "#F6569A"),
      continuous = c("#5B2A9A", "#866300")
    )
  ),
  # a tri color Koosh ball
  koosh = list(
    title_font = "Varela Round", title_weight = 400, title_size = 1.5,
    mode = "light",
    light = list(
      cols = c(bg = "#FFFFFF", frame = "#EB4A05", panel = "#F6F3F7",
               grid = "#E6DDE9", text = "#1C1B1C", title = "#775384",
               strip = "#775384", strip_text = "#FFFFFF",
               accent = "#775384", colour = "#1C1B1C", fill = "#EB4A05"),
      # orange, purple, ink, peach, lilac, red
      discrete = c("#EB4A05", "#775384", "#1C1B1C", "#EC906F", "#927BA1",
                   "#AD1409")
    ),
    # the black filaments become the background
    dark = list(
      cols = c(bg = "#1C1B1C", frame = "#EB4A05", panel = "#28252A",
               grid = "#423D45", text = "#F6F3F7", title = "#C3A3D0",
               strip = "#C3A3D0", strip_text = "#1C1B1C",
               accent = "#C3A3D0", colour = "#F6F3F7", fill = "#F26A2E"),
      # orange, purple, white, peach, lilac, red
      discrete = c("#F26A2E", "#A77FBA", "#F6F3F7", "#F2B29A", "#8E6CC0",
                   "#E0463A")
    )
  ),
  # Pogs milk caps on cardboard
  pogs = list(
    title_font = "Caveat", title_weight = 700, title_size = 1.4,
    mode = "light",
    light = list(
      cols = c(bg = "#E9D8B4", frame = "#343F5D", panel = "#F6EDDA",
               grid = "#D8C49A", text = "#1E1815", title = "#343F5D",
               strip = "#343F5D", strip_text = "#E9D8B4",
               accent = "#CA1E26", colour = "#1E1815", fill = "#CA1E26"),
      # red, blue, yellow, teal, purple, rust
      discrete = c("#CA1E26", "#06BAF3", "#B4AE00", "#239E8C", "#6F627C",
                   "#713F2A")
    ),
    # a slammer black background with cardboard text
    dark = list(
      cols = c(bg = "#1E1815", frame = "#E9D8B4", panel = "#2A221D",
               grid = "#463A30", text = "#F6EDDA", title = "#E9D8B4",
               strip = "#E9D8B4", strip_text = "#1E1815",
               accent = "#F0525A", colour = "#F6EDDA", fill = "#F0525A"),
      # red, blue, yellow, teal, purple, rust
      discrete = c("#F0525A", "#20B8F0", "#E8E04A", "#1E9E86", "#D8C8F0",
                   "#A6643A")
    )
  ),
  # a Super Soaker CPS 2000
  supersoaker = list(
    title_font = "Archivo Black", title_weight = 400, title_size = 1.4,
    mode = "light",
    light = list(
      cols = c(bg = "#FF7F00", frame = "#3DBE29", panel = "#E6F7FF",
               grid = "#B3E5FC", text = "#1A1A1A", title = "#1A1A1A",
               strip = "#3DBE29", strip_text = "#1A1A1A",
               accent = "#0091EA", colour = "#0091EA", fill = "#3DBE29"),
      # green, purple, blue
      discrete = c("#3DBE29", "#7B2FBE", "#0091EA")
    ),
    # deep water background with neon orange text
    dark = list(
      cols = c(bg = "#0B1A26", frame = "#FF7F00", panel = "#10283A",
               grid = "#1E4560", text = "#E6F7FF", title = "#FF7F00",
               strip = "#3DBE29", strip_text = "#0B1A26",
               accent = "#1E7FE0", colour = "#1E7FE0", fill = "#3DBE29"),
      # green, purple, blue
      discrete = c("#3DBE29", "#D09CFF", "#1E7FE0")
    )
  ),
  # a Tamagotchi egg and its LCD screen
  tamagotchi = list(
    title_font = "Jost", title_weight = 400, title_size = 1.4,
    mode = "light",
    light = list(
      cols = c(bg = "#C9B6E4", frame = "#E84A8A", panel = "#B8C4A0",
               grid = "#A3AF8B", text = "#2F3A2F", title = "#2F3A2F",
               strip = "#2F3A2F", strip_text = "#C9B6E4",
               accent = "#E84A8A", colour = "#2F3A2F", fill = "#1F9E8F"),
      # pink, teal, yellow
      discrete = c("#E84A8A", "#1F9E8F", "#B07B00")
    ),
    # the LCD pixels become the background
    dark = list(
      cols = c(bg = "#1F271F", frame = "#E84A8A", panel = "#2F3A2F",
               grid = "#465446", text = "#D7E0C4", title = "#C9B6E4",
               strip = "#C9B6E4", strip_text = "#1F271F",
               accent = "#F06A9E", colour = "#D7E0C4", fill = "#2DC2B0"),
      # pink, teal, yellow
      discrete = c("#F06A9E", "#2DC2B0", "#E0A82E")
    )
  )
)
