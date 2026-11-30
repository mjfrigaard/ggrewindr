#' 90s soda theme
#'
#' A `ggplot2` theme built from four 90s sodas:
#'
#' * `"oksoda"`: OK Soda cans (1993 to 1995): brushed silver, a black frame,
#'   a gray comic panel, OK red marks and title, slate and brick accents, and
#'   a Cousine title.
#' * `"surge"`: Surge soda: a black background, a Surge green frame and
#'   title, green, red, orange, yellow, and white marks, a dark to bright
#'   green continuous scale, and a Barlow title.
#' * `"bawls"`: Bawls Guarana (1996): a cobalt blue bottle with raised
#'   bumps, a white logo, a silver cap, blue, silver, and violet marks, and
#'   a Libre Caslon Display title.
#' * `"orbitz"`: Orbitz, the 1997 drink with floating balls: a black
#'   background, a gold frame, gold and magenta ball marks, sand, maroon, and
#'   amber accents, and a Permanent Marker title.
#'
#' Every variant has a dark and a light mode. OK Soda defaults to light (the
#' silver can), the others default to dark.
#'
#' @param variant One of `"oksoda"` (the default), `"surge"`, `"bawls"`, or
#'     `"orbitz"`.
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
#'   labs(title = "Bawls")
#' p + theme_soda("bawls", base_family = "sans", title_family = "sans")
#' p + theme_soda("surge", mode = "light", base_family = "sans",
#'                title_family = "sans")
theme_soda <- function(variant = c("oksoda", "surge", "bawls", "orbitz"),
                       mode = NULL,
                       base_size = 15,
                       base_family = register_font("Arimo"),
                       title_family = NULL) {
  variant <- match.arg(variant)
  spec <- soda_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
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
                                         face = spec$title_face,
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
# palettes share role names so theme_soda() can use one theme body.
soda_specs <- list(
  # the OK Soda cans: brushed aluminum, comic book ink, and OK red
  oksoda = list(
    title_font = "Cousine", title_weight = 700, title_face = "bold",
    title_size = 1.5, mode = "light",
    light = list(
      cols = c(bg = "#DEDEDF", frame = "#1C1C1E", panel = "#C3C5C9",
               grid = "#A8AAB0", text = "#303235", title = "#CE4C50",
               strip = "#1C1C1E", strip_text = "#DEDEDF",
               accent = "#465973", colour = "#303235", fill = "#CE4C50"),
      # red, slate, brick, steel, pink, ink
      discrete = c("#CE4C50", "#465973", "#843C3C", "#676A6F", "#D47B84",
                   "#303235")
    ),
    # the comic ink becomes the background
    dark = list(
      cols = c(bg = "#1C1C1E", frame = "#DEDEDF", panel = "#2A2B2E",
               grid = "#46484C", text = "#DEDEDF", title = "#E0666A",
               strip = "#DEDEDF", strip_text = "#1C1C1E",
               accent = "#8CA3C6", colour = "#DEDEDF", fill = "#E0666A"),
      # red, slate, brick, steel, pink, silver
      discrete = c("#E0666A", "#8CA3C6", "#B86A5C", "#A8AAB0", "#F0A8B0",
                   "#DEDEDF")
    )
  ),
  # the Surge can green and red splash
  surge = list(
    title_font = "Barlow", title_weight = 700, title_face = "plain",
    title_size = 1.5, mode = "dark",
    dark = list(
      cols = c(bg = "#000000", frame = "#7ED321", panel = "#0D1A0D",
               grid = "#1F3A1F", text = "#E8FFE0", title = "#7ED321",
               strip = "#7ED321", strip_text = "#000000",
               accent = "#E41E26", colour = "#000000", fill = "#7ED321"),
      # green, red, orange, yellow, fizz
      discrete = c("#7ED321", "#E41E26", "#FF7A00", "#FFE600", "#E8FFE0"),
      continuous = c("#1B5E20", "#C8FF4D")
    ),
    light = list(
      cols = c(bg = "#E6EDE2", frame = "#197A00", panel = "#F9FCF8",
               grid = "#D1DACD", text = "#1E3110", title = "#197A00",
               strip = "#197A00", strip_text = "#E6EDE2",
               accent = "#EA272E", colour = "#E6EDE2", fill = "#197A00"),
      discrete = c("#197A00", "#EA272E", "#BB3F00", "#A89100", "#1E3110"),
      continuous = c("#1B5E20", "#6CA000")
    )
  ),
  # a Bawls bottle: cobalt glass, raised bumps, a white logo, a silver cap
  bawls = list(
    title_font = "Libre Caslon Display", title_weight = 400,
    title_face = "plain", title_size = 1.7, mode = "dark",
    dark = list(
      cols = c(bg = "#0B1238", frame = "#0458FF", panel = "#141E52",
               grid = "#26357A", text = "#EEF2FF", title = "#FFFFFF",
               strip = "#0458FF", strip_text = "#FFFFFF",
               accent = "#DCD8CE", colour = "#EEF2FF", fill = "#1F6BFF"),
      # glass blue, cap silver, violet, highlight cyan
      discrete = c("#1F6BFF", "#DCD8CE", "#B39CFF", "#5FD3F3"),
      continuous = c("#191B45", "#5FB4FF")
    ),
    light = list(
      cols = c(bg = "#E6ECFA", frame = "#0458FF", panel = "#F8FAFF",
               grid = "#CED8EE", text = "#191B45", title = "#0440C8",
               strip = "#0440C8", strip_text = "#FFFFFF",
               accent = "#5A4BC8", colour = "#F8FAFF", fill = "#0458FF"),
      # glass blue, cap silver, violet, highlight cyan
      discrete = c("#0458FF", "#6B6455", "#5A4BC8", "#0A7E99"),
      continuous = c("#C9DBFF", "#191B45")
    )
  ),
  # an Orbitz bottle: gold and magenta balls in clear liquid
  orbitz = list(
    title_font = "Permanent Marker", title_weight = 400,
    title_face = "plain", title_size = 1.6, mode = "dark",
    dark = list(
      cols = c(bg = "#070506", frame = "#EFBA09", panel = "#1F201E",
               grid = "#3A3A36", text = "#E2E0DB", title = "#EFBA09",
               strip = "#E21D73", strip_text = "#070506",
               accent = "#E21D73", colour = "#E2E0DB", fill = "#EFBA09"),
      # gold, magenta, sand, maroon, amber, navy
      discrete = c("#EFBA09", "#E21D73", "#E0C66C", "#A20549", "#B27F20",
                   "#163F6F")
    ),
    light = list(
      cols = c(bg = "#F0EAE2", frame = "#8D5F00", panel = "#FDFAF7",
               grid = "#DDD6CC", text = "#372A0B", title = "#8D5F00",
               strip = "#CF0063", strip_text = "#FDFAF7",
               accent = "#CF0063", colour = "#372A0B", fill = "#8D5F00"),
      discrete = c("#8D5F00", "#CF0063", "#A89039", "#95003D", "#A77500",
                   "#163F6F")
    )
  )
)
