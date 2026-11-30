#' 90s snack theme
#'
#' A `ggplot2` theme built from three 90s snacks:
#'
#' * `"squeezit"`: Squeezit drink bottles on gravel: a gravel background, a
#'   red frame and title, red, orange, green, pink, blue, and gold bottle
#'   marks, and a Marcellus title.
#' * `"gushers"`: Fruit Gushers: a white plate background, a red frame and
#'   title, red, green, teal, orange, and pink fruit snack marks, and a
#'   Patrick Hand title.
#' * `"happymeal"`: a McDonald's Happy Meal box: a red box, golden yellow
#'   marks, a cream plot area, and a Varela Round title.
#'
#' Every variant has a dark and a light mode. Squeezit and Gushers default to
#' light, the Happy Meal defaults to dark (the red box).
#'
#' @param variant One of `"squeezit"` (the default), `"gushers"`, or
#'     `"happymeal"`.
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
#'   labs(title = "Fruit Gushers")
#' p + theme_snacks("gushers", base_family = "sans", title_family = "sans")
#' p + theme_snacks("happymeal", mode = "light", base_family = "sans",
#'                  title_family = "sans")
theme_snacks <- function(variant = c("squeezit", "gushers", "happymeal"),
                         mode = NULL,
                         base_size = 15,
                         base_family = NULL,
                         title_family = NULL) {
  variant <- match.arg(variant)
  spec <- snacks_specs[[variant]]
  if (is.null(mode)) {
    mode <- spec$mode
  }
  mode <- match.arg(mode, c("dark", "light"))
  if (is.null(base_family)) {
    base_family <- register_font("Arimo")
  }
  if (is.null(title_family)) {
    title_family <- register_font(spec$title_font)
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
# palettes share role names so theme_snacks() can use one theme body. `ink`
# is the default mark ink, which differs from the text colour for the Happy
# Meal box.
snacks_specs <- list(
  # Squeezit bottles standing in gravel
  squeezit = list(
    title_font = "Marcellus", title_face = "bold", title_size = 1.5,
    mode = "light",
    light = list(
      cols = c(bg = "#C1BCB5", frame = "#B21527", panel = "#E4E0DA",
               grid = "#AAA094", text = "#43332D", title = "#B21527",
               strip = "#43332D", strip_text = "#E4E0DA", ink = "#43332D",
               accent = "#4B9ACB", colour = "#43332D", fill = "#B21527"),
      # red, orange, green, pink, blue, gold
      discrete = c("#B21527", "#BB5E03", "#026400", "#D36165", "#4B9ACB",
                   "#BE974F")
    ),
    # wet gravel at night
    dark = list(
      cols = c(bg = "#2A2724", frame = "#E8484F", panel = "#38342F",
               grid = "#524C45", text = "#E4E0DA", title = "#E8484F",
               strip = "#E4E0DA", strip_text = "#2A2724", ink = "#E4E0DA",
               accent = "#6FB4E0", colour = "#E4E0DA", fill = "#E8484F"),
      # red, orange, green, pink, blue, gold
      discrete = c("#E8484F", "#F08A2E", "#9ADB8F", "#F2A0A3", "#6FB4E0",
                   "#D9B36B")
    )
  ),
  # a pile of Fruit Gushers
  gushers = list(
    title_font = "Patrick Hand", title_face = NULL, title_size = 1.5,
    mode = "light",
    light = list(
      cols = c(bg = "#F2F1F0", frame = "#D01D27", panel = "#FFFFFF",
               grid = "#DAD9D8", text = "#1C180C", title = "#D01D27",
               strip = "#4E6B44", strip_text = "#F2F1F0", ink = "#1C180C",
               accent = "#225453", colour = "#D01D27", fill = "#D01D27"),
      # red, green, teal, orange, pink, maroon, moss, gray
      discrete = c("#D01D27", "#4E6B44", "#225453", "#E06A2A", "#D16165",
                   "#63291F", "#223700", "#7B7A7B")
    ),
    # the dark wrapper ink becomes the background
    dark = list(
      cols = c(bg = "#1C180C", frame = "#F0444C", panel = "#2A2618",
               grid = "#454030", text = "#F2F1F0", title = "#F0444C",
               strip = "#9ED4A1", strip_text = "#1C180C", ink = "#F2F1F0",
               accent = "#008591", colour = "#D82607", fill = "#D82607"),
      # red, green, teal, orange, pink, maroon, moss, gray
      discrete = c("#D82607", "#9ED4A1", "#008591", "#EB8300", "#FFD3E5",
                   "#C27A60", "#D1EE31", "#A8A8A8")
    )
  ),
  # a McDonald's Happy Meal box
  happymeal = list(
    title_font = "Varela Round", title_face = NULL, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#A0372B", frame = "#E5C049", panel = "#FFF7E0",
               grid = "#F6D7A7", text = "#FFFFFF", title = "#E5C049",
               strip = "#E5C049", strip_text = "#631D19", ink = "#631D19",
               accent = "#A0372B", colour = "#A0372B", fill = "#E5C049"),
      # yellow, brown, orange, green
      discrete = c("#E5C049", "#631D19", "#F7941D", "#2E8B57")
    ),
    # the cream plot area becomes the background
    light = list(
      cols = c(bg = "#FFF7E0", frame = "#A0372B", panel = "#FFFFFF",
               grid = "#F6D7A7", text = "#631D19", title = "#A0372B",
               strip = "#A0372B", strip_text = "#FFFFFF", ink = "#631D19",
               accent = "#A0372B", colour = "#A0372B", fill = "#B78C47"),
      # gold, brown, orange, green
      discrete = c("#B78C47", "#631D19", "#D57B00", "#2E8B57")
    )
  )
)
