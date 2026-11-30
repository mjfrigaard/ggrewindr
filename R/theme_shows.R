#' 90s TV show theme
#'
#' A `ggplot2` theme built from four 90s TV shows:
#'
#' * `"freshprince"`: The Fresh Prince of Bel-Air logo: a pink glow
#'   background, a graffiti green frame, green, teal, lime, and olive marks,
#'   a teal to lime continuous fill, and an Archivo Black title.
#' * `"savedbythebell"`: the Saved by the Bell logo: a black background with
#'   a royal blue frame, a white panel, sky blue, pink, yellow, orange, royal,
#'   and navy marks, and a yellow Yellowtail title.
#' * `"seinfeld"`: the Seinfeld logo: the black drop shadow background, a
#'   yellow frame, a red Special Elite title, and yellow, red, cyan, and white
#'   marks.
#' * `"powerrangers"`: the Mighty Morphin Power Rangers: a light gray
#'   background, a gold lightning bolt frame, the six Ranger suit colors as
#'   marks, and a red Cormorant SC title.
#'
#' Every variant has a dark and a light mode. The Fresh Prince and the Power
#' Rangers default to light, the others default to dark.
#'
#' @param variant One of `"freshprince"` (the default), `"savedbythebell"`,
#'     `"seinfeld"`, or `"powerrangers"`.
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
#'   labs(title = "Seinfeld")
#' p + theme_shows("seinfeld", base_family = "sans", title_family = "sans")
#' p + theme_shows("powerrangers", mode = "dark", base_family = "sans",
#'                 title_family = "sans")
theme_shows <- function(variant = c("freshprince", "savedbythebell",
                                    "seinfeld", "powerrangers"),
                        mode = NULL,
                        base_size = 15,
                        base_family = NULL,
                        title_family = NULL) {
  variant <- match.arg(variant)
  spec <- shows_specs[[variant]]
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
  if (!is.null(pal$fill_continuous)) {
    # continuous fills
    thm <- thm + ggplot2::theme(palette.fill.continuous = pal$fill_continuous)
  }
  thm
}

# Each variant: title font and face, default mode, and a dark and light
# palette. The palettes share role names so theme_shows() can use one theme
# body. `fill_continuous` is optional.
shows_specs <- list(
  # the Fresh Prince of Bel-Air logo: graffiti greens, a cyan Bel-Air, and a
  # pink glow
  freshprince = list(
    title_font = "Archivo Black", title_weight = 400,
    title_size = 1.4, mode = "light",
    light = list(
      cols = c(bg = "#FBD5F0", frame = "#3CD039", panel = "#FFFFFF",
               grid = "#F4BDE3", text = "#3A4D21", title = "#009200",
               strip = "#3CD039", strip_text = "#3A4D21",
               accent = "#33B6B7", colour = "#3A4D21", fill = "#3CD039"),
      # green, teal, lime, olive
      discrete = c("#3CD039", "#33B6B7", "#BCF22A", "#3A4D21"),
      fill_continuous = c("#33B6B7", "#BCF22A")
    ),
    # the olive outline becomes the background, the pink glow the text
    dark = list(
      cols = c(bg = "#1A2410", frame = "#3CD039", panel = "#24301A",
               grid = "#3A4D21", text = "#FBD5F0", title = "#3CD039",
               strip = "#3CD039", strip_text = "#1A2410",
               accent = "#33B6B7", colour = "#FBD5F0", fill = "#3CD039"),
      # green, teal, lime, pink glow
      discrete = c("#3CD039", "#33B6B7", "#BCF22A", "#F4BDE3"),
      fill_continuous = c("#33B6B7", "#BCF22A")
    )
  ),
  # the Saved by the Bell logo colors
  savedbythebell = list(
    title_font = "Yellowtail", title_weight = 400,
    title_size = 1.8, mode = "dark",
    dark = list(
      cols = c(bg = "#292424", frame = "#415DE5", panel = "#FFFFFF",
               grid = "#E6E6E6", text = "#F5F5F5", title = "#E4CD0E",
               strip = "#459CFA", strip_text = "#292424",
               accent = "#415DE5", colour = "#292424", fill = "#459CFA"),
      # sky, pink, yellow, orange, royal, navy
      discrete = c("#459CFA", "#F96083", "#E4CD0E", "#DB590E", "#415DE5",
                   "#364C82")
    ),
    # a chalk background with a royal title and darker logo marks
    light = list(
      cols = c(bg = "#F5F5F5", frame = "#415DE5", panel = "#FFFFFF",
               grid = "#E6E6E6", text = "#292424", title = "#415DE5",
               strip = "#415DE5", strip_text = "#FFFFFF",
               accent = "#E0406A", colour = "#FFFFFF", fill = "#1F7AE0"),
      # sky, pink, yellow, orange, royal, navy
      discrete = c("#1F7AE0", "#E0406A", "#A89000", "#C24A05", "#415DE5",
                   "#364C82")
    )
  ),
  # the Seinfeld logo: a yellow oval, red letters, a cyan dot over the i,
  # and a black drop shadow
  seinfeld = list(
    title_font = "Special Elite", title_weight = 400, title_face = "bold",
    title_size = 1.5, mode = "dark",
    dark = list(
      cols = c(bg = "#0F0803", frame = "#F7D524", panel = "#1F1A16",
               grid = "#3D352D", text = "#FFFFFF", title = "#EC1D2F",
               strip = "#F7D524", strip_text = "#0F0803",
               accent = "#EC1D2F", colour = "#F7D524", fill = "#F7D524"),
      discrete = c("#F7D524", "#EC1D2F", "#2EB8CA", "#FFFFFF")
    ),
    light = list(
      cols = c(bg = "#F7D524", frame = "#0F0803", panel = "#FFFFFF",
               grid = "#F1E6B8", text = "#0F0803", title = "#E9172B",
               strip = "#E9172B", strip_text = "#FFFFFF",
               accent = "#E9172B", colour = "#0F0803", fill = "#E9172B"),
      discrete = c("#E9172B", "#2EB8CA", "#D6B500", "#0F0803")
    )
  ),
  # the six Ranger suits and the lightning bolt
  powerrangers = list(
    title_font = "Cormorant SC", title_weight = 600,
    title_size = 1.4, mode = "light",
    light = list(
      cols = c(bg = "#EDEDED", frame = "#F5B800", panel = "#FFFFFF",
               grid = "#E0E0E0", text = "#1A1A1A", title = "#D7141A",
               strip = "#1A1A1A", strip_text = "#FFFFFF",
               accent = "#F5B800", colour = "#D7141A", fill = "#D7141A"),
      # red, blue, yellow, pink, black, green
      discrete = c("#D7141A", "#1F4FBF", "#F5C400", "#F06EAA", "#2B2B2B",
                   "#1E9E3C")
    ),
    # the Black Ranger suit becomes the background; silver replaces black
    dark = list(
      cols = c(bg = "#1A1A1A", frame = "#F5B800", panel = "#242424",
               grid = "#3A3A3A", text = "#EDEDED", title = "#FF4A4F",
               strip = "#F5B800", strip_text = "#1A1A1A",
               accent = "#F5B800", colour = "#FF4A4F", fill = "#FF4A4F"),
      # red, blue, yellow, pink, silver, green
      discrete = c("#FF4A4F", "#4F86FF", "#F5C400", "#F06EAA", "#EDEDED",
                   "#3CCB6B")
    )
  )
)
