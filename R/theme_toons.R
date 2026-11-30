#' 90s cartoon theme
#'
#' A `ggplot2` theme built from 90s cartoons:
#'
#' * `"snick"`: Nickelodeon's Saturday night block (SNICK): a night purple
#'   background, an orange frame and title, the orange couch, slime green,
#'   purple, blue, yellow, pink, and white marks, and an Archivo Black title.
#'
#' Every variant has a dark and a light mode. SNICK defaults to dark.
#'
#' @param variant `"snick"` (the default).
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
#'   labs(title = "SNICK")
#' p + theme_toons("snick", base_family = "sans", title_family = "sans")
#' p + theme_toons("snick", mode = "light", base_family = "sans",
#'                 title_family = "sans")
theme_toons <- function(variant = c("snick"),
                        mode = NULL,
                        base_size = 15,
                        base_family = NULL,
                        title_family = NULL) {
  variant <- match.arg(variant)
  spec <- toons_specs[[variant]]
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
      geom = ggplot2::element_geom(ink = cols[["text"]],
                                   paper = cols[["panel"]],
                                   accent = cols[["accent"]],
                                   colour = cols[["colour"]],
                                   fill = cols[["fill"]],
                                   family = base_family)
    )
}

# Each variant: title font, default mode, and a dark and light palette. The
# palettes share role names so theme_toons() can use one theme body.
toons_specs <- list(
  # Nickelodeon orange, slime green, and the SNICK night sky
  snick = list(
    title_font = "Archivo Black", title_weight = 400, title_size = 1.4,
    mode = "dark",
    dark = list(
      cols = c(bg = "#1E1238", frame = "#F57D0D", panel = "#2C1D52",
               grid = "#46356F", text = "#F4F1FA", title = "#F57D0D",
               strip = "#F57D0D", strip_text = "#1E1238",
               accent = "#8CC63F", colour = "#F57D0D", fill = "#F57D0D"),
      # orange, slime, purple, blue, yellow, pink, white
      discrete = c("#F57D0D", "#8CC63F", "#A16BD9", "#29B6F6", "#FFD200",
                   "#FF5FA2", "#F4F1FA")
    ),
    light = list(
      cols = c(bg = "#EDE9FB", frame = "#B54600", panel = "#FBFAFF",
               grid = "#D9D4E9", text = "#2F2843", title = "#B54600",
               strip = "#B54600", strip_text = "#EDE9FB",
               accent = "#3B7700", colour = "#B54600", fill = "#B54600"),
      discrete = c("#B54600", "#3B7700", "#AD79E5", "#0085C3", "#B58C00",
                   "#F6569A", "#2F2843")
    )
  )
)
