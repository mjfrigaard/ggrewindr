#' 90s shoe theme
#'
#' A `ggplot2` theme built from popular 90s shoe companies and styles:
#'
#' * `"jordan"`: Air Jordan XI (1995) in black and red: a black patent
#'   leather background, a red sole frame, strips, and title, red, white,
#'   carbon gray, and sky blue marks, and an Anton title.
#' * `"lagear"`: the L.A. Gear Regulator (1991 and 1992): a black shoe
#'   box, a teal frame, lime strips, lime, orange, royal blue, white,
#'   and teal marks, and a lime Kaushan Script title. Light mode has cream
#'   paper, a black frame, and a teal title, with black marks for white.
#' * `"britishknights"`: the shoes in British Knights print ads: white
#'   leather, a black frame, royal blue strips and title, royal blue, red,
#'   slate teal, and black marks, and an Archivo Black title.
#' * `"reebokpump"`: Reebok Pump print ads: a black Omni Zone, a pump button
#'   orange frame, lime strips, orange, lime, white, and blue marks, and a
#'   white Archivo Narrow title like the ad headlines.
#' * `"airmax"`: Nike Air Max 95 in Grape: gray gradient panels, purple
#'   strips and title, purple, Air bubble teal, black, and gray marks, and a
#'   Barlow Condensed title.
#' * `"docmartens"`: Dr. Martens boots: black leather, a welt stitch yellow
#'   frame, yellow strips, yellow, cherry red (oxblood in light mode), forest
#'   green, white, and slate marks, and a Yellowtail title like the heel loop.
#' * `"timberland"`: Timberland 6 inch boots: wheat nubuck, a brown frame,
#'   wheat strips, wheat, brown, blue, and gray marks, and an Arvo title.
#'
#' Every variant has a dark and a light mode. British Knights, Air Max, and
#' Timberland default to light, the others to dark.
#'
#' @param variant One of `"jordan"` (the default), `"lagear"`,
#'     `"britishknights"`, `"reebokpump"`, `"airmax"`, `"docmartens"`, or
#'     `"timberland"`.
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
#' p <- ggplot(data.frame(x = c("a", "b", "b", "c")), aes(x = x, fill = x)) +
#'   geom_bar() +
#'   labs(title = "Air Jordan")
#' p + theme_shoes("jordan", base_family = "sans", title_family = "sans")
#' p + theme_shoes("lagear", base_family = "sans", title_family = "sans")
#' p + theme_shoes("airmax", mode = "dark", base_family = "sans",
#'                 title_family = "sans")
theme_shoes <- function(variant = c("jordan", "lagear", "britishknights",
                                    "reebokpump", "airmax", "docmartens",
                                    "timberland"),
                        mode = NULL,
                        base_size = 15,
                        base_family = NULL,
                        title_family = NULL) {
  variant <- match.arg(variant)
  spec <- shoes_specs[[variant]]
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
# theme_shoes() can use one theme body. `key` fills the legend keys and `ink`
# is the default ink for marks.
shoes_specs <- list(
  # Air Jordan XI, 1995 (Ma Got Sole on Flickr, CC BY-ND 2.0, linked not
  # bundled): patent leather #131115, sole red #C60404, midsole white #EDFFFF,
  # carbon gray #818795, sky #A3CAE1. Red is brightened on black.
  jordan = list(
    title_font = "Anton", title_weight = 400, title_face = NULL,
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#131115", frame = "#C60404", panel = "#1E1C20",
               grid = "#3A383C", text = "#F4F1EA", title = "#FF4A42",
               strip = "#C60404", strip_text = "#FFFFFF", key = "#1E1C20",
               ink = "#F4F1EA", accent = "#F4F1EA", colour = "#EE3B36",
               fill = "#EE3B36"),
      # sole red, midsole white, carbon gray, sky blue
      discrete = c("#EE3B36", "#F4F1EA", "#7F7F87", "#6DB4E0")
    ),
    # the white midsole
    light = list(
      cols = c(bg = "#E9E7E4", frame = "#131115", panel = "#FFFFFF",
               grid = "#DEDCD9", text = "#131115", title = "#B20E15",
               strip = "#B20E15", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#131115", accent = "#131115", colour = "#C60404",
               fill = "#C60404"),
      # sole red, patent black, carbon gray, sky blue
      discrete = c("#C60404", "#131115", "#85878D", "#2F86BD")
    )
  ),
  # L.A. Gear Regulator pictures, 1991 and 1992 (copyrighted, sampled not
  # bundled). Print ad: paper #FBFCF2, laces #D3CD2A, dial #A9BE26, sole black
  # #0B0A0A, logo teal #1B8E77. Photos of a white pair: orange #DF6336 to
  # #F7672F, blue #08256C to #2D3F7B, box #1D1D1E. Marks are more saturated
  # than the pictures; light mode darkens lime, and dark mode lightens blue.
  lagear = list(
    title_font = "Kaushan Script", title_weight = 400, title_face = NULL,
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#0F0F10", frame = "#1B8E77", panel = "#1B1C1E",
               grid = "#34363A", text = "#F7F7F2", title = "#B8F01E",
               strip = "#B8F01E", strip_text = "#0F0F10", key = "#1B1C1E",
               ink = "#F7F7F2", accent = "#FF6F1F", colour = "#B8F01E",
               fill = "#B8F01E"),
      # dial lime, orange, blue, white leather, logo teal
      discrete = c("#B8F01E", "#FF6F1F", "#3D7BFF", "#F7F7F2", "#1FA98F")
    ),
    # the ad's paper
    light = list(
      cols = c(bg = "#FAF9E8", frame = "#0F0F10", panel = "#FFFFFF",
               grid = "#E8E6D6", text = "#141415", title = "#0A7A6A",
               strip = "#B8E61E", strip_text = "#141415", key = "#FFFFFF",
               ink = "#141415", accent = "#FF5A00", colour = "#62A000",
               fill = "#62A000"),
      # dial lime, orange, blue, sole black, logo teal
      discrete = c("#62A000", "#FF5A00", "#0B46C4", "#141415", "#0A7A6A")
    )
  ),
  # Shoes in three British Knights print ads and catalog pages (copyrighted,
  # sampled not bundled; backdrops left out): leather #F7F7F4 to #D2C7BE,
  # black #0F0D0F, royal blue #1D2B55 to #5C6D8E, red #A4574A to #CB5E51,
  # slate teal #7C8A93. Blue and red are more saturated than the faded scans.
  britishknights = list(
    title_font = "Archivo Black", title_weight = 400, title_face = NULL,
    title_size = 1.3, grid_width = 0.4, mode = "light",
    # the white high top
    light = list(
      cols = c(bg = "#E6E1DB", frame = "#0F0D0F", panel = "#FAFAF8",
               grid = "#E3DFDA", text = "#0F0D0F", title = "#1D4596",
               strip = "#1D4596", strip_text = "#FFFFFF", key = "#FAFAF8",
               ink = "#0F0D0F", accent = "#C93A32", colour = "#1D4596",
               fill = "#1D4596"),
      # royal blue, red, slate teal, black
      discrete = c("#1D4596", "#C93A32", "#6C8FA3", "#0F0D0F")
    ),
    # the black runner
    dark = list(
      cols = c(bg = "#0F0D0F", frame = "#2F5FC4", panel = "#1E1C1F",
               grid = "#3B383C", text = "#F7F7F4", title = "#F7F7F4",
               strip = "#2F5FC4", strip_text = "#FFFFFF", key = "#1E1C1F",
               ink = "#F7F7F4", accent = "#E2574C", colour = "#5C8AE6",
               fill = "#5C8AE6"),
      # royal blue, red, slate teal, leather white
      discrete = c("#5C8AE6", "#E2574C", "#9DB9C7", "#F7F7F4")
    )
  ),
  # Three Reebok Pump print ads (copyrighted, sampled not bundled): the black
  # Omni Zone (1990), the white and blue Pump, and the white and lime
  # Twilight Zone. Black #050406 to #161519, leather white, gray #C6C5C9,
  # button orange #D35C39, lime #C3D258, blue #2E4062 to #46618F. Colors are
  # brightened on black and darkened on white for contrast.
  reebokpump = list(
    title_font = "Archivo Narrow", title_weight = 700, title_face = "bold",
    title_size = 1.6, grid_width = 0.4, mode = "dark",
    # the black Omni Zone
    dark = list(
      cols = c(bg = "#0A0A0C", frame = "#EE5A30", panel = "#1B1A1E",
               grid = "#38373C", text = "#F4F3F1", title = "#FFFFFF",
               strip = "#C4DB3A", strip_text = "#0A0A0C", key = "#1B1A1E",
               ink = "#F4F3F1", accent = "#C4DB3A", colour = "#EE5A30",
               fill = "#EE5A30"),
      # button orange, lime, leather white, blue
      discrete = c("#EE5A30", "#C4DB3A", "#F4F3F1", "#5B82C4")
    ),
    # the white Pump and Twilight Zone
    light = list(
      cols = c(bg = "#E4E4E6", frame = "#161519", panel = "#FFFFFF",
               grid = "#DEDEE1", text = "#161519", title = "#161519",
               strip = "#C4DB3A", strip_text = "#161519", key = "#FFFFFF",
               ink = "#161519", accent = "#2E4A86", colour = "#C23A0C",
               fill = "#C23A0C"),
      # button orange, blue, lime, black
      discrete = c("#C23A0C", "#2E4A86", "#8A9E1C", "#161519")
    )
  ),
  # Nike Air Max 95 in Grape (Footshop on Wikimedia Commons, linked not
  # bundled): white, gray gradient #E4E2E6 to #948F95, purple #3F1C90, Air
  # bubble teal #007177 to #3CA6A2, outsole black #07060A.
  airmax = list(
    title_font = "Barlow Condensed", title_weight = 700, title_face = "bold",
    title_size = 1.6, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#E4E2E6", frame = "#948F95", panel = "#FFFFFF",
               grid = "#E4E2E6", text = "#1B1A20", title = "#3F1C90",
               strip = "#3F1C90", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#1B1A20", accent = "#139998", colour = "#3F1C90",
               fill = "#3F1C90"),
      # grape, Air bubble teal, outsole black, gray
      discrete = c("#3F1C90", "#007177", "#1B1A20", "#948F95")
    ),
    # the outsole
    dark = list(
      cols = c(bg = "#16151B", frame = "#139998", panel = "#222028",
               grid = "#3B3843", text = "#E4E2E6", title = "#3CC8C2",
               strip = "#139998", strip_text = "#07060A", key = "#222028",
               ink = "#E4E2E6", accent = "#9B7BF0", colour = "#3CC8C2",
               fill = "#3CC8C2"),
      # grape, Air bubble teal, upper white, gray
      discrete = c("#9B7BF0", "#3CC8C2", "#E4E2E6", "#7D7880")
    )
  ),
  # Dr. Martens 10 eyelet boots (Khaosaming, CC BY-SA 3.0): leather #0C0C0D
  # to #2A292B, glint slate #757378 to #8C8DA8, speckled floor #D1CECB to
  # #FDFBF4, heel loop and welt stitch yellow. Cherry red, oxblood, and forest
  # green are other popular boot colors, not in the photo.
  docmartens = list(
    title_font = "Yellowtail", title_weight = 400, title_face = NULL,
    title_size = 1.7, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#0C0C0D", frame = "#D9B92E", panel = "#1C1C1E",
               grid = "#3A3A3D", text = "#F1ECE0", title = "#E8C63A",
               strip = "#E8C63A", strip_text = "#0C0C0D", key = "#1C1C1E",
               ink = "#F1ECE0", accent = "#D04A55", colour = "#E8C63A",
               fill = "#E8C63A"),
      # stitch yellow, cherry red, forest green, white, slate
      discrete = c("#E8C63A", "#D04A55", "#2A7A4A", "#F1ECE0", "#7C7F95")
    ),
    # the speckled floor
    light = list(
      cols = c(bg = "#E3DFD8", frame = "#0C0C0D", panel = "#FDFBF4",
               grid = "#E3DFD8", text = "#1C1C1E", title = "#1C1C1E",
               strip = "#E8C63A", strip_text = "#0C0C0D", key = "#FDFBF4",
               ink = "#1C1C1E", accent = "#7A1A26", colour = "#1C1C1E",
               fill = "#1C1C1E"),
      # leather black, oxblood, forest green, stitch yellow, slate
      discrete = c("#1C1C1E", "#7A1A26", "#2F7D4F", "#A5850E", "#7A7F9A")
    )
  ),
  # Timberland 6 inch boots (Dough4872, public domain): nubuck #D4B895 to
  # #BB9D7B, shadow #947242, laces and collar brown #684624 to #492F1D, box
  # blue #3E568F, eyelet gray #98969C.
  timberland = list(
    title_font = "Arvo", title_weight = 400, title_face = "bold",
    title_size = 1.3, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#EBD9BC", frame = "#684624", panel = "#FBF5EA",
               grid = "#EADFCB", text = "#32251A", title = "#684624",
               strip = "#D4B895", strip_text = "#32251A", key = "#FBF5EA",
               ink = "#32251A", accent = "#3E568F", colour = "#B57F3C",
               fill = "#B57F3C"),
      # wheat, collar brown, box blue, eyelet gray
      discrete = c("#B57F3C", "#492F1D", "#3E568F", "#8B8990")
    ),
    # the brown collar
    dark = list(
      cols = c(bg = "#2A1C12", frame = "#D4B895", panel = "#38271A",
               grid = "#57402E", text = "#F8EAD4", title = "#DBB77A",
               strip = "#D4B895", strip_text = "#2A1C12", key = "#38271A",
               ink = "#F8EAD4", accent = "#86A5EA", colour = "#DBB77A",
               fill = "#DBB77A"),
      # wheat, box blue, lace white, leather brown
      discrete = c("#DBB77A", "#6F93E6", "#F8EAD4", "#A8744A")
    )
  )
)
