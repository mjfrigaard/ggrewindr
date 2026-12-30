#' 90s car theme
#'
#' A `ggplot2` theme built from 90s cars and weird 90s car trends:
#'
#' * `"travtek"`: TravTek (1992), the in-car navigation test run in 100
#'   Oldsmobile Toronados in Orlando: a black dashboard, a charcoal CRT,
#'   cyan touchscreen button strips, cyan, green, yellow, and red map marks,
#'   and a yellow Cousine title like the welcome screen.
#' * `"digitaldash"`: a vacuum fluorescent digital dashboard (Mercury Grand
#'   Marquis): a black cluster, a charcoal bezel frame, VFD teal text,
#'   teal, yellow, red, and orange gauge marks, and a yellow Archivo Narrow
#'   title like the warning lights.
#' * `"teal"`: teal paint, here a Chevrolet Cavalier in Bright Aqua Metallic:
#'   an overcast sky background, an aqua frame and strips, aqua, amber
#'   lamp, bumper black, and highlight blue marks, and a Barlow title.
#' * `"crt"`: a late 80s GM CRT touchscreen showing its navigation compass:
#'   a dark bezel, a blue screen with a green grid, orange button strips,
#'   green, orange, white, and pink marks, and a Barlow Condensed title.
#' * `"countach"`: the Lamborghini Countach 25th Anniversary (1988 to 1990) in
#'   Rosso Siviglia: a black interior, a red frame and strips, paint red,
#'   white, turn signal amber, and wheel silver marks, and a red Michroma
#'   title. Light mode has a black frame and strips, with black marks for
#'   white.
#' * `"f1lm"`: the McLaren F1 LM (1995). Light mode is the exterior: a papaya
#'   orange frame, black carbon strips and title, and a pale gray background.
#'   Dark mode is the interior: bare carbon, a charcoal suede panel, a gray suede frame,
#'   and papaya strips like the driver's seat. Both have papaya, black (white
#'   in dark mode), harness buckle blue, and suede gray marks, and a slanted
#'   Chakra Petch title.
#' * `"viper"`: the second generation Dodge Viper GTS (1996 to 2002) in blue:
#'   a blue frame, white strips like its racing stripes, and a white title on
#'   navy. Light mode is a silver GTS with blue stripes: a silver frame and
#'   background, with blue strips and title. Both have blue, white (black in
#'   light mode), red, and yellow marks, and a Sedgwick Ave Display title like
#'   the Viper badge.
#'
#' Every variant has a dark and a light mode. Teal and the F1 LM default to
#' light, the others to dark.
#'
#' @param variant One of `"travtek"` (the default), `"digitaldash"`,
#'     `"teal"`, `"crt"`, `"countach"`, `"f1lm"`, or
#'     `"viper"`.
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
#'   labs(title = "TravTek")
#' p + theme_cars("travtek", base_family = "sans", title_family = "sans")
#' p + theme_cars("digitaldash", base_family = "sans", title_family = "sans")
#' p + theme_cars("teal", mode = "dark", base_family = "sans",
#'                title_family = "sans")
#' p + theme_cars("crt", base_family = "sans", title_family = "sans")
#' p + theme_cars("countach", base_family = "sans", title_family = "sans")
#' p + theme_cars("f1lm", base_family = "sans", title_family = "sans")
#' p + theme_cars("viper", base_family = "sans", title_family = "sans")
theme_cars <- function(variant = c("travtek", "digitaldash", "teal", "crt",
                                   "countach", "f1lm", "viper"),
                       mode = NULL,
                       base_size = 15,
                       base_family = NULL,
                       title_family = NULL) {
  variant <- match.arg(variant)
  spec <- cars_specs[[variant]]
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
# theme_cars() can use one theme body. `key` fills the legend keys and `ink`
# is the default ink for marks.
cars_specs <- list(
  # TravTek video stills (Motoring TV, linked not bundled): dashboard black,
  # CRT #383B3D, white text #DFDFE1, welcome text yellow #EBE9AA, button
  # cyan #A2F2FC, map cyan #7EC5D7, YES/NO green #90E581, street blue
  # #89B7D1, interstate red. Green and red are shifted for colour blindness.
  travtek = list(
    title_font = "Cousine", title_weight = 700, title_face = "bold",
    title_size = 1.4, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#1C1D1E", frame = "#4A4B4C", panel = "#2E3133",
               grid = "#46505A", text = "#DFDFE1", title = "#E8E27A",
               strip = "#A2F2FC", strip_text = "#1C1D1E", key = "#2E3133",
               ink = "#DFDFE1", accent = "#7EC5D7", colour = "#7EC5D7",
               fill = "#7EC5D7"),
      # map cyan, button green, welcome yellow, interstate red
      discrete = c("#7EC5D7", "#4FB83F", "#ECE57A", "#E07070")
    ),
    # the FHWA report's printed screens
    light = list(
      cols = c(bg = "#E6E7E8", frame = "#393A3A", panel = "#FFFFFF",
               grid = "#D9DEE3", text = "#1C1D1E", title = "#1F6F80",
               strip = "#7EC5D7", strip_text = "#1C1D1E", key = "#FFFFFF",
               ink = "#1C1D1E", accent = "#1C7C90", colour = "#1C7C90",
               fill = "#1C7C90"),
      # cyan, green, yellow, and black
      discrete = c("#1C7C90", "#3B9A2F", "#806F00", "#1C1D1E")
    )
  ),
  # Mercury Grand Marquis VFD cluster (Ruben de Rijcke, CC BY-SA 3.0): black
  # #121412, bezel #40494A, VFD teal #3FECBA, yellow #FEFA43, red #C6130E,
  # orange gear letter, blue vinyl dash #5A748C.
  digitaldash = list(
    title_font = "Archivo Narrow", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#121412", frame = "#40494A", panel = "#0A0C0A",
               grid = "#1F2A26", text = "#3FECBA", title = "#FEFA43",
               strip = "#3FECBA", strip_text = "#121412", key = "#0A0C0A",
               ink = "#3FECBA", accent = "#FEFA43", colour = "#3FECBA",
               fill = "#3FECBA"),
      # VFD teal, yellow, red, and orange
      discrete = c("#3FECBA", "#FEFA43", "#F2443A", "#F08A30")
    ),
    # the cluster switched off, framed by the blue vinyl dash
    light = list(
      cols = c(bg = "#DCE3E8", frame = "#5A748C", panel = "#FFFFFF",
               grid = "#E3E8EB", text = "#0E3B30", title = "#0E3B30",
               strip = "#5A748C", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#0E3B30", accent = "#0E8A6A", colour = "#0E8A6A",
               fill = "#0E8A6A"),
      # teal, olive, red, and black
      discrete = c("#0E8A6A", "#635A00", "#D63A2E", "#1E2227")
    )
  ),
  # Chevrolet Cavalier in Bright Aqua Metallic (Cutlass, CC0): paint
  # #1F4058 to #126692 to #17ABDB to #61C2EA, amber lamp #F2884B, bumper
  # #06090D, overcast sky #C2CED1.
  teal = list(
    title_font = "Barlow", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#E3EAEC", frame = "#126692", panel = "#F7FAFB",
               grid = "#D3DEE2", text = "#1F2A33", title = "#126692",
               strip = "#126692", strip_text = "#FFFFFF", key = "#F7FAFB",
               ink = "#1F2A33", accent = "#C8581A", colour = "#126692",
               fill = "#126692"),
      # aqua, amber, bumper black, highlight blue
      discrete = c("#126692", "#C8581A", "#1E2227", "#4F8FB5")
    ),
    # the car in a parking lot at night
    dark = list(
      cols = c(bg = "#1E2125", frame = "#17ABDB", panel = "#2A2E33",
               grid = "#3D434A", text = "#E3EAEC", title = "#61C2EA",
               strip = "#17ABDB", strip_text = "#0B0E12", key = "#2A2E33",
               ink = "#E3EAEC", accent = "#F2884B", colour = "#61C2EA",
               fill = "#61C2EA"),
      # aqua, amber, chrome, lot line yellow
      discrete = c("#61C2EA", "#F2884B", "#E3EAEC", "#E2C64A")
    )
  ),
  # GM CRT navigation screen (Oldsmobile_CRT.jpg on Wikimedia Commons,
  # linked not bundled): bezel #1E1C20, screen blue #0104FC, grid green
  # #18BC58, PWR and OFF button orange #EA7211, screen text #D0E9FF, red
  # heading stripe. Blue is darkened and green brightened for contrast.
  crt = list(
    title_font = "Barlow Condensed", title_weight = 700, title_face = NULL,
    title_size = 1.6, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#1E1C20", frame = "#5A5560", panel = "#1418B8",
               grid = "#23935A", text = "#D0E9FF", title = "#D0E9FF",
               strip = "#EA7211", strip_text = "#1E1C20", key = "#1418B8",
               ink = "#D0E9FF", accent = "#F59A3C", colour = "#3FD46E",
               fill = "#3FD46E"),
      # grid green, button orange, screen white, stripe pink
      discrete = c("#3FD46E", "#F59A3C", "#D0E9FF", "#FF7A9A")
    ),
    # the screen colours on paper
    light = list(
      cols = c(bg = "#DCDAE0", frame = "#1418B8", panel = "#FFFFFF",
               grid = "#DADDF2", text = "#1E1C20", title = "#1418B8",
               strip = "#1418B8", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#1E1C20", accent = "#C2560A", colour = "#1418B8",
               fill = "#1418B8"),
      # screen blue, grid green, button orange, bezel black
      discrete = c("#1418B8", "#0E8A45", "#C2560A", "#1E1C20")
    )
  ),
  # Lamborghini Countach 25th Anniversary in Rosso Siviglia (Mr.choppers,
  # CC BY-SA 4.0): paint #900322 to #C2042D and #A60213 to #C21638, amber
  # turn signals #E58B1E to #F39009, wheel silver #83939E, black interior.
  # Red is warmed, and brightened in dark mode, for contrast.
  countach = list(
    title_font = "Michroma", title_weight = 400, title_face = NULL,
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#121113", frame = "#C4161C", panel = "#1C1B1D",
               grid = "#343236", text = "#F3F1EC", title = "#F0433A",
               strip = "#C4161C", strip_text = "#FFFFFF", key = "#1C1B1D",
               ink = "#F3F1EC", accent = "#E8A838", colour = "#F0433A",
               fill = "#F0433A"),
      # paint red, white, turn signal amber, wheel silver
      discrete = c("#F0433A", "#F3F1EC", "#E8A838", "#8E959C")
    ),
    light = list(
      cols = c(bg = "#ECEAE6", frame = "#1A1A1C", panel = "#FFFFFF",
               grid = "#E2E0DC", text = "#1A1A1C", title = "#C4161C",
               strip = "#1A1A1C", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#1A1A1C", accent = "#B8801A", colour = "#C4161C",
               fill = "#C4161C"),
      # paint red, trim black, turn signal amber, wheel silver
      discrete = c("#C4161C", "#1A1A1C", "#B8801A", "#7C8288")
    )
  ),
  # McLaren F1 LM. Exterior (Clement Bucco-Lechat, CC BY-SA 3.0, and Chelsea
  # Jay, CC BY-SA 4.0): papaya #FB9003 to #F7A403, shadow #BF6208, carbon
  # #110C0D. Interior (Chelsea Jay, linked not bundled): seat #FDA906, suede
  # #463E3D to #9F9893, carbon #110807, blue harness buckle #1851BC. Papaya
  # marks are darkened on white, and blue is brightened on charcoal.
  f1lm = list(
    title_font = "Chakra Petch Italic", title_weight = 700, title_face = NULL,
    title_size = 1.7, grid_width = 0.4, mode = "light",
    # the exterior
    light = list(
      cols = c(bg = "#EDEAE7", frame = "#FB9003", panel = "#FFFFFF",
               grid = "#E6E2DF", text = "#110F10", title = "#110F10",
               strip = "#110F10", strip_text = "#FB9003", key = "#FFFFFF",
               ink = "#110F10", accent = "#1851BC", colour = "#D06A00",
               fill = "#D06A00"),
      # papaya shadow, carbon black, buckle blue, suede gray
      discrete = c("#D06A00", "#1A1718", "#1851BC", "#8A8588")
    ),
    # the interior
    dark = list(
      cols = c(bg = "#110F10", frame = "#5C575B", panel = "#2B2627",
               grid = "#463E3D", text = "#F2EEE9", title = "#FB9003",
               strip = "#FB9003", strip_text = "#110F10", key = "#2B2627",
               ink = "#F2EEE9", accent = "#5B9BF0", colour = "#FB9003",
               fill = "#FB9003"),
      # papaya, white, buckle blue, suede gray
      discrete = c("#FB9003", "#F2EEE9", "#5B9BF0", "#8F898C")
    )
  ),
  # Dodge Viper GTS, second generation (SR II). Blue with white stripes
  # (Greg Gjerdingen, CC BY 2.0; Michael Barera, CC BY-SA 4.0): #19206A to
  # #1B3FA3 to #5984E9. Other factory cars: red #A60508 to #EA3D45, yellow
  # #D9AA3B to #EFC157, shadow #AC8023, and silver with blue stripes.
  viper = list(
    title_font = "Sedgwick Ave Display", title_weight = 400, title_face = NULL,
    title_size = 1.9, grid_width = 0.4, mode = "dark",
    # blue with white stripes
    dark = list(
      cols = c(bg = "#0A0F24", frame = "#1B3FA3", panel = "#121A3A",
               grid = "#26305A", text = "#F4F6FA", title = "#F4F6FA",
               strip = "#F4F6FA", strip_text = "#1B3FA3", key = "#121A3A",
               ink = "#F4F6FA", accent = "#EFC157", colour = "#6A93F5",
               fill = "#6A93F5"),
      # blue, stripe white, red, yellow
      discrete = c("#6A93F5", "#F4F6FA", "#F2504F", "#EFC157")
    ),
    # silver with blue stripes
    light = list(
      cols = c(bg = "#E4E7EC", frame = "#9AA3B0", panel = "#FFFFFF",
               grid = "#DFE3E9", text = "#14161C", title = "#1B3FA3",
               strip = "#1B3FA3", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#14161C", accent = "#C8171F", colour = "#1B3FA3",
               fill = "#1B3FA3"),
      # blue, tire black, red, yellow
      discrete = c("#1B3FA3", "#14161C", "#C8171F", "#B58A1E")
    )
  )
)
