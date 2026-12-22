#' 90s tech theme
#'
#' A `ggplot2` theme built from nine pieces of 90s tech:
#'
#' * `"audrey"`: the 3Com Audrey internet appliance: a white plastic
#'   background, a black tile frame, teal, navy, tan, brown, and aqua marks,
#'   and a teal Varela Round title.
#' * `"cuseeme"`: the CU-SeeMe phone book window: a dithered gray background,
#'   a black frame, a white panel, black, magenta, and gray marks, and a
#'   magenta Noto Sans title.
#' * `"cuecat"`: the :CueCat barcode scanner: a pale paper background, a putty
#'   frame, red, ink, LED orange, and putty marks, and a red Permanent Marker
#'   title.
#' * `"visor"`: a green Handspring Visor Deluxe: a pale lavender background, a
#'   translucent green frame, a gray LCD panel, green, gray, mint, and silver
#'   marks, and a Fira Sans title.
#' * `"microdrive"`: IBM and Hitachi Microdrive cards: a tan desk background, a
#'   black frame, IBM blue, red, navy, and Hitachi sky blue marks, and a red
#'   Tinos title.
#' * `"palmpilot"`: a PalmPilot Professional: a charcoal case background, a
#'   teal frame, a green LCD panel, ink, LCD green, plum, and teal marks, and
#'   a white Jost title.
#' * `"walkman"`: the Sony Sports Walkman: a sports yellow body with a blue
#'   button frame, a silver plot area, a charcoal title and text, blue,
#'   charcoal, orange, gold, and silver marks, and a Barlow Condensed title.
#' * `"talkboy"`: the Deluxe Talkboy cassette recorder: a dark walnut
#'   background, a silver frame and panel, button blue marks, and a Kaushan
#'   Script title.
#' * `"pager"`: a RIM 950 two-way pager: a concrete background, a charcoal
#'   frame and title, a pale LCD panel, charcoal, orange, and slate marks, and
#'   an Archivo Black title.
#'
#' Every variant has a dark and a light mode. The PalmPilot and Talkboy
#' default to dark, the others default to light.
#'
#' @param variant One of `"audrey"` (the default), `"cuseeme"`, `"cuecat"`,
#'     `"visor"`, `"microdrive"`, `"palmpilot"`, `"walkman"`, `"talkboy"`, or
#'     `"pager"`.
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
#'   labs(title = "PalmPilot")
#' p + theme_tech("palmpilot", base_family = "sans", title_family = "sans")
#' p + theme_tech("walkman", mode = "dark", base_family = "sans",
#'                title_family = "sans")
theme_tech <- function(variant = c("audrey", "cuseeme", "cuecat", "visor",
                                   "microdrive", "palmpilot", "walkman",
                                   "talkboy", "pager"),
                       mode = NULL,
                       base_size = 15,
                       base_family = NULL,
                       title_family = NULL) {
  variant <- match.arg(variant)
  spec <- tech_specs[[variant]]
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
# theme_tech() can use one theme body. `key` fills the legend keys and `ink`
# is the default ink for marks.
tech_specs <- list(
  # A 3Com Audrey on a kitchen counter
  audrey = list(
    title_font = "Varela Round", title_weight = 400, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#DCDBD5", frame = "#0D0C0D", panel = "#F2F1EC",
               grid = "#C1BFBA", text = "#0D0C0D", title = "#357A84",
               strip = "#0D0C0D", strip_text = "#F2F1EC", key = "#F2F1EC",
               ink = "#0D0C0D", accent = "#AA875B", colour = "#0D0C0D",
               fill = "#357A84"),
      # teal, navy, tan, brown, aqua
      discrete = c("#357A84", "#0C263D", "#AA875B", "#6C4D35", "#55ABB1")
    ),
    # the black tile frame becomes the background
    dark = list(
      cols = c(bg = "#151516", frame = "#DCDBD5", panel = "#222224",
               grid = "#3A3A3C", text = "#ECEBE6", title = "#55ABB1",
               strip = "#DCDBD5", strip_text = "#151516", key = "#222224",
               ink = "#ECEBE6", accent = "#C8A273", colour = "#ECEBE6",
               fill = "#4FA3AD"),
      # teal, blue, tan, brown, aqua
      discrete = c("#4FA3AD", "#7D9BD0", "#C8A273", "#A87B5C", "#9FDCDD")
    )
  ),
  # The CU-SeeMe phone book window
  cuseeme = list(
    title_font = "Noto Sans", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#BFBFBF", frame = "#000000", panel = "#FFFFFF",
               grid = "#D9D9D9", text = "#000000", title = "#7B2D78",
               strip = "#000000", strip_text = "#FFFFFF", key = "#FFFFFF",
               ink = "#000000", accent = "#7F7F7F", colour = "#000000",
               fill = "#7B2D78"),
      # ink, magenta, dim
      discrete = c("#000000", "#7B2D78", "#7F7F7F")
    ),
    # a black video window
    dark = list(
      cols = c(bg = "#1A1A1A", frame = "#BFBFBF", panel = "#0D0D0D",
               grid = "#333333", text = "#FFFFFF", title = "#C77BC4",
               strip = "#BFBFBF", strip_text = "#000000", key = "#0D0D0D",
               ink = "#FFFFFF", accent = "#8F8F8F", colour = "#FFFFFF",
               fill = "#C77BC4"),
      # white, magenta, dim
      discrete = c("#FFFFFF", "#C77BC4", "#8F8F8F")
    )
  ),
  # A :CueCat scanner on paper
  cuecat = list(
    title_font = "Permanent Marker", title_weight = 400, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#D9D9D4", frame = "#9C9C94", panel = "#F0F0EC",
               grid = "#C9C9C2", text = "#3A3A36", title = "#B0261C",
               strip = "#3A3A36", strip_text = "#F0F0EC", key = "#F0F0EC",
               ink = "#3A3A36", accent = "#E06753", colour = "#3A3A36",
               fill = "#B0261C"),
      # red, ink, led, putty
      discrete = c("#B0261C", "#3A3A36", "#E06753", "#9C9C94")
    ),
    # the scanner's dark ink becomes the background
    dark = list(
      cols = c(bg = "#2A2A27", frame = "#9C9C94", panel = "#1E1E1C",
               grid = "#3E3E3A", text = "#F0F0EC", title = "#E06753",
               strip = "#9C9C94", strip_text = "#1E1E1C", key = "#1E1E1C",
               ink = "#F0F0EC", accent = "#F0A060", colour = "#F0F0EC",
               fill = "#E5483B"),
      # red, paper, led, putty
      discrete = c("#E5483B", "#F0F0EC", "#F0A060", "#9C9C94")
    )
  ),
  # A green Handspring Visor Deluxe
  visor = list(
    title_font = "Fira Sans", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#DBDCEF", frame = "#50ADA0", panel = "#D5D9CF",
               grid = "#B4BBAF", text = "#3E3F3A", title = "#21786B",
               strip = "#3E3F3A", strip_text = "#D5D9CF", key = "#D5D9CF",
               ink = "#3E3F3A", accent = "#5CB8AC", colour = "#3E3F3A",
               fill = "#21786B"),
      # green, ink, mint, silver
      discrete = c("#21786B", "#3E3F3A", "#5CB8AC", "#808284")
    ),
    # a backlit LCD at night
    dark = list(
      cols = c(bg = "#1E1F2A", frame = "#50ADA0", panel = "#2A2D27",
               grid = "#454A42", text = "#E6E7F2", title = "#5CB8AC",
               strip = "#5CB8AC", strip_text = "#1E1F2A", key = "#2A2D27",
               ink = "#E6E7F2", accent = "#B3A8E6", colour = "#E6E7F2",
               fill = "#3FA595"),
      # green, lcd, lavender, and the orange Visor Deluxe case
      discrete = c("#3FA595", "#D5D9CF", "#B3A8E6", "#E07B39")
    )
  ),
  # IBM and Hitachi Microdrive cards on a tan desk
  microdrive = list(
    title_font = "Tinos", title_weight = 700, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#CCBAA9", frame = "#1F1F1E", panel = "#E6DCD2",
               grid = "#B8A694", text = "#1F1F1E", title = "#CE0525",
               strip = "#1F1F1E", strip_text = "#E6DCD2", key = "#E6DCD2",
               ink = "#1F1F1E", accent = "#CE0525", colour = "#1F1F1E",
               fill = "#3D6BD6"),
      # blue, red, navy, sky, ink
      discrete = c("#3D6BD6", "#CE0525", "#344D60", "#75A2C3", "#1F1F1E")
    ),
    # the black card case becomes the background
    dark = list(
      cols = c(bg = "#2B241E", frame = "#CCBAA9", panel = "#1F1F1E",
               grid = "#3A3633", text = "#E6DCD2", title = "#F0485A",
               strip = "#CCBAA9", strip_text = "#1F1F1E", key = "#1F1F1E",
               ink = "#E6DCD2", accent = "#F0485A", colour = "#E6DCD2",
               fill = "#6A92F0"),
      # blue, red, sky, tan
      discrete = c("#6A92F0", "#F0485A", "#9DC4E0", "#CCBAA9")
    )
  ),
  # A PalmPilot Professional
  palmpilot = list(
    title_font = "Jost", title_weight = 400, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#4C4949", frame = "#55C0B8", panel = "#B5C7B8",
               grid = "#8DB5A2", text = "#F2F2EE", title = "#F2F2EE",
               strip = "#2B302C", strip_text = "#B5C7B8", key = "#B5C7B8",
               ink = "#2B302C", accent = "#71626A", colour = "#2B302C",
               fill = "#4E7454"),
      # ink, green, plum, teal
      discrete = c("#2B302C", "#4E7454", "#71626A", "#2E8C85")
    ),
    # a white desk with a pale LCD
    light = list(
      cols = c(bg = "#F2F2EE", frame = "#2E8C85", panel = "#DDE8DF",
               grid = "#B9CFC0", text = "#2B302C", title = "#1F6F69",
               strip = "#2B302C", strip_text = "#DDE8DF", key = "#DDE8DF",
               ink = "#2B302C", accent = "#71626A", colour = "#2B302C",
               fill = "#4E7454"),
      # ink, green, plum, teal
      discrete = c("#2B302C", "#4E7454", "#71626A", "#2E8C85")
    )
  ),
  # the Sony Sports Walkman
  walkman = list(
    title_font = "Barlow Condensed", title_weight = 700, title_face = NULL,
    title_size = 1.5, grid_width = 0.5, mode = "light",
    light = list(
      cols = c(bg = "#F8CE00", frame = "#3351C6", panel = "#F6F6F4",
               grid = "#E4E2DB", text = "#3A3A36", title = "#3A3A36",
               strip = "#3351C6", strip_text = "#F6F6F4", key = "#F8CE00",
               ink = "#3A3A36", accent = "#C55C35", colour = "#3A3A36",
               fill = "#3351C6"),
      # blue, charcoal, orange, gold, silver
      discrete = c("#3351C6", "#3A3A36", "#C55C35", "#D9A308", "#B2AD9C")
    ),
    # the charcoal display becomes the background
    dark = list(
      cols = c(bg = "#3A3A36", frame = "#F8CE00", panel = "#2A2A27",
               grid = "#45453F", text = "#F6F6F4", title = "#F8CE00",
               strip = "#F8CE00", strip_text = "#2A2A27", key = "#3A3A36",
               ink = "#F6F6F4", accent = "#E07A50", colour = "#F6F6F4",
               fill = "#6F88E8"),
      # blue, yellow, orange, silver
      discrete = c("#6F88E8", "#F8CE00", "#E07A50", "#B2AD9C")
    )
  ),
  # the Deluxe Talkboy on a walnut table
  talkboy = list(
    title_font = "Kaushan Script", title_weight = 400, title_face = NULL,
    title_size = 1.9, grid_width = 0.4, mode = "dark",
    dark = list(
      cols = c(bg = "#291717", frame = "#E2E2E0", panel = "#E2E2E0",
               grid = "#BCBBB3", text = "#E2E2E0", title = "#E2E2E0",
               strip = "#5D81BE", strip_text = "#1E1012", key = "#291717",
               ink = "#1E1012", accent = "#3C4A62", colour = "#5D81BE",
               fill = "#5D81BE"),
      # blue, brown, navy, sky, slate, gray
      discrete = c("#5D81BE", "#48332B", "#3C4A62", "#709CE1", "#6B7086",
                   "#8C8D91")
    ),
    # the silver body becomes the background
    light = list(
      cols = c(bg = "#E2E2E0", frame = "#291717", panel = "#F7F7F5",
               grid = "#D3D2CC", text = "#291717", title = "#3C4A62",
               strip = "#3C4A62", strip_text = "#F7F7F5", key = "#E2E2E0",
               ink = "#1E1012", accent = "#3C4A62", colour = "#4A70B0",
               fill = "#4A70B0"),
      # blue, brown, rust, slate
      discrete = c("#4A70B0", "#48332B", "#A0623F", "#6B7086")
    )
  ),
  # A RIM 950 pager on concrete
  pager = list(
    title_font = "Archivo Black", title_weight = 400, title_face = "bold",
    title_size = 1.5, grid_width = 0.4, mode = "light",
    light = list(
      cols = c(bg = "#ABAFB2", frame = "#252B38", panel = "#C3D7D9",
               grid = "#A3B6B8", text = "#252B38", title = "#252B38",
               strip = "#252B38", strip_text = "#C3D7D9", key = "#C3D7D9",
               ink = "#252B38", accent = "#C38F3B", colour = "#252B38",
               fill = "#728194"),
      # ink, orange, slate
      discrete = c("#252B38", "#C38F3B", "#728194")
    ),
    # the charcoal case becomes the background
    dark = list(
      cols = c(bg = "#252B38", frame = "#ABAFB2", panel = "#1B2029",
               grid = "#343B4A", text = "#C3D7D9", title = "#C3D7D9",
               strip = "#C3D7D9", strip_text = "#1B2029", key = "#1B2029",
               ink = "#C3D7D9", accent = "#D9A24E", colour = "#C3D7D9",
               fill = "#8FA0B5"),
      # lcd, orange, slate
      discrete = c("#C3D7D9", "#D9A24E", "#8FA0B5")
    )
  )
)
