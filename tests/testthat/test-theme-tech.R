tech_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

tech_variants <- c("audrey", "cuseeme", "cuecat", "visor", "microdrive",
                   "palmpilot", "walkman", "talkboy", "pager")

test_that("theme_tech keeps each variant's default look", {
  expected <- list(
    audrey = c(bg = "#DCDBD5", fill = "#357A84"),
    cuseeme = c(bg = "#BFBFBF", fill = "#7B2D78"),
    cuecat = c(bg = "#D9D9D4", fill = "#B0261C"),
    visor = c(bg = "#DBDCEF", fill = "#21786B"),
    microdrive = c(bg = "#CCBAA9", fill = "#3D6BD6"),
    palmpilot = c(bg = "#4C4949", fill = "#4E7454"),
    walkman = c(bg = "#F8CE00", fill = "#3351C6"),
    talkboy = c(bg = "#291717", fill = "#5D81BE"),
    pager = c(bg = "#ABAFB2", fill = "#728194")
  )
  for (v in names(expected)) {
    thm <- theme_tech(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(tech_plot() + thm))
  }
})

test_that("theme_tech has a dark and light mode for every variant", {
  for (v in tech_variants) {
    for (m in c("dark", "light")) {
      thm <- theme_tech(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(tech_plot() + thm))
    }
  }
  expect_equal(theme_tech("walkman", mode = "dark", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#3A3A36")
  expect_equal(theme_tech("talkboy", mode = "light", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#E2E2E0")
})

test_that("theme_tech keeps per variant details", {
  walkman <- theme_tech("walkman", base_family = "sans", title_family = "sans")
  expect_equal(walkman$panel.grid.major$linewidth, 0.5)
  expect_equal(walkman$legend.key$fill, "#F8CE00")
  talkboy <- theme_tech("talkboy", base_family = "sans", title_family = "sans")
  expect_equal(talkboy$plot.title$size, ggplot2::rel(1.9))
  expect_null(talkboy$plot.title$face)
  expect_equal(theme_tech("audrey", base_family = "sans",
                          title_family = "sans")$plot.title$face, "bold")
})

test_that("theme_tech rejects unknown variants and modes", {
  expect_error(theme_tech("zune", base_family = "sans", title_family = "sans"))
  expect_error(theme_tech("pager", mode = "dim", base_family = "sans",
                          title_family = "sans"))
})

test_that("theme_tech visor has four discrete colors in both modes", {
  for (m in c("dark", "light")) {
    thm <- theme_tech("visor", mode = m, base_family = "sans", title_family = "sans")
    expect_length(thm$palette.fill.discrete, 4)
  }
})
