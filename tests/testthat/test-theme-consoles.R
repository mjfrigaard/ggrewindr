consoles_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_consoles keeps each variant's default look", {
  expected <- list(
    consolewars = c(bg = "#1C1C1C", fill = "#427EFF"),
    genesis = c(bg = "#151A1C", fill = "#5E97DA"),
    n64 = c(bg = "#D3D3D3", fill = "#0047AB"),
    nes = c(bg = "#CBCAC6", fill = "#C70D02"),
    rzone = c(bg = "#1D1D1E", fill = "#F0382A")
  )
  for (v in names(expected)) {
    thm <- theme_consoles(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(consoles_plot() + thm))
  }
})

test_that("theme_consoles has a dark and light mode for every variant", {
  for (v in c("consolewars", "genesis", "n64", "nes", "rzone")) {
    for (m in c("dark", "light")) {
      thm <- theme_consoles(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(consoles_plot() + thm))
    }
  }
  expect_equal(theme_consoles("consolewars", mode = "light", base_family = "sans",
                              title_family = "sans")$geom$fill, "#0061EA")
  expect_equal(theme_consoles("rzone", mode = "light", base_family = "sans",
                              title_family = "sans")$plot.background$fill, "#F6E8E7")
  expect_equal(theme_consoles("n64", mode = "dark", base_family = "sans",
                              title_family = "sans")$plot.background$fill, "#2B2B2B")
  expect_equal(theme_consoles("genesis", mode = "light", base_family = "sans",
                              title_family = "sans")$plot.background$fill, "#EEF2EF")
  expect_equal(theme_consoles("nes", mode = "dark", base_family = "sans",
                              title_family = "sans")$plot.background$fill, "#383835")
})

test_that("theme_consoles n64 uses the button colors for its frame", {
  thm <- theme_consoles("n64", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$colour, "#0047AB")
  expect_equal(thm$panel.border$colour, "#009E3C")
  expect_equal(thm$strip.background$fill, "#FFC300")
  expect_equal(thm$plot.title$colour, "#E4000F")
})

test_that("theme_consoles draws a panel border only for n64", {
  expect_s3_class(theme_consoles("n64", base_family = "sans",
                                 title_family = "sans")$panel.border,
                  "element_rect")
  expect_s3_class(theme_consoles("rzone", base_family = "sans",
                                 title_family = "sans")$panel.border,
                  "element_blank")
})

test_that("theme_consoles rejects unknown variants and modes", {
  expect_error(theme_consoles("saturn", base_family = "sans", title_family = "sans"))
  expect_error(theme_consoles("n64", mode = "dim", base_family = "sans",
                              title_family = "sans"))
})
