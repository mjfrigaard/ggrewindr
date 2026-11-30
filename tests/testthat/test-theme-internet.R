internet_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_internet keeps each variant's default look", {
  expected <- list(
    aim = c(bg = "#CBCBCC", fill = "#396AE1"),
    geocities = c(bg = "#000000", fill = "#00FF00"),
    netscape = c(bg = "#19171F", fill = "#38AAB0")
  )
  for (v in names(expected)) {
    thm <- theme_internet(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(internet_plot() + thm))
  }
})

test_that("theme_internet has a dark and light mode for every variant", {
  for (v in c("aim", "geocities", "netscape")) {
    for (m in c("dark", "light")) {
      thm <- theme_internet(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(internet_plot() + thm))
    }
  }
  expect_equal(theme_internet("aim", mode = "dark", base_family = "sans",
                              title_family = "sans")$plot.background$fill, "#0A0E2A")
  thm <- theme_internet("geocities", mode = "light", base_family = "sans",
                        title_family = "sans")
  expect_equal(thm$plot.background$fill, "#ECECE1")
  expect_equal(thm$geom$fill, "#005B00")
  thm <- theme_internet("netscape", mode = "light", base_family = "sans",
                        title_family = "sans")
  expect_equal(thm$plot.background$fill, "#DFEEEB")
  expect_equal(thm$geom$fill, "#006267")
})

test_that("theme_internet sets a continuous palette only for geocities", {
  expect_equal(theme_internet("geocities", base_family = "sans",
                              title_family = "sans")$palette.fill.continuous,
               c("#3366FF", "#FFFF00"))
  expect_null(theme_internet("aim", base_family = "sans",
                             title_family = "sans")$palette.fill.continuous)
})

test_that("theme_internet rejects unknown variants and modes", {
  expect_error(theme_internet("myspace", base_family = "sans", title_family = "sans"))
  expect_error(theme_internet("aim", mode = "dim", base_family = "sans",
                              title_family = "sans"))
})
