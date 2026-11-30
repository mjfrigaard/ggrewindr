soda_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_soda keeps each variant's default look", {
  expected <- list(
    oksoda = c(bg = "#DEDEDF", fill = "#CE4C50"),
    surge = c(bg = "#000000", fill = "#7ED321"),
    bawls = c(bg = "#0B1238", fill = "#1F6BFF"),
    orbitz = c(bg = "#070506", fill = "#EFBA09")
  )
  for (v in names(expected)) {
    thm <- theme_soda(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(soda_plot() + thm))
  }
})

test_that("theme_soda has a dark and light mode for every variant", {
  for (v in c("oksoda", "surge", "bawls", "orbitz")) {
    for (m in c("dark", "light")) {
      thm <- theme_soda(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(soda_plot() + thm))
    }
  }
  expect_equal(theme_soda("oksoda", mode = "dark", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#1C1C1E")
  expect_equal(theme_soda("surge", mode = "light", base_family = "sans",
                          title_family = "sans")$geom$fill, "#197A00")
  expect_equal(theme_soda("orbitz", mode = "light", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#F0EAE2")
})

test_that("theme_soda sets continuous palettes only for surge and bawls", {
  expect_equal(theme_soda("surge", base_family = "sans",
                          title_family = "sans")$palette.fill.continuous,
               c("#1B5E20", "#C8FF4D"))
  expect_null(theme_soda("oksoda", base_family = "sans",
                         title_family = "sans")$palette.fill.continuous)
})

test_that("theme_soda rejects unknown variants and modes", {
  expect_error(theme_soda("tab", base_family = "sans", title_family = "sans"))
  expect_error(theme_soda("surge", mode = "dim", base_family = "sans",
                          title_family = "sans"))
})
