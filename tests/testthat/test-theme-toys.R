toys_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_toys keeps each variant's default look", {
  expected <- list(
    bopit = c(bg = "#23123F", fill = "#FFD400"),
    koosh = c(bg = "#FFFFFF", fill = "#EB4A05"),
    pogs = c(bg = "#E9D8B4", fill = "#CA1E26"),
    supersoaker = c(bg = "#FF7F00", fill = "#3DBE29"),
    tamagotchi = c(bg = "#C9B6E4", fill = "#1F9E8F")
  )
  for (v in names(expected)) {
    thm <- theme_toys(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(toys_plot() + thm))
  }
})

test_that("theme_toys has a dark and light mode for every variant", {
  for (v in c("bopit", "koosh", "pogs", "supersoaker", "tamagotchi")) {
    for (m in c("dark", "light")) {
      thm <- theme_toys(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(toys_plot() + thm))
    }
  }
  thm <- theme_toys("bopit", mode = "light", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$fill, "#EDE8FB")
  expect_equal(thm$geom$fill, "#866300")
  expect_equal(theme_toys("koosh", mode = "dark", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#1C1B1C")
})

test_that("theme_toys sets continuous palettes only for bopit", {
  expect_equal(theme_toys("bopit", base_family = "sans",
                          title_family = "sans")$palette.fill.continuous,
               c("#5B2A9A", "#FFD400"))
  expect_null(theme_toys("pogs", base_family = "sans",
                         title_family = "sans")$palette.fill.continuous)
})

test_that("theme_toys rejects unknown variants and modes", {
  expect_error(theme_toys("furby", base_family = "sans", title_family = "sans"))
  expect_error(theme_toys("koosh", mode = "dim", base_family = "sans",
                          title_family = "sans"))
})
