snacks_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_snacks keeps each variant's default look", {
  expected <- list(
    squeezit = c(bg = "#C1BCB5", fill = "#B21527"),
    gushers = c(bg = "#F2F1F0", fill = "#D01D27"),
    happymeal = c(bg = "#A0372B", fill = "#E5C049")
  )
  for (v in names(expected)) {
    thm <- theme_snacks(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(snacks_plot() + thm))
  }
  expect_equal(theme_snacks("squeezit", base_family = "sans",
                            title_family = "sans")$plot.title$face, "bold")
  expect_equal(theme_snacks("happymeal", base_family = "sans",
                            title_family = "sans")$geom$ink, "#631D19")
})

test_that("theme_snacks has a dark and light mode for every variant", {
  for (v in c("squeezit", "gushers", "happymeal")) {
    for (m in c("dark", "light")) {
      thm <- theme_snacks(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(snacks_plot() + thm))
    }
  }
  expect_equal(theme_snacks("squeezit", mode = "dark", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#2A2724")
  expect_equal(theme_snacks("happymeal", mode = "light", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#FFF7E0")
})

test_that("theme_snacks rejects unknown variants and modes", {
  expect_error(theme_snacks("dunkaroos", base_family = "sans", title_family = "sans"))
  expect_error(theme_snacks("gushers", mode = "dim", base_family = "sans",
                            title_family = "sans"))
})
