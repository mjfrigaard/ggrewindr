dna_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_dna keeps each variant's default look", {
  thm <- theme_dna("autorad", base_family = "sans", title_family = "sans")
  expect_s3_class(thm, "theme")
  expect_equal(thm$plot.background$fill, "#ECECEC")
  expect_equal(thm$panel.background$fill, "#D7D7D7")
  expect_equal(thm$geom$fill, "#3F3F3F")
  expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
})

test_that("theme_dna has a dark and light mode for every variant", {
  for (m in c("dark", "light")) {
    thm <- theme_dna("autorad", mode = m, base_family = "sans",
                     title_family = "sans")
    expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
  }
  expect_equal(theme_dna("autorad", mode = "dark", base_family = "sans",
                         title_family = "sans")$plot.background$fill, "#1E1E1E")
})

test_that("theme_dna rejects unknown variants and modes", {
  expect_error(theme_dna("pcr", base_family = "sans", title_family = "sans"))
  expect_error(theme_dna("autorad", mode = "dim", base_family = "sans",
                         title_family = "sans"))
})
