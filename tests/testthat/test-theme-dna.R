dna_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_dna keeps each variant's default look", {
  thm <- theme_dna("autorad", base_family = "sans", title_family = "sans")
  expect_s3_class(thm, "theme")
  expect_equal(thm$plot.background$fill, "#EDFEFE")
  expect_equal(thm$panel.background$fill, "#C9EAF5")
  expect_equal(thm$geom$fill, "#2F5D86")
  expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
  thm <- theme_dna("str", base_family = "sans", title_family = "sans")
  expect_equal(thm$panel.background$fill, "#FFFFFF")
  expect_equal(thm$strip.background$fill, "#C6C9C4")
  expect_equal(thm$palette.fill.discrete,
               c("#3A3AE6", "#2E9A2E", "#1E1E1E", "#B01E1E"))
  expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
  thm <- theme_dna("flavrsavr", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$fill, "#FBEFE0")
  expect_equal(thm$geom$fill, "#CD2F12")
  expect_equal(thm$palette.fill.discrete,
               c("#CD2F12", "#7C9A35", "#423BAB", "#3A2A18"))
  expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
})

test_that("theme_dna has a dark and light mode for every variant", {
  for (v in c("autorad", "str", "flavrsavr")) {
    for (m in c("dark", "light")) {
      thm <- theme_dna(v, mode = m, base_family = "sans",
                       title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(dna_plot() + thm))
    }
  }
  expect_equal(theme_dna("autorad", mode = "dark", base_family = "sans",
                         title_family = "sans")$plot.background$fill, "#0F1A24")
  expect_equal(theme_dna("str", mode = "dark", base_family = "sans",
                         title_family = "sans")$plot.background$fill, "#000000")
  expect_equal(theme_dna("flavrsavr", mode = "dark", base_family = "sans",
                         title_family = "sans")$plot.background$fill, "#141D0D")
})

test_that("theme_dna rejects unknown variants and modes", {
  expect_error(theme_dna("pcr", base_family = "sans", title_family = "sans"))
  expect_error(theme_dna("autorad", mode = "dim", base_family = "sans",
                         title_family = "sans"))
})
