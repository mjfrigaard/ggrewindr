movies_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_movies keeps each variant's default look", {
  expected <- list(
    batman = c(bg = "#050203", fill = "#E96A23"),
    jurassic = c(bg = "#101011", fill = "#B3142A"),
    titanic = c(bg = "#2A2C2B", fill = "#CC9552")
  )
  for (v in names(expected)) {
    thm <- theme_movies(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(movies_plot() + thm))
  }
})

test_that("theme_movies has a dark and light mode for every variant", {
  for (v in c("batman", "jurassic", "titanic")) {
    for (m in c("dark", "light")) {
      thm <- theme_movies(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(movies_plot() + thm))
    }
  }
  expect_equal(theme_movies("batman", mode = "light", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#F1EAE2")
  expect_equal(theme_movies("jurassic", mode = "light", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#EEEBE1")
  expect_equal(theme_movies("titanic", mode = "light", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#E8E1D0")
})

test_that("theme_movies rejects unknown variants and modes", {
  expect_error(theme_movies("classic", base_family = "sans", title_family = "sans"))
  expect_error(theme_movies("batman", mode = "dim", base_family = "sans",
                            title_family = "sans"))
})
