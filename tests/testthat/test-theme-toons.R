test_that("theme_toons keeps the SNICK look in both modes", {
  p <- ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
  thm <- theme_toons("snick", base_family = "sans", title_family = "sans")
  expect_s3_class(thm, "theme")
  expect_equal(thm$geom$fill, "#F57D0D")
  expect_no_error(ggplot2::ggplotGrob(p + thm))
  thm <- theme_toons("snick", mode = "light", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$fill, "#EDE9FB")
  expect_equal(thm$geom$fill, "#B54600")
  expect_no_error(ggplot2::ggplotGrob(p + thm))
})

test_that("theme_toons rejects unknown variants and modes", {
  expect_error(theme_toons("rugrats", base_family = "sans", title_family = "sans"))
  expect_error(theme_toons("snick", mode = "dim", base_family = "sans",
                           title_family = "sans"))
})
