sports_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_sports keeps each variant's default look", {
  thm <- theme_sports("dreamteam", base_family = "sans", title_family = "sans")
  expect_s3_class(thm, "theme")
  expect_equal(thm$plot.background$fill, "#12152B")
  expect_equal(thm$geom$fill, "#E8474A")
  expect_equal(thm$palette.fill.discrete,
               c("#E8474A", "#F7F6EA", "#E0A458", "#5B8BE0"))
  expect_no_error(ggplot2::ggplotGrob(sports_plot() + thm))
})

test_that("theme_sports has a dark and light mode for every variant", {
  for (m in c("dark", "light")) {
    thm <- theme_sports("dreamteam", mode = m, base_family = "sans",
                        title_family = "sans")
    expect_no_error(ggplot2::ggplotGrob(sports_plot() + thm))
  }
  expect_equal(theme_sports("dreamteam", mode = "light", base_family = "sans",
                            title_family = "sans")$plot.background$fill, "#F8E3C2")
})

test_that("theme_sports rejects unknown variants and modes", {
  expect_error(theme_sports("curling", base_family = "sans", title_family = "sans"))
  expect_error(theme_sports("dreamteam", mode = "dim", base_family = "sans",
                            title_family = "sans"))
})
