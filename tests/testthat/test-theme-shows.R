shows_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_shows keeps each variant's default look", {
  expected <- list(
    freshprince = c(bg = "#FBD5F0", fill = "#3CD039"),
    savedbythebell = c(bg = "#292424", fill = "#459CFA"),
    seinfeld = c(bg = "#0F0803", fill = "#F7D524"),
    powerrangers = c(bg = "#EDEDED", fill = "#D7141A")
  )
  for (v in names(expected)) {
    thm <- theme_shows(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(shows_plot() + thm))
  }
})

test_that("theme_shows has a dark and light mode for every variant", {
  for (v in c("freshprince", "savedbythebell", "seinfeld", "powerrangers")) {
    for (m in c("dark", "light")) {
      thm <- theme_shows(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(shows_plot() + thm))
    }
  }
  thm <- theme_shows("seinfeld", mode = "light", base_family = "sans",
                     title_family = "sans")
  expect_equal(thm$plot.background$fill, "#F7D524")
  expect_equal(thm$geom$fill, "#E9172B")
})

test_that("theme_shows keeps the Seinfeld bold title and Fresh Prince continuous fill", {
  expect_equal(theme_shows("seinfeld", base_family = "sans",
                           title_family = "sans")$plot.title$face, "bold")
  expect_equal(theme_shows("freshprince", base_family = "sans",
                           title_family = "sans")$palette.fill.continuous,
               c("#33B6B7", "#BCF22A"))
  expect_null(theme_shows("seinfeld", base_family = "sans",
                          title_family = "sans")$palette.fill.continuous)
})

test_that("theme_shows rejects unknown variants and modes", {
  expect_error(theme_shows("friends", base_family = "sans", title_family = "sans"))
  expect_error(theme_shows("seinfeld", mode = "dim", base_family = "sans",
                           title_family = "sans"))
})
