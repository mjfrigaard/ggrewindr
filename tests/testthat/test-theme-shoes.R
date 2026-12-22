shoes_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_shoes keeps each variant's default look", {
  expected <- list(
    jordan = c(bg = "#131115", fill = "#EE3B36"),
    lagear = c(bg = "#0F0F10", fill = "#B8F01E"),
    britishknights = c(bg = "#E6E1DB", fill = "#1D4596"),
    reebokpump = c(bg = "#0A0A0C", fill = "#EE5A30"),
    airmax = c(bg = "#E4E2E6", fill = "#3F1C90"),
    docmartens = c(bg = "#0C0C0D", fill = "#E8C63A"),
    timberland = c(bg = "#EBD9BC", fill = "#B57F3C")
  )
  for (v in names(expected)) {
    thm <- theme_shoes(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(shoes_plot() + thm))
  }
})

test_that("theme_shoes has a dark and light mode for every variant", {
  for (v in c("jordan", "lagear", "britishknights", "reebokpump", "airmax",
              "docmartens", "timberland")) {
    for (m in c("dark", "light")) {
      thm <- theme_shoes(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(shoes_plot() + thm))
    }
  }
  expect_equal(theme_shoes("jordan", mode = "light", base_family = "sans",
                           title_family = "sans")$plot.background$fill, "#E9E7E4")
  expect_equal(theme_shoes("lagear", mode = "light", base_family = "sans",
                           title_family = "sans")$plot.background$fill, "#FAF9E8")
  expect_equal(theme_shoes("airmax", mode = "dark", base_family = "sans",
                           title_family = "sans")$plot.background$fill, "#16151B")
})

test_that("theme_shoes rejects unknown variants and modes", {
  expect_error(theme_shoes("crocs", base_family = "sans", title_family = "sans"))
  expect_error(theme_shoes("airmax", mode = "dim", base_family = "sans",
                           title_family = "sans"))
})
