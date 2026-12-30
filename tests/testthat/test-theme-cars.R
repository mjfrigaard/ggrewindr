cars_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_cars keeps each variant's default look", {
  expected <- list(
    travtek = c(bg = "#1C1D1E", fill = "#7EC5D7"),
    digitaldash = c(bg = "#121412", fill = "#3FECBA"),
    teal = c(bg = "#E3EAEC", fill = "#126692"),
    crt = c(bg = "#1E1C20", fill = "#3FD46E"),
    countach = c(bg = "#121113", fill = "#F0433A"),
    f1lm = c(bg = "#EDEAE7", fill = "#D06A00"),
    viper = c(bg = "#0A0F24", fill = "#6A93F5")
  )
  for (v in names(expected)) {
    thm <- theme_cars(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(cars_plot() + thm))
  }
})

test_that("theme_cars has a dark and light mode for every variant", {
  for (v in c("travtek", "digitaldash", "teal", "crt", "countach", "f1lm",
              "viper")) {
    for (m in c("dark", "light")) {
      thm <- theme_cars(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(cars_plot() + thm))
    }
  }
  expect_equal(theme_cars("travtek", mode = "light", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#E6E7E8")
  expect_equal(theme_cars("teal", mode = "dark", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#1E2125")
  expect_equal(theme_cars("countach", mode = "light", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#ECEAE6")
  expect_equal(theme_cars("f1lm", mode = "dark", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#110F10")
  expect_equal(theme_cars("viper", mode = "light", base_family = "sans",
                          title_family = "sans")$plot.background$fill, "#E4E7EC")
})

test_that("theme_cars rejects unknown variants and modes", {
  expect_error(theme_cars("aztek", base_family = "sans", title_family = "sans"))
  expect_error(theme_cars("teal", mode = "dim", base_family = "sans",
                          title_family = "sans"))
})
