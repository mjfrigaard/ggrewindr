games_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_pc_games keeps each variant's default look", {
  expected <- list(
    oregontrail = c(bg = "#010201", fill = "#278027"),
    doom = c(bg = "#1A0F0A", fill = "#F28C28")
  )
  for (v in names(expected)) {
    thm <- theme_pc_games(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(games_plot() + thm))
  }
})

test_that("theme_pc_games has a dark and light mode for every variant", {
  for (v in c("oregontrail", "doom")) {
    for (m in c("dark", "light")) {
      thm <- theme_pc_games(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(games_plot() + thm))
    }
  }
  light <- function(v) theme_pc_games(v, mode = "light", base_family = "sans",
                                      title_family = "sans")
  expect_equal(light("oregontrail")$plot.background$fill, "#E4EEE4")
  expect_equal(light("oregontrail")$geom$fill, "#278027")
  expect_equal(light("doom")$plot.background$fill, "#FBE7E0")
  expect_equal(light("doom")$geom$fill, "#C26200")
})

test_that("theme_pc_games rejects unknown variants and modes", {
  expect_error(theme_pc_games("tetris", base_family = "sans", title_family = "sans"))
  expect_error(theme_pc_games("doom", mode = "dim", base_family = "sans",
                           title_family = "sans"))
})
