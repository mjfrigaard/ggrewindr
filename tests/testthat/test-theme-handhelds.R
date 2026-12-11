hh_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_handhelds keeps each variant's default look", {
  thm <- theme_handhelds("gameboy", base_family = "sans")
  expect_s3_class(thm, "theme")
  expect_equal(thm$plot.background$fill, "#9BBC0F")
  expect_equal(thm$geom$fill, "#0F380F")
  expect_no_error(ggplot2::ggplotGrob(hh_plot() + thm))
  thm <- theme_handhelds("gamegear", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$fill, "#0B0B0D")
  expect_equal(thm$geom$fill, "#4F86E8")
  expect_no_error(ggplot2::ggplotGrob(hh_plot() + thm))
  thm <- theme_handhelds("tetris", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$fill, "#000000")
  expect_equal(thm$geom$fill, "#00F0F0")
  expect_no_error(ggplot2::ggplotGrob(hh_plot() + thm))
})

test_that("theme_handhelds has a dark and light mode for every variant", {
  for (v in c("gameboy", "gamegear", "tetris")) {
    for (m in c("dark", "light")) {
      thm <- theme_handhelds(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(hh_plot() + thm))
    }
  }
  expect_equal(theme_handhelds("gameboy", mode = "dark",
                                base_family = "sans")$plot.background$fill,
               "#0F380F")
  light <- theme_handhelds("tetris", mode = "light", base_family = "sans",
                           title_family = "sans")
  expect_equal(light$plot.background$fill, "#EDEDED")
  expect_equal(light$geom$fill, "#00A0A0")
})

test_that("theme_handhelds uses Press Start 2P for the Game Boy", {
  thm <- theme_handhelds("gameboy")
  expect_equal(thm$text$family, gameboy_font())
  expect_equal(thm$plot.title$family, thm$text$family)
})

test_that("theme_handhelds uses Press Start 2P for the Tetris title", {
  thm <- theme_handhelds("tetris", base_family = "sans")
  expect_equal(thm$plot.title$family, gameboy_font())
})

test_that("theme_handhelds rejects unknown variants and modes", {
  expect_error(theme_handhelds("lynx", base_family = "sans"))
  expect_error(theme_handhelds("gameboy", mode = "dim", base_family = "sans"))
})
