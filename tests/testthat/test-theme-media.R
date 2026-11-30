media_plot <- function() {
  ggplot2::ggplot(data.frame(x = c("a", "b", "b")), ggplot2::aes(x = x, fill = x)) +
    ggplot2::geom_bar() +
    ggplot2::labs(title = "title")
}

test_that("theme_media keeps each variant's default look", {
  expected <- list(
    wired = c(bg = "#040404", fill = "#E4180A"),
    y2k = c(bg = "#000000", fill = "#FF2A2A"),
    blockbuster = c(bg = "#0B3A8C", fill = "#FFD200"),
    goosebumps = c(bg = "#040304", fill = "#46A664")
  )
  for (v in names(expected)) {
    thm <- theme_media(v, base_family = "sans", title_family = "sans")
    expect_s3_class(thm, "theme")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
    expect_no_error(ggplot2::ggplotGrob(media_plot() + thm))
  }
})

test_that("theme_media has a dark and light mode for every variant", {
  expected <- list(
    wired = c(bg = "#ECECEB", fill = "#E4180A"),
    y2k = c(bg = "#F6E8E8", fill = "#D60000"),
    blockbuster = c(bg = "#E7EAFB", fill = "#896300"),
    goosebumps = c(bg = "#E2EEE5", fill = "#007A34")
  )
  for (v in names(expected)) {
    for (m in c("dark", "light")) {
      thm <- theme_media(v, mode = m, base_family = "sans", title_family = "sans")
      expect_no_error(ggplot2::ggplotGrob(media_plot() + thm))
    }
    thm <- theme_media(v, mode = "light", base_family = "sans", title_family = "sans")
    expect_equal(thm$plot.background$fill, expected[[v]][["bg"]])
    expect_equal(thm$geom$fill, expected[[v]][["fill"]])
  }
})

test_that("theme_media keeps Blockbuster's thin frame and theme_bw() strips", {
  thm <- theme_media("blockbuster", base_family = "sans", title_family = "sans")
  expect_equal(thm$plot.background$linewidth, 5)
  expect_equal(thm$strip.background,
               ggplot2::theme_bw(base_family = "sans")$strip.background)
  expect_equal(theme_media("wired", base_family = "sans",
                           title_family = "sans")$plot.title$face, "bold")
})

test_that("theme_media rejects unknown variants and modes", {
  expect_error(theme_media("mtv", base_family = "sans", title_family = "sans"))
  expect_error(theme_media("y2k", mode = "dim", base_family = "sans",
                           title_family = "sans"))
})
