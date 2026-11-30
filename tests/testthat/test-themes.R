test_that("gameboy_font finds the bundled font and falls back to sans", {
  expect_equal(gameboy_font(), "Press Start 2P")
  expect_equal(gameboy_font(path = tempfile()), "sans")
})
