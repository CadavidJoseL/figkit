test_that("unit conversions are consistent", {
  expect_equal(figkit:::mm_to_pt(25.4), 72)
  expect_equal(figkit:::pt_to_mm(72), 25.4)
  lw <- figkit:::mm_to_gg_linewidth(0.25)
  expect_equal(figkit:::gg_linewidth_to_mm(lw), 0.25)
  # ggplot2 draws lwd = linewidth * .pt, and lwd is in 1/96 inch
  expect_equal(lw * ggplot2::.pt / 96 * 25.4, 0.25)
  expect_equal(figkit:::gg_size_to_pt(figkit:::pt_to_gg_size(7)), 7)
  expect_equal(figkit:::effective_dpi(300, 25.4), 300)
})
