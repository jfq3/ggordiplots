test_that("gg_ordisurf draws contours when env.var has missing values", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  ord <- vegan::rda(dune)
  a1 <- dune.env$A1
  a1[3] <- NA

  res <- gg_ordisurf(ord, a1, plot = FALSE)
  contours <- ggplot2::layer_data(res$plot, 2)

  expect_gt(nrow(contours), 0)
  expect_equal(diff(sort(unique(contours$level)))[1],
               diff(range(a1, na.rm = TRUE)) / 15)
})
