test_that("gg_ordiplot accepts a factor with unused levels", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  keep <- dune.env$Management != "NM"
  ord <- vegan::rda(dune[keep, ])
  groups <- dune.env$Management[keep]

  res <- gg_ordiplot(ord, groups, plot = FALSE)
  ref <- gg_ordiplot(ord, droplevels(groups), plot = FALSE)

  expect_equal(res$df_ellipse, ref$df_ellipse)
  expect_equal(res$df_hull, ref$df_hull)
  expect_equal(res$df_spiders$cntr.x, ref$df_spiders$cntr.x)
})
