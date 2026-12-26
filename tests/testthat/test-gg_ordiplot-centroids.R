test_that("gg_ordiplot centroids are weighted by the cca site weights", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  ord <- vegan::cca(dune)
  groups <- dune.env$Management

  res <- gg_ordiplot(ord, groups, spiders = TRUE, plot = FALSE)
  ref <- vegan::ordiellipse(ord, groups, scaling = 1, kind = "sd",
                            draw = "none")
  centers <- t(sapply(ref[levels(groups)], `[[`, "center"))

  expect_equal(res$df_mean.ord$x, unname(centers[, 1]))
  expect_equal(res$df_mean.ord$y, unname(centers[, 2]))
  expect_equal(res$df_spiders$cntr.x,
               unname(centers[as.character(res$df_spiders$Group), 1]))
})

test_that("gg_ordiplot centroids of a matrix ordination are plain means", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  ord <- stats::cmdscale(vegan::vegdist(dune), k = 2)
  groups <- dune.env$Management

  res <- gg_ordiplot(ord, groups, plot = FALSE)

  expect_equal(res$df_mean.ord$x, as.vector(tapply(ord[, 1], groups, mean)))
  expect_equal(res$df_mean.ord$y, as.vector(tapply(ord[, 2], groups, mean)))
})
