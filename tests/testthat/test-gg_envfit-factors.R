test_that("gg_envfit plots factor centroids when env has no numeric variable", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  ord <- vegan::rda(dune)
  env <- dune.env["Management"]

  set.seed(1)
  res <- gg_envfit(ord, env, show_factors = TRUE, plot = FALSE)
  ref <- vegan::scores(vegan::envfit(ord, env, perm = 0), "factors")

  expect_equal(res$df_factors$labels, rownames(ref))
  expect_null(res$df_arrows)
  expect_s3_class(res$plot, "ggplot")
  expect_silent(ggplot2::ggplot_build(res$plot))
})

test_that("gg_envfit plots factor centroids when no numeric variable passes", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  ord <- vegan::rda(dune)
  env <- data.frame(alt = rep(1:2, 10), Management = dune.env$Management)

  set.seed(1)
  res <- gg_envfit(ord, env, show_factors = TRUE, plot = FALSE)
  expect_equal(res$df_factors$labels,
               paste0("Management", levels(dune.env$Management)))
  expect_null(res$df_arrows)

  expect_output(gg_envfit(ord, env["alt"], show_factors = TRUE, plot = FALSE),
                "No variable significant")
})
