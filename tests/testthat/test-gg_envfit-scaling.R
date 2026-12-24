test_that("gg_envfit fits variables to the scores selected by scaling", {
  data(dune, package = "vegan")
  data(dune.env, package = "vegan")
  env <- dune.env[c("A1", "Management")]

  for (ord in list(vegan::rda(dune), vegan::cca(dune))) {
    for (scaling in 1:3) {
      res <- gg_envfit(ord, env, scaling = scaling, perm = 9, alpha = 1,
                       plot = FALSE)
      fit <- vegan::envfit(ord, env, scaling = scaling, perm = 0)
      v <- vegan::scores(fit, "vectors")
      f <- vegan::scores(fit, "factors")

      expect_equal(res$df_arrows$y / res$df_arrows$x, unname(v[, 2] / v[, 1]))
      expect_equal(res$df_factors$x, unname(f[, 1]))
      expect_equal(res$df_factors$y, unname(f[, 2]))
    }
  }
})
