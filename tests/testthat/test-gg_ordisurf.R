test_that("gg_ordisurf fits the surface on the axes given by choices", {
  data(varespec, package = "vegan")
  data(varechem, package = "vegan")
  ord <- vegan::rda(varespec)

  res <- gg_ordisurf(ord, varechem$Baresoil, choices = c(1, 3), plot = FALSE)
  ref <- vegan::ordisurf(ord, varechem$Baresoil, choices = c(1, 3),
                         plot = FALSE)

  expect_equal(range(res$df_surf$x), range(ref$grid$x))
  expect_equal(range(res$df_surf$y), range(ref$grid$y))
  expect_equal(res$df_surf$z, as.vector(ref$grid$z)[!is.na(ref$grid$z)])
})
