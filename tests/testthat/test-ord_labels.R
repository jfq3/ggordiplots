test_that("ord_labels uses sumev attribute when present on eigenvals", {
  data(varespec, package = "vegan")

  ord_dca <- vegan::decorana(varespec)
  ev_dca <- vegan::eigenvals(ord_dca)
  expected_dca <- paste0(
    names(ev_dca),
    " ",
    round(100 * summary(ev_dca)["Proportion Explained", ], 2),
    "%"
  )
  expect_equal(ord_labels(ord_dca), expected_dca)

  ord_pca_full <- stats::prcomp(varespec)
  ord_pca_trunc <- stats::prcomp(varespec, rank. = 3)
  expect_equal(ord_labels(ord_pca_trunc), ord_labels(ord_pca_full)[1:3])
})

test_that("ord_labels falls back to sum(ev) when sumev is absent", {
  data(varespec, package = "vegan")

  ord_rda <- vegan::rda(varespec)
  ev_rda <- vegan::eigenvals(ord_rda)
  expect_null(attr(ev_rda, "sumev"))
  expected_rda <- paste0(
    names(ev_rda),
    " ",
    round(100 * (ev_rda / sum(ev_rda)), 2),
    "%"
  )
  expect_equal(ord_labels(ord_rda), expected_rda)
})
