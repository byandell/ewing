test_that("tricoord constructs valid triangular coordinates and supports arithmetic", {
  tc1 <- tricoord(c(1, 2, 3), c(0, 1, 2), c(-1, -3, -5))
  tc2 <- tricoord(c(1, 1, 1), c(1, 0, -1), c(-2, -1, 0))

  expect_s3_class(tc1, "tricoord")
  expect_equal(ncol(tc1), 3)
  expect_equal(colnames(tc1), c("a", "b", "c"))

  tc_sum <- tc1 + tc2
  tc_diff <- tc1 - tc2
  expect_s3_class(tc_sum, "tricoord")
  expect_s3_class(tc_diff, "tricoord")
  expect_equal(tc_sum$a, c(2, 3, 4))
  expect_equal(tc_diff$a, c(0, 1, 2))
  expect_equal(tc_sum$a + tc_sum$b + tc_sum$c, c(0, 0, 0))
})

test_that("substrate_topology and create_substrate build consistent geometries", {
  topo <- substrate_topology()
  expect_true(is.data.frame(topo) || is.list(topo))

  sub <- create_substrate(topo)
  expect_s3_class(sub, "substrate")
})
