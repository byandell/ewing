test_that("ewing_extinction computes valid extinction and time-to-extinction summaries", {
  set.seed(55)
  sim0 <- init_simulation(count = c(25, 10), messages = FALSE)
  sim1 <- future_events(sim0, nstep = 30L, plotit = FALSE, messages = FALSE)

  ext1 <- ewing_extinction(sim1)
  expect_s3_class(ext1, "tbl_df")
  expect_equal(nrow(ext1), 2L)
  expect_true(all(c("species", "n_runs", "n_extinct", "extinction_prob", "median_tte", "mean_tte") %in% names(ext1)))
  expect_equal(ext1$n_runs, c(1L, 1L))
  expect_true(all(ext1$extinction_prob >= 0 & ext1$extinction_prob <= 1))

  set.seed(56)
  sims <- ewing_discrete(nsim = 3L, nstep = 40L, count = c(25, 10), verbose = FALSE)
  ext_ens <- ewing_extinction(sims)
  expect_s3_class(ext_ens, "tbl_df")
  expect_equal(ext_ens$n_runs, c(3L, 3L))
})

test_that("ggplot_phase_plane builds valid ggplot objects for single and ensemble runs", {
  set.seed(57)
  sim0 <- init_simulation(count = c(25, 10), messages = FALSE)
  sim1 <- future_events(sim0, nstep = 30L, plotit = FALSE, messages = FALSE)

  p1 <- ggplot_phase_plane(sim1)
  expect_s3_class(p1, "ggplot")

  set.seed(58)
  sims <- ewing_discrete(nsim = 3L, nstep = 40L, count = c(25, 10), verbose = FALSE)
  p_ens <- ggplot_phase_plane(sims)
  expect_s3_class(p_ens, "ggplot")
})
