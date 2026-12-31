test_that("init.simulation initializes a valid ewing community", {
  set.seed(42)
  sim <- init_simulation(count = c(20, 10), messages = FALSE)

  expect_s3_class(sim, "ewing")
  expect_true(all(c("pop", "org", "temp") %in% names(sim)))
  expect_equal(sort(names(sim$pop)), c("host", "parasite"))
})

test_that("future.events is deterministic under a fixed RNG seed", {
  set.seed(1234)
  sim_a0 <- init_simulation(count = c(30, 15), messages = FALSE)
  sim_a <- future_events(sim_a0, nstep = 25, messages = FALSE, plotit = FALSE)

  set.seed(1234)
  sim_b0 <- init_simulation(count = c(30, 15), messages = FALSE)
  sim_b <- future_events(sim_b0, nstep = 25, messages = FALSE, plotit = FALSE)

  expect_s3_class(sim_a, "ewing")
  expect_equal(sim_a$step, 25)
  expect_equal(sim_a$count$counts, sim_b$count$counts)
  expect_equal(sim_a$pop$host, sim_b$pop$host)
  expect_equal(sim_a$pop$parasite, sim_b$pop$parasite)

  # Discrete summary and ageclass tally produce valid S3 outputs
  disc <- ewing_discrete1(sim_a)
  expect_true(is.list(disc) && length(disc) > 0)

  ac <- ewing_ageclass(sim_a)
  expect_s3_class(ac, "ewing_ageclass")
})

test_that("future.events supports incremental continuation with monotonic species clocks", {
  set.seed(99)
  sim0 <- init_simulation(count = c(25, 10), messages = FALSE)
  sim1 <- future_events(sim0, nstep = 10, messages = FALSE, plotit = FALSE)
  sim2 <- future_events(sim1, nstep = 10, messages = FALSE, plotit = FALSE)

  expect_equal(sim1$step, 10)
  expect_equal(sim2$step, 20)
  expect_gte(nrow(sim2$count$counts), nrow(sim1$count$counts))

  for (sp in unique(sim2$count$counts$species)) {
    sp_times <- sim2$count$counts$time[sim2$count$counts$species == sp]
    expect_true(all(diff(sp_times) >= 0))
  }
})
