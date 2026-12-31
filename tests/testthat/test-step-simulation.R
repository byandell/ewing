test_that("peek_event_queue returns ordered upcoming events without mutating state", {
  set.seed(42)
  sim0 <- init.simulation(count = c(15, 8), messages = FALSE)
  q <- peek_event_queue(sim0, k = 5L)

  expect_s3_class(q, "tbl_df")
  expect_equal(nrow(q), 5L)
  expect_true(all(c("species", "id", "time", "species_time", "stage", "event_type", "substrate") %in% names(q)))
  expect_true(all(diff(q$time) >= 0))

  # P0-1: Top queued species in common calendar time must match the first event popped by future.events()
  sim1 <- step_simulation(sim0, n = 1L, trace = TRUE)
  expect_equal(q$species[1L], sim1$trace$species[1L])
  expect_equal(q$time[1L], sim1$trace$time[1L], tolerance = 1e-8)
})

test_that("step_simulation records deterministic event traces and monotonic calendar time", {
  set.seed(2026)
  sim_a0 <- init.simulation(count = c(20, 10), messages = FALSE)
  sim_a1 <- step_simulation(sim_a0, n = 3L, trace = TRUE)
  sim_a2 <- step_simulation(sim_a1, n = 2L, trace = TRUE)

  set.seed(2026)
  sim_b0 <- init.simulation(count = c(20, 10), messages = FALSE)
  sim_b <- step_simulation(sim_b0, n = 5L, trace = TRUE)

  expect_s3_class(sim_a2, "ewing")
  expect_equal(sim_a2$step, 5L)
  expect_equal(nrow(sim_a2$trace), 5L)
  expect_equal(sim_a2$trace$step, 1:5)
  expect_true(all(diff(sim_a2$trace$time) >= 0))
  expect_equal(sim_a2$trace, sim_b$trace)
})
