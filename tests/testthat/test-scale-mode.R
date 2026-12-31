test_that("format_event_explainer handles empty and traced simulations", {
  expect_match(format_event_explainer(NULL), "Ready to step")

  set.seed(42)
  sim0 <- init_simulation(count = c(15, 8), messages = FALSE)
  sim3 <- step_simulation(sim0, n = 3L, trace = TRUE)
  msg <- format_event_explainer(sim3$trace)

  expect_true(is.character(msg) && length(msg) == 1L)
  expect_match(msg, "^Step 3 ")
  expect_match(msg, "alive\\.$")
})

test_that("push_sim_history and pop_sim_history implement a bounded LIFO ring buffer", {
  h <- list()
  for (i in 1:5) {
    h <- push_sim_history(h, list(step = i), max_len = 3L)
  }
  expect_equal(length(h), 3L)
  expect_equal(vapply(h, `[[`, integer(1L), "step"), 3:5)

  p1 <- pop_sim_history(h)
  expect_equal(p1$state$step, 5L)
  expect_equal(length(p1$history), 2L)

  empty <- pop_sim_history(list())
  expect_null(empty$state)
  expect_equal(length(empty$history), 0L)
})

test_that("snapshot_count and get_snapshot safely index recorded keyframes", {
  set.seed(77)
  sim0 <- init_simulation(count = c(20, 10), messages = FALSE)
  expect_equal(snapshot_count(sim0), 0L)
  expect_null(get_snapshot(sim0, 1L))

  sim_run <- future_events(sim0, nstep = 20L, refresh = 5L, plotit = FALSE, messages = FALSE)
  n <- snapshot_count(sim_run)
  expect_gte(n, 4L)
  expect_false(is.null(get_snapshot(sim_run, 1L)))
  expect_false(is.null(get_snapshot(sim_run, n + 10L)))
})
