test_that("tricoord matches golden parity_tricoord.csv bit-for-bit", {
  fp <- testthat::test_path("fixtures", "parity_tricoord.csv")
  expect_true(file.exists(fp))

  ref <- utils::read.csv(fp, stringsAsFactors = FALSE)
  tc1 <- tricoord(ref$a1, ref$b1, ref$c1)
  tc2 <- tricoord(ref$a2, ref$b2, ref$c2)
  tc_sum <- tc1 + tc2
  tc_diff <- tc1 - tc2

  expect_equal(tc_sum$a, ref$sum_a)
  expect_equal(tc_sum$b, ref$sum_b)
  expect_equal(tc_sum$c, ref$sum_c)
  expect_equal(tc_diff$a, ref$diff_a)
  expect_equal(tc_diff$b, ref$diff_b)
  expect_equal(tc_diff$c, ref$diff_c)
  expect_true(all(tc_sum$a + tc_sum$b + tc_sum$c == 0))
})

test_that("seed-42 queue and 10-step trace match golden parity CSV fixtures", {
  q_path <- testthat::test_path("fixtures", "parity_queue_seed42.csv")
  t_path <- testthat::test_path("fixtures", "parity_trace_seed42.csv")
  m_path <- testthat::test_path("fixtures", "parity_manifest.json")
  expect_true(all(file.exists(c(q_path, t_path, m_path))))

  ref_q <- utils::read.csv(q_path, stringsAsFactors = FALSE)
  ref_t <- utils::read.csv(t_path, stringsAsFactors = FALSE)

  set.seed(42)
  sim0 <- init.simulation(count = c(20, 10), messages = FALSE)
  got_q <- as.data.frame(peek_event_queue(sim0, k = 5L))
  sim10 <- step_simulation(sim0, n = 10L, trace = TRUE, messages = FALSE)
  got_t <- as.data.frame(sim10$trace)

  expect_equal(names(got_q), names(ref_q))
  expect_equal(got_q$species, ref_q$species)
  expect_equal(got_q$id, ref_q$id)
  expect_equal(got_q$stage, ref_q$stage)
  expect_equal(got_q$event_type, ref_q$event_type)
  expect_equal(got_q$time, ref_q$time, tolerance = 1e-8)

  expect_equal(names(got_t), names(ref_t))
  expect_equal(got_t$step, ref_t$step)
  expect_equal(got_t$species, ref_t$species)
  expect_equal(got_t$id, ref_t$id)
  expect_equal(got_t$stage, ref_t$stage)
  expect_equal(got_t$event_type, ref_t$event_type)
  expect_equal(got_t$alive, ref_t$alive)
  expect_equal(got_t$time, ref_t$time, tolerance = 1e-8)
})
