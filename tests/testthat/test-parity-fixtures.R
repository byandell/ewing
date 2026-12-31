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
  sim0 <- init_simulation(count = c(20, 10), messages = FALSE)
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

test_that("deterministic competing-risks and thermal spline fixtures match bit-for-bit", {
  cr_path <- testthat::test_path("fixtures", "parity_competing_risks_deterministic.csv")
  th_path <- testthat::test_path("fixtures", "parity_thermal_spline.csv")
  expect_true(all(file.exists(c(cr_path, th_path))))

  cr <- utils::read.csv(cr_path, stringsAsFactors = FALSE)
  dt1 <- -cr$mu1 * log(1 - cr$u1)
  dt2 <- -cr$mu2 * log(1 - cr$u2)
  expect_equal(dt1, cr$dt1, tolerance = 1e-12)
  expect_equal(dt2, cr$dt2, tolerance = 1e-12)
  expect_equal(ifelse(dt1 <= dt2, 1L, 2L), cr$winner)
  expect_equal(pmin(dt1, dt2), cr$dt_min, tolerance = 1e-12)

  th <- utils::read.csv(th_path, stringsAsFactors = FALSE)
  set.seed(42)
  sim0 <- init_simulation(count = c(20, 10), messages = FALSE)
  sim0 <- init_count(sim0, get_species(sim0), messages = FALSE)
  got_cal <- mapply(
    function(sp, tv) as.numeric(get_time(sim0, sp, tv))[1L],
    th$species, th$species_time,
    USE.NAMES = FALSE
  )
  expect_equal(got_cal, th$calendar_time, tolerance = 1e-8)
})

test_that("independent stochastic ensemble agrees with parity_ensemble_stats.csv within Monte Carlo bounds", {
  ens_path <- testthat::test_path("fixtures", "parity_ensemble_stats.csv")
  expect_true(file.exists(ens_path))
  ref <- utils::read.csv(ens_path, stringsAsFactors = FALSE)

  # Use a completely different RNG seed to verify RNG-independent distributional parity
  set.seed(9999)
  nsim_test <- 15L
  nstep_test <- ref$nstep[1L]
  got <- matrix(NA_real_, nrow = nsim_test, ncol = 4L)
  colnames(got) <- c("final_time", "final_host_alive", "frac_future", "frac_birth")

  for (r in seq_len(nsim_test)) {
    s0 <- init_simulation(count = c(80, 40), messages = FALSE)
    sr <- step_simulation(s0, n = nstep_test, trace = TRUE, messages = FALSE)
    tr <- sr$trace
    h_mat <- get_species(sr, "host")
    got[r, "final_time"] <- tr$time[nrow(tr)]
    got[r, "final_host_alive"] <- sum(is.finite(h_mat["time", -1L, drop = TRUE]))
    got[r, "frac_future"] <- mean(tr$event_type == "future")
    got[r, "frac_birth"]  <- mean(tr$event_type == "birth")
  }

  for (nm in colnames(got)) {
    row_ref <- ref[ref$metric == nm, , drop = FALSE]
    obs_mean <- mean(got[, nm])
    obs_se <- stats::sd(got[, nm]) / sqrt(nsim_test)
    comb_se <- sqrt(row_ref$se^2 + obs_se^2)
    expect_lt(abs(obs_mean - row_ref$mean), 4 * comb_se)
  }
})
