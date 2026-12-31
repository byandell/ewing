test_that("available_ecosystems and site cache resolver discover bundled sites", {
  ecos <- available_ecosystems()
  expect_true(is.character(ecos))
  expect_true("isle_royale" %in% ecos)

  tables <- discover_dataset_tables(get_site_cache_file("", site = "isle_royale"))
  expect_true(length(tables) > 0)
  expect_false(any(grepl("\\.rds$", tables, ignore.case = TRUE)))
})

test_that("ecosystem_sim initializes and advances deterministically for isle_royale", {
  skip_if_not_installed("sf")

  set.seed(101)
  sim_a <- init_ecosystem_sim(ecosystem = "isle_royale", n_hosts = 40, n_predators = 5)
  sim_a <- run_ecosystem_sim(sim_a, nstep = 5)

  set.seed(101)
  sim_b <- init_ecosystem_sim(ecosystem = "isle_royale", n_hosts = 40, n_predators = 5)
  sim_b <- run_ecosystem_sim(sim_b, nstep = 5)

  expect_s3_class(sim_a, "ecosystem_sim")
  expect_s3_class(sim_a, "ewing")
  expect_equal(sim_a$nstep, 5L)
  expect_equal(sim_a$community$step, 5L)
  expect_equal(nrow(sim_a$community$trace), 5L)
  expect_true(all(diff(sim_a$community$trace$time) >= 0))
  expect_equal(sim_a$nstep, sim_b$nstep)
  expect_equal(nrow(sim_a$moose_pop), nrow(sim_b$moose_pop))
  expect_equal(nrow(sim_a$wolf_pop), nrow(sim_b$wolf_pop))
  expect_equal(sim_a$history, sim_b$history)
})

test_that("run_ecosystem_sim uses local hex-neighbor dispersal without global teleportation", {
  skip_if_not_installed("sf")

  set.seed(202)
  sim0 <- init_ecosystem_sim(ecosystem = "isle_royale", n_hosts = 30, n_predators = 5)
  prev_moose <- sim0$moose_pop
  prev_wolf <- sim0$wolf_pop

  sim1 <- run_ecosystem_sim(sim0, nstep = 1L)
  expect_equal(sim1$nstep, 1L)
  expect_equal(nrow(sim1$community$trace), 1L)

  # Every surviving individual from step 0 must remain in its hex or an immediate neighbor
  for (pair in list(list(prev_moose, sim1$moose_pop), list(prev_wolf, sim1$wolf_pop))) {
    old_df <- pair[[1]]
    new_df <- pair[[2]]
    common <- intersect(old_df$id, new_df$id)
    for (cid in common) {
      h0 <- old_df$hex_id[old_df$id == cid]
      h1 <- new_df$hex_id[new_df$id == cid]
      expect_true(h1 %in% sim0$hex_neighbors[[h0]])
    }
  }
})
