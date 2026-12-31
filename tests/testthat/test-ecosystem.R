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
  expect_equal(sim_a$nstep, 5)
  expect_equal(sim_a$nstep, sim_b$nstep)
  expect_equal(nrow(sim_a$moose_pop), nrow(sim_b$moose_pop))
  expect_equal(nrow(sim_a$wolf_pop), nrow(sim_b$wolf_pop))
  expect_equal(sim_a$history, sim_b$history)
})
