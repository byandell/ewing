test_that("simulation community initializes complete thermal spline regime", {
  set.seed(7)
  sim <- init.simulation(count = c(10, 5), messages = FALSE)

  expect_true(is.list(sim$temp))
  expect_true(all(c("Unit", "Min", "Time", "Base", "Low", "High", "DegreeDay", "Hour") %in% names(sim$temp)))
  expect_true(inherits(sim$temp$DegreeDay, "polySpline") || inherits(sim$temp$DegreeDay, "spline"))
  expect_true(inherits(sim$temp$Hour, "polySpline") || inherits(sim$temp$Hour, "spline"))
})

test_that("step_size_choices and parse_step_size handle direct values and 0-based slider indices", {
  expect_equal(parse_step_size(NULL), 50)
  expect_equal(parse_step_size(0), step_size_choices[1])
  expect_equal(parse_step_size(5), step_size_choices[6])
  expect_equal(parse_step_size(500), 500)
  expect_equal(parse_step_size(2000), 2000)
})
