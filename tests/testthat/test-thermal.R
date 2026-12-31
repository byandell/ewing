test_that("simulation community initializes complete thermal spline regime", {
  set.seed(7)
  sim <- init_simulation(count = c(10, 5), messages = FALSE)

  expect_true(is.list(sim$temp))
  expect_true(all(c("Unit", "Min", "Time", "Base", "Low", "High", "DegreeDay", "Hour") %in% names(sim$temp)))
  expect_true(inherits(sim$temp$DegreeDay, "polySpline") || inherits(sim$temp$DegreeDay, "spline"))
  expect_true(inherits(sim$temp$Hour, "polySpline") || inherits(sim$temp$Hour, "spline"))
})
