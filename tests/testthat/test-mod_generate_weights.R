test_that("iphra_weights_inputs aggregates groups and drops blanks", {
  out <- iphra_weights_inputs(c("A", "A", "B", "", NA), c(10, 5, 20, 1, 1))
  expect_equal(out$values, c("A", "B"))
  expect_equal(out$population, c(15, 20))
})

test_that("iphra_weights_preview computes design weights", {
  pv <- iphra_weights_preview(c("A", "B", "C"), c(50, 50, 10), c("A", "A", "A", "B", NA))
  expect_equal(pv$sample_n, c(3, 1, 0))
  expect_equal(pv$weight[1:2], round(c((50 / 110) / (3 / 4), (50 / 110) / (1 / 4)), 4))
  expect_true(is.na(pv$weight[3]))
})

test_that("iphra_weights_check compares groups with data values", {
  ck <- iphra_weights_check(c("A", "B"), c("A", "A", "C", NA))
  expect_false(ck$ok)
  expect_equal(ck$missing_in_data, "B")
  expect_equal(ck$missing_in_groups, "C")
  expect_true(iphra_weights_check("A", c("A", "A"))$ok)
})

test_that("iphra_weights_inputs validates population", {
  expect_error(iphra_weights_inputs(c("", NA), c(1, 2)), "No groups")
  expect_error(iphra_weights_inputs("A", NA), "numeric")
  expect_error(iphra_weights_inputs("A", -1), "non-negative")
})
