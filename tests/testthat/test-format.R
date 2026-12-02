test_that("format_cz uses a decimal comma and optional sign", {
  expect_equal(format_cz(c(1.26, -0.5, 10), digits = 1), c("1,3", "-0,5", "10,0"))
  expect_equal(format_cz(0.333, digits = 2, sign = TRUE), "+0,33")
  expect_equal(format_cz(-1.5, sign = TRUE), "-1,5")
  expect_equal(format_cz(1234.56, digits = 0), "1 235")
})

test_that("format_cz does not print negative zero or NA", {
  expect_equal(format_cz(-0.04, digits = 1, sign = TRUE), "0,0")
  expect_equal(format_cz(c(1, NA)), c("1,0", NA))
})
