
expect_equal(object = {
  double() |>
    mod_(e2 = 3)
}, expected = structure(integer(), mod = numeric()))




x0 = 48*2 - .Machine$double.eps*1e1
x = 48*2 - .Machine$double.eps*1e2

expect_equal(
  object = x0 %/% 48, 
  expected = 2
  # R takes care of this
)

expect_equal(
  object = x0 %% 48,
  expected = 0
  # R takes care of this
)

expect_equal(
  object = x %/% 48, 
  expected = 1
  # nah
)

expect_equal(
  object = x %% 48, 
  expected = 48
  # nah
)

expect_equal(
  object = mod_(x, e2 = 48, tol = 1e-6),
  expected = structure(2L, mod = 0)
)


