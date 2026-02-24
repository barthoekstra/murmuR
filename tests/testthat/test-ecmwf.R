test_that("sum_window returns correct trailing sum", {
  x <- c(1, 2, 3, 4, 5)
  result <- sum_window(x, windowsize = 3L)

  expect_length(result, length(x))
  # Position 3 onward: trailing sums of window 3
  expect_equal(result[3], 1 + 2 + 3)
  expect_equal(result[5], 3 + 4 + 5)
})

test_that("sum_window with windowsize=1 equals input", {
  x <- c(2.5, 0, -1, 4)
  expect_equal(sum_window(x, windowsize = 1L), x)
})

test_that("sum_window handles NA with na.rm", {
  x <- c(1, NA, 3, 4)
  result <- sum_window(x, windowsize = 2L)
  # Window of 2 at pos 2: sum(1, NA, na.rm=TRUE) = 1
  expect_false(is.na(result[2]))
})

test_that("slope_window returns NA for windows containing NA", {
  x <- c(1, 2, NA, 4, 5)
  result <- slope_window(x, windowsize = 3L)
  # Position 3: window is x[1:3] = c(1, 2, NA) — contains NA
  expect_true(is.na(result[3]))
  # Position 4: window is x[2:4] = c(2, NA, 4) — still contains NA
  expect_true(is.na(result[4]))
  # Position 5: window is x[3:5] = c(NA, 4, 5) — still contains NA
  expect_true(is.na(result[5]))
})

test_that("slope_window returns non-NA when window has no NA", {
  x <- c(NA, NA, 1, 2, 3, 4, 5)
  result <- slope_window(x, windowsize = 3L)
  # Window at position 7 is x[5:7] = c(3, 4, 5) — no NA
  expect_false(is.na(result[7]))
})

test_that("slope_window returns positive slope for increasing series", {
  x <- 1:20
  result <- slope_window(x, windowsize = 5L)
  # All slopes should be 1 (perfectly linear)
  expect_equal(result[5:20], rep(1, 16), tolerance = 1e-10)
})

test_that("slope_window returns negative slope for decreasing series", {
  x <- 20:1
  result <- slope_window(x, windowsize = 5L)
  expect_equal(result[5:20], rep(-1, 16), tolerance = 1e-10)
})

test_that("min_window returns correct trailing minimum", {
  x <- c(5, 3, 8, 1, 9)
  result <- min_window(x, windowsize = 3L)

  expect_equal(result[3], min(5, 3, 8))
  expect_equal(result[4], min(3, 8, 1))
  expect_equal(result[5], min(8, 1, 9))
})

test_that("max_window returns correct trailing maximum", {
  x <- c(5, 3, 8, 1, 9)
  result <- max_window(x, windowsize = 3L)

  expect_equal(result[3], max(5, 3, 8))
  expect_equal(result[5], max(8, 1, 9))
})

test_that("std_window returns zero for constant series", {
  x <- rep(7, 10)
  result <- std_window(x, windowsize = 5L)
  expect_equal(result[5:10], rep(0, 6))
})

test_that("std_window returns positive values for variable series", {
  x <- c(1, 10, 1, 10, 1, 10)
  result <- std_window(x, windowsize = 4L)
  expect_true(all(result[4:6] > 0))
})

test_that("all window functions return numeric of same length as input", {
  x <- runif(50)
  for (fn in list(sum_window, slope_window, min_window, max_window, std_window)) {
    result <- fn(x, windowsize = 24L)
    expect_type(result, "double")
    expect_length(result, 50L)
  }
})
