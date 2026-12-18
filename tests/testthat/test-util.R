test_that("subset_in detects whether all of x are present in xs", {
  expect_true(subset_in(c("A", "D", "Z"), c("D", "Z")))
  expect_false(subset_in(c("A", "D"), c("D", "Z")))
  expect_true(subset_in(1:10, integer(0)))  # empty subset is always contained
})

test_that("subseq_in detects ordered subsequences", {
  expect_true(subseq_in(c("A", "D", "Z"), c("D", "Z")))
  expect_true(subseq_in(1:10, 3:8))
  # present but not as a contiguous-order subsequence
  expect_false(subseq_in(1:10, c(1L, 8L)))
  # x longer than xs cannot be a subsequence
  expect_false(subseq_in(1:3, 1:5))
})

test_that("renormalize_simplex returns a probability simplex", {
  out <- renormalize_simplex(c(1, 2, 3, 4))
  expect_equal(sum(out), 1)
  expect_true(all(out >= 0))
  expect_equal(out, c(1, 2, 3, 4) / 10)
  # rejects negative input
  expect_error(renormalize_simplex(c(1, -1, 2)))
})
