test_that("works with strings", {
  expect_equal(paste_("a", "b"), "a_b")
})


test_that("works with numbers", {
  expect_equal(paste_("1", "9"), "1_9")
})
