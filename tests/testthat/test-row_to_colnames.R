test_that("colnames are modified", {
  test_tibble <- tibble(x = c("numbers", "1", "2", "3"),
                        y = c("letters", "a", "b", "c"),
                        z = c("colors", "red", "green", "blue"))
  test_tibble <- row_to_colnames(test_tibble)
  expect_equal(colnames(test_tibble), c("numbers", "letters", "colors"))
})
