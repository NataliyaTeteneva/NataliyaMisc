test_that("the file is read correctly", {
  files <- list.files("D:/PLATE READER DEMO DATA", full.names = T)
  tst1 <- read.plate.xlsx(files[[2]], lbls = c("OD", "eGFP"))
  well1 <- filter(tst1, Wells=="C01")
  expect_equal(pull(well1, eGFP), 500)

  tst2 <- read.plate.xlsx(files[[6]], lbls = c("OD", "eGFP"))
  well2 <- filter(tst2, Wells=="E06")
  expect_equal(pull(well2, OD), 1)

  tst3 <- read.plate.xlsx(files[[5]], lbls = "OD")
  expect_equal(ncol(tst3), 2)
})
