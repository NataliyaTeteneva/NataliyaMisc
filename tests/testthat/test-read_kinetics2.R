test_that("the file is read corrrectly", {
  files <- list.files("D:/PLATE READER DEMO DATA", full.names = T)
  tst1 <- read_kinetics2(files[[3]], lbls = c("OD", "eGFP"))
  well1 <- filter(tst1, Wells=="A01", Cycle==19)
  expect_equal(pull(well1, eGFP), 1500)
})
