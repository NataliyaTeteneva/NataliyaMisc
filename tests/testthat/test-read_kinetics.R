test_that("the file is read corrrectly", {
  files <- list.files("D:/PLATE READER DEMO DATA", full.names = T)
  tst1 <- read_kinetics(files[[4]], lbls = c("OD", "eGFP"))
  well1 <- filter(tst1, Wells=="C01", Cycle==11)
  expect_equal(pull(well1, OD), 1.5)
})
