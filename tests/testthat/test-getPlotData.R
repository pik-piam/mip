test_that("getPlotData works for a single gdx file", {
  tempDir <- withr::local_tempdir()

  testData <- data.frame(
    iteration = as.factor(rep(1:4, each = 4)),
    year = as.factor(c(2000, 2000, 3000, 3000)),
    region = as.factor(c("ABC", "XYZ")),
    testSymbolName = rep(1:4, each = 4) + 0.1
  )
  attr(testData, "symName") <- "testSymbolName"
  attr(testData, "domains") <- c("iteration", "year", "region")

  # write test data to gdx file
  testFile <- file.path(tempDir, "fulldata.gdx")
  piamutils::writeDfToGDXparameter(testData, gdxFileName = testFile,
                                   paramName = "testSymbolName", valueCol = "testSymbolName")

  expected <- data.frame(
    iteration = rep(1:4, each = 4),
    year = c(2000, 2000, 3000, 3000),
    region = c("ABC", "XYZ"),
    testSymbolName = rep(1:4, each = 4) + 0.1
  )

  expect_equal(getPlotData("testSymbolName", testFile), expected)
  expect_equal(getPlotData("testSymbolName", dirname(testFile)), expected)
})

test_that("getPlotData works for multiple gdx files", {
  tempDir <- withr::local_tempdir()

  testData1 <- data.frame(
    year = as.factor(rep(2000 + 0:7, each = 2)),
    region = as.factor(c("ABC", "XYZ")),
    testSymbolName = rep(1:4, each = 4) + 0.1
  )
  attr(testData1, "symName") <- "testSymbolName"
  attr(testData1, "domains") <- c("year", "region")
  piamutils::writeDfToGDXparameter(testData1, gdxFileName = file.path(tempDir, "fulldata_1.gdx"),
                                   paramName = "testSymbolName", valueCol = "testSymbolName")


  testData2 <- data.frame(
    year = as.factor(rep(2000 + 0:7, each = 2)),
    region = as.factor(c("ABC", "XYZ")),
    testSymbolName = rep(1:4, each = 4) + 0.2
  )
  attr(testData2, "symName") <- "testSymbolName"
  attr(testData2, "domains") <- c("year", "region")
  piamutils::writeDfToGDXparameter(testData2, gdxFileName = file.path(tempDir, "fulldata_2.gdx"),
                                   paramName = "testSymbolName", valueCol = "testSymbolName")

  expected <- data.frame(
    year = c(rep(2000 + 0:7, each = 2), rep(2000 + 0:7, each = 2)),
    region = c("ABC", "XYZ"),
    iteration = rep(1:2, each = 16),
    testSymbolName = c(rep(1:4, each = 4) + 0.1, rep(1:4, each = 4) + 0.2)
  )

  actual <- getPlotData("testSymbolName", file.path(tempDir, paste0("fulldata_", 1:2, ".gdx")))
  expect_equal(actual, expected)
  actual2 <- getPlotData("testSymbolName", tempDir)
  expect_equal(actual2, expected)
})

test_that("getPlotData uses the first symbol name that exists in the gdx", {
  tempDir <- withr::local_tempdir()

  testData <- data.frame(
    iteration = as.factor(rep(1:2, each = 2)),
    region = as.factor(c("ABC", "XYZ")),
    testSymbolName = rep(1:2, each = 2) + 0.1
  )
  attr(testData, "symName") <- "testSymbolName"
  attr(testData, "domains") <- c("iteration", "region")
  testFile <- file.path(tempDir, "fulldata.gdx")
  piamutils::writeDfToGDXparameter(testData, gdxFileName = testFile,
                                   paramName = "testSymbolName", valueCol = "testSymbolName")

  expected <- data.frame(
    iteration = rep(1:2, each = 2),
    region = c("ABC", "XYZ"),
    testSymbolName = rep(1:2, each = 2) + 0.1
  )

  # new name does not exist (yet), old name is found; value column carries the first name
  actual <- getPlotData(c("newSymbolName", "testSymbolName"), testFile)
  expect_equal(names(actual), c("iteration", "region", "newSymbolName"))
  expect_equal(actual$newSymbolName, expected$testSymbolName)

  # first name exists: it is used as is
  expect_equal(getPlotData(c("testSymbolName", "otherSymbolName"), testFile), expected)

  # no name exists
  expect_error(getPlotData(c("a", "b"), testFile), "None of the symbols")
  expect_error(getPlotData("a", testFile))
})
