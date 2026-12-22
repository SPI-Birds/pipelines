# Run quality check for dummy data and produce no report
message("Create dummy data quality check output...")

dummy_check <- quality_check(test = TRUE,
                             report = FALSE)

test_that("All quality check summary items are returned...", {

  expect_true(exists("CheckList", where = dummy_check))
  expect_true(exists("NumberChecks", where = dummy_check))
  expect_true(exists("WarningChecks", where = dummy_check))
  expect_true(exists("SkippedChecks", where = dummy_check))
  expect_true(exists("ErrorChecks", where = dummy_check))
  expect_true(exists("ElapsedTime", where = dummy_check))
  expect_true(exists("R_data", where = dummy_check))

})

test_that("CheckList returns an expected outcome...", {

  expect_true(all(c("tbl_df", "tbl", "data.frame") %in% class(dummy_check$CheckList)))
  expect_equal(dummy_check$CheckList[1,]$CheckID, "B1")
  expect_equal(dummy_check$CheckList[1,]$CheckDescription, "Compare clutch and brood sizes")
  expect_equal(dummy_check$CheckList[1,]$Warning, TRUE)
  expect_equal(dummy_check$CheckList[1,]$Error, TRUE)

})

test_that("NumberChecks returns an expected outcome...", {

  expect_equal(class(dummy_check$NumberChecks), "integer")
  expect_equal(dummy_check$NumberChecks, nrow(dummy_check$CheckList))

})

test_that("SkippedChecks returns an expected outcome...", {

  expect_equal(dummy_check$SkippedChecks, 0)

})

test_that("WarningChecks returns an expected outcome...", {

  expect_equal(class(dummy_check$WarningChecks), "integer")
  expect_lte(dummy_check$WarningChecks, dummy_check$NumberChecks)
  expect_equal(dummy_check$WarningChecks, sum(dplyr::pull(dummy_check$CheckList[, "Warning"]), na.rm = TRUE))

})

test_that("ErrorChecks returns an expected outcome...", {

  expect_equal(class(dummy_check$ErrorChecks), "integer")
  expect_lte(dummy_check$ErrorChecks, dummy_check$NumberChecks)
  expect_equal(dummy_check$ErrorChecks, sum(dplyr::pull(dummy_check$CheckList[, "Error"]), na.rm = TRUE))

})

test_that("ElapsedTime returns an expected outcome...", {

  expect_equal(class(dummy_check$ElapsedTime), "difftime")

})

test_that("R_data returns an expected outcome...", {

  expect_length(dummy_check$R_data, 4)
  expect_equal(names(dummy_check$R_data), c("Brood_data", "Capture_data", "Individual_data", "Location_data"))
  expect_gt(length(dummy_check$R_data$Brood_data), 0)
  expect_gt(length(dummy_check$R_data$Capture_data), 0)
  expect_gt(length(dummy_check$R_data$Individual_data), 0)
  expect_gt(length(dummy_check$R_data$Location_data), 0)

})

test_that("Output reports are not created...", {

  expect_false(file.exists("output-report.md"))
  expect_false(file.exists("output-report.pdf"))
  expect_false(file.exists("output-report.html"))

})

test_that("Single checks function as expected...", {

  # Test check B1
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B1")$Warning, c(NA, NA, NA, TRUE))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B1")$Error, c(NA, TRUE, NA, NA))

  # Test check B2
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B2")$Warning, c(NA, NA, NA, TRUE))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B2")$Error, c(NA, TRUE, NA, NA))

  # Test check B3
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B3")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B3")$Error, c(NA, TRUE))

  # Test check B4
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B4")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B4")$Error, c(NA, TRUE))

  # Test check B5a
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5a")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5a")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B5b
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5b")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5b")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B5c
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5c")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5c")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B5d
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5d")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5d")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B5e
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5e")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5e")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B5f
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5f")$Warning[c(1, 152, 153)], c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B5f")$Error[c(1, 152, 153)], c(NA, TRUE, TRUE))

  # Test check B6
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B6")$Warning, c(NA, TRUE, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B6")$Error, c(NA, NA, TRUE))

  # Test check B7
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B7")$Warning, c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B7")$Error, c(NA, TRUE, TRUE))

  # Test check B8
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B8")$Warning, c(NA, NA, NA, NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B8")$Error, c(NA, NA, NA, NA, NA, TRUE))

  # Test check B9
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B9")$Warning, c(NA, TRUE, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B9")$Error, c(NA, NA, TRUE))

  # Test check B10
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B10")$Warning, c(NA, TRUE, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B10")$Error, c(NA, NA, TRUE))

  # Test check B11
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B11")$Warning, c(NA, TRUE, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B11")$Error, c(NA, NA, TRUE))

  # Test check B12
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B12")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B12")$Error, c(NA, TRUE))

  # Test check B13
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B13")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B13")$Error, c(NA, TRUE))

  # Test check B14
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B14")$Warning, c(NA, NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B14")$Error, c(NA, TRUE, TRUE, TRUE))

  # Test check B15
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B15")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "B15")$Error, c(NA, TRUE))

  # Test check C1a
  # adults
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1a_adults")$Warning[c(1, 152, 153)],
               c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1a_adults")$Error[c(1, 152, 153)],
               c(NA, NA, TRUE))

  # chicks
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1a_chicks")$Warning[1:9],
               c(NA, NA, NA, NA, NA, NA, NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1a_chicks")$Error[1:9],
               c(NA, NA, TRUE, NA, NA, TRUE, NA, NA, TRUE))

  # Test check C1b
  # adults
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1b_adults")$Warning[c(1, 152, 153)],
               c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1b_adults")$Error[c(1, 152, 153)],
               c(NA, NA, TRUE))

  # chicks
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1b_chicks")$Warning[c(1, 152, 153)],
               c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C1b_chicks")$Error[c(1, 152, 153)],
               c(NA, NA, TRUE))

  # Test check C2
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C2")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C2")$Error, c(NA, TRUE))

  # Test check C3
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C3")$Warning, c(NA, NA, TRUE))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C3")$Error, c(NA, NA, NA))

  # Test check C4
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C4")$Warning, c(NA, NA, NA, NA, TRUE, NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C4")$Error, c(NA, NA, NA, NA, NA, NA, TRUE, NA))

  # Test check C5
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C5")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C5")$Error, c(NA, TRUE))

  # Test check C6
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C6")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Capture_data, CheckID == "C6")$Error, c(NA, TRUE))

  # Test check I1
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I1")$Warning, c(NA, NA, NA))
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I1")$Error, c(NA, TRUE, TRUE))

  # Test check I2
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I2")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I2")$Error, c(NA, TRUE))

  # Test check I3
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I3")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I3")$Error, c(NA, TRUE))

  # Test check I4
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I4")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I4")$Error, c(NA, TRUE))

  # Test check I5
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I5")$Warning, c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Individual_data, CheckID == "I5")$Error, c(NA, TRUE))

  # Test check L1
  expect_equal(subset(dummy_check$R_data$Location_data, CheckID == "L1")$Warning[c(1, 102)], c(NA, NA))
  expect_equal(subset(dummy_check$R_data$Location_data, CheckID == "L1")$Error[c(1, 102)], c(NA, TRUE))

})

test_that("Approved-listing procedure functions as expected...", {

  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "Approved list")$Warning, NA)
  expect_equal(subset(dummy_check$R_data$Brood_data, CheckID == "Approved list")$Error, NA)

})

# Run quality check for dummy data and produce no report
message("Create dummy data quality check output and skip check B5...")

dummy_check_skip <- quality_check(test = TRUE,
                                  report = FALSE,
                                  skip = "B5")

test_that("Skipping checks functions as expected...", {

  expect_equal(dummy_check_skip$SkippedChecks, 6)

})

test_that("Quality checks run on nest-only data", {
  nest_data <- lapply(create_dummy_data(), function(x) {
    dplyr::select(x, -"Row")
  })
  nest_data$Capture_data <- nest_data$Capture_data[0, ]
  nest_data$Individual_data <- nest_data$Individual_data[0, ]

  checked <- quality_check(nest_data, report = FALSE, map = FALSE)

  expect_identical(checked$NumberChecks, dummy_check$NumberChecks)
  expect_identical(lapply(checked$R_data, function(x) x$Row),
                   lapply(nest_data, function(x) seq_len(nrow(x))))
})
