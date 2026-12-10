pipeline_output <- format_DON(db = paste0(data_path, "/DON_DonanaBiolReserve_Spain"))

test_that("DON outputs all files...", {
  expect_true(all("DON" %in% pipeline_output$Brood_data$PopID))
  expect_true(all("DON" %in% pipeline_output$Location_data$PopID))
  expect_true(pipeline_output$protocol_version == "1.1.0")
  # No capture data shared
  expect_equal(nrow(pipeline_output$Capture_data), 0)
  expect_equal(nrow(pipeline_output$Individual_data), 0)
})

test_that("Brood_data returns an expected outcome...", {
  # Take a subset of only DON data
  DON_data <- dplyr::filter(pipeline_output$Brood_data, PopID %in% "DON")

  # Test 1: Successful brood (E24 2013, Excel row 16)
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$Species, "PARMAJ")
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$LocationID, "E24")
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$LayDate_observed, as.Date("2013-03-31"))
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$ClutchSize_observed, 8L)
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$BroodSize_observed, 8L)
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$NumberFledged_observed, 8L)
  expect_equal(subset(DON_data, BroodID == "2013_E24_1")$FemaleID, NA_character_)

  # Test 2: Nest that did not hatch (E22 2013, Excel row 2)
  expect_equal(subset(DON_data, BroodID == "2013_E22_1")$LayDate_observed, as.Date("2013-04-02"))
  expect_equal(subset(DON_data, BroodID == "2013_E22_1")$BroodSize_observed, 0L)
  expect_equal(subset(DON_data, BroodID == "2013_E22_1")$NumberFledged_observed, 0L)

  # Test 3: Later brood in a "B" box (E14B 2014, Excel row 49), day 85 = 24 May
  expect_equal(subset(DON_data, BroodID == "2014_E14_2")$LocationID, "E14")
  expect_equal(subset(DON_data, BroodID == "2014_E14_2")$LayDate_observed, as.Date("2014-05-24"))
  expect_equal(subset(DON_data, BroodID == "2014_E14_2")$ClutchSize_observed, 6L)
  expect_equal(subset(DON_data, BroodID == "2014_E14_2")$BroodSize_observed, 6L)
  expect_equal(subset(DON_data, BroodID == "2014_E14_2")$NumberFledged_observed, 5L)
  expect_equal(subset(DON_data, BroodID == "2014_E14_1")$LayDate_observed, as.Date("2014-03-15"))

  # Test 4: Hatched, but no lay date, clutch size or brood size (E44 2013, Excel row 28)
  expect_equal(subset(DON_data, BroodID == "2013_E44_1")$LayDate_observed, as.Date(NA))
  expect_equal(subset(DON_data, BroodID == "2013_E44_1")$ClutchSize_observed, NA_integer_)
  expect_equal(subset(DON_data, BroodID == "2013_E44_1")$BroodSize_observed, NA_integer_)
})

test_that("Location_data returns an expected outcome...", {
  # Take a subset of only DON data
  DON_data <- dplyr::filter(pipeline_output$Location_data, PopID %in% "DON")

  # "B" boxes are not separate locations
  expect_false(any(grepl("B$", DON_data$LocationID)))

  # Test 1: Nestbox E14, first used in 2014
  expect_true(subset(DON_data, LocationID == "E14")$LocationType == "NB")
  expect_true(subset(DON_data, LocationID == "E14")$NestboxID == "E14")
  expect_equal(subset(DON_data, LocationID == "E14")$StartSeason, 2014L)
  expect_equal(subset(DON_data, LocationID == "E14")$EndSeason, NA_integer_)
  expect_equal(subset(DON_data, LocationID == "E14")$HabitatType, "evergreen")
})

### Test protocol compliance
test_protocol_compliance(pipeline_output)
