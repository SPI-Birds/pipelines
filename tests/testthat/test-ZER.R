pipeline_output <- format_ZER(db = paste0(data_path, "/ZER_ZeromskiPark_Poland"))

test_that("ZER outputs all files...", {
  # This pipeline covers two sites: Zeromski Park (ZER) and Kowale (KOW)
  expect_true(all(c("ZER", "KOW") %in% pipeline_output$Brood_data$PopID))
  expect_true(all(c("ZER", "KOW") %in% pipeline_output$Capture_data$CapturePopID))
  expect_true(all(c("ZER", "KOW") %in% pipeline_output$Individual_data$PopID))
  expect_true(all(c("ZER", "KOW") %in% pipeline_output$Location_data$PopID))
  expect_true(pipeline_output$protocol_version == "1.1.0")

  # Single-species study: only Common Blackbird
  expect_equal(unique(pipeline_output$Brood_data$Species), "TURMER")
  # ClutchType contains brood sequence numbers, not protocol clutch categories
  expect_true(all(is.na(pipeline_output$Brood_data$ClutchType_observed)))
})

test_that("Brood_data returns an expected outcome...", {
  ZER_data <- dplyr::filter(pipeline_output$Brood_data, PopID %in% c("ZER", "KOW"))

  # Test 1: First clutch at ZER with both parents known
  expect_equal(subset(ZER_data, BroodID == "1998-10")$PopID, "ZER")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$Species, "TURMER")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$LocationID, "1998-4")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$FemaleID, "HC92428")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$MaleID, "HC99418")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$ClutchType_calculated, "first")
  expect_equal(subset(ZER_data, BroodID == "1998-10")$LayDate_observed, as.Date("1998-04-20"))
  expect_equal(subset(ZER_data, BroodID == "1998-10")$ClutchSize_observed, 5L)
  expect_equal(subset(ZER_data, BroodID == "1998-10")$HatchDate_observed, as.Date("1998-05-06"))
  expect_equal(subset(ZER_data, BroodID == "1998-10")$BroodSize_observed, 5L)
  expect_equal(subset(ZER_data, BroodID == "1998-10")$NumberFledged_observed, 5L)

  # Test 2: Second clutch (calculated), same season
  expect_equal(subset(ZER_data, BroodID == "1998-9,1")$ClutchType_calculated, "second")
  expect_equal(subset(ZER_data, BroodID == "1998-9,1")$FemaleID, "HC92520")
  expect_equal(subset(ZER_data, BroodID == "1998-9,1")$LayDate_observed, as.Date("1998-05-27"))
  expect_equal(subset(ZER_data, BroodID == "1998-9,1")$ClutchSize_observed, 3L)

  # Test 3: Failed brood - 0 fledglings is a valid observed value; the protocol
  # allows 0-99 for NumberFledged_observed/_min. Only _max must be >= 1, so
  # that one is NA for a failed brood.
  expect_equal(subset(ZER_data, BroodID == "1998-05")$ClutchSize_observed, 4L)
  expect_equal(subset(ZER_data, BroodID == "1998-05")$BroodSize_observed, 3L)
  expect_equal(subset(ZER_data, BroodID == "1998-05")$NumberFledged_observed, 0L)
  expect_equal(subset(ZER_data, BroodID == "1998-05")$NumberFledged_min, 0L)
  expect_true(is.na(subset(ZER_data, BroodID == "1998-05")$NumberFledged_max))

  # Test 4: A brood at the second site (Kowale)
  expect_equal(subset(ZER_data, BroodID == "1998-13-1k")$PopID, "KOW")
  expect_equal(subset(ZER_data, BroodID == "1998-13-1k")$LayDate_observed, as.Date("1998-05-04"))
  expect_equal(subset(ZER_data, BroodID == "1998-13-1k")$ClutchSize_observed, 5L)

  # Test 5: Brood only in the nest workbook (row 2, nr 2): no parents, failed
  # (fledgling count empty, failure recorded) so 0 fledged, no location
  expect_equal(subset(ZER_data, BroodID == "N2")$PopID, "ZER")
  expect_equal(subset(ZER_data, BroodID == "N2")$BreedingSeason, 1997L)
  expect_equal(subset(ZER_data, BroodID == "N2")$FemaleID, NA_character_)
  expect_equal(subset(ZER_data, BroodID == "N2")$LayDate_observed, as.Date("1997-04-08"))
  expect_equal(subset(ZER_data, BroodID == "N2")$ClutchSize_observed, 4L)
  expect_equal(subset(ZER_data, BroodID == "N2")$BroodSize_observed, 4L)
  expect_equal(subset(ZER_data, BroodID == "N2")$NumberFledged_observed, 0L)
  expect_equal(subset(ZER_data, BroodID == "N2")$LocationID, NA_character_)

  # Test 6: Brood only in the nest workbook (row 58, nr 59) with both parents
  expect_equal(subset(ZER_data, BroodID == "N59")$FemaleID, "HC92516")
  expect_equal(subset(ZER_data, BroodID == "N59")$MaleID, "HC92557")
  expect_equal(subset(ZER_data, BroodID == "N59")$LayDate_observed, as.Date("1998-04-26"))
  expect_equal(subset(ZER_data, BroodID == "N59")$NumberFledged_observed, 3L)

  # A written fledgling value is not a blank count, even with a failure date.
  expect_equal(subset(ZER_data, BroodID == "N1840")$NumberFledged_observed, NA_integer_)

  # Test 7: Nest records that are not added as new broods
  # Row 67 (nr 68) is brood 1998-05 of the brood sheet (same date and male)
  expect_equal(nrow(subset(ZER_data, BroodID == "1998-05")), 1L)
  expect_false("N68" %in% ZER_data$BroodID)
  # Row 84 (nr 85) is 3 days from 1998-9,1 of the same pair: held back for the owner
  expect_false("N85" %in% ZER_data$BroodID)
  # Row 2513 (nr 2539) has year 2014 but a first egg in 2023: held back
  expect_false("N2539" %in% ZER_data$BroodID)
  # Row 4142 (nr 4202) was abandoned before laying ("porzuca")
  expect_false("N4202" %in% ZER_data$BroodID)
  expect_false(anyDuplicated(pipeline_output$Brood_data$BroodID) > 0)

  # The source's bulk-entered 2018 fledge year is invalid for pre-2018 broods.
  brood_raw <- readxl::read_excel(
    file.path(data_path, "ZER_ZeromskiPark_Poland", "ZER_PrimaryData_capt.xlsx"),
    sheet = "Brood Blackbird"
  )
  suspect_ids <- brood_raw$broodID[
    !is.na(brood_raw$broodID) &
      brood_raw$LayYear < 2018 &
      brood_raw$FledgeYear == 2018
  ]
  expect_gt(length(suspect_ids), 0)
  expect_true(all(is.na(
    pipeline_output$Brood_data$FledgeDate_observed[
      pipeline_output$Brood_data$BroodID %in% suspect_ids
    ]
  )))
})

test_that("Individual data returns an expected outcome...", {
  ZER_data <- dplyr::filter(pipeline_output$Individual_data, PopID %in% c("ZER", "KOW"))

  # Test 1: Adult female (parent of brood 1998-10), first caught earlier in 1996
  expect_equal(subset(ZER_data, IndvID == "HC92428")$Species, "TURMER")
  expect_equal(subset(ZER_data, IndvID == "HC92428")$PopID, "ZER")
  expect_equal(subset(ZER_data, IndvID == "HC92428")$Sex_calculated, "F")
  expect_equal(subset(ZER_data, IndvID == "HC92428")$RingSeason, 1996L)
  expect_equal(subset(ZER_data, IndvID == "HC92428")$RingAge, "adult")
  expect_equal(subset(ZER_data, IndvID == "HC92428")$BroodIDLaid, NA_character_)

  # Test 2: Ringed as a chick, recruited as a breeding adult (male)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$Species, "TURMER")
  expect_equal(subset(ZER_data, IndvID == "HE83515")$Sex_calculated, "M")
  expect_equal(subset(ZER_data, IndvID == "HE83515")$RingSeason, 2012L)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$RingAge, "chick")
  # BroodIDFledged is assumed equal to BroodIDLaid (blackbirds don't move before fledging)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$BroodIDLaid, "2012-40")
  expect_equal(subset(ZER_data, IndvID == "HE83515")$BroodIDFledged, "2012-40")
})

test_that("Capture data returns an expected outcome...", {
  ZER_data <- dplyr::filter(pipeline_output$Capture_data, CapturePopID %in% c("ZER", "KOW"))

  # No mortality info is recorded, so every capture is alive on capture and release
  expect_true(all(ZER_data$CaptureAlive))
  expect_true(all(ZER_data$ReleaseAlive))

  # Test 1: Chick recruit - ringed as chick in 2012, recaptured as adult in 2013
  expect_equal(nrow(subset(ZER_data, IndvID == "HE83515")), 2)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$CaptureDate[1], as.Date("2012-07-21"))
  expect_equal(subset(ZER_data, IndvID == "HE83515")$CaptureDate[2], as.Date("2013-11-23"))
  # First capture is a chick (age observed 1) with a recorded chick age
  expect_equal(subset(ZER_data, IndvID == "HE83515")$Age_observed[1], 1L)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$ChickAge[1], 5L)
  # Age calculated: 1 (chick) then 5 (at least one year old)
  expect_equal(subset(ZER_data, IndvID == "HE83515")$Age_calculated, c(1L, 5L))

  # Test 2: Adult female, single capture; age not observed but calculated as adult (4)
  expect_equal(nrow(subset(ZER_data, IndvID == "HC92428")), 1)
  expect_equal(subset(ZER_data, IndvID == "HC92428")$Sex_observed, "F")
  expect_equal(subset(ZER_data, IndvID == "HC92428")$CaptureDate, as.Date("1996-05-21"))
  expect_equal(subset(ZER_data, IndvID == "HC92428")$Age_observed, NA_integer_)
  expect_equal(subset(ZER_data, IndvID == "HC92428")$Age_calculated, 4L)
})

test_that("Location_data returns an expected outcome...", {
  ZER_data <- dplyr::filter(pipeline_output$Location_data, PopID %in% c("ZER", "KOW"))

  # All captures assumed to be by mist net
  expect_true(all(ZER_data$LocationType == "MN"))

  # Test 1: A ZER nest location, carrying the ZER site-level coordinates
  expect_equal(subset(ZER_data, LocationID == "1998-4")$PopID, "ZER")
  expect_equal(subset(ZER_data, LocationID == "1998-4")$LocationType, "MN")
  expect_equal(subset(ZER_data, LocationID == "1998-4")$Latitude, 53.260)
  expect_equal(subset(ZER_data, LocationID == "1998-4")$Longitude, 14.3342)

  # Test 2: A KOW nest location, carrying the KOW site-level coordinates
  expect_equal(subset(ZER_data, LocationID == "1998-7")$PopID, "KOW")
  expect_equal(subset(ZER_data, LocationID == "1998-7")$Latitude, 53.273)
  expect_equal(subset(ZER_data, LocationID == "1998-7")$Longitude, 14.3250)

  # Test 3: StartSeason/EndSeason are derived from the seasons in which each
  # location is referenced. They must not be entirely NA: quality_check()
  # substitutes min(StartSeason, na.rm = TRUE) for missing values, which is
  # Inf for an all-NA column, and tidyr::uncount() then rejects the weight.
  expect_true(any(!is.na(ZER_data$StartSeason)))
  expect_true(is.integer(ZER_data$StartSeason))
  expect_true(is.integer(ZER_data$EndSeason))
  expect_true(all(ZER_data$EndSeason >= ZER_data$StartSeason, na.rm = TRUE))
  expect_equal(subset(ZER_data, LocationID == "1998-4")$StartSeason, 1998L)
  expect_equal(subset(ZER_data, LocationID == "1998-4")$EndSeason, 1998L)
})

test_that("site codes with Polish diacritics are normalised...", {
  # The source spells the Zeromski Park site "ZER", "Zer" and "Żer". All three
  # must map to PopID "ZER"; none of the rows may be dropped. Transliteration
  # is done with chartr() rather than iconv(to = "ASCII//TRANSLIT"), which is
  # locale- and platform-dependent.
  capture_raw <- suppressWarnings(readxl::read_excel(
    file.path(data_path, "ZER_ZeromskiPark_Poland", "ZER_PrimaryData_capt.xlsx"),
    sheet = "Capture Blackbird"
  ))
  expect_true(any(grepl("\u017b", capture_raw$siteID)))
  expect_equal(nrow(pipeline_output$Capture_data), nrow(capture_raw))
  expect_setequal(unique(pipeline_output$Capture_data$CapturePopID), c("ZER", "KOW"))
})

test_that("pop argument restricts output to a single site...", {
  # Requesting only ZER should drop all KOW records
  zer_only <- suppressWarnings(
    format_ZER(db = paste0(data_path, "/ZER_ZeromskiPark_Poland"), pop = "ZER")
  )
  expect_equal(unique(zer_only$Brood_data$PopID), "ZER")
  expect_equal(unique(zer_only$Capture_data$CapturePopID), "ZER")
  expect_false("KOW" %in% zer_only$Location_data$PopID)
})

### Test protocol compliance
test_protocol_compliance(pipeline_output)
