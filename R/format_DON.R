#' Construct standard format for data from Donana, Spain
#'
#' A pipeline to produce the standard format v1.1 for the great tit nest box population in the Reserva Biologica de Donana, Spain.
#'
#' This section provides details on data management choices that are unique to
#' this data. For a general description of the standard format please see
#' \href{https://github.com/SPI-Birds/documentation/blob/master/standard_protocol/SPI_Birds_Protocol_v1.1.0.pdf}{here}.
#'
#' The primary data is one sheet with one row per nest, 2013-2017. There are no ringing or capture records,
#' so Capture_data and Individual_data are returned empty.
#'
#' \strong{Species}: Only great tits.
#'
#' \strong{LocationID}: Nest box code. Boxes with a "B" suffix (e.g. "E18B") always show up in the same year as the
#' box without the suffix, with a later lay date. We assume these are later broods in the same box and remove the "B"
#' from LocationID.
#'
#' \strong{BroodID}: BreedingSeason, LocationID and the number of the brood in that box and season,
#' in order of lay date, e.g. "2014_E14_1" and "2014_E14_2".
#'
#' \strong{LayDate_observed}: Recorded as March days (1 = 1 March), see Alvarez-Blanco et al. (2020)
#' \doi{10.1007/s10530-020-02297-3}. Some lay dates were estimated by the data owner by backdating from hatching.
#'
#' \strong{BroodSize_observed}: Number of chicks on day 10, so chicks that died before day 10 are not counted.
#' Set to 0 when the nest did not hatch.
#'
#' \strong{ClutchType_observed}: Not recorded.
#'
#' \strong{Not used}: Invasion of the nest tree by Argentine ants (INVADED) and predation (PREDATED) have no
#' place in the standard format.
#'
#' \strong{Latitude, Longitude}: No nest box coordinates, every box gets the coordinates of the population.
#'
#' \strong{HabitatType}: Boxes hang in cork oak and stone pine stands, so all boxes are set to "evergreen".
#'
#' @inheritParams pipeline_params
#'
#' @return Generates either 4 .csv files or 4 data frames in the standard format.
#' @export

format_DON <- function(db = choose_directory(),
                       path = ".",
                       species = NULL,
                       pop = NULL,
                       output_type = "R") {
    # Force choose_directory() if used
    force(db)

    # The version of the standard protocol on which this pipeline is based
    protocol_version <- "1.1.0"

    start_time <- Sys.time()

    message("Importing primary data...")

    #### Determine species and population codes for filtering
    if (is.null(species)) {
        species_filter <- NULL
    } else {
        species_filter <- species
    }

    if (is.null(pop)) {
        pop_filter <- NULL
    } else {
        pop_filter <- pop
    }

    ## Read in nest data
    ## TODO: Ask the data owner for the ringing and capture data (parents and chicks)
    nest_data <- readxl::read_xlsx(
        path = paste0(db, "/DON_PrimaryData.xlsx"),
        guess_max = 5000,
        col_types = "text"
    ) %>%
        janitor::clean_names(case = "upper_camel") %>%
        janitor::remove_empty(which = "rows") %>%
        ## Rename and process columns
        dplyr::transmute(
            PopID = "DON",
            BreedingSeason = as.integer(.data$Yea),
            Species = species_codes[species_codes$speciesEURINGCode == 14640, ]$Species,
            ## "B" boxes are later broods in the same box
            LocationID = stringr::str_remove(.data$Nestbox, "B$"),
            ## Lay dates are recorded as March days (1 = 1 March)
            LayDate_observed = as.Date(paste0(.data$BreedingSeason, "-03-01")) + as.integer(.data$Ld) - 1L,
            ClutchSize_observed = as.integer(.data$Cs),
            BroodSize_observed = dplyr::case_when(
                .data$Hatched == "0" ~ 0L,
                TRUE ~ as.integer(.data$BroodSizeD10)
            ),
            NumberFledged_observed = as.integer(.data$Fledglings)
        ) %>%
        dplyr::arrange(.data$PopID, .data$BreedingSeason, .data$LocationID, .data$LayDate_observed)

    #### BROOD DATA
    message("Compiling brood information...")
    Brood_data_temp <- create_brood_DON(nest_data)

    #### CAPTURE DATA
    # No capture data shared, so we return an empty table
    Capture_data_temp <- data_templates[["v1.1.0"]]$Capture_data[0, ]

    #### INDIVIDUAL DATA
    # No individual data shared, so we return an empty table
    Individual_data_temp <- data_templates[["v1.1.0"]]$Individual_data[0, ]

    #### LOCATION DATA
    message("Compiling location information...")
    Location_data_temp <- create_location_DON(nest_data)

    time <- difftime(Sys.time(), start_time, units = "sec")

    message(paste0("All tables generated in ", round(time, 2), " seconds"))

    #### PROCESSING FINAL DATA TO EXPORT

    ## Brood data
    Brood_data <- Brood_data_temp %>%
        ## Keep only necessary columns
        dplyr::select(dplyr::contains(names(data_templates[["v1.1.0"]]$Brood_data))) %>%
        ## Add missing columns
        dplyr::bind_cols(data_templates[["v1.1.0"]]$Brood_data[0, !(names(data_templates[["v1.1.0"]]$Brood_data) %in% names(.))] %>%
            tibble::add_row()) %>%
        ## Reorder columns
        dplyr::select(names(data_templates[["v1.1.0"]]$Brood_data)) %>%
        dplyr::ungroup() %>%
        ## Remove any NAs from critical columns
        dplyr::filter(dplyr::if_all(
            c("BroodID", "PopID", "BreedingSeason", "Species"), ~ !is.na(.)
        ))

    ## Capture data
    Capture_data <- Capture_data_temp

    ## Individual data
    Individual_data <- Individual_data_temp

    ## Location data
    Location_data <- Location_data_temp %>%
        ## Keep only template columns that exist
        dplyr::select(dplyr::any_of(names(data_templates[["v1.1.0"]]$Location_data))) %>%
        ## Add missing template columns
        {
            missing_cols <- setdiff(names(data_templates[["v1.1.0"]]$Location_data), names(.))
            dplyr::mutate(., !!!stats::setNames(rep(list(NA), length(missing_cols)), missing_cols))
        } %>%
        ## Reorder and keep only template columns
        dplyr::select(names(data_templates[["v1.1.0"]]$Location_data)) %>%
        dplyr::ungroup() %>%
        ## Remove any NAs from critical columns
        dplyr::filter(dplyr::if_all(
            c("LocationID", "LocationType", "PopID"), ~ !is.na(.)
        ))


    ## Filter to keep only desired Species if specified
    if (!is.null(species_filter)) {
        Brood_data <- Brood_data %>%
            dplyr::filter(.data$Species %in% species_filter & !(is.na(.data$Species)))
    }

    ## Filter to keep only desired Pops if specified
    if (!is.null(pop_filter)) {
        Brood_data <- Brood_data %>%
            dplyr::filter(.data$PopID %in% pop_filter & !(is.na(.data$PopID)))

        Location_data <- Location_data %>%
            dplyr::filter(.data$PopID %in% pop_filter & !(is.na(.data$PopID)))
    }

    #### EXPORT DATA

    if (output_type == "csv") {
        message("Saving .csv files...")

        utils::write.csv(x = Brood_data, file = paste0(path, "\\Brood_data_DON.csv"), row.names = F)

        utils::write.csv(x = Capture_data, file = paste0(path, "\\Capture_data_DON.csv"), row.names = F)

        utils::write.csv(x = Individual_data, file = paste0(path, "\\Individual_data_DON.csv"), row.names = F)

        utils::write.csv(x = Location_data, file = paste0(path, "\\Location_data_DON.csv"), row.names = F)

        utils::write.table(
            x = protocol_version, file = paste0(path, "\\protocol_version_DON.txt"),
            quote = FALSE, row.names = FALSE, col.names = FALSE
        )

        invisible(NULL)
    }

    if (output_type == "R") {
        message("Returning R objects...")

        return(list(
            Brood_data = Brood_data,
            Capture_data = Capture_data,
            Individual_data = Individual_data,
            Location_data = Location_data,
            protocol_version = protocol_version
        ))
    }
}

#### --------------------------------------------------------------------------~
#### FUNCTIONS
#### --------------------------------------------------------------------------~

#' Create brood data table in Donana, Spain.
#'
#' @param nest_data Data frame of nest data from Donana, Spain.
#'
#' @return A data frame.

create_brood_DON <- function(nest_data) {
    ## Create brood data from nest data
    Brood_data_temp <- nest_data %>%
        ## Create BroodID
        ## nest_data is sorted by lay date, so the first brood in a box gets _1
        dplyr::group_by(.data$BreedingSeason, .data$LocationID) %>%
        dplyr::mutate(BroodID = paste(.data$BreedingSeason, .data$LocationID, dplyr::row_number(), sep = "_")) %>%
        dplyr::ungroup() %>%
        ## Calculate clutch type
        ## No FemaleID, so calc_clutchtype() can only use the 30 day cutoff after the first lay date
        dplyr::mutate(FemaleID = NA_character_) %>%
        dplyr::arrange(.data$PopID, .data$BreedingSeason, .data$Species, .data$FemaleID, .data$LayDate_observed) %>%
        dplyr::mutate(ClutchType_calculated = calc_clutchtype(data = ., protocol_version = "1.1", na.rm = FALSE)) %>%
        ## Reorder columns
        dplyr::select(dplyr::any_of(names(data_templates[["v1.1.0"]]$Brood_data)), tidyselect::everything())

    return(Brood_data_temp)
}

#' Create location data table for Donana, Spain.
#'
#' @param nest_data Data frame of nest data from Donana, Spain.
#'
#' @return A data frame.

create_location_DON <- function(nest_data) {
    ## Build location data based on nest data
    ## TODO: Ask for nest box coordinates, the 2020 paper used them
    ## https://doi.org/10.1007/s10530-020-02297-3
    Location_data_temp <- nest_data %>%
        ## Summarize information for each nest box
        dplyr::group_by(.data$PopID, .data$LocationID) %>%
        dplyr::mutate(
            NestboxID = .data$LocationID,
            LocationType = "NB",
            StartSeason = min(.data$BreedingSeason, na.rm = TRUE),
            EndSeason = NA_integer_,
            # Coordinates of the population as a whole, same for every box
            Latitude = pop_codes[pop_codes$PopID == "DON", ]$Latitude,
            Longitude = pop_codes[pop_codes$PopID == "DON", ]$Longitude,
            HabitatType = "evergreen"
        ) %>%
        ## Keep distinct records
        dplyr::distinct(.data$PopID, .data$LocationID, .keep_all = TRUE) %>%
        dplyr::ungroup() %>%
        dplyr::select(dplyr::any_of(names(data_templates[["v1.1.0"]]$Location_data)), tidyselect::everything())

    return(Location_data_temp)
}
