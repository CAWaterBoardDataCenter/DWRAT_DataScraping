# This script contains functions related to forecasting the current water year

# (These outputs are incorporated into DAT files for modeling with PRMS and/or SRP)

# The primary function of this script is `predict_current_WY`


#### Setup ####


# Import shared functions 
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")


#### Functions ####

predict_current_WY <- function (mergedDAT, startDate, endDate, model,
                                modelCols, dirPath, pathMainDAT) {
  
  # Based on 'endDate', apply different methods to select predictions 
  # to append to 'mergedDAT'
  
  
  # Before doing anything else, check if 'endDate' is equal to the 
  # end of the current water year
  # (No predictions are required in this edge case)
  if (endDate == getModeledWY(endDate)[2]) {
    
    # The final DAT file will be an unchanged copy of 'mergedDAT'
    finalDAT <- mergedDAT
    
    
    # But still update the metadata file after that
    update_metadata_DAT(dirPath, datStartDate = min(finalDAT$DATE),
                        modelEndDate = endDate, 
                        "Not Required", pathMainDAT,
                        model = model)
    
  } else {
    
    # Otherwise, a prediction method is required
    
    # One of two methods will be used:
    
    # (*) SPI-based prediction
    # (*) "Most Similar WY" prediction
    
    # In both cases, historic precipitation data is required for
    # the PRMS model domain
    
    # Get the path to that file
    pastPrecipPath <- model |> 
      get_model_domain_precip_filepath("HISTORIC")
    
    
    # Read in the file and validate it
    pastPrecip <- pastPrecipPath |>
      get_file()
    
    pastPrecip |>
      validateHistoricPrecipFile(pastPrecipPath,
                                 getModeledWY(endDate)[1])
    
    
    # For October - February, use the SPI prediction method
    if (month(endDate) < 3 || month(endDate) > 9) {
      
      # Use 'pastPrecip' to calculate the Standard Precipitation Index
      # Then, choose months with the driest conditions and use them 
      # as predictions for the remaining months of the current water year
      finalDAT <- predict_SPI(mergedDAT, pastPrecip, 
                              startDate, endDate, 
                              model, modelCols, dirPath, pathMainDAT,
                              pastPrecipPath)
      
      # (The metadata file will be updated in this function's procedure too)
      
      # If 'endDate' is within March - September, the most similar WY will be used
    } else {
      
      
      # In a separate function, the most similar water year will be identified
      # using a linear regression model and data downloaded from PRISM in a 
      # previous script
      finalDAT <- predict_similar_wy(mergedDAT, pastPrecip,
                                     endDate, model, dirPath, pathMainDAT,
                                     pastPrecipPath)
      
      # The metadata will be updated in that function too 
      
    }
    
    
    # For both the SPI and Similar Water Year methods, archive 'pastPrecipPath'
    copy_file_to_archive(pastPrecipPath, dirPath, model)
    
  }
  
  
  # Make sure the "Runoff" columns all contain "1" for every row
  # (The meteorological dataset does not have these columns, and that causes
  #  "NA" entries to appear)
  if (model %in% c("PRMS", "RRIHM")) {
    
    finalDAT <- finalDAT |>
      mutate(across(starts_with("RUNOFF"), ~replace_na(., 1)))
    
  } else if (model %in% c("SRP", "SRPHM")) {
    
    # Do nothing
    
  } else {
    
    paste0("No action specified for model \"", model, "\"") |>
      stop_script()
    
  }
  
  
  # Perform a few checks on 'finalDAT'
  validateInputDAT(finalDAT, sourcePath = NA_character_, model, modelCols,
                   startDate, endDate, datType = "Final")
  
  
  # Then, return 'finalDAT'
  return(finalDAT)
  
}



predict_SPI <- function (mergedDAT, pastPrecip, startDate, endDate, model, modelCols, 
                         dirPath, pathMainDAT, pastPrecipPath) {
  
  # Use the 12-month Standard Precipitation Index (SPI) to predict precipitation
  # and temperature for the rest of the water year
  
  # At this point in time, insufficient precipitation data is available
  
  # The "worst case scenario" from past months will be used to fill in the 
  # missing data gaps
  
  
  # Get the current water year bounds
  wyBounds <- getModeledWY(endDate)
  
  
  # Restrict 'pastPrecip' to the bounds of 'mergedDAT' 
  # and identify the months with the lowest SPI (for each month)
  monthDF <- calc_SPI(mergedDAT, wyBounds, pastPrecip)
  
  # 'monthDF' will contain entries for twelve months and is comprised of 
  # the worst January on record, the worst February on record, etc. 
  
  # Reminder: 'pastPrecip' contains PRISM precipitation values that are averaged 
  #           over the entire watershed domain (i.e., one average value for the 
  #           entire watershed for each day)
  
  
  spiDAT <- generate_SPI_DAT(mergedDAT, monthDF, wyBounds,
                             model, modelCols, startDate, endDate)
  
  
  # Filter 'spiDAT' to dates after the last date in 'mergedDAT'
  # Then, append it to 'mergedDAT'
  finalDAT <- mergedDAT |>
    bind_rows(spiDAT |> filter(DATE > max(mergedDAT$DATE)))
  
  
  # Finally, add metadata about this procedure
  update_metadata_DAT(dirPath, datStartDate = min(finalDAT$DATE), 
                      modelEndDate = wyBounds[2],
                      predictionMethod = "SPI", 
                      pathMainDAT = pathMainDAT, 
                      pathPastPrecip = pastPrecipPath,
                      spiMonths = make_year_month_col(monthDF$YEAR, monthDF$MONTH) |> 
                        paste0(collapse = spi_separator()),
                      model = model)
  
  
  # Return 'finalDAT' afterwards
  return(finalDAT)
  
}



calc_SPI <- function (mergedDAT, wyBounds, pastPrecip) {
  
  # Calculate the Standard Precipitation Index (SPI) and identify the 
  # worst months on record in 'pastPrecip'
  
  # This function will return a modified version of 'pastPrecip' that contains
  # only the months with the lowest SPI values for each month
  
  
  # Data Validation
  validate_parameter(mergedDAT, class = "data.frame", 
                     col.names = c("DATE", "YEAR", "MONTH"), 
                     col.types = c("date", "numeric", "numeric"))
  
  
  # The next step is to summarize 'pastPrecip' on a monthly timescale
  # Before doing that, certain filters must be applied
  
  # First, ignore records from the current water year onwards
  pastPrecip <- pastPrecip |>
    filter(Date < wyBounds[1])
  
  
  # Filter 'pastPrecip' to contain year-month pairs that appear in 'mergedDAT'
  # Add a "YEAR" and "MONTH" column to 'pastPrecip' to create "YEAR_MONTH"
  # Compare that column to strings that combine "YEAR" and "MONTH" in 'mergedDAT'
  pastPrecip <- pastPrecip |>
    mutate(YEAR = year(Date), MONTH = month(Date)) |>
    mutate(YEAR_MONTH = make_year_month_col(YEAR, MONTH)) |>
    filter(YEAR_MONTH %in% make_year_month_col(mergedDAT$YEAR, mergedDAT$MONTH)) |>
    filter(YEAR_MONTH %notin% get_incomplete_year_months(mergedDAT$DATE))
  
  
  # After that, summarize 'pastPrecip' into a monthly dataset
  monthDF <- pastPrecip |>
    group_by(YEAR, MONTH, YEAR_MONTH) |>
    summarize(PRECIP = sum(`ppt (mm)`), .groups = "drop") |>
    arrange(YEAR, MONTH)
  
  
  # For the SPI calculation to work properly, every year must have a complete
  # set of data (one value per month)
  # If any year in the dataset is missing a month's data, a dummy entry will 
  # be appended to it (and removed later)
  
  # First get a vector of all expected year-month pairs 
  
  # Start with the years that are present in 'monthDF'
  # There should be one entry per month for each year
  expectedPairs <- monthDF$YEAR |> 
    unique() |> sort() |> 
    expand.grid(1:12) |>
    mutate(YEAR_MONTH = make_year_month_col(Var1, Var2)) |>
    pull(YEAR_MONTH)
  
  # In the above code, every unique year that appears in 'monthDF' is extracted
  #
  # Then, `expand.grid` creates a data frame of combinations between each of 
  # those years and the numbers 1 through 12 (corresponding to each month)
  #
  # Thus, the data frame has one row for each month in each of the years in 'monthDF'
  # (The years are stored in a column called "Var1", while the months are in "Var2")
  #
  # Those two columns are then combined into a "YEAR_MONTH" column using the 
  # function `make_year_month_col`
  #
  # Finally, with `pull`, the "YEAR_MONTH" column is extracted from the data frame
  # as a vector (and that is the final result assigned to 'expectedPairs')
  
  
  # Find which pairs are not present in 'monthDF'
  missingEntries <- expectedPairs[which(expectedPairs %notin% monthDF$YEAR_MONTH)]
  
  
  # Add dummy entries for every missing year-month pair in 'missingEntries'
  # (This data will round out 'monthDF' into 12 months of data per year)
  dummyDF <- tibble(YEAR_MONTH = missingEntries,
                    PRECIP = 0) |>
    mutate(YEAR = str_extract(YEAR_MONTH, "^[0-9]{4}") |> as.numeric(),
           MONTH = str_extract(YEAR_MONTH, "[0-9]{1,2}$") |> as.numeric())
  
  # These regular expressions consider "YEAR_MONTH" and use either the first 
  # portion of the string (for "YEAR") or the last portion (for "MONTH")
  #
  # For "YEAR", the expectation is that the string begins with four digits
  # For "MONTH", there should be one or two digits at the end
  #
  # This check works regardless of what type of separator is used in "YEAR_MONTH"
  # (like a hyphen "-" or forward slash "/")
  
  
  # Append these dummy rows to 'monthDF'
  # (and make sure the sorting is chronological)
  monthDF <- monthDF |>
    bind_rows(dummyDF) |>
    arrange(YEAR, MONTH)
  
  
  # As a final check, make sure that 'monthDF' is complete and 
  # the total number of rows in this variable is divisible by 12
  error_if(nrow(monthDF) %% 12 != 0 ||
             any(expectedPairs %notin% monthDF$YEAR_MONTH) ||
             anyNA(monthDF),
           paste0("SPI Prep Step Failed\n\n",
                  "The table of historic watershed-averaged precipitation values ",
                  "must have twelve months of data for every year that is ",
                  "present in the dataset. However, the adjustment procedure ",
                  "appears to have failed.\n\n",
                  "The dataset should have twelve entries per year, with one ",
                  "corresponding to each month. However, this was not the case. ",
                  "Please investigate."))
  
  
  # Calculate the twelve-month scale SPI for this dataset
  spiRes <- spi(monthDF$PRECIP, scale = 12, verbose = TRUE)
  
  
  # Add 'spiRes' to a new column in 'monthDF'
  monthDF <- monthDF |>
    mutate(SPI = spiRes[["fitted"]])
  
  
  # For the next step, exclude certain entries from 'monthDF': 
  #  (*) Year-month pairs with a "NA" value for "SPI"
  #  (*) Year-month pairs present in 'dummyDF'
  #  (*) Year-month pairs that are not present in 'mergedDF'
  
  # Define a "YEAR-MONTH" column to help with these edits
  monthDF <- monthDF |>
    filter(!is.na(SPI)) |>
    mutate(YEAR_MONTH = make_year_month_col(YEAR, MONTH)) |>
    filter(YEAR_MONTH %notin% dummyDF$YEAR_MONTH) |>
    filter(YEAR_MONTH %in% make_year_month_col(mergedDAT$YEAR, mergedDAT$MONTH))
  
  
  # For each month, identify the years with the lowest "SPI" value
  monthDF <- monthDF |>
    group_by(MONTH) |>
    filter(SPI == min(SPI)) |>
    filter(YEAR == max(YEAR)) |>
    arrange(MONTH) |>
    ungroup()
  
  # The filter for max "YEAR" is just in case there is a tie for  
  # any of the months
  # The more recent year will be chosen among the options 
  
  
  # Return 'monthDF'
  return(monthDF)
  
}



generate_SPI_DAT <- function (mergedDAT, monthDF, wyBounds,
                              model, modelCols, startDate, endDate, 
                              validate.result = TRUE) {
  
  # Given the selected year-month pairs in 'monthDF', construct a forecast 
  # for the water year identified by 'wyBounds'
  
  # Past data in 'mergedDAT' will be used to construct this SPI-based dataset
  
  # The final result of this function will be a tibble resembling the formatting
  # of 'mergedDAT'
  
  # Historic data (as identified by 'monthDF') will be used, but the date values 
  # will be adjusted to match the water year being forecasted
  
  
  # Start with data validation
  validate_parameter(mergedDAT, class = "data.frame", 
                     col.names = c("DATE", "YEAR", "MONTH", "DAY"), 
                     col.types = c("date", "numeric", "numeric", "numeric"))
  
  
  # Extract entries from 'mergedDAT' for this SPI dataset
  # Get the relevant entries with matching "YEAR-MONTH" pairs in 'monthDF'
  # Then, alter "YEAR" to match the current water year
  spiDAT <- mergedDAT |>
    mutate(YEAR_MONTH = make_year_month_col(YEAR, MONTH)) |>
    filter(YEAR_MONTH %in% monthDF$YEAR_MONTH) |>
    select(-YEAR_MONTH) |>
    mutate(YEAR = if_else(MONTH < 10, year(wyBounds[2]), year(wyBounds[1])))
  
  
  # One important check is for leap years
  # 'spiDAT' may need to be modified to account for that
  spiDAT <- spiDAT |>
    adjust_for_leap_day(wyBounds[2])
  
  # This function also sorts the data frame and updates the "DATE" column
  # using "YEAR", "MONTH", and "DAY"
  
  
  # Validate the DAT file before continuing (if 'validate.result' is TRUE)
  if (validate.result == TRUE) {
    
    spiDAT <- validateInputDAT(spiDAT, NA_character_, model, modelCols, 
                               startDate, endDate, datType = "SPI")
    
  }
  
  
  # Return 'spiDAT'
  return(spiDAT)
  
}



spi_separator <- function () {
  
  # This is the string that separate year-month pairs in the SPI metadata string
  
  return("; ")
  
}



adjust_for_leap_day <- function (datDF, wyEnd) {
  
  # When using historic data in forecasting, one important check is for leap years
  
  # February 29th may or may not be present in the historic dataset
  # Similarly, in the water year being forecasted, it may or may not be required too
  
  # Given a DAT data frame and the end date of the forecasted water year,
  # determine whether an entry should be added or removed for the February leap day
  
  
  # Data Validation
  validate_parameter(datDF, class = "data.frame",
                     col.names = c("DATE", "YEAR", "MONTH", "DAY"),
                     col.types = c("date", "numeric", "numeric", "numeric"))
  
  validate_parameter(wyEnd, class = "Date")
  
  
  # If February 29th does not exist in the current water year, 
  # ensure that it is not present in 'datDF'
  if (paste0(year(wyEnd), "-02-29") |>
      as.Date(format = "%Y-%m-%d") |> is.na()) {
    
    # Take the year from the water year's end date and try to convert February 29th
    # into a Date object for this year
    # If this is not a valid leap year, the attempt with `as.Date` will result in NA
    
    # In that case, remove any entries for February 29th from 'datDF'
    datDF <- datDF |>
      filter_out(MONTH == 2 & DAY == 29)
    
    # However, if February 29th is present in the modeled water year,
    # double-check that an entry is present for that date
  } else {
    
    # If no row is present for the leap day, duplicate the row for February 28th
    # and use it for February 29th as well
    if (nrow(datDF |> filter(MONTH == 2 & DAY == 29)) == 0) {
      
      # Bind the altered entry for February 28th to 'datDF'
      datDF <- datDF |>
        bind_rows(datDF[datDF$MONTH == 2 & datDF$DAY == 28, ] |>
                    mutate(DAY = 29))
      
      # The row for February 28th is duplicated, with "DAY" updated to 29
      
    }
    
  }
  
  
  # Either way, end the procedure by sorting 'datDF' and making sure that 
  # the "DATE" column is accurate
  return(datDF |>
           arrange(YEAR, MONTH, DAY) |>
           mutate(DATE = paste0(YEAR, "-", MONTH, "-", DAY) |>
                    as.Date(format = "%Y-%m-%d")))
  
}



get_incomplete_year_months <- function (dateVec) {
  
  # Given a vector of dates, construct a vector of year-month pairs
  # that have an incomplete set of data in 'dateVec'
  
  
  # Data Validation
  validate_parameter(dateVec, class = "Date")
  
  
  # First, construct a vector of expected dates
  
  # These are the required dates for a "complete" dataset, 
  # where every month in the dataset has a complete set of entries
  expectedDates <- seq(from = floor_date(min(dateVec), unit = "months"),
                       to = ceiling_date(max(dateVec), unit = "months") - days(1),
                       by = "days")
  
  # This vector should cover from the earliest date's floor to the latest
  # date's ceiling (minus one day)
  
  # `floor_date` (with units of "months") get the first day of the month
  #
  # `min` applied to 'dateVec' gives the earliest date in the dataset
  #
  # Combined together, the "from" parameter is the first day of the earliest 
  # month in 'dateVec'
  
  # `ceiling_date` (with units of "months") instead gives the first day of 
  # the subsequent month
  #
  # `max` applied to 'dateVec' gives the latest date in the dataset
  #
  # Together, they provide the first day of the month that follows the latest
  # date in 'dateVec'
  #
  # To get the last day of the month for the latest date in 'dateVec', 
  # we have to subtract one day from that result
  #
  # Thus, the "to" parameter in `seq` uses `ceiling_date`, `max`, and `days`
  
  # Example:
  
  # The floor month for "2026-12-10" is "2026-12-01"
  # (This is true for every day in December 2026)
  
  # The ceiling month for "2026-12-10" is "2027-01-01"
  # (This is true for every day in December 2026)
  # (Subtract one day from "2027-01-01", and you get "2026-12-31")
  
  # If the December 2026 portion of our hypothetical dataset is complete,
  # it should have a value for every day from 2026-12-01 to 2026-12-31
  
  
  # Check which dates in 'expectedDates' are NOT present in 'dateVec'
  missingDates <- expectedDates[expectedDates %notin% dateVec]
  
  
  # Get strings representing the year-month pairs of these missing dates
  # (Any year-month pair in this vector is incomplete)
  if (length(missingDates) > 0) {
    
    incompletePairs <- make_year_month_col(date = missingDates)
    
  } else {
    
    # If 'dateVec' has no incomplete year-month pairs, 
    # 'missingDates' will be empty
    
    # In that case, make 'incompletePairs' an empty character vector
    # So just `character(0)`
    incompletePairs <- character(0)
    
  }
  
  
  # Return all unique values in 'incompletePairs'
  return(unique(incompletePairs))
  
}



update_metadata_DAT <- function (dirPath, datStartDate, modelEndDate, 
                                 predictionMethod, pathMainDAT, 
                                 pathPastPrecip = NA_character_, 
                                 pathCurrentPrecip = NA_character_,
                                 similarWY = NA_real_, 
                                 linModel = list(m = NA_real_, b = NA_real_),
                                 spiMonths = NA_character_,
                                 model = "PRMS") {
  
  # Update "metadata.csv" in the model run hydrology folder
  
  # Add information about the water year prediction method and the 
  # component DAT files
  
  newCols <- list(pathMainDAT,
                  predictionMethod,
                  pathPastPrecip,
                  pathCurrentPrecip,
                  spiMonths,
                  similarWY,
                  linModel$m,
                  linModel$b,
                  datStartDate,
                  modelEndDate) |>
    set_names(c(paste0(model, "_MAIN_DAT_FILE"),
                paste0(model, "_WY_PREDICTION_METHOD"),
                paste0(model, "_MODEL_DOMAIN_HISTORIC_PRECIP"),
                paste0(model, "_MODEL_DOMAIN_CURRENT_WY_PRECIP"),
                paste0(model, "_SPI_COMPONENTS"),
                paste0(model, "_MOST_SIMILAR_WY"),
                paste0(model, "_REGRESSION_MODEL_SLOPE"),
                paste0(model, "_REGRESSION_MODEL_INTERCEPT"),
                paste0(model, "_DAT_START_DATE"),
                paste0(model, "_MODEL_END_DATE")))
  
  
  # Update the metadata file using the values in 'newCols'
  updateMetadataCSV(dirPath, newCols)
  
  
  # Return nothing
  return(invisible(NULL))
  
}



predict_similar_wy <- function (mergedDAT, pastPrecip, endDate, model, 
                                dirPath, pathMainDAT, pathPastPrecip,
                                returnDAT = TRUE, saveOutput = TRUE) {
  
  # Use data downloaded from PRISM for the PRMS model bounds
  # in a linear regression model to identify which past water year 
  # is most similar to the current water year's conditions
  
  # That similar water year's data will be used for the remainder of the 
  # current water year
  
  # If 'returnDAT' is TRUE, this function returns a combination of 'mergedDAT'
  # and the similar water year's data (as a forecasting component)
  # Otherwise, only the similar water year is identified and returned
  
  # Similarly, if 'saveOutput' is TRUE, metadata and related files will be
  # generated; otherwise, no files will be saved 
  
  
  # There are three different models that can be applied
  # (The selection is based on 'endDate')
  #  (*) "October - February" will be used in March
  #  (*) "October - March" will be used in April
  #  (*) "October - April" will be used in May - September
  
  
  # The hard-coded model coefficients are stored in another function
  linModel <- import_linear_models(model)
  
  
  # The model to use depends on the current month in 'endDate'
  # Get the index of the previous month
  selectedMonth <- month(endDate) - 1
  
  
  if (selectedMonth == 2) {
    
    linModel <- linModel[["FEB"]]
    
  } else if (selectedMonth == 3) {
    
    linModel <- linModel[["MAR"]]
    
  } else {
    
    # For May through September, use the "October - April" model
    linModel <- linModel[["APR"]]
    
    
    # Make sure 'selectedMonth' is set to 4 as well (corresponding to April)
    selectedMonth <- 4
    
  }
  
  
  # PRISM data that was previously downloaded for the model is also required
  # Locate that file, confirm its existence, and validate the data
  prismPath <- get_model_domain_precip_filepath(model, "CURRENT", endDate) |>
    checkForPreviousOutput()
  
  
  # Read in and process PRISM data from across the watershed for the current WY 
  currentPrecip <- prismPath |>
    getPRISM() |>
    calc_model_domain_prism_precip(prismPath = prismPath)
  
  # Now, 'currentPrecip' will be a two-column data frame equivalent to 'pastPrecip'
  # (with "Date" and "ppt (mm)" columns, where the precipitation column is an 
  #  average across the PRISM grid cells in the model domain)
  
  
  # After that, adjust 'pastPrecip'
  # It should only contain data for dates present in 'mergedDAT'
  # (The analysis will fail if a year with no data in 'mergedDAT' is selected)
  pastPrecip <- pastPrecip |>
    filter(Date >= min(mergedDAT$DATE) & Date <= max(mergedDAT$DATE)) |>
    mutate(YEAR_MONTH = make_year_month_col(date = Date)) |>
    filter(YEAR_MONTH %notin% get_incomplete_year_months(mergedDAT$DATE))
  
  # (A "YEAR_MONTH" column is added to 'pastPrecip' too so that months in 
  #  'mergedDAT' that lack values for every day are not considered either)
  
  
  # Use 'pastPrecip' and 'currentPrecip' in conjunction with the linear model
  # Identify the most similar water year for the current water year
  similarWY <- calc_similar_wy(endDate, model, pastPrecip, currentPrecip, 
                               dirPath, selectedMonth, linModel, 
                               saveOutput = saveOutput)
  
  
  # If 'returnDAT' is FALSE, return 'similarWY'
  if (returnDAT == FALSE) {
    return(similarWY)
  }
  
  
  # Create a final DAT tibble after that using the similar water year
  finalDAT <- generate_similar_wy_DAT(mergedDAT, endDate, similarWY)
  
  
  # If 'saveOutput' is given as TRUE, record metadata and copy files
  if (saveOutput == TRUE) {
    
    # After that, update the metadata file
    update_metadata_DAT(dirPath, datStartDate = min(finalDAT$DATE), 
                        modelEndDate = getModeledWY(endDate)[2],
                        predictionMethod = "WY", pathMainDAT = pathMainDAT,
                        pathPastPrecip = pathPastPrecip, 
                        pathCurrentPrecip = prismPath,
                        similarWY = similarWY, linModel = linModel,
                        model = model)
    
    
    # The model domain precipitation files should be archived as well
    # ('pastPrecip' will already be archived by 'predict_current_wy')
    copy_file_to_archive(prismPath, dirPath, model)
    
  }
  
  
  # Return 'finalDAT'
  return(finalDAT)
  
}



import_linear_models <- function (model) {
  
  # This function contains the linear regression model coefficients for PRMS and SRP
  # These models were developed using the procedure described in "RRW_EX1_Similar_Water_Year_Models.R"
  
  # Depending on the specified model, the corresponding "October to February", 
  # "October to March", and "October to April" coefficients are returned 
  
  
  if (model %in% c("PRMS", "RRIHM")) {
    
    return(list("FEB" = list(m = 1.17609533458122, b = 179.674010163306),
                "MAR" = list(m = 1.10546021129827, b = 25.5273627224535),
                "APR" = list(m = 1.00852388216750, b = 47.0563971511456)))
    
  } else if (model %in% c("SRP", "SRPHM")) {
    
    return(list("FEB" = list(m = 1.18889417583887, b = 127.497807635486),
                "MAR" = list(m = 1.09263349165030, b = 28.1349370455440),
                "APR" = list(m = 1.01611885039427, b = 33.7042053778413)))
    
  } else {
    
    paste0("Unknown 'model' value (expected \"PRMS\", \"SRP\", or \"SRPHM\")\n\n",
           "Please revise the script!") |>
      errWrap() |>
      stop()
    
  }
  
}



calc_model_domain_prism_precip <- function (prismPath, prismDF = NULL) {
  
  # This function is intended to work with model domain PRISM data
  
  # For every PRISM grid cell in a model's domain, precipitation data (in mm)
  # should be obtained
  
  # The resultant file contains precipitation values for each date and for each
  # PRISM grid cell
  
  # This dataset will be aggregated across grid cells, and one average precipitation
  # value will be computed for each date
  
  # These average precipitation values will represent the average conditions 
  # for the entire model domain
  
  
  # This function performs the data aggregation and precipitation averaging
  # The final tibble will just have "Date" and "ppt (mm)" columns
  
  
  # Start with data validation
  validate_parameter(prismPath, type = "character", length = 1)
  validate_parameter(prismDF, class = "data.frame", null.okay = TRUE)
  
  
  # If 'prismDF' is NULL, first read it in 
  if (is.null(prismDF)) {
    
    prismDF <- prismPath |>
      getPRISM()
    
  }
  
  
  # Next, validate the PRISM data using `validateWebData`
  # Summarizing its values into a daily average precipitation will occur after that
  
  
  # 'prismDF' may not contain temperature columns
  # Therefore, add dummy rows before applying the validation function
  # (Since 'prismDF' will be wrapped up into daily average precipitation,
  #  the temperature columns are unimportant anyways)
  prismDF |>
    mutate(`tmin (degrees C)` = 0, `tmax (degrees C)` = 0) |>
    validateWebData(dataSource = "PRISM",
                    inputPath = prismPath,
                    stationVec = prismDF$Name |> unique(),
                    siPRISM = TRUE)
  
  
  # Group 'prismDF' by Date and average the precipitation values
  # of all stations in its dataset
  prismDF <- prismDF |>
    group_by(Date) |>
    summarize(`ppt (mm)` = mean(`ppt (mm)`), .groups = "drop")
  
  # This is now a two-column data frame with just "Date" and "ppt (mm)"
  
  
  # Perform one last check on 'prismDF' before returning it
  validate_parameter(prismDF, class = "data.frame",
                     col.names = c("Date", "ppt (mm)"),
                     col.types = c("Date", "numeric"))
  
  
  # Return 'prismDF'
  return(prismDF)
  
}



calc_similar_wy <- function (endDate, model, pastPrecip, currentPrecip, 
                              dirPath, endMonth, linModel, saveOutput = TRUE) {
  
  # In March 2026, SDA staff developed three calibrated and validated linear 
  # regression models that linked partial precipitation to total water year 
  # precipitation
  
  # These models cover "Oct - Feb", "Oct - Mar", and "Oct - Apr"
  
  # These models will now be applied here to find the most similar water year
  # for the current water year
  
  # Given the partial precipitation, the total precipitation for the water year
  # will be estimated
  
  # Then, this predicted total will be compared to the total precipitation
  # in previous water years
  
  # The "most similar water year" will have a total precipitation closest to 
  # the current water year's predicted total
  
  
  # First, make sure that 'endMonth' is a valid value
  # It should correspond to a month between February and April
  if (!(endMonth %in% 2:4)) {
    
    paste0("Script Error - Invalid 'endMonth'\n\n",
           "The \"Similar Water Year\" method uses data from October to ",
           "February/March/April to predict the total precipitation ",
           "for the current water year. As a result, the input ",
           "\"endMonth\" should have a value between 2 ",
           "and 4 (inclusive). However, \"", endMonth, "\" was provided ",
           "to `calc_similar_wy` instead. Please revise the script.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Get the current water year 
  currentWY <- getModeledWY(endDate)[2] |> year()
  
  
  # Adjust the formatting of 'pastPrecip'
  # Add water year and date columns
  # (Additional edits will occur later)
  pastPrecip <- pastPrecip |>
    mutate(YEAR = year(Date), MONTH = month(Date)) |>
    mutate(WY = if_else(MONTH < 10, YEAR, YEAR + 1)) |>
    filter(!is.na(`ppt (mm)`)) |>
    arrange(Date)
  
  
  # Calculate the partial precipitation for the current water year
  # It will be Oct - Feb/Mar/Apr
  partialPrecip <- currentPrecip |>
    mutate(YEAR = year(Date), MONTH = month(Date)) |>
    mutate(WY = if_else(MONTH < 10, YEAR, YEAR + 1)) |>
    filter(WY == currentWY) |>
    filter(MONTH > 9 | MONTH <= endMonth) |>
    select(`ppt (mm)`) |>
    sum()
  
  
  # Apply the linear regression model to get the predicted total this year
  predictedPrecip <- linModel$m * partialPrecip + linModel$b
  
  
  # Before finding the most similar water year in 'pastPrecip', some additional
  # adjustments are necessary first
  
  # Only keep water years in 'pastPrecip' that have a complete set of data
  # (Ignore the current water year too)
  
  # To determine which water years are missing data, two approaches will be used
  
  # First, a count of days for every water year will be established
  # Any year with less than 365 days of data is incomplete
  # These water years should be removed from 'pastPrecip'
  countDF <- pastPrecip |>
    group_by(WY) |>
    summarize(COUNT = n()) |>
    filter(COUNT < 365)
  
  
  # Water years with incomplete data will be removed from 'pastPrecip'
  # (At this step, the current water year will be excluded too)
  pastPrecip <- pastPrecip |>
    filter(!(WY %in% countDF$WY | WY == currentWY))
  
  
  # The second method to determine which water years are missing data will rely
  # on a separate tibble of expected dates
  # (This extra check is needed because some years should have 365 days 
  #  and others should have 366. It could be cleaner to just verify that water  
  #  years have 365 days by default and require 366 if YEAR %% 4 == 0, but 
  #  this method can also weed out instances where a date is missing and another 
  #  date is duplicated in the same water year--it is unlikely to happen though)
  dateDF <- tibble(DATE = seq(from = min(pastPrecip$Date), 
                              to = max(pastPrecip$Date), 
                              by = "days")) |>
    mutate(WY = if_else(month(DATE) < 10, year(DATE), year(DATE) + 1))
  
  
  # Figure out which dates are missing in 'outDF' from 'dateDF'
  missingDates <- which(!(dateDF$DATE %in% pastPrecip$Date))
  
  
  # If missing dates are found, remove their water years from 'pastPrecip'
  if (length(missingDates) > 0) {
    
    # Identify the water years that correspond to the missing dates
    incompleteWYs <- dateDF$WY[missingDates] |> unique()
    
    
    # Remove those water years from 'outDF'
    pastPrecip <- pastPrecip |>
      filter(!(WY %in% incompleteWYs))
    
  }
  
  
  # Now that all incomplete water years have been excluded, calculate
  # the partial precipitation and total water year precipitation for
  # every water year in 'outDF'
  precipDF <- pastPrecip |>
    group_by(WY) |>
    summarize(!! paste0("OCT_TO_", toupper(month.abb[endMonth]), 
                        "_PARTIAL_PRECIP") := 
                sum(`ppt (mm)`[MONTH > 9 | MONTH <= endMonth]),
              TOTAL_WY_PRECIP = sum(`ppt (mm)`), 
              .groups = "drop")
  
  
  # Using 'predictedPrecip', calculate the absolute difference between 
  # every value of "TOTAL_WY_PRECIP" and this predicted total
  precipDF <- precipDF |>
    mutate(ERROR = abs(TOTAL_WY_PRECIP - predictedPrecip))
  
  
  # Identify which water year has the smallest absolute difference
  # (If multiple water years have the same minimum error, the most recent water
  #  year will be chosen. Its data quality will be higher and more accurate.)
  similarWY <- precipDF$WY[which.min(precipDF$ERROR)] |> max()
  
  
  # Before returning 'similarWY', if 'saveOutput' is TRUE, 
  # record information on this analysis to a file
  if (saveOutput == TRUE) {
    
    # Append additional information to 'precipDF':
    #  (1): The current water year's information will be appended at the end
    #       (It has a partial precipitation value like the other columns, 
    #        but its total water year is a prediction, so that will be listed
    #        in a separate column)
    #  (2): Identify the years that have the minimum error
    #  (3): Identify the year labeled as "most similar"
    
    # After that, rearrange the columns in 'precipDF' and make sure it is sorted
    precipDF <- precipDF |>
      bind_rows(tibble(WY = currentWY,
                       !! paste0("OCT_TO_", toupper(month.abb[endMonth]), 
                                 "_PARTIAL_PRECIP") := partialPrecip,
                       PREDICTED_TOTAL_WY_PRECIP = predictedPrecip)) |>
      mutate(MINIMUM_ABS_DIFFERENCE_ERROR = !is.na(ERROR) &
               ERROR == min(ERROR, na.rm = TRUE),
             MOST_SIMILAR_WY = (WY == similarWY)) |>
      select(WY, paste0("OCT_TO_", toupper(month.abb[endMonth]), 
                        "_PARTIAL_PRECIP"), TOTAL_WY_PRECIP,
             PREDICTED_TOTAL_WY_PRECIP, ERROR, MINIMUM_ABS_DIFFERENCE_ERROR,
             MOST_SIMILAR_WY) |>
      arrange(WY)
    
    
    # Write 'precipDF' as a CSV file to 'dirPath' next
    precipDF |>
      writeOutput(paste0(dirPath, "/", model, "/Input/SimilarWY_Analysis.csv") |>
                    normalizePath(mustWork = FALSE))
    
  }
  
  
  # Finally, return 'similarWY'
  return(similarWY)
  
}



generate_similar_wy_DAT <- function (mergedDAT, endDate, similarWY) {
  
  # Copy the data in 'mergedDAT' from a previous water year and 
  # use it as predictions for the rest of the current water year
  
  
  # Get the current water year's bounds
  currentWY <- getModeledWY(endDate)
  
  
  # Extract data from 'mergedDAT' for the water year identified in 'similarWY'
  wyDAT <- mergedDAT |>
    filter(DATE >= paste0(similarWY - 1, "-10-01") &
             DATE <= paste0(similarWY, "-09-30"))
  
  
  # Adjust the "YEAR" and "DATE" columns to be for the current water year
  wyDAT <- wyDAT |>
    mutate(YEAR = if_else(MONTH < 10, 
                          year(currentWY[2]), year(currentWY[1]))) |>
    mutate(DATE = paste0(YEAR, "-", MONTH, "-", DAY) |> 
             as.Date(format = "%Y-%m-%d"))
  
  
  # Check 'wyDAT' and potentially adjust for leap years
  # (This function also sorts 'wyDAT' and updates its "DATE" column)
  wyDAT <- wyDAT |>
    adjust_for_leap_day(wyBounds[2])
  
  # The leap year procedure is kinda extraneous since the "Most Similar WY"
  # method is only used for data substitutions from March onwards 
  # (therefore, real February data from the current water year will already be present)
  
  # However, let's keep it in case upstream modifications to the procedure
  # change that restriction
  
  
  # Filter 'wyDAT' to after 'endDate'
  wyDAT <- wyDAT |>
    filter(DATE > endDate)
  
  
  # Append 'wyDAT' to 'mergedDAT' and return it
  return(mergedDAT |>
           bind_rows(wyDAT))
  
}
