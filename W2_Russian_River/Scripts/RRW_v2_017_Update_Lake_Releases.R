# This script sets up the Mendo_Lake_release and Sonoma_Lake_release DAT files 
# that are input into RRIHM's modflow component

# CDEC data was downloaded for these locations, and that streamflow data 
# will be integrated into the existing DAT files for these lakes

# Note: The CDEC dataset uses cfs, while RRIHM requires m^3/s


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("Shared_Scripts/!Shared_Functions_Importer.R")
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")
source("W2_Russian_River/Scripts/HLP_014_Generate_Metorological_Dataset.R")
source("W2_Russian_River/Scripts/HLP_015_Forecast_Water_Year.R")


#### Functions ####

mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'RRW_v2_017_Update_Lake_Releases.R'!\n")
  
  
  # Import a function from another RRIHM DAT-adjustment script
  functionStealer("W2_Russian_River/Scripts/RRW_v2_014_Update_Mark_West.R", 
                  "integrate_streamflow")
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  # Check for the directory that contains metadata and model input/output files
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Start by reading in the required files
  cat("\n[1/2]\tGathering files...\n")
  
  
  # Confirm that the "RRIHM" folder was copied to "Output"
  # Get the path to that folder
  rrPath <- validate_model_copy("RRIHM")
  
  
  # Locate the two lake release DAT files
  mendoPath <- paste0(rrPath, "/modflow/input/",
                      "Mendo_Lake_release.dat") |>
    checkForPreviousOutput()
  
  
  sonomaPath <- paste0(rrPath, "/modflow/input/",
                      "Sonoma_Lake_release.dat") |>
    checkForPreviousOutput()
  

  # Next, read in the two DAT files and validate them
  mendoDF <- mendoPath |>
    read_dat() |>
    validate_rrihm_dat(mendoPath, "Lake Mendocino Release")
  
  
  sonomaDF <- sonomaPath |>
    read_dat() |>
    validate_rrihm_dat(sonomaPath, "Lake Sonoma Release")
  
  
  cat("\tDone!\n\n")
  
  
  # Next, update both of the DAT files
  cat("[2/2]\tApplying update procedure to both lake release DAT files...\n")
  
  
  # Because the procedure is essentially the same for both files,
  # use another function to apply the same sequence of actions for each file
  
  
  cat("\t[1/2]\tLake Mendocino Release\n")
  
  mendoDF <- mendoDF |>
    update_lake_release_dat("COY", startDate, endDate, dirPath)
  
  cat("\t\tDone!\n\n")
  
  
  cat("\t[2/2]\tLake Sonoma Release\n")
  
  sonomaDF <- sonomaDF |> 
    update_lake_release_dat("WRS", startDate, endDate, dirPath)
  
  cat("\t\tDone!\n\n")
  
  
  # Save the updated 'mendoDF' and 'sonomaDF' variables to both the model folder
  # and the archive folder
  writeOutput(mendoDF, mendoPath, col_names = FALSE, writeFunction = "write_tsv")
  
  writeOutput(sonomaDF, sonomaPath, col_names = FALSE, writeFunction = "write_tsv")
  
  # The DAT files in the model folder have now been replaced with their modified versions
  
  # These same files will now be copied over to the model hydrology folder
  copy_file_to_archive(mendoPath, dirPath, "RRIHM")
  
  copy_file_to_archive(sonomaPath, dirPath, "RRIHM")
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  cat(col_green("\n'RRW_v2_017_Update_Lake_Releases.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



update_lake_release_dat <- function (datDF, cdecID, startDate, endDate, dirPath, 
                                     model = "RRIHM") {
  
  # Update 'datDF' to incorporate data from CDEC
  
  # The first step is to download outflow data for this lake from CDEC 
  # (its corresponding CDEC station is given by 'cdecID')
  
  # The range of data to download depends on 'startDate' and 'endDate'
  # as well as whether additional historic data is required for forecasting
  
  # The raw data must be validated and QC'd next
  # CDEC has data quality flags to apply and a missing value substitution procedure is required
  
  # Finally, the CDEC data can be reformatted and merged into 'datDF'
  
  
  # The first step is obtaining CDEC data
  cdecDF <- get_streamflow_from_cdec(cdecID, startDate, endDate, dirPath, model)
  
  
  # After that, process 'cdecDF' into a format that matches 'datDF'
  # Remove erroneous data and adjust the columns, potentially including forecasting data
  cdecProcessed <- cdecDF |>
    prep_cdec_data(cdecID, startDate, endDate, dirPath, model)
  
  
  # Save 'cdecProcessed' to the archive folder before moving to the next step
  cdecProcessed |>
    writeOutput(paste0(dirPath, "/", model, "/Input/CDEC_Processed_Streamflow_Data_",
                       cdecID, "_", startDate, "_", endDate, ".csv"))
  
  
  # Next, combine 'datDF' and 'cdecProcessed'
  # ('cdecProcessed' still has units of CFS, but it will be converted to m^3/s
  #  inside of this function)
  datDF <- datDF |>
    integrate_streamflow(cdecProcessed)
  
  
  # NOTE
  
  # Missing value substitution for CDEC data was suspended 
  # Thus, forecasting for the water year was moved to this point instead
  
  
  # Check if forecasting was done for precipitation data in the other RRIHM DAT files
  forecastDates <- get_precip_forecast_components(startDate, endDate, dirPath, model)
  
  # If yes, 'forecastDates' will contain Date values
  # Otherwise, it will be NA
  
  
  # If 'forecastDates' is not NA, apply forecasting for the streamflow data 
  # of this water year 
  if (!any(is.na(forecastDates))) {
    
    # Remove the DAT dataset's existing values for the remainder of the water year
    # Then, fill in those entries using `append_streamflow_forecasting`
    datDF <- datDF |>
      filter_out(DATE > endDate & DATE <= getModeledWY(endDate)[2]) |>
      append_streamflow_forecasting(startDate, endDate, dirPath, model,
                                    cdecID, forecastDates)
    
  }
  
  
  # After that, perform some final checks and edits
  
  
  # Every date in 'datDF' should appear once, and there should be no missing values
  datDF |> pull(DATE) |>
    validate_date_seq(name.str = paste0(cdecID, " streamflow DAT"))
  
  
  # After that, keep only three columns in 'datDF' ("Time", "Flow", and "Date")
  # The rest are unneeded
  datDF <- datDF |>
    select(Time, Flow, Date)
  
  
  # Return the result afterwards
  return(datDF)
  
}



get_streamflow_from_cdec <- function (cdecID, startDate, endDate, dirPath, model) {
  
  # Download outflow data (in CFS) from CDEC
  
  # 'cdecID' contains the station ID
  
  
  # However, an important step is determining how much CDEC data is required
  
  # This is mainly based on the precipitation data scraping dates 
  # ('startDate' and 'endDate')
  
  # On top of that, when precipitation for the rest of the water year was forecasted,
  # historic data was used in that process
  
  # Streamflow data from the same dates will be applied in the forecast for 'datDF'
  
  
  # Once that data is acquired, it will be saved directly into the archive folder
  # (given by 'dirPath')
  
  
  # Start by determining how much data should be acquired from CDEC
  # At minimum, it should match the range of data downloaded for precipitation
  # (i.e., from 'startDate' to 'endDate')
  # But, more historic data may be needed for forecasting  
  dlRange <- get_download_range(startDate, endDate, dirPath, model)
  
  # 'dlRange' will be a vector containing the chosen start date and end date
  # for scraping streamflow data
  
  
  # The next step is to download data from CDEC
  # Save the raw result directly into the archive folder
  cdecRawPath <- paste0(dirPath, "/", model, "/Input/CDEC_API_Streamflow_Data_",
                        cdecID, "_", dlRange[1], "_", dlRange[2], ".csv")
  
  
  # Download data from CDEC next
  # 'dlRange' contains the full range for which data is needed
  # Meanwhile, Sensor Number 23 corresponds to reservoir outflow (and should be in CFS)
  cdecDF <- request_cdec(cdecID, dlRange[1], dlRange[2], sensorNum = 23)
  
  
  # Save 'cdecDF' before proceeding
  cdecDF |>
    writeOutput(cdecRawPath)
  
  
  # Conclude by validating 'cdecDF'
  
  # Even though 'cdecDF' contains stream outflow data, the validation function for 
  # precipitation data from CDEC is still usable 
  cdecDF |> 
    validateWebData("CDEC", cdecRawPath, cdecDF[["STATION_ID"]])
  
  
  # Return 'cdecDF' afterwards
  return(cdecDF)
  
}



get_download_range <- function (startDate, endDate, dirPath, model) {
  
  # Given the start date and end date for scraping precipitation data, 
  # as well as the path to the hydrology archive folder, 
  # choose the data scraping bounds for streamflow data from CDEC
  
  # If forecasting was performed with the precipitation data, 
  # additional months of data outside of the range from 'startDate' to 'endDate' 
  # were used for precipitation
  
  # This function will consult the metadata file to see which dates are required
  
  # It will consider the precipitation forecasting fields as well as the 
  # start date in the precipitation DAT file 
  
  # This information will help set the bounds for requesting CDEC data
  
  # Since CDEC's server is fairly responsive and fast, 
  # requesting a large amount of data is not much of a concern
  
  
  # Get the key dates from the metadata file related to forecasting precipitation
  forecastDates <- get_precip_forecast_components(startDate, endDate, dirPath, model)
  
  # If no forecasting was necessary, 'forecastDates' should contain NA
  
  # If SPI forecasting was used, there should be twelve dates in this vector
  # (one year-month pair per month)
  
  # If Similar Water Year forecasting was used, there should be two dates
  # (the start and end dates of a single water year)
  
  
  # Next, check the metadata file for the "[MODEL]_DAT_START_DATE" field
  # This is the earliest date for which precipitation data is considered
  datStart <- paste0(model, "_DAT_START_DATE") |>
    get_column_from_metadata(dirPath = dirPath) |>
    pluck(1)
  
  # Side Note: `pluck` extracts the date from the data frame column and 
  #            creates a single vector
  #            `pull` could work here too
  #            `unlist` would not because it could cause the date to lose its 
  #            "Date" class and be converted into a number
  
  
  # For the download of CDEC data, get the maximum and minimum values among 
  # 'startDate', 'endDate', 'forecastDates', and 'datStart'
  
  # That will ensure that sufficient data is gathered to cover all of these components
  
  # The `range` function can help with that
  return(c(startDate, endDate, forecastDates, datStart) |>
           range(na.rm = TRUE))
  
  # The most likely result is that the range will cover 'datStart' to 'endDate'
  
  # However, the additional variables are still included to ensure that, if 
  # modifications to the DAT file ever occur in the future to reduce the amount
  # of data, the minimum required dates are still obtained
  
  # Since the models may be set to start running from a more recent date (to avoid
  # long runtimes), the DAT file length may one day be adjusted to only reflect
  # that range of data
  
  # Ignoring 'datStart' for a moment, this is how the other variables 
  # would contribute to selecting the download bounds: 
  
  # If no forecasting is needed, the CDEC download would only cover the same range
  # as the precipitation data in the DAT file ('startDate' to 'endDate')
  
  # If SPI forecasting is performed, the earliest date among the twelve options
  # would likely be the starting bound for the CDEC download
  # (and 'endDate' would likely remain the closing bound)
  
  # If Similar WY forecasting is used, the start of the similar water year would
  # likely be the initial bound (and 'endDate' would likely be the ending bound
  # here too)
  
}



get_precip_forecast_components <- function (startDate, endDate, dirPath, model) {
  
  # Use the model run's metadata file to gather information on the forecasting
  # performed for precipitation data 
  
  # This function will return either NA or a vector of dates that contain 
  # important values for the applied forecasting method
  
  
  ### Data Validation ###
  validate_parameter(startDate, class = "Date")
  validate_parameter(endDate, class = "Date")
  validate_parameter(dirPath, type = "character")
  validate_parameter(model, type = "character")
  
  
  # Start by reading in three important columns from the metadata CSV file:
  
  # (1) "RRIHM_WY_PREDICTION_METHOD" states what type of forecasting method was used
  #
  #     If it contains "SPI" or "WY", then forecasting was applied for the 
  #     precipitation data (and those selections will be reused here)
  #
  # (2) "RRIHM_SPI_COMPONENTS" has a semicolon-separated list of the year-month
  #     pairs that were used to construct an SPI-based forecast
  #
  #     If the prediction method was "SPI", this column must be consulted
  #
  # (3) "RRIHM_MOST_SIMILAR_WY" contains the water year that is most similar 
  #     to the current water year, and that year's dataset was used to assemble
  #     the remaining forecast
  #
  #     If the prediction method was "WY", this column must be consulted
  forecastColumns <- c("METHOD" = paste0(model, "_WY_PREDICTION_METHOD"),
                       "SPI" = paste0(model, "_SPI_COMPONENTS"),
                       "WY" = paste0(model, "_MOST_SIMILAR_WY"))
  
  
  # Extract the columns in 'forecastColumns' from the metadata
  forecastDF <- dirPath |>
    get_column_from_metadata(forecastColumns)
  
  # Note: 'forecastDF' will be a tibble with these extracted columns, but 
  #       the columns have been automatically renamed to match the vector names 
  #       used in 'forecastColumns' (i.e., "METHOD", "SPI", and "WY")
  
  
  # Make sure that the prediction method is one of several expected values
  error_if(forecastDF[["METHOD"]] %notin% c(NA, "Not Required", "SPI", "WY"),
           paste0("Unknown Prediction Method in Metadata\n\n",
                  "In the metadata file for this model run, the method specified ",
                  "in \"", forecastColumns["METHOD"], "\" is \"", 
                  forecastDF[["METHOD"]], "\". But this is not a recognized method. ",
                  "Please investigate."))
  
  
  # If the prediction method is NA or "Not Required", 
  # return NA
  if (is.na(forecastDF[["METHOD"]]) || forecastDF[["METHOD"]] == "Not Required") {
    
    return(NA_Date_)
    
  }
  
  
  # If the prediction method is "SPI", the driest occurrence for each month 
  # in the historic watershed-averaged PRISM dataset was noted and 
  # used in the forecast for the current water year
  if (forecastDF[["METHOD"]] == "SPI") {
    
    # In the metadata field, the SPI month-years are stored in a single string 
    # There are twelve year-month pairs (in the format "YYYY-MM") separated by 
    # a semicolon and space ("; ")
    
    # Get the year-month pairs as date values
    # They'll be extracted from the metadata string and converted into date format values
    return(forecastDF[["SPI"]] |>
             extract_spi_components())
    
    # After that, this vector of dates will be returned
    
  }
  
  
  # If the prediction method is "WY", a water year that had similar levels of 
  # October - February/March/April precipitation as the current water year
  # was used in forecasting
  if (forecastDF[["METHOD"]] == "WY") {
    
    # The metadata field contains just the water year 
    
    # Thus, the relevant period for this forecasting method is the dates
    # bound by the start and end of the similar water year
    
    # (Remember, a water year starts from October 1st of the previous calendar
    #  year and ends on September 30th of the same calendar year)
    # (e.g., WY2021 extends from October 1, 2020 to September 30, 2021)
    
    
    # Create a dummy date for the water year and use `getModeledWY` to obtain
    # the start and end bounds for this water year
    return(paste0(forecastDF[["WY"]], "-01-01") |>
             as.Date(format = "%Y-%m-%d") |>
             getModeledWY())
    
    # This vector will then be returned
    
  }
  
  
  # The code should not reach this point
  paste0("Script Issue: No handling of prediction method \"", forecastDF[["METHOD"]], 
         "\"") |>
    stop_script()
  
}



extract_spi_components <- function (spiStr) {
  
  # Given a string containing year-month pairs, 
  # extract these values and convert them into a vector of dates
  
  # This string represents the twelve months used to construct the "worst-case" 
  # water year that serves as the initial forecast for the current water year
  
  # (e.g., 'spiStr' should look like "2024-01; 2012-02; 2003-03; ... ; 2012-12")
  
  
  # Split apart 'spiStr' using the semicolons
  # Then trim the strings of whitespace and interpret them as date values
  spiVec <- spiStr |>
    str_split(spi_separator()) |> unlist() |>
    trimws() |>
    as_date(format = "%Y-%m")
  
  
  # Confirm that 'spiVec' does not contain any NA values
  error_if(anyNA(spiVec),
           paste0("Could Not Decompose SPI Metadata Information\n\n",
                  "The metadata for this model run should contain a field ",
                  "with every year-month pair that contributes to the forecast ",
                  "for the current water year. However, the extraction attempt ",
                  "failed. Please investigate \"", spiStr, "\"."))
  
  
  # Also confirm that all twelve months appear among these dates
  error_if(length(spiVec) != 12 || !all(1:12 %in% month(spiVec)),
           paste0("Unexpected Date Extraction Results\n\n",
                  "When separating out the components of the SPI-constructed ",
                  "water year, there should have been one year-month pair ",
                  "for each of the twelve months. However, this was not the case. ",
                  "Please investigate \"", spiStr, "\"."))
  
  
  # After that, return 'spiVec'
  return(spiVec)
  
  
}



prep_cdec_data <- function (cdecDF, cdecID, startDate, endDate, dirPath, model) {
  
  # Given raw CDEC data, process it into a format that matches an RRIHM-style DAT file
  
  # QC processes will be performed as well
  # Based on the included data quality flags too, problematic data will be removed
  # (Missing entries will be filled in after that)
  
  
  # NOTE
  
  # Initially, this function incorporated missing value substitution 
  # and forecasting procedures
  
  # However, the missing value process will not be used at this time
  
  # Because of this, the forecasting procedure was moved too
  # It now occurs after combining the CDEC dataset with the existing RRIHM DAT file
  
  
  # First, filter 'cdecDF' to only contain data for 'cdecID'
  # (The tibble may contain records for multiple stations)
  
  # Confirm that "STATION_ID" is present in 'cdecDF'
  # Then, filter the dataset to have data for the station indicated by 'cdecID' only
  cdecDF |>
    checkMissingCol(colNames = "STATION_ID")
  
  
  cdecDF <- cdecDF |>
    filter(STATION_ID == cdecID)
  
  
  # After that, rename the key columns in 'cdecDF' 
  # Use the same names that appear in `validateWebData_expectedColumnNames`
  renameVec <- validateWebData_expectedColumnNames("CDEC")
  
  # NOTE 1: These column renames are normally used when extracting precipitation 
  #         data from CDEC, but the same original columns should appear in 'cdecDF'
  # NOTE 2: However, the CDEC data column will be renamed to "PRECIP" after 
  #         'renameVec' is applied, but we will actually want that to be "Flow"
  #         instead
  
  
  # Rename the columns in 'cdecDF' 
  # (The "PRECIP" rename introduced by 'renameVec' will be renamed again to "Flow")
  cdecDF <- cdecDF |>
    rename(all_of(renameVec)) |>
    rename(Flow = PRECIP)
  
  
  # Before proceeding with the adjustments to 'cdecDF', check its values
  
  
  # Confirm that all data values in CDEC have units of cubic feet per second (CFS)
  error_if("UNITS" %notin% names(cdecDF) || !all(cdecDF$UNITS == "CFS"),
           paste0("CDEC \"UNITS\" Column Issue\n\n",
                  "The raw CDEC streamflow data should have a \"UNITS\" column ",
                  "that contains the unit of measure that each observation uses. ",
                  "For streamflow data, each row should have \"CFS\" in this column. ",
                  "However, these requirements were not satisified. Please investigate."))
  
  
  # After that, apply QC edits to 'cdecDF', 
  # removing certain data based on their quality flags
  
  
  # First, make sure the flag column appears in 'cdecDF'
  cdecDF |>
    checkMissingCol(colNames = "DATA_FLAG")
  
  
  # Then, remove entries with any of the following flags:
  # N	  Error in data
  # v	  Out of Valid Range
  cdecDF <- cdecDF |>
    mutate(Flow = if_else(DATA_FLAG %in% c("N", "v"), 
                          NA_real_, Flow))
  
  # The flow values in those entries will be set to NA
  
  
  # The next steps are currently suspended
  
  # Missing streamflow values are NOT replaced
  # (The existing DAT file values will be used instead)
  
  # In addition, forecasting will consider the existing DAT file values too
  
  # Just remove entries with NA and negative flow values from 'cdecDF'
  cdecDF <- cdecDF |>
    filter(!is.na(Flow) & Flow >= 0)
  
  # # After that, check for gaps in the dataset
  # # These entries will need to be filled in with streamflow data
  # cdecDF <- cdecDF |>
  #   replace_missing_streamflow()
  # 
  # 
  # # The last major step is incorporating forecasting to 'cdecDF'
  # cdecDF <- cdecDF |>
  #   append_streamflow_forecasting(startDate, endDate, dirPath, model, cdecID)
  # 
  
  
  # As a final edit, make sure the "DATE" column is read as a Date type variable
  # instead of a Datetime variable
  if ("POSIXct" %in% class(cdecDF$DATE)) {
    
    cdecDF <- cdecDF |>
      mutate(DATE = as.Date(DATE))
    
    # NOTE: The "DATE" column originated from the "OBS DATE" column, which 
    #       was renamed using 'renameVec'
    
  }
  
  
  # Return 'cdecDF'
  return(cdecDF)
  
}



replace_missing_streamflow <- function (cdecDF, consecutive.threshold = 30) {
  
  # WARNING
  
  # THIS FUNCTION HAS SOME INCOMPLETE SECTIONS
  
  # ITS USE HAS BEEN SUSPENDED
  
  
  # Check for a continuous stream of daily streamflow data (in CFS)
  
  # If gaps are found, try to fill them in
  
  # The primary approach relies on linear interpolation
  
  # If there are multiple consecutive days with missing data, 
  # alternative methods are necessary  
  
  # 'consecutive.threshold' sets the minimum number of consecutive missing-value
  # days before alternative remediation procedures are applied
  
  
  # First, define a vector of all expected dates
  # Get every day from the start of 'cdecDF' to its latest date
  dateVec <- seq(from = min(cdecDF$DATE), to = max(cdecDF$DATE), by = "day")
  
  # When CDEC streamflow data was originally downloaded, 
  # it should have been obtained for this entire range
  
  # But, if there are missing records and/or data quality issues, 
  # 'cdecDF' may lack sufficient data
  
  
  # Before proceeding, remove records with "NA" or negative flow values from 'cdecDF'
  # (This was done now so that, if a value at the boundary of the dataset had 
  #  an issue, it was still incorporated into 'dateVec' before being removed)
  cdecDF <- cdecDF |>
    filter(!is.na(Flow) & Flow >= 0)
  
  
  # If every date in 'dateVec' appears in 'cdecDF', no edits are required
  if (all(dateVec %in% cdecDF$DATE)) {
    
    # Return 'cdecDF' without any changes
    return(cdecDF)
    
  }
  
  
  # Otherwise, if the code reaches this point, there is insufficient data
  # Notify the user that streamflow data is missing
  cat("\n\n")
  cat("The CDEC dataset has missing records and/or data quality issues!\n")
  cat("Applying QC remediation procedure...")
  cat("\n\n")
  
  
  # Define a vector with all missing dates in 'cdecDF'
  # Any date between the start and end of the dataset that 
  # lacks a flow value is present in this vector 
  missingDates <- dateVec[dateVec %notin% cdecDF$DATE]
  
  
  # Also define a variable to hold instances of excessive consecutive missing values
  consecutiveMissing <- NULL
  
  
  # Check for consecutive missing entries
  # The default use of linear interpolation may be inappropriate in those cases
  if (missing_many_consecutive_days(missingDates, consecutive.threshold)) {
    
    # Notify the user
    cat("\n\n")
    paste0("A procedure different from linear interpolation may be applied ",
           "for part of this dataset\n\nAt least ", consecutive.threshold,
           " consecutive missing values were detected in at least one instance") |>
      errWrap() |>
      cat()
    cat("\n\n")
    
    
    # Update 'consecutiveMissing' to contain the dates where  
    
    
    # Attempt to fill in the consecutive missing portion of the dataset 
    # using a more-involved procedure
    cdecDF <- cdecDF |>
      correct_consecutive_missing(missingDates)
    
    
  }
  
  
  # This function will attempt to calculate values for each of these dates
  # and append them to 'cdecDF'
  
  # Use linear interpolation to fill in missing entries
  interpRes <- approx(cdecDF$DATE, cdecDF$Flow, xout = missingDates,
                      method = "linear")
  
  # Given the non-missing "DATE" and "Flow" values in 'cdecDF', 
  # this function performs linear interpolation for the dates in 'missingDates'
  
  # The result ('interpRes') contains a list with two elements: "x" and "y"
  # These are vectors with the missing dates and their 
  # interpolated streamflow values, respectively
  
  # Convert this result into a data frame and append them to 'cdecDF'
  cdecDF <- bind_rows(cdecDF,
                      data.frame(DATE = interpRes$x, Flow = interpRes$y)) |>
    arrange(DATE)
  
  # ('cdecDF' should be sorted by date too so that these missing values appear
  #  in the correct position)
  
  
  # Check if either the first or the last value in 'cdecDF' is still NA
  # (because it lacks both a prior and subsequent value)
  if (is.na(cdecDF$Flow[1]) || is.na(tail(cdecDF$Flow, 1))) {
    
    
    
  }
  
  
  # Linear interpolation would fail at the beginning and end of a dataset
  # (Since there i)
  
  
  # Check if there are still missing streamflow values in 'cdecDF'
  if (anyNA(cdecDF$Flow)) {
    
    
    
    
    
  }
  
  
  
  # Return 'cdecDF' after this
  return(cdecDF)
  
  
  #### POTENTIAL ALTERNATIVE ####
  
  # To fill in missing data for this time series, rely on a similar procedure
  # that the USGS has in their old R package 
  # (See https://github.com/USGS-R/waterData/blob/main/fillMiss.R)
  
  
  # missingDates <- tibble(DATE = dateVec[dateVec %notin% cdecDF$DATE],
  #                        Flow = NA_real_)
  
  # Treat the streamflow values as a linear, Gaussian timeseries
  # With these state-space models, 
  
  # temp <- cdecDF |>
  #   bind_rows(missingDates) |>
  #   arrange(DATE)
  # 
  # streamflow <- temp$Flow |>
  #   ts(start = c(year(cdecDF$DATE[1]), yday(cdecDF$DATE[1]) + 
  #      (year(cdecDF$DATE[1]) %% 4) * 0.25),
  #      frequency = 365.25)
  # 
  # test <- StructTS(streamflow, type = "trend")
  # 
  # smoothStream <- tsSmooth(test)[, 1]
  #
  # smoothStream[which(is.na(temp$Flow))]
  
  # (The "trend" model is equivalent to performing linear interpolation)
  
  
  
  # # While 'missingDates' has any NA values in its "Flow" column, keep iterating
  # while (anyNA(missingDates$Flow)) {
  #   
  #   # Look for easy cases first
  #   
  #   # Case 1: Single Missing Date
  #   
  #   # Find entries in 'missingDates' where a single date is missing a value
  #   # (its prior and subsequent dates should have streamflow values)
  #   # (we are ignoring cases with consecutive missing values at this step)
  #   
  #   # These "Case 1" records would be present in 'missingDates' without their 
  #   # immediately prior and immediately subsequent dates in 'missingDates'
  #   
  #   
  #   # Identify "Case 1" missing values
  #   singleMissing <- which((missingDates$DATE + days(1)) %notin% missingDates$DATE &
  #                            (missingDates$DATE - days(1)) %notin% missingDates$DATE)
  #   
  #   
  #   # If 'singleMissing' contains records, iterate through them 
  #   # and create new entries in 'cdecDF' for them
  #   if (length(singleMissing) > 0) {
  #     
  #     # Iterate through each Case 1 missing entry
  #     for (j in 1:length(singleMissing)) {
  #       
  #       # Since there are known streamflow values before and after this number, 
  #       # the missing value can be replaced by the average of these two numbers
  #       
  #       
  #       # Get the date in 'missingDates' that is a Case 1 occurrence
  #       iterDate <- missingDates$DATE[singleMissing[j]]
  #       
  #       
  #       # Get the immediately prior and immediately subsequent streamflow values
  #       missingPrior <- cdecDF$Flow[cdecDF$DATE == (iterDate - days(1))]
  #       missingAfter <- cdecDF$Flow[cdecDF$DATE == (iterDate + days(1))]
  #       
  #       
  #       # Set the "Flow" entry in 'missingDates' to the average of these two values
  #       missingDates$Flow[missingDates$DATE == iterDate] <- 
  #         c(missingPrior, missingAfter) |>
  #         mean()
  #       
  #     }
  #     
  #   }
  # 
  # }
  
}



missing_many_consecutive_days <- function (missingDates, threshold = 7) {
  
  # Check 'missingDates' for many consecutive days with missing data
  
  # If there are many consecutive days, at least as many as the value in 'threshold',
  # return TRUE
  
  # Otherwise, return FALSE
  
  
  # Get the difference between dates in 'missingDates'
  missingDiffs <- sort(missingDates) |> 
    diff(units = "days")
  
  # If there are consecutive missing days, the number "1" should appear
  # in 'missingDiffs'
  
  # So if "1" is NOT present in the vector, return FALSE
  # (that means there are no consecutive days with missing values at all)
  if (1 %notin% missingDiffs) {
    return(FALSE)
  }
  
  
  # If the code reaches this point, 'missingDiffs' contains 
  # at least one instance of "1" 
  
  # That means that, at minimum, there are two consecutive dates with missing values
  
  # The next question is how many consecutive days have missing values? 
  # If there are at least as many consecutive missing dates as 'threshold', 
  # this function will return TRUE
  
  
  # Generate a data frame related to missing values
  
  
  # Check the run length encoding of 'missingDiffs'
  # This tells the number of consecutive instances of a value
  diffLengths <- missingDiffs |> as.vector() |> rle()
  
  # For example, for a vector with these numbers: c(1, 2, 3, 3, 3, 4, 4, 3)
  
  # The result of `rle` would be a list of two vectors
  
  # The first vector ('lengths') would have the count of each value
  # appearing consecutively: c(1, 1, 3, 2, 1)
  
  # The second vector ('values') would have the specific value that corresponds
  # to each count: c(1, 2, 3, 4, 3)
  
  
  # If there are two consecutive days with missing values, both dates would 
  # appear in 'missingDates', and the difference between them would be 1
  
  # Therefore, '1' would appear in 'missingDiffs' 
  
  # If there are three consecutive days with missing values, then
  # 'missingDiffs' would have two consecutive instances of '1'
  
  # So, if the 'lengths' vector contains a value of X, 
  # there are X + 1 consecutive missing dates
  
  
  # Get the consecutive counts for values of "1" in 'diffLengths'
  consecutiveCounts <- diffLengths$lengths[diffLengths$values == 1]
  
  
  # The maximum value of 'consecutiveCounts' plus one is the largest number of 
  # consecutive missing values
  
  # If that result is greater than 'threshold', return TRUE
  # Otherwise, return FALSE
  return(max(consecutiveCounts) + 1 >= threshold)
  
  # For example, if 'threshold' is 7, then if there are at least a full week of 
  # NA values in a row, this function would return TRUE
  
}



construct_consecutive_missing_df <- function (missingDates) {
  
  # Given a vector of missing dates, construct a table that simplifies the 
  # vector based on the number of consecutive missing dates
  
  
  # The result will be a tibble that has three columns:
  # "START_DATE" - The first date in the range of missing values
  # "END_DATE"   - The last date in the range of missing values
  # "NUM_DAYS"   - The number of days in that range of consecutive missing values
  
  # If there is only a single date in a range of missing values, 
  # "START_DATE" and "END_DATE" are the same, while "NUM_DAYS" is equal to 1
  # (This applies to missing dates that are NOT consecutive)
  
  
  # This variable corresponds to the index of 'missingDates' that is being considered
  counter <- 1
  
  
  # This is the final tibble that will ultimately contain the missing date information
  compiledDF <- tibble(START_DATE = Date(0), 
                       END_DATE = Date(0), 
                       NUM_DAYS = numeric(0))
  
  
  # Iterate through every entry in 'missingDates'
  # (from index 1 to the final missing date in the vector)
  while (counter <= length(missingDates)) {
    
    # Start by constructing a new row to add the current date to 'compiledDF'
    newRow <- tibble(START_DATE = missingDates[counter], 
                     END_DATE = missingDates[counter],
                     NUM_DAYS = 1)
    
    # The initial assumption is that a missing date has no consecutive missing values
    # 'newRow' is initialized as if the missing value occurred in isolation
    # Thus, it is a "range" of 1 date initially
    
    # The next step is to check if it actually is part of a consecutive
    
    
    # If there is a next missing date in the vector (not NA),
    # and its date is immediately one day after the date in 'newRow',
    # this is a consecutive range of missing dates
    # In that case, a second `while` loop is required to update 'newRow'
    while (!is.na(missingDates[counter + 1]) &&
           difftime(missingDates[counter + 1], missingDates[counter], units = "days") == 1) {
      
      # If `difftime` returns a value of 1 day, the next date in 'missingDates'
      # is in a consecutive range with the date identified by 'counter'
      
      # In that case, the end date of 'newRow' should be changed to the next
      # missing date in 'missingDates'
      newRow$END_DATE <- missingDates[counter + 1]
      
      
      # Similarly, "NUM_DAYS" must be incremented to reflect this additional day
      newRow$NUM_DAYS <- newRow$NUM_DAYS + 1
      
      
      # Since the next date in 'missingDates' was just examined, 
      # 'counter' should be incremented too
      counter <- counter + 1
      
      
      # If the next date in 'missingDates' is also part of this range, 
      # `difftime` will again return a value of 1 day, and the nested loop will continue
      # In that case, "END_DATE" and "NUM_DAYS" will again be adjusted
      
    }
    
    
    # Whether 'newRow' was adjusted or not, add this missing range information
    # to 'compiledDF'
    compiledDF <- bind_rows(compiledDF, newRow)
    
    
    # Then, increment 'counter' to proceed to the next missing date
    counter <- counter + 1
    
  }
  
  
  # As a final check, make sure that every date in 'missingDates' is
  # accounted for in 'compiledDF'
  error_if(!all(missingDates %in% 
                  map2(compiledDF$START_DATE, compiledDF$END_DATE,
                       ~ seq(from = .x, to = .y, by = "days")) |>
                  unlist()),
           paste0("One or more dates was not accounted for when constructing ",
                  "a data frame for missing CDEC streamflow data that considers ",
                  "missing date ranges. Please investigate."))
  
  
  # If there are no issues, return 'compiledDF'
  return(compiledDF)
  
}



append_streamflow_forecasting <- function (cdecDF, startDate, endDate, dirPath, model,
                                           cdecID, forecastDates = NULL) {
  
  # If forecasting was performed for precipitation data, 
  # then for the streamflow data in 'cdecDF', 
  # incorporate forecasting for the rest of the modeled water year
  
  # Data validation
  validate_parameter(cdecDF, class = "data.frame",
                     col.names = "DATE", col.types = "date",
                     datetime.is.date = FALSE)
  
  
  # 'forecastDates' should contain date components related to forecasting a water year
  # If it's NULL, use the precipitation forecast as a baseline for constructing 
  # the streamflow forecast
  if (is.null(forecastDates)) {
    
    # Check the current model run's metadata for precipitation forecasting information
    forecastDates <- get_precip_forecast_components(startDate, endDate, dirPath, model)
    
  }
  
  
  # If 'forecastDates' is NA, no forecasting was performed, 
  # so 'cdecDF' can be returned without any changes
  if (all(is.na(forecastDates))) {
    
    # Note in the metadata file that no forecasting occurred
    update_metadata_streamflow(dirPath, model, cdecID)
    
    # Then, return 'cdecDF'
    return(cdecDF)
    
  }
  
  
  # If SPI-based forecasting occurred, 'forecastDates' will contain twelve dates
  if (length(forecastDates) == 12) {

    # Each value represents a year-month pair that was used to construct 
    # the forecast for the modeled water year
    
    # Because of `get_download_range`, 'cdecDF' definitely has the required data
    # to apply the same year-month pairs and construct the forecast year
    
    # Convert the dates in 'forecastDates' into "YEAR-MONTH" strings
    forecastDates <- forecastDates |>
      make_year_month_col(date = _)
    
    
    # Calculate similar "YEAR-MONTH" strings for each "DATE" value in 'cdecDF' 
    # and extract entries that match a string in 'forecastDates'
    forecastDF <- cdecDF |>
      mutate(YEAR_MONTH = make_year_month_col(date = DATE)) |>
      filter(YEAR_MONTH %in% forecastDates)
    
    
    # If the precipitation forecast used data from dates that have no available 
    # streamflow data on CDEC, a more involved procedure is required to select
    # appropriate forecasts
    if (has_incomplete_forecast(forecastDF, endDate)) {
      
      return(forecastDF |>
               fix_incomplete_forecast(cdecDF, startDate, endDate, dirPath, 
                                       model, cdecID, "SPI"))
      
    }
    
    
    # Otherwise, use the SPI processing function from the precipitation forecasting
    # procedure to incorporate these values into 'cdecDF'
    
    # Before attempting that, "YEAR", "MONTH", and "DAY" columns must be added
    # to 'cdecDF'
    cdecDF <- cdecDF |>
      mutate(YEAR = year(DATE), MONTH = month(DATE), DAY = day(DATE))
    
    
    # Generate the forecast dataset using 'forecastDates'
    forecastDF <- cdecDF |>
      generate_SPI_DAT(tibble(YEAR_MONTH = forecastDates), 
                       getModeledWY(endDate), model, NA_character_,
                       startDate, endDate, validate.result = FALSE)
    
    # Note: In order to use the precipitation SPI function, 'forecastDates' 
    #       must be provided as a tibble with "YEAR_MONTH" as the column name 
    
    # Note 2: 'model' and the subsequent parameters must be provided, but they
    #         will not be used since 'validate.result' is set to FALSE
    
    
    # Before proceeding to the final step, add information about 'forecastDates'
    # to the metadata file
    forecastDates |>
      paste0(collapse = spi_separator()) |>
      update_metadata_streamflow(dirPath, model, cdecID, spiDates = _)
    
    # The year-month pairs are condensed into a single string and input as 
    # the 'spiDates' parameter in `update_metadata_streamflow`
    
    
  # If Similar WY forecasting occurred, 'forecastDates' will contain two dates
  } else if (length(forecastDates) == 2) {
    
    # These two dates are the start and end of the water year deemed "similar"
    # to the modeled water year
    
    # To construct the forecast, data from between these two bounds will be obtained
    # Then, the "DATE" values will be adjusted in this copy to match the modeled
    # water year
    
    # Get the modeled water year
    # (It is equivalent to the calendar year of its end date bound)
    modeledWY <- getModeledWY(endDate)[2] |> year()
    
    # `getModeledWY` returns the start and end dates of the modeled water year,
    # and `[2]` picks the second date
    # Then, `year` gets the calendar year associated with that date, which is 
    # equivalent to the water year's value
    
    
    # Get values from 'cdecDF' for the range specified in 'forecastDates'
    # Then, update their "DATE" values to match 'modeledWY'
    forecastDF <- cdecDF |>
      filter(DATE >= forecastDates[1] & DATE <= forecastDates[2])
    
    
    # If 'forecastDF' does not contain a full water year, the chosen 
    # Similar Water Year might not have streamflow data available on CDEC
    # If the precipitation forecast used data from dates that have no available 
    # streamflow data on CDEC, a more involved procedure is required to select
    # appropriate forecasts
    if (has_incomplete_forecast(forecastDF, endDate)) {
      
      return(forecastDF |>
               fix_incomplete_forecast(cdecDF, startDate, endDate, dirPath, 
                                       model, cdecID, "WY"))
      
    }
    
    
    # Update only the year portion of the "DATE" column using 'modeledWY'
    year(forecastDF$DATE) <- if_else(month(forecastDF$DATE) < 10, 
                                     modeledWY, modeledWY - 1)
    
    # In this year of forecast data, if the month is between October and December,
    # it is the start of the water year, and its calendar year is one less than 
    # the water year value ('modeledWY')
    
    # Meanwhile, if the month of the date is between January and September, 
    # it is the next portion of the water year, and its calendar year exactly
    # matches the water year value
    
    
    # Before completing the procedure, save information about 'forecastDates'
    # to the metadata file
    year(forecastDates[2]) |>
      update_metadata_streamflow(dirPath, model, cdecID, similarWY = _)
    
    # Record the similar water year 
    # (which equals the calendar year of its end bound)
    
    # (e.g., The end bound of WY2022 is September 30, 2022, meaning that both
    #  use 2022 at that point)
    
  } else {
    
    # In all other cases, return an error message
    paste0("Script Error: No handling of forecast information when the variable ",
           "'forecastDates' is a vector of length ", length(forecastDates)) |>
      stop_script()
    
  }
  
  
  # If the code reaches this point, 'forecastDF' has been generated successfully
  # These values will be appended to 'cdecDF', and the result will be returned
  
  # Though, any dates that already appear in 'cdecDF' should be removed from 'forecastDF'
  return(cdecDF |>
           bind_rows(forecastDF |> filter(DATE %notin% cdecDF$DATE)) |>
           arrange(DATE))
  
  # Once the two data frames are joined, the result will be sorted by "DATE"
  
}



has_incomplete_forecast <- function (forecastDF, endDate) {
  
  # 'forecastDF' was constructed using specifications from the precipitation
  # forecasting procedure
  
  # However, the precipitation gages may have more available data than CDEC
  # does for streamflow
  
  # As a result, some of the months used in forecasting precipitation may not 
  # be usable for streamflow
  
  # This function will check if the forecast can be completed successfully with
  # the data that has already been downloaded 
  # (if not, a more complicated procedure is required)
  
  # If this function returns TRUE, the forecast requires an alternative approach
  # because the precipitation data uses values from months where streamflow data
  # is unavailable
  
  # If there are no issues with the forecast, this function will return FALSE instead
  
  
  # The simplest check is the length of 'forecastDF'
  # Depending on whether the water year is a leap year or not, it should have 
  # either 365 or 366 records of data
  if (nrow(forecastDF) < 365) {
    
    # There is an issue if there are fewer than 365 records in 'forecastDF'
    return(TRUE)
    
  }
  
  
  # Next, determine if every required date is present in 'forecastDF'
  # (ignoring February 29th for now)
  
  # Get a vector of dates that represent the entire forecast year
  forecastBounds <- getModeledWY(endDate)
  
  
  # Focus on month-day pairs since the years are currently inconsistent
  expectedDates <- seq(from = forecastBounds[1], to = forecastBounds[2],
                       by = "days") |>
    format("%m-%d") |>
    str_subset("^02-29$", negate = TRUE)
  
  # (February 29th is ignored currently if present because the forecast components
  #  may have it when it's not needed, or it may need to be added after assembling
  #  'forecastDF')
  
  
  # Temporarily add an equivalent column to 'forecastDF'
  forecastDF <- forecastDF |> 
    mutate(MONTH_DAY = format(DATE, "%m-%d"))
  
  
  # Confirm that all entries in 'expectedDates' appear in 'forecastDF'
  # If not, there is an issue
  if (any(expectedDates %notin% forecastDF$MONTH_DAY)) {
    
    # If 'forecastDF' does not have all of the required dates (aside from 2-29),
    # return TRUE to indicate that there is an issue
    return(TRUE)
    
  }
  
  
  # As a random error check, 'forecastDF' should not have more than 366 rows
  # If it does, that should have an error message rather than a Boolean result
  error_if(nrow(forecastDF) > 366,
           paste0("Unexpected Forecast Issue\n\n",
                  "The compilation of data for use in forecasting Water Year ",
                  year(forecastBounds[2]), " has more than a year's worth of ",
                  "data. This is unexpected and should be investigated."))
  
  
  # If there are no issues, return FALSE
  return(FALSE)
  
}



fix_incomplete_forecast <- function (forecastDF, cdecDF, startDate, endDate, 
                                     dirPath, model, cdecID, predictionType) {
  
  # Originally, the script attempted to use the same dates for forecasting 
  # streamflow in the water year that were used for the precipitation dataset 
  
  # But, because of differences in data availability, that was not possible
  
  # Instead, the same forecasting procedure will be reapplied, using the same
  # watershed-average PRISM precipitation files, but the selection for forecasting
  # will consider the range of available streamflow data from CDEC
  
  
  # Regardless of the forecasting method used, both approaches require
  # a file containing historic precipitation data (averaged spatially over the
  # entire model domain)
  # In both cases, historic precipitation data is required for
  # the PRMS model domain
  
  # First, get the path to that file
  pastPrecipPath <- model |> 
    get_model_domain_precip_filepath("HISTORIC")
  
  
  # Read in the file and validate it
  pastPrecip <- pastPrecipPath |>
    getFile()
  
  pastPrecip |>
    validateHistoricPrecipFile(pastPrecipPath,
                               getModeledWY(endDate)[1])
  
  
  # In addition, 'cdecDF' must be modified slightly to match the precipitation DAT
  # files as they are used in the precipitation forecasting approach
  cdecDF <- cdecDF |>
    mutate(YEAR = year(DATE), MONTH = month(DATE), DAY = day(DATE))
  
  # "YEAR", "MONTH", and "DAY" columns must be added
  
  
  # The next steps depend on the forecasting method specified in 'predictionType'
  if (predictionType == "SPI") {
    
    # For an SPI-based approach, `calc_SPI` can help identify the worst months
    # on record for each month
    monthDF <- calc_SPI(cdecDF, getModeledWY(endDate), pastPrecip)
    
    # 'monthDF' is a data frame with a selection of year-month pairs for each month
    # Unlike the previous assembly of forecast dates, 
    # these months are all available in 'cdecDF' 
    
    # Using this updated list of forecast dates, retry `append_streamflow_forecasting`
    
    # Recreate the "YEAR_MONTH" pairs as Date-type values before proceeding
    newForecastDates <- make_year_month_col(monthDF$YEAR, monthDF$MONTH,
                                            as.date = TRUE)
    
    # (Technically, there is already a character-type "YEAR_MONTH" column,
    #  but using `make_year_month_col` allows us to avoid hard-coding the separator)
    
    
    return(append_streamflow_forecasting(cdecDF, startDate, endDate, dirPath, model,
                                         cdecID, forecastDates = newForecastDates))
    
  } else if (predictionType == "WY") {
    
    # If the Similar WY approach will be applied, use `predict_similar_wy`
    # with the 'returnDAT' argument set to FALSE
    # This function will return the similar water year as a single number
    
    # The difference this time is that, with 'cdecDF' in use, the Similar WY
    # will only be identified among the options available in 'cdecDF'
    similarWY <- predict_similar_wy(cdecDF, pastPrecip, endDate, model, 
                                    dirPath, NA_character_, pathPastPrecip,
                                    returnDAT = FALSE, saveOutput = FALSE)
    
    
    # Take 'similarWY' and get its start and end bounds
    # (these help define the forecast date range for the current water year)
    newForecastDates <- similarWY |>
      getModeledWY()
    
    
    # Retry `append_streamflow_forecasting` with these updated values
    return(append_streamflow_forecasting(cdecDF, startDate, endDate, dirPath, model,
                                         cdecID, forecastDates = newForecastDates))
    
  } else {
    
    paste0("Unknown 'predictionType' value: \"", predictionType, "\"") |>
      stop_script()
    
  }
  
}



update_metadata_streamflow <- function (dirPath, model, cdecID, 
                                        spiDates = NA_character_, 
                                        similarWY = NA_real_) {
  
  # Record information about the forecasting measures used 
  # for the CDEC streamflow data
  newCols <- list(spiDates,
                  similarWY) |>
    set_names(c(paste0(model, "_", cdecID, "_SPI_COMPONENTS"),
                paste0(model, "_", cdecID, "_MOST_SIMILAR_WY")))
  
  
  # Update the metadata file using the values in 'newCols'
  updateMetadataCSV(dirPath, newCols)
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
