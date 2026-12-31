# Compare data in a SRP gag file to USGS gage data at the same location
# This script is specifically designed for comparing SRP gag files' values to 
# USGS gage 11446680 and other Russian River gages


# Precipitation data is included in some versions of these comparison plots too

# There are two sources of precipitation data: PRISM grid cell averages and
# the average precipitation among gages in the SRP DAT file


# To Do: Most of the main code procedure can be modularized 
#        and reused for PRMS, SRP, RRIHM, and SRPHM


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")
source("W2_Russian_River/Scripts/HLP_015_Forecast_Water_Year.R")


#### Functions ####

mainProcedure <- function (gageID = "11466800") {
  
  cat("\n\n")
  cat("Starting 'HLP_011_Compare_SRP_Output_to_USGS_Gage.R'!\n")
  
  
  # Notify the user which USGS gage is being assessed
  cat(paste0("\n\nRunning comparison for USGS Gage ", gageID, "!\n\n"))
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  cat("\n[1/3]\tGetting gag file and precipitation data...\n")
  
  
  # Confirm that the model hydrology folder exists and get its directory path
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Confirm that the gage's corresponding gag file is present in the SRP "output" folder
  gagPath <- paste0(dirPath, "/SRP/Output/SRP_inflow_", gageID, ".gag") |>
    checkForPreviousOutput()
  
  
  # Read in the gag file
  gagDF <- read_gag(gagPath)
  
  
  # Validate the contents of 'gagDF'
  gagDF <- gagDF |>
    validate_gag_or_go(gagPath, dirPath, "SRP")
  
  # NOTE: `validate_gag_or_go` will also add a "DATE" column to the file
  
  
  # Gather precipitation data next
  
  
  # Use the average precipitation among PRISM grid cells in the SRP model domain
  # However, this may be split between one to three files
  
  # Because of its complexity, use a separate function to gather (and archive)
  # this dataset
  prismDF <- gatherPrecipPRISM(dirPath, endDate)
  
  
  # Read in precipitation data from the SRP DAT file too
  datDF <- gatherPrecipDAT(dirPath, startDate, endDate)
  
  
  # For consistency, have both 'prismDF' and 'datDF' use "PRECIP" as the
  # name for their precipitation columns (and "Date" for dates)
  
  # Also, their units should be inches
  
  
  cat("\tDone!\n\n")
  
  
  # Next, request data from USGS 
  cat("\n[2/3]\tGetting data from USGS...\n")
  
  
  # Check if the user provided an API key in the control spreadsheet
  # If so, import and validate it
  apiKey <- checkForValidKey()
  
  
  # Send a HTTP GET request
  usgsDF <- requestUSGS(stationID = gageID, 
                        startDate = min(gagDF$DATE), endDate = max(gagDF$DATE),
                        apiKey = apiKey)
  
  
  # If 'usgsDF' is an empty tibble, that means that no streamflow data is available
  if (nrow(usgsDF) == 0) {
    
    # Notify the user
    cat("\n\n")
    paste0("No streamflow data is available at Station ", gageID, " between ",
           min(gagDF$DATE), " and ", max(gagDF$DATE)) |>
      col_red() |>
      cat()
    cat("\n\n")
    cat("Terminating the script run!")
    cat("\n\n")
    
    # Return nothing
    return(invisible(NULL))
    
  }
  
  
  # Validate and process the returned dataset
  usgsDF <- usgsDF |>
    validateUSGS()
  
  
  cat("\tDone!\n\n")
  
  
  # Finally, compare the two datasets
  # Produce plots and calculate parameters such as Nash-Sutcliffe Efficiency
  cat("\n[3/3]\tComparing gage data and model results...\n")
  
  
  compareGageAndModel(usgsDF, gagDF, dirPath, gageID, gagPath, prismDF, datDF)
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  "'HLP_011_Compare_SRP_Output_to_USGS_Gage.R' is complete!\n\n" |>
    col_green() |>
    cat()
  
  
  # Return nothing
  return(invisible(NULL))
  
}



gatherPrecipPRISM <- function (dirPath, endDate, model = "SRP",
                               convert.to.inches = TRUE) {
  
  # This function produces a tibble containing precipitation data for the 
  # entire modeled timeframe
  
  # This can come from:
  #   (*) The historic PRISM precipitation dataset, which covers 
  #       CY1981 to a recent WY
  #   (*) The downloaded precipitation dataset from the current run, which 
  #       covers the start of the water year to 'endDate'
  
  # Additional data may be required if there is a gap between the historic 
  # dataset and the recent precipitation dataset
  
  # (Similarly, if more PRISM data is available today compared to on the model
  #  run date, that should be downloaded too)
  # (PRISM data through 2 days ago should be used)
  
  
  # For subsequent runs of this function, generate and archive a compiled version
  # of these datasets to avoid having to redownload or redo this procedure
  
  # (In that case, there would be only one source for precipitation data)
  
  
  # First check if the "Input" model folder contains a single CSV for these 
  # PRISM precipitation averages
  compiledPath <- paste0(dirPath, "/", model, "/Input/",
                         "PRISM_Precip_", model, "_Domain_QAQC_",
                         Sys.Date() - 2, ".csv") |>
    normalizePath(mustWork = FALSE)
  
  
  # If the compiled file already exists from a previous run, use that
  if (file.exists(compiledPath)) {
    
    # Read in that file 
    compiledDF <- compiledPath |>
      get_file()
    
    
    # Validate 'compiledDF'
    compiledDF |>
      validateHistoricPrecipFile(compiledPath, getModeledWY(endDate)[1])
    
    
    # Then, return it
    return(compiledDF |>
             convert_prism_precip(convert.to.inches))
    
  }
  
  
  # Otherwise, get both the historic precipitation data and the current WY
  # precipitation files
  historicPath <- model |>
    get_model_domain_precip_filepath("HISTORIC")
  
  
  currentPath <- paste0(dirPath, "/", model, "/Input/",
                        model |>
                          get_model_domain_precip_filepath("CURRENT", endDate) |>
                          extract_filename())
  
  
  # Read in both files
  historicDF <- historicPath |>
    get_file()
  
  
  # 'currentPath' may not exist if the procedure did not use the "Similar WY"
  # forecasting methodology
  if (!file.exists(currentPath)) {
    
    # In that case, create an empty tibble
    # This will contain the expected columns from this file
    currentDF <- tibble(Name = character(0), 
                        Date = Date(0), 
                        `ppt (mm)` = numeric(0))
    
  } else {
    
    currentDF <- currentPath |>
      getPRISM()
    
  }
  
  
  # Validate these variables
  validateHistoricPrecipFile(historicDF, historicPath, getModeledWY(endDate)[1])
  
  
  # This function will also convert 'currentDF'
  # into the same format as 'historicDF'
  # (An average precipitation value for each day)
  currentDF <- currentDF |>
    calc_model_domain_prism_precip(prismPath = currentPath)
  
  
  # After that, combine both files
  compiledDF <- bind_rows(historicDF,
                          currentDF |> select(Date, `ppt (mm)`)) |>
    arrange(Date)
  
  
  # Check for missing data
  missingDF <- tibble(Date = seq(from = min(compiledDF$Date),
                                 to = max(c(compiledDF$Date, Sys.Date() - 2)),
                                 by = "days")) |>
    filter(!(Date %in% compiledDF$Date))
  
  
  # If 'missingDF' is empty, there are no missing dates
  if (nrow(missingDF) == 0) {
    
    # Save 'compiledDF' to the archive hydrology folder
    compiledDF |>
      writeOutput(compiledPath, quietly = TRUE)
    
    
    # Then, return 'compiledDF'
    return(compiledDF |>
             convert_prism_precip(convert.to.inches))
    
  }
  
  
  # If there are missing dates in 'missingDF', they must be downloaded from PRISM
  cat("\n\n")
  message("Additional PRISM data is required for this analysis!")
  cat("\n\n")
  
  
  # Setup the filepath for the new dataset
  extraPath <- paste0("W2_Russian_River/Intermediate/PRISM_Precip_", model, 
                      "_Domain_Extra_QAQC_Data_",
                      Sys.Date() - 2, ".csv")
  
  
  # Then, import `runModifiedPRISM` from a prior script 
  # ('HLP_008_Update_Main_DAT_and_Historic_Precip_Files.R')
  # This function can download PRISM data 
  functionStealer("W2_Russian_River/Scripts/HLP_008_Update_Main_DAT_and_Historic_Precip_Files.R",
                  "runModifiedPRISM")
  
  
  runModifiedPRISM(get_model_prism_grid_cells(model), 
                   startDate = min(missingDF$Date), 
                   endDate = max(missingDF$Date), 
                   outFile = extraPath,
                   useHighRes = TRUE, interpCells = FALSE,
                   getPrecip = TRUE, getTemp = FALSE, useMetric = TRUE)
  
  
  # After that, read in the dataset
  extraDF <- getPRISM(extraPath)
  
  
  # Validate it and convert the dataset into the same format as 'compiledDF'
  extraDF <- extraDF |>
    calc_model_domain_prism_precip(prismPath = extraPath)
  
  
  # Merge it with 'compiledDF'
  compiledDF <- bind_rows(compiledDF |> filter(Date %notin% extraDF$Date),
                          extraDF) |>
    arrange(Date)
  
  
  # Validate the dataset one extra time
  validateHistoricPrecipFile(compiledDF, NA_character_, getModeledWY(endDate)[1])
  
  
  # Archive 'extraDF' and 'compiledDF' in the hydrology folder
  copyFile(extraPath,
           paste0(dirPath, "/", model, "/Input/",
                  extraPath |> extract_filename()), 
           quietly = TRUE)
  
  
  compiledDF |>
    writeOutput(compiledPath, quietly = TRUE)
  
  
  # Before returning 'compiledDF', if 'convert.to.inches' is TRUE, 
  # create a "PRECIP" column in 'compiledDF' that has the precipitation data
  # in units of inches instead of millimeters
  compiledDF <- compiledDF |>
    convert_prism_precip(convert.to.inches)
  
  
  # Finally, return 'compiledDF'
  return(compiledDF)
  
}



convert_prism_precip <- function (prismDF, convert.to.inches) {
  
  # Add a "PRECIP" column to 'prismDF' (a data frame of processed PRISM data)
  
  # If 'convert.to.inches' is TRUE, convert the "ppt (mm)" column to use inches
  
  
  # Data Validation
  validate_parameter(prismDF, class = "data.frame", 
                     col.names = c("Date", "ppt (mm)"),
                     col.types = c("Date", "numeric"))
  
  validate_parameter(convert.to.inches, type = "logical", length = 1)
  
  
  # If 'convert.to.inches' is TRUE, define a new "PRECIP" column that modifies
  # the "ppt (mm)" column to have units of inches
  if (convert.to.inches == TRUE) {
    
    prismDF <- prismDF |>
      mutate(PRECIP = convert_mm_to_in(`ppt (mm)`))
    
  } else {
    
    # Otherwise, define the "PRECIP" column to keep using millimeters
    prismDF <- prismDF |>
      mutate(PRECIP = `ppt (mm)`)
    
  }
  
  
  # Return 'prismDF'
  return(prismDF)
  
}



gatherPrecipDAT <- function (dirPath, startDate, endDate, model = "SRP") {
  
  # Use the DAT file that is input into SRP
  
  # It contains precipitation data for different gages
  
  # Take the averages of these values to get an estimate of basin precipitation 
  
  
  # Get the path to the DAT file and confirm that it exists
  datPath <- paste0(dirPath, "/", model, "/Input/DAT_", model, 
                    "_", startDate, "_", endDate, ".dat") |>
    checkForPreviousOutput()
  
  
  # Read in 'datPath'
  datDF <- read_dat(datPath)
  
  
  # Validate the file
  # (Some adjustments are needed to match the function's expectations)
  # (The column names must be temporarily capitalized 
  #  and "sec" must be renamed to "SECOND")
  datDF |>
    set_names(toupper(names(datDF))) |>
    rename(SECOND = SEC) |>
    validateInputDAT(sourcePath = datPath,
                     model = model,
                     modelCols = names(datDF) |> 
                       str_subset("^((precip)|(tm))") |>
                       toupper(),
                     startDate, endDate,
                     datType = "Final")
  
  
  # After that, proceed with the adjustments to 'datDF'
  # Use 'year', 'month', and 'day' to define a "Date" variable
  # After that, select the new "Date" column and any precipitation columns
  datDF <- datDF |>
    mutate(Date = paste0(year, "-", month, "-", day) |>
             as.Date("%Y-%m-%d")) |>
    select(Date, contains("precip"))
  
  
  # Then, calculate a new "PRECIP" column 
  # Take the average of the precipitation values
  # Make sure the precipitation values are numeric and then reshape the tibble
  # so that all precipitation columns appear in the same column
  # After that, group by "Date" and average precipitation values 
  # that occurred on the same day
  datDF <- datDF |>
    mutate(across(contains("precip"), as.numeric)) |>
    pivot_longer(contains("precip"), 
                 names_to = "STATION", values_to = "PRECIP") |>
    group_by(Date) |>
    summarize(PRECIP = mean(PRECIP), .groups = "drop")
  
  
  # The "PRECIP" column should have units of inches
  # This is already the case for SRP and similar models
  # But for PRMS and similar models, the units must be converted
  if (model_dat_uses_si(model)) {
    
    # Convert the data in the "PRECIP" column from millimeters to inches
    datDF <- datDF |>
      mutate(PRECIP = convert_mm_to_in(PRECIP))
    
  }
  
  
  # Return 'datDF' afterwards
  return(datDF)
  
}



checkForValidKey <- function () {
  
  # If a key for USGS's API has been provided, use it in the request
  
  
  # Check if the user has provided a file containing a key
  apiPath <- getFromControl_RR("USGS_API_KEY")
  
  
  # If the field is empty, return NA
  if (is.na(apiPath)) {
    return(NA_character_)
  }
  
  
  # Otherwise, try to read in the file
  apiKey <- apiPath |>
    sharepointPathCheck(isFolder = FALSE) |>
    get_file()
  
  
  # Borrow the API key validation function from the CIMIS script
  functionStealer("W2_Russian_River/Scripts/RRW_004_CIMIS_API_Scraper.R",
                  "validateAPI")
  
  
  # Try to validate the API key
  validateAPI(apiKey, "USGS_API_KEY", provider = "USGS")
  
  
  # If no errors were detected, extract the first element in 'apiKey'
  # and return it
  return(apiKey |> unlist(use.names = FALSE) |> head(1))
  
}



requestUSGS <- function (stationID, startDate, endDate, 
                         limit = 50000, offset = 0, apiKey = NA_character_) {
  
  # Request daily average streamflow data from a USGS station
  
  # This function uses the new OCG API from USGS
  # (NWIS will be decommissioned over time)
  
  # A "GET" request will be sent, and data will be retrieved (in CSV format)
  
  
  # API documentation page
  # https://api.waterdata.usgs.gov/ogcapi/v0/
  
  # Sandbox
  # https://api.waterdata.usgs.gov/ogcapi/v0/openapi?f=html#/daily/getDailyFeature
  
  
  # NOTE
  
  # Parameter Code 00060 in the OCG API corresponds to 
  # discharge in cubic feet per second (cfs)
  
  # Statistic ID 00003 corresponds to average values ("mean")
  
  
  # Prepare the request URL first
  # (The "api_key" parameter will only be included if the user provided 
  #  a valid API key)
  requestURL <- paste0("https://api.waterdata.usgs.gov/ogcapi/v1/",
                       "collections/daily/items?",
                       "f=csv&lang=en-US",
                       if_else(is.na(apiKey), "", paste0("&api_key=", apiKey)),
                       "&limit=", limit, 
                       "&skipGeometry=false",
                       "&offset=", offset,  
                       "&datetime=", format(startDate, "%Y-%m-%d"), "T00:00:00Z",
                       URLencode("/", reserved = TRUE), 
                       format(endDate, "%Y-%m-%d"), "T12:31:12Z",
                       "&monitoring_location_id=USGS-", stationID,
                       "&parameter_code=00060&statistic_id=00003")
  
  
  # Wait a bit before proceeding
  Sys.sleep(1.1)
  
  
  # Submit the request
  req <- GET(requestURL)
  
  
  # Wait a bit again
  Sys.sleep(0.4)
  
  
  # Check for a successful request
  if (req$status_code != 200) {
    
    # Output the results of the request and the response's content
    cat("\n\n")
    print(req)
    cat("\n\n")
    print(content(req))
    cat("\n\n")
    
    
    # Send an error message too
    paste0("USGS HTTP Request Failed\n\n",
           "A GET request sent to USGS's server returned an error code of ", 
           req$status_code, ". This could be a problem with the request ",
           "and/or USGS's server. An excessive number of requests can ",
           "trigger an error too.\n\n",
           "Please investigate this issue.") |>
      errWrap() |>
      stop()
    
  } 
  
  
  # Extract the CSV result from 'req'
  usgsDF <- content(req)
  
  
  # If 'usgsDF' is NULL despite 'req' having a status code of 200, 
  # that generally means that no data is available for the requested time period
  if (is.null(usgsDF)) {
    
    # Return an empty tibble in that case
    return(tibble())
    
  }
  
  
  
  # If 'usgsDF' contains as many rows as specified in 'limit',
  # it may have hit the limit for the maximum number of returned rows
  if (nrow(usgsDF) == limit) {
    
    # Wait a bit before proceeding
    Sys.sleep(0.8)
    
    
    # Recursively call this function
    # Submit another request with the "offset" parameter incremented
    # Bind that result to this run's 'usgsDF'
    return(usgsDF |>
             bind_rows(requestUSGS(stationID, startDate, endDate, limit, 
                                   offset = offset + limit)) |>
             unique())
    
  }
  
  
  # Return 'usgsDF' otherwise
  return(usgsDF)
  
}



validateUSGS <- function (usgsDF) {
  
  # Validate a dataset containing streamflow values from a USGS gage
  
  # The values should be daily average discharge (in cfs)
  
  
  # First, confirm that 'usgsDF' contains the expected columns
  requiredCols <- tibble(NAME = c("time", "value", "unit_of_measure"),
                         TYPE = c("Date", "numeric", "character"))
  
  
  # Make sure the column type requirements are met too
  validate_parameter(usgsDF, class = "data.frame", 
                     col.names = requiredCols$NAME, col.types = requiredCols$TYPE,
                     datetime.is.date = FALSE)
  
  
  # Make sure the "unit_of_measure" column only contains "ft^3/s"
  if (length(unique(usgsDF$unit_of_measure)) != 1 ||
      anyNA(usgsDF$unit_of_measure) || 
      unique(usgsDF$unit_of_measure) != "ft^3/s") {
    
    # Output the unique values in this column first
    cat("\n\n")
    print(usgsDF$unit_of_measure |> unique())
    cat("\n\n")
    
    
    # Then display an error message
    paste0("\"unit_of_measure\" Variable Issue\n\n",
           "The \"unit_of_measure\" variable in the USGS gage dataset should ",
           "have only one possible value (\"ft^3/s\"). However, the column ",
           "contains something else. Its unique values were printed above. ",
           "Please investigate the dataset for errors.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # The "time" column in 'usgsDF' should not have any duplicate days
  if (length(unique(usgsDF$time)) != nrow(usgsDF)) {
    
    paste0("\"time\" Variable Issue\n\n",
           "The \"time\" variable in the USGS gage dataset should have one ",
           "row per day. However, at least one date appears to be duplicated ",
           "in the dataset. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Finally, to aid in processing the dataset, look for missing dates
  # Note which "YEAR-MONTH" pairs in the dataset are incomplete
  
  
  # There may be "NA" records in the dataset, so remove those first
  usgsDF <- usgsDF |>
    filter(!is.na(value))
  
  
  # Get a tibble of all dates between the first and last dates in 'usgsDF'
  # This will be used to identify gaps in 'usgsDF'
  dateDF <- tibble(DATE = seq(from = min(usgsDF$time),
                              to = max(usgsDF$time),
                              by = "days")) |>
    mutate(YEAR_MONTH = make_year_month_col(date = DATE, as.date = TRUE))
  
  
  # Filter 'dateDF' to dates that are missing from "time" in 'usgsDF'
  missingDF <- dateDF |>
    filter(!(DATE %in% usgsDF$time))
  
  
  # Add "YEAR_MONTH" to 'usgsDF' and another column that indicates whether
  # its month has a complete set of data
  # (Months that are *incomplete* will appear in 'missingDF')
  usgsDF <- usgsDF |>
    mutate(YEAR_MONTH = make_year_month_col(date = time, as.date = TRUE)) |>
    mutate(IS_COMPLETE_MONTH = YEAR_MONTH %notin% missingDF$YEAR_MONTH)
  
  
  # Return 'usgsDF' if there are no issues
  return(usgsDF)
  
}



compareGageAndModel <- function (usgsDF, gagDF, dirPath, gageID, gagPath,
                                 prismDF, datDF, model = "SRP") {
  
  # Compare the streamflow data in 'usgsDF' and 'gagDF' 
  
  # On both daily and monthly timescales, perform comparisons:
  #   (*) 1-year comparisons
  #   (*) 5-year comparisons
  #   (*) 10-year comparisons
  #   (*) Full dataset range comparisons
  
  # Produces plots and calculate statistical metrics too
  # (Nash-Sutcliffe efficiency, P-Bias, etc.)
  
  
  # Filter both 'usgsDF' and 'gagDF'
  # They need to contain data for the same dates
  modelDF <- gagDF[gagDF$DATE %in% usgsDF$time, ] |>
    arrange(DATE)
  
  gageDF <- usgsDF[usgsDF$time %in% modelDF$DATE, ] |>
    arrange(time)
  
  # 'modelDF' will hold the modeled streamflow data
  # 'gageDF' will contain the USGS gage discharge data
  
  
  # Then, merge the two together into one tibble
  # It will have daily streamflow data from both sources
  dailyDF <- left_join(gageDF |>
                         select(time, value, YEAR_MONTH, IS_COMPLETE_MONTH) |>
                         rename(DATE = time, GAGE = value),
                       modelDF |>
                         select(DATE, Flow) |>
                         rename(MODEL = Flow),
                       by = "DATE")
  
  
  # Make sure no "NA" values appear in 'dailyDF'
  if (anyNA(dailyDF)) {
    
    paste0("Failed to Combine Gage and Model Streamflow Data\n\n",
           "The script attempted to create a dataset with both USGS gage data ",
           "and modeled streamflow in the same data frame. However, \"NA\" ",
           "values occurred when combining the two tables. An unknown error ",
           "has occurred. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Adjust the units to match next 
  
  
  # The goal is daily values, so the units must be "per day"
  
  # If 'model' is "SRP", "SRPHM", or "RRIHM", the streamflow data has units 
  # of cubic feet per day (cfd)
  # If 'model' is "PRMS", the streamflow data is using cubic feet per second (cfs)
  
  # Either way, the gage data is using cubic feet per second (cfs) and must be converted
  
  
  # Adjust the units in "GAGE" and convert it to cfd
  # cfs * 60 s/min * 60 min/hr * 24 hr/day = cfd
  dailyDF <- dailyDF |>
    mutate(GAGE = GAGE |> convert_per_sec_to_per_day())
  
  
  # Whether the "MODEL" column must be adjusted too is specified here
  if (model_streamflow_output_is_per_second(model)) {
    
    # For models like PRMS, the streamflow output provides a daily average 
    # cubic feet per second, and that must be converted into "per day" 
    dailyDF <- dailyDF |>
      mutate(MODEL = MODEL |> convert_per_sec_to_per_day())
    
  }
  
  
  # After that, convert both "GAGE" and "MODEL" flows into acre-feet per day (AFD)
  # cfd * 1/43559.9 AF/ft^3 = AF/d
  dailyDF <- dailyDF |>
    mutate(GAGE = convert_cf_to_af(GAGE),
           MODEL = convert_cf_to_af(MODEL))
  
  
  # Prepare to generate plots and tables
  
  
  # First, create a new folder in the model "output" directory 
  # This will hold the data output by this function
  newDir <- prepNewDirectory(dirPath, 
                             paste0(dirPath, "/", model, "/output/", 
                                    gageID, "_Comparison"))
  
  
  # Once 'newDir' has been established, 
  # create plots and summary statistics for different timescales
  
  
  # First generate plots and a table for the full datasets
  statDF <- generatePlotsAndTable(dailyDF, newDir, "All", prismDF, datDF)
  
  
  # If the dataset contains at least one year of data, 
  # generate a one-year version too
  if (nrow(dailyDF) > 365) {
    
    statDF <- bind_rows(statDF,
                        generatePlotsAndTable(dailyDF, newDir, "1_yr",
                                              prismDF, datDF))
    
  }
  
  
  # If the dataset contains at least five years of data, 
  # generate a five-year version too
  if (nrow(dailyDF) > 365 * 5) {
    
    statDF <- bind_rows(statDF,
                        generatePlotsAndTable(dailyDF, newDir, "5_yr",
                                              prismDF, datDF))
    
  }
  
  
  # If the dataset contains at least ten years of data, 
  # generate a ten-year version too
  if (nrow(dailyDF) > 365 * 10) {
    
    statDF <- bind_rows(statDF,
                        generatePlotsAndTable(dailyDF, newDir, "10_yr",
                                              prismDF, datDF))
    
  }
  
  
  # Write 'statDF' to 'newDir'
  statDF |>
    writeOutput(paste0(newDir, "/Stat_Metrics_", gageID, ".csv"))
  
  
  # Save both 'usgsDF' and 'gagDF' to 'newDir' as well
  usgsDF |>
    writeOutput(paste0(newDir, "/USGS_Gage_Streamflow_", gageID, ".csv"),
                quietly = TRUE)
  
  gagDF |>
    writeOutput(paste0(newDir, "/", 
                       gagPath |> extract_filename() |> 
                         str_replace("\\.gag$", "_Processed.csv")),
                quietly = TRUE)
  
  
  # Finally, make a decision based on the values in 'statDF'
  
  # If something is extremely problematic, do NOT proceed with the workflow
  
  
  # Checking the entire data range, 
  # if the monthly streamflow NSE value is below 0.5, 
  # stop the script and flag it as an error
  # (Exceptions are made for PRMS streamflow gages)
  if (statDF$MONTHLY_RESULT[grepl("^Nash", statDF$METRIC) & 
                            statDF$TIMESCALE == "All" & statDF$SEASON == "All"] < 0.50 &&
      !(gageID %in% c("11461500", "11464000", "11465390", "11467000"))) {
    
    paste0("Unexpectedly Low Nash-Sutcliffe Result for Monthly Streamflow\n\n",
           "In a comparison with USGS gage data (ID \"", gageID, "\"), the ",
           "modeled streamflow values appear to be excessively different. ",
           "On a monthly timescale, the calculated Nash-Sutcliffe Efficiency is ",
           statDF$MONTHLY_RESULT[grepl("Nash", statDF$METRIC) & 
                                   statDF$TIMESCALE == "All"] |> 
             round(digits = 3), ". Please investigate this issue.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Return nothing
  return(invisible(NULL))
  
}



prepNewDirectory <- function (dirPath, newDir) {
  
  # Generate a new folder in the model "output" folder
  # It will contain data from this gage comparison
  
  # This function will be written generically for use in other scripts
  
  # Given a base folder path, 'newDir', check if that path already exists
  # If so, incrementally adjust the path name until a previously unused 
  # path is obtained
  
  
  # If the directory already exists, adjust the name to have a number at the end
  while (dir.exists(newDir)) {
    
    # If 'newDir' doesn't have any incrementing number in its name (e.g., "(#2)"),
    # add "_(#2)" to the directory name now
    if (!grepl("_\\(#[0-9]+\\)$", newDir)) {
      
      newDir <- paste0(newDir, "_(#2)")
      
      # (This situation happens only in the first iteration of this loop)
      
    } else {
      
      # If there's already an incrementing number in the folder name, 
      # extract it into 'dirNum'
      dirNum <- newDir |>
        str_extract("[0-9]+(?=\\)$)") |>
        as.numeric()
      
      
      # Increment the number
      dirNum <- dirNum + 1
      
      
      # Update the name in 'newDir' to have the new 'dirNum' instead
      newDir <- newDir |>
        str_replace("_\\(#[0-9]+\\)$",
                    paste0("_(#", dirNum, ")"))
      
    }
    
  } # End of loop to pick a name for the new gage folder
  
  
  # Create the new folder for the gage data comparisons
  dir.create(newDir)
  
  
  # Return the path 'newDir'
  return(newDir)
  
}



generatePlotsAndTable <- function (dailyDF, newDir, timescale, prismDF, datDF,
                                   dryMonths = 6:9) {
  
  # For the input timescale, produce plots and a table
  
  # Save the plots to 'newDir' and return the table as a tibble
  
  # These actions will be performed for both daily and monthly streamflow datasets
  
  # Precipitation data is included in some versions of these plots
  # (It can come from two different sources: Either PRISM or the input DAT file)
  
  # An additional plot is created at the end that plots just gage data 
  # vs model data in a scatterplot
  
  
  # Based on the value in 'timescale', apply a different filter to 'dailyDF'
  if (timescale == "1_yr") {
    
    # Keep only data from the past year
    cutoff <- max(dailyDF$DATE) - years(1)
    
    
    dailyDF <- dailyDF |>
      filter(DATE > cutoff)
    
    # This filter is for the last five years
  } else if (timescale == "5_yr") {
    
    cutoff <- max(dailyDF$DATE) - years(5)
    
    
    dailyDF <- dailyDF |>
      filter(DATE > cutoff)
    
    # This filter applies to the last ten years
  } else if (timescale == "10_yr") {
    
    cutoff <- max(dailyDF$DATE) - years(10)
    
    
    dailyDF <- dailyDF |>
      filter(DATE > cutoff)
    
  }
  
  
  # Next, create a monthly version of 'dailyDF' too
  # Use only complete months and rely on "YEAR_MONTH" to help group data
  
  # With data in acre-feet per day, summing the data by month will 
  # result in units of acre-feet per month
  monthlyDF <- dailyDF |>
    filter(IS_COMPLETE_MONTH) |>
    group_by(YEAR_MONTH) |>
    summarize(GAGE = sum(GAGE),
              MODEL = sum(MODEL))
  
  
  # After that, move on to the charts and statistics 
  
  # Start by generating plots
  # Use a separate function for that
  
  
  # Generate plots without any precipitation data
  dailyDF |>
    generateStreamflowPlot(paste0(newDir, "/Daily_Comparison_", 
                                  timescale, ".png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           is.daily = TRUE)
  
  monthlyDF |>
    generateStreamflowPlot(paste0(newDir, "/Monthly_Comparison_", 
                                  timescale, ".png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           is.daily = FALSE)
  
  
  # Then, use PRISM grid cell precipitation data
  dailyDF |>
    generateStreamflowPlot(paste0(newDir, "/Daily_Comparison_", 
                                  timescale, "_PRISM_Precip.png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           prismDF, is.daily = TRUE, precipType = "PRISM Avg")
  
  
  monthlyDF |>
    generateStreamflowPlot(paste0(newDir, "/Monthly_Comparison_", 
                                  timescale, "_PRISM_Precip.png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           prismDF, is.daily = FALSE, precipType = "PRISM Avg")
  
  
  # Try, precipitation data from the model's input DAT file next
  dailyDF |>
    generateStreamflowPlot(paste0(newDir, "/Daily_Comparison_", 
                                  timescale, "_DAT_Precip.png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           datDF, is.daily = TRUE, precipType = "DAT Avg")
  
  
  monthlyDF |>
    generateStreamflowPlot(paste0(newDir, "/Monthly_Comparison_", 
                                  timescale, "_DAT_Precip.png"),
                           yCol = c("GAGE", "MODEL"),
                           yColLegendName = c("Gage", "Model"),
                           datDF, is.daily = FALSE, precipType = "DAT Avg")
  
  
  # For 'dailyDF' only, create a modified Flow Duration Curve
  # (plotting the unique flow values and their percentiles)
  dailyDF |>
    generate_flow_duration_curve(paste0(newDir, "/FDC_", timescale, ".png"))
  
  
  # For 'monthlyDF' only, plot "GAGE" and "MODEL" in a scatterplot
  monthlyDF |>
    generateComparisonScatterplot(paste0(newDir, "/Monthly_Scatterplot_", 
                                         timescale, ".png"),
                                  xCol = "GAGE", yCol = "MODEL",
                                  xLab = "Gage Streamflow (AF/Month)",
                                  yLab = "Model Streamflow (AF/Month)")
  
  
  # After that, create a tibble that contains different statistical metrics
  statDF <- tibble("TIMESCALE" = timescale,
                   "SEASON" = "All", 
                   "METRIC" = c("Nash-Sutcliffe Efficiency",
                                "P-Bias",
                                paste0("Root Mean Square Error to ",
                                       "Standard Deviation Ratio"),
                                "Modified Kling-Gupta Efficiency",
                                "R Squared"),
                   "DAILY_RESULT" = NA_real_,
                   "DAILY_NOTES" = "--",
                   "MONTHLY_RESULT" = NA_real_,
                   "MONTHLY_NOTES" = "--")
  
  
  # Calculate statistical summaries for daily and monthly timescales
  statDF <- statDF |>
    calcMetrics(dailyDF, monthlyDF)
  
  
  # Prepare two additional versions of 'statDF'
  # There will be "dry-month" and "wet-month" versions based on the
  # months selected in 'dryMonths'
  statDF_Dry <- statDF |>
    mutate(SEASON = "Dry")
  
  
  statDF_Wet <- statDF |>
    mutate(SEASON = "Wet")
  
  
  # Create different versions of both 'dailyDF' and 'monthlyDF' too
  dryDaily <- dailyDF |>
    filter(month(DATE) %in% dryMonths)
  
  wetDaily <- dailyDF |>
    filter(month(DATE) %notin% dryMonths)
  
  dryMonthly <- monthlyDF |>
    filter(month(YEAR_MONTH) %in% dryMonths)
  
  wetMonthly <- monthlyDF |>
    filter(month(YEAR_MONTH) %notin% dryMonths)
  
  
  # Calculate the metrics in the dry and wet versions of 'statDF'
  statDF_Dry <- statDF_Dry |>
    calcMetrics(dryDaily, dryMonthly)
  
  statDF_Wet <- statDF_Wet |>
    calcMetrics(wetDaily, wetMonthly)
  
  
  # Similarly, for "dry-month" and "wet-month" metrics,  
  # add notes that specify which months are considered "dry" and "wet"
  dryStr <- month.abb[dryMonths] |> paste0(collapse = "; ")
  wetStr <- month.abb[-dryMonths] |> paste0(collapse = "; ")
  
  
  statDF_Dry <- statDF_Dry |>
    mutate(DAILY_NOTES = if_else(DAILY_NOTES == "--",
                                 dryStr,
                                 paste0(DAILY_NOTES, "; ", dryStr))) |>
    mutate(MONTHLY_NOTES = if_else(MONTHLY_NOTES == "--",
                                   dryStr,
                                   paste0(MONTHLY_NOTES, "; ", dryStr)))
  
  statDF_Wet <- statDF_Wet |>
    mutate(DAILY_NOTES = if_else(DAILY_NOTES == "--",
                                 wetStr,
                                 paste0(DAILY_NOTES, "; ", wetStr))) |>
    mutate(MONTHLY_NOTES = if_else(MONTHLY_NOTES == "--",
                                   wetStr,
                                   paste0(MONTHLY_NOTES, "; ", wetStr)))
  
  
  # Finally, combine 'statDF', 'statDF_Dry', and 'statDF_Wet'
  statDF <- statDF |>
    bind_rows(statDF_Dry, statDF_Wet)
  
  
  # Return 'statDF'
  return(statDF)
  
}



generateStreamflowPlot <- function (streamDF, writePath, yCol, 
                                    yColLegendName = "", 
                                    precipDF = NULL, is.daily = TRUE, 
                                    volUnit = "AF", precipUnit = "in", 
                                    precipType = "PRISM Avg",
                                    extraYLabelFragment = "") {
  
  # Generate a plot for 'streamDF' 
  # It can contain either daily or monthly streamflow data
  
  # 'yCol' should contain the name of the streamflow column
  # If there are multiple streamflow lines being plotted, 'yCol' should have
  # multiple names
  
  # 'yColLegendName' should contain the labels for the streamflow column(s)
  # (This is used in a legend if multiple streamflow lines are plotted)
  
  # 'precipDF', which generally contains precipitation data for the same period,
  # will be included as bars in the graph (if it isn't NULL)
  
  # 'extraYLabelFragment' can be used to add text to the primary y-axis
  # (after "Daily" or "Monthly" in the label)
  
  
  # Make sure 'yCol' and 'yLabel' have matching lengths
  if (length(yCol) != length(yColLegendName)) {
    
    paste0("Streamflow Dataset Label Mismatch\n\n",
           "For each streamflow line being plotted, there must be a ",
           "corresponding entry in 'yColLegendName'. However, the lengths of ",
           "'yCol' and 'yColLegendName' do not match up (", length(yCol), " vs ", 
           length(yColLegendName), "). Please correct this issue.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # This function is currently setup for at most three streamflow lines at a time
  if (length(yCol) > 3 || length(yColLegendName) > 3) {
    
    paste0("Function Update Required\n\n",
           "`generateStreamflowPlot` was only designed for at most three ",
           "simultaneous streamflow lines in a plot. Please adjust it if ",
           "more lines are desired.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Make sure 'yCol' matches names in 'streamDF'
  if (!all(yCol %in% names(streamDF))) {
    
    cat("\n\n")
    cat("Missing Column(s):\n")
    print(yCol[which(!(yCol %in% names(streamDF)))])
    cat("\n\n")
    
    paste0("Streamflow Dataset Missing Column(s)\n\n",
           "The column names specified in 'yCol' (", vec2QuotedStr(yCol), ") ",
           "must exist in 'streamDF'. However, this was not the case. Please ",
           "correct this issue.") |>
      errWrap() |>
      stop()
    
    # The streamflow columns in 'yCol' must be numeric or integer variables
  } else if (!all(streamDF[yCol] |> 
                  map_lgl(~ class(.) %in% c("numeric", "integer")))) {
    
    cat("\n\n")
    cat("Is a Numeric Column?\n")
    print(streamDF[yCol] |> 
            map_lgl(~ class(.) %in% c("numeric", "integer")))
    cat("\n\n")
    
    
    paste0("Non-Numeric Streamflow Column(s)\n\n",
           "The column names specified in 'yCol' (", vec2QuotedStr(yCol), ") ",
           "must be numeric- or integer-type columns in 'streamDF'. However, ",
           "this was not the case. Please correct this issue.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # If 'precipDF' was provided as input, adjust it to the bounds of 'streamDF'
  if (!is.null(precipDF)) {
    
    # For daily streamflow, filter 'precipDF' to the same range as 'streamDF'
    if (is.daily) {
      
      # Rename "Date" to "DATE" in order to match 'streamDF'
      precipDF <- precipDF |>
        filter(Date >= min(streamDF$DATE) & Date <= max(streamDF$DATE)) |>
        rename(DATE = Date)
      
      
      # Then, filter 'streamDF' to match the date range in 'precipDF'
      streamDF <- streamDF |>
        filter(DATE >= min(precipDF$DATE) & DATE <= max(precipDF$DATE))
      
      
      # Otherwise, for monthly streamflow, 
      # the procedure is a little more complicated
    } else {
      
      # Convert 'precipDF' into a monthly timescale using a "YEAR_MONTH" column
      precipDF <- precipDF |>
        mutate(YEAR_MONTH = make_year_month_col(date = Date, as.date = TRUE)) |>
        filter(YEAR_MONTH >= min(streamDF$YEAR_MONTH) & 
                 YEAR_MONTH <= max(streamDF$YEAR_MONTH)) |>
        group_by(YEAR_MONTH) |>
        summarize(PRECIP = sum(PRECIP), .groups = "drop")
      
      
      # Then, filter 'streamDF' to match the date range in 'precipDF'
      streamDF <- streamDF |>
        filter(YEAR_MONTH >= min(precipDF$YEAR_MONTH) & 
                 YEAR_MONTH <= max(precipDF$YEAR_MONTH))
      
    }
    
  }
  
  
  # If every value for "PRECIP" in 'precipDF' is 0, treat it as NULL
  if (!is.null(precipDF) && all(precipDF$PRECIP == 0)) {
    
    precipDF <- NULL
    
  }
  
  
  # If daily streamflow will be plotted, the x-axis will be the "DATE" column
  # Otherwise, for monthly streamflow, it is the "YEAR_MONTH" column
  xCol <- if_else(is.daily, "DATE", "YEAR_MONTH")
  
  
  # Make sure this column exists in 'streamDF' too
  if (!(xCol %in% names(streamDF))) {
    
    paste0("Streamflow Dataset Missing Expected Column\n\n",
           "Because ", if_else(is.daily, "daily", "monthly"), " streamflow ",
           "will be plotted, this function expected the input data frame ",
           "to contain the column \"", xCol, "\". However, it was not found. ",
           "Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # The selected 'xCol' column in 'streamDF' should be a "Date" type variable
  if (is.null(class(streamDF[[xCol]])) || "Date" %notin% class(streamDF[[xCol]])) {
    
    paste0("Streamflow Dataset Column Type Issue\n\n",
           "To plot ", if_else(is.daily, "daily", "monthly"), " streamflow, ",
           "this function uses the column \"", xCol, "\". However, it is not ",
           "a \"Date\" type variable. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Get the limits for the y-axis (streamflow)
  yBounds <- streamDF[yCol] |>
    range()
  
  
  # Prepare the label for the y-axis too
  yLabel <- paste0(if_else(is.daily, "Daily ", "Monthly "),
                   extraYLabelFragment, 
                   "Streamflow (", volUnit, "/",
                   if_else(is.daily, "Day", "Month"), ")")
  
  
  # If 'precipDF' was provided, a label will be needed for a secondary y-axis too
  if (!is.null(precipDF)) {
    
    yLabel2 <- paste0(if_else(is.daily, "Daily ", "Monthly "),
                      "Precipitation (", precipUnit, "/",
                      if_else(is.daily, "Day", "Month"), ")")
    
  }
  
  
  # The graph can contain vertical bars at missing dates
  # Identify them using a new variable
  if (is.daily) {
    
    # For daily streamflow, get the dates that are missing in 'streamDF'
    missingDF <- tibble(DATE = seq(from = min(streamDF$DATE),
                                   to = max(streamDF$DATE),
                                   by = "days")) |>
      filter(!(DATE %in% streamDF$DATE))
    
    # For monthly streamflow charts, get the missing "YEAR_MONTH" pairs instead
  } else {
    
    missingDF <- tibble(DATE = seq(from = min(streamDF$YEAR_MONTH),
                                   to = max(streamDF$YEAR_MONTH),
                                   by = "days")) |>
      mutate(YEAR_MONTH = make_year_month_col(date = DATE, as.date = TRUE)) |>
      filter(!(YEAR_MONTH %in% streamDF$YEAR_MONTH)) |>
      select(YEAR_MONTH) |> unique()
    
  }
  
  # Either way, 'missingDF' will be a single-column tibble containing a 
  # "Date" type variable ("DATE" or "YEAR_MONTH")
  
  
  # The next step is to design the plots
  
  # The setup differs depending on whether 'precipDF' is present
  
  
  # For 'precipDF', to have vertical bars coming down from the top, 
  # both y-axes must be reversed
  
  # That means that transformations are necessary to get the streamflow data
  # back into the correct position (i.e., back to having zero at the bottom)
  
  
  # Start by initializing 'streamPlot' with all customizations that are SHARED
  # between the two options (i.e., with and without 'precipDF')
  streamPlot <- ggplot(streamDF) +
    
    xlab("Date") + ylab(yLabel) +
    # Axis labels
    
    scale_x_date(date_labels = if_else(nrow(streamDF) < 365 * 5, "%Y-%m", "%Y")) +
    # Set the appearance of the x-axis date labels (see more details below)
    
    coord_cartesian(ylim = yBounds) +
    # Limit the chart's y-axis to the values in 'yBounds'
    
    theme_gray(base_size = 20)
  # Set the default font size to "20" units instead of "11"
  
  
  # The x-axis labels use either "Year-Month" or "Year" depending on the size
  # of 'streamDF' 
  
  # For daily data, plots with at least 5 years worth of data use just
  # years in their labels; smaller plots use "Year-Month"
  
  # For monthly data, essentially all cases use "Year-Month" ('streamDF' 
  # would need at least 365 * 5 = 1825 months of data to switch its labels)
  
  
  # There is one more setting that can be added right now, but it is dependent
  # on the number of streamflow lines being plotted
  
  # These are the planned colors of the streamflow lines
  colOptions <- c("blue", "red", "green")[1:length(yCol)]
  
  # If there's only one line, the first entry of 'colOptions' will be used only
  
  # `generateStreamflowPot` is currently setup to handle at most three 
  # simultaneous streamflow lines
  
  # That's because 'colOptions' has only three colors in it!
  # To support more streamflow lines, more colors need to be added
  
  
  # If there are multiple streamflow lines in the plot, add a legend too 
  # Use the "color" attribute and 'colOptions' to set that up
  if (length(yCol) > 1) {
    
    # Set the colors of the streamflow lines (plus the name of their legend)
    streamPlot <- streamPlot +
      guides(color = guide_legend(title = "Flow Type")) +
      scale_color_manual(values = colOptions |> set_names(yColLegendName))
    
  }
  
  
  # All of these settings are shared in both versions of 'streamPlot'
  
  # The next set of edits are dependent on 'precipDF' 
  
  
  # First handle the (simpler) case when 'precipDF' is NOT present
  if (is.null(precipDF)) {
    
    # In this case, the only components missing from 'streamPlot' 
    # are the actual streamflow lines themselves
    
    # Iterate through the streamflow lines
    for (i in 1:length(yCol)) {
      
      # Update 'streamPlot' by generating a string containing R code
      exeStr <- paste0("streamPlot <- streamPlot + ",
                       "geom_line(mapping = aes(x = ", xCol, ", ",
                       "y = ", yCol[i], 
                       if_else(length(yCol) > 1,
                               paste0(", color = \"", yColLegendName[i],
                                      "\")"),
                               paste0("), color = \"", colOptions[1], "\"")),
                       ", lwd = 0.8",
                       if_else(i > 1, ", linetype = 2, alpha = 0.6", ""), 
                       ")")
      
      # Note: For "color", if there is only one streamflow line being plotted,
      #       that color is specified directly (through 'colOptions')
      #
      #       Otherwise, if there are multiple streamflow lines, the legend 
      #       entry is referenced
      #       (The legend was setup in the earlier conditional statement)
      #
      #       In that conditional statement, both `guides` and 
      #       `scale_color_manual` were setup to use the streamflow lines' 
      #       colors as a legend (so the actual color assignments are in 
      #       `scale_color_manual`)
      
      
      # Next, execute the string to update 'streamPlot'
      eval(parse(text=exeStr))  
      
      # The string that was executed as R code is mostly equivalent to this: 
      
      # streamPlot <- streamPlot +
      #   
      #   geom_line(mapping = aes(x = get(xCol), y = get(yCol[i]), 
      #                           color = if_else(length(yCol) > 1,
      #                                           yColLegendName[i],
      #                                           colOptions[1])), 
      #             lwd = 0.8)
      
      # Why is it done through a string? It's because `ggplot` is lazy.
      
      # The value 'i' is changing in each iteration, but `ggplot` is not 
      # keeping track of what 'i' is in each step
      
      # At the very end, it finally checks 'i', and now 'i' is equal to
      # the last value in the loop (i.e., whatever the length of 'yCol' is). 
      # For every line. 
      
      # With this executed string, the values that are picked in iteration 'i'
      # are correctly applied 
      
      # The actual recommended method of handling this is reshaping the data
      # to be longer and using a grouping column to distinguish between 
      # streamflow values from different sources
      
      # However, since linetypes and alpha will differ between the lines,
      # they would appear as part of the legends for those parameters by 
      # default. Other components of the chart will use those same parameters
      # in creating their own legends, so it would create a mess to handle
      # all of that. While not ideal, this approach avoids that pitfall. 
      
    }
    
    
    # The alternative scenario occurs if 'precipDF' is present
  } else {
    
    # Prepare 'streamPlot' with a more complicated approach
    
    # We have to reverse the y-axes to make the precipitation columns come down
    # from the top
    
    # We can't just do this to one axis, and if we try to flip the precipitation
    # data from a regular set of axes, the columns will not draw correctly
    
    # So we have to reverse all the y-axes first, and it will be easier to 
    # reverse the streamflow lines back to a normal appearance
    
    
    # A requirement of this approach is that the primary y-axis breaks 
    # will have to be set manually
    
    # We want nice roundish numbers as the axis breaks
    # However, `ggplot` will default to nice breaks for the reversed primary axis
    
    # When we transform the primary y-axis back into a normal ordering (i.e.,
    # with zero at the bottom), the corresponding values at the axis breaks 
    # will not be nice numbers
    
    # This function will get us nice numbers on the post-transformation axis
    breakVals <- getNiceAxisBreaks(yBounds[2], yBounds[1])
    
    
    # After that, get the extreme values in 'precipDF'
    precipRange <- range(precipDF$PRECIP)
    
    
    # Prepare the chart next
    
    
    # Start with the streamflow data
    # Again, a loop will be used in case there are multiple streamflow lines
    for (i in 1:length(yCol)) {
      
      # Update 'streamPlot' by generating a string containing R code
      exeStr <- paste0("streamPlot <- streamPlot + ",
                       "geom_line(mapping = aes(x = ", xCol, ", ",
                       "y = yBounds[2] + yBounds[1] - ", yCol[i], 
                       if_else(length(yCol) > 1,
                               paste0(", color = \"", yColLegendName[i],
                                      "\")"),
                               paste0("), color = \"", colOptions[1], "\"")),
                       ", lwd = 0.8",
                       if_else(i > 1, ", linetype = 2, alpha = 0.6", ""), 
                       ")")
      
      # The gage data will be coming from the top down, and this transformation
      # to the "y" variable using 'yBounds' will correct it to appear as if 
      # it came from the bottom up instead
      
      # If subsequent lines will be included in 'streamPlot', they will be
      # slightly different
      
      
      # Next, execute the string to update 'streamPlot'
      eval(parse(text=exeStr))  
      
      
      # 'exeStr' is mostly equivalent to this:
      # 
      # streamPlot <- streamPlot +
      #   
      #   geom_line(mapping = aes(x = get(xCol), 
      #                           y = yBounds[2] + yBounds[1] - get(yCol[i]), 
      #                           color = if_else(length(yCol) > 1, 
      #                                           yColLegendName[i],
      #                                           colOptions[1])), 
      #             lwd = 0.8)
      
    }
    
    
    # Add the precipitation data next
    # (This is unaffected by the number of streamflow lines)
    streamPlot <- streamPlot + 
      
      geom_col(data = precipDF, 
               mapping = aes(x = get(xCol), 
                             y = PRECIP * diff(yBounds) / diff(precipRange), 
                             fill = precipType), 
               width = setPrecipColumnWidths(is.daily, nrow(precipDF)), 
               alpha = 0.35) +
      # Set precipitation values next--a transformation maps the precipitation
      # data to the same scale as the streamflow data (see more details below)
      # Its color is setup to appear in a legend, the width of each column is 
      # determined in a separate function, and the columns are set to be mostly
      # transparent
      
      guides(fill = guide_legend(title = "Precipitation")) + 
      scale_fill_manual(values = c("#0081FF") |> set_names(precipType)) + 
      # Set the colors of the precipitation columns (and the name of their legend)
      
      scale_y_reverse(breaks = breakVals, 
                      labels = ~ yBounds[2] + yBounds[1] - .,
                      sec.axis = 
                        sec_axis(~ . * diff(precipRange) / diff(yBounds), 
                                 name = yLabel2))
    # This is what actually flips the y-axis to come down from the top
    # 
    # The breaks are set using 'breakVals' (described earlier)
    # 
    # The labels have a transformation applied so that they reflect the
    # bottom-up streamflow data correctly (and their numbers are actually 
    # nice thanks to the efforts in creating 'breakVals')
    # 
    # The secondary y-axis for precipitation is also setup here
    # 
    # Its values *should* come from the top down, so the default axis values
    # will already be nice numbers
    # 
    # The only requirement is specifying the transformation correctly 
    # (since all secondary y-axes are purely decorative, and the data is 
    #  actually still plotted relative to the streamflow axis)
    # 
    # This is why a transformation was applied to the precipitation data in
    # the `geom_col` call
    # 
    # The data was rescaled to follow the reversed streamflow axis properly
    # 
    # The secondary axis has the opposite of this transformation so that 
    # the streamflow y-axis values can be rescaled in the secondary y-axis and 
    # properly reflect the original precipitation values
    # 
    
    
    # ...Who knew the plotting would get so complicated? (>.<)
    
    # To summarize, the streamflow and precipitation values are a lie
    # As are both y-axes' labels
    
    # The streamflow lines and precipitation columns get their values 
    # by assuming that y = 0 is at the top of the graph
    
    # This is still true
    
    # However, their values have been rescaled to create the illusion that: 
    # (1) the streamflow data is coming from the bottom
    # (2) the precipitation data is relative to the secondary axis
    
    
    # The formula applied to the streamflow data made it so that the values we 
    # want to show are indeed scaled correctly (and relative to the bottom of 
    # the graph--as if y = 0 was at the bottom of the plot!)
    
    # Meanwhile, the main y-axis labels are also reversing the y-axis reverse, 
    # with breaks in the graph set at "nice numbers" when considered from the 
    # bottom-up (i.e., y = 0 at the bottom of the plot)
    
    # These breaks are likely ugly if we consider their "true" top-down values
    
    # And the precipitation data is intended to be top-down, but it is plotted
    # against the streamflow data's y-axis, which has a different scaling
    
    # So the precipitation data is transformed (mapping its extremes to the 
    # extremes of the streamflow data)
    
    # Then, to support this illusion, the labels have the reverse of that 
    # transformation applied (scaling the streamflow y-axis values to the  
    # precipitation values' actual range)
    
    # In this case, since we are maintaining the top-down axis labeling, the
    # breaks set by `ggplot` end up being nice numbers for the precipitation
    # values
    
  }
  
  
  # Regardless of whether 'precipDF' is present, consider incorporating 
  # missing data into the plot (if there are any)
  if (nrow(missingDF) > 0) {
    
    streamPlot <- streamPlot +
      
      geom_col(data = missingDF, 
               mapping = aes(x = get(xCol), y = yBounds[2], alpha = "")) +
      # Use the dates in 'missingDF' and set the "y" values to the maximum 
      # possible streamflow values for the dataset 
      # (Regardless of whether the y-axis is reversed, these columns will 
      #  extend across the entirety of the graph)
      
      scale_alpha_manual(values = 0.2) + 
      guides(alpha = guide_legend(title = "Missing Data"))
    # Use the transparency "alpha" parameter and create a legend for missing data
    
  }
  
  
  # Next, save 'streamPlot' to a file
  
  # The size of the chart should partially depend on the number of records
  
  
  # If the dates in 'streamDF' cover a period of more than 5,000 days, 
  # a larger chart is needed
  if (difftime(max(streamDF[[xCol]]), min(streamDF[[xCol]]), 
               units = "days") > 5000) {
    
    widthFactor <- 10
    heightFactor <- 8
    
    # Otherwise, a smaller dataset can use a smaller chart area
  } else {
    
    widthFactor <- 8
    heightFactor <- 6
    
  }
  
  
  # Save 'streamPlot' to 'writePath'
  streamPlot |>
    save_chart(writePath, width.factor = widthFactor, height.factor = heightFactor)
  
  
  # Return nothing
  return(nothing())
  
}



getNiceAxisBreaks <- function (yMax, yMin = 0) {
  
  # Get a couple of nice numbers to use as breakpoints in the primary y-axis
  # (This is for the streamflow data)
  
  # Since the y-axis will start out reversed, the data will be transformed
  # to restore its appearance
  
  # We want nice values for the axis after that transformation is applied
  
  
  # The first step is to find a couple of nice breaks for the normal y-axis
  
  
  # Get the number of digits in the maximum possible y-axis value
  numDigits <- yMax |> round() |> nchar()
  
  
  # Get a nice number divisible by 10 that bounds 'yMax'
  maxNiceBound <- ceiling(yMax / 10^(numDigits - 1)) * 10^(numDigits - 1)
  
  # This formula rounds up to a nice round number
  
  # For example, "2100" and "2900" become "3000"
  # Or "156" and "104" become "200"
  
  # In the case of "2100" and "104", though, 'maxNiceBound' would be too high
  # of a value to use
  
  # Consider how "far along" 'yMax' is between 'maxNiceBound' and one increment
  # down (e.g., "1000" vs "2000" or "80" vs "90")
  
  # If 'yMax' is closer to a nearby nice breakpoint, set 'maxNiceBound' to
  # that other value instead
  
  # For example, "104" is closer to "100" than "200", so use that instead
  # Or, for "140", use "150" instead of "200"
  
  
  # If 'yMax' is less than 25% of the way to 'maxNiceBound', 
  if (yMax < maxNiceBound - 7.5 * 10^(numDigits - 2)) {
    
    # Use one increment lower for 'maxNiceBound'
    maxNiceBound <- maxNiceBound - 10^(numDigits - 1)
    
    # If 'yMax' is closer to the halfway point to 'maxNiceBound'
  } else if (yMax < maxNiceBound - 4 * 10^(numDigits - 2)) {
    
    # Use half an increment lower for 'maxNiceBound'
    maxNiceBound <- maxNiceBound - 5 * 10^(numDigits - 2)
    
  }
  
  
  # Look at 'yMin' next
  
  
  # Look at the difference between 'yMax' and 'yMin' 
  # Find a nearby "nice" starting point for the axis that respects the difference
  # in scale between these two values
  numDigits <- (yMax - yMin) |> round() |> nchar()
  
  
  # Find a number divisible by 10 that is close to (but less than) 'yMin'
  minNiceBound <- floor(yMin / 10^(numDigits - 1)) * 10^(numDigits - 1)
  
  
  # Based on the value of 'minNiceBound' and 'maxNiceBound', 
  # find a preferable number of breaks to include in the y-axis
  numBreaks <- 1:5 |>
    map_lgl(~ (maxNiceBound - minNiceBound) %% . == 0) |>
    which() |> max()
  
  # Considering the numbers 1 through 5, find which numbers divide cleanly with 
  # the chosen values for 'maxNiceBound' and 'minNiceBound'
  
  # After that, the maximum number among those options
  # That will be the number of axis breaks to include in the dataset
  
  
  # The actual final break values are determined here
  breakVals <- seq(from = minNiceBound, 
                   to = maxNiceBound, 
                   length.out = numBreaks)
  
  
  # The numbers in 'breakVals' should be nice round numbers
  
  # However, if these values were input directly into the chart,
  # the labels would not be clean still once the data is rescaled back into
  # a regular primary y-axis
  
  
  # Instead, pretend that 'breakVals' contains the post-transformation 
  # y-axis break values
  
  # To get the actual values to input into the chart, apply the reverse of 
  # normal transformation rescale (though its formulation is the same in both 
  # directions)
  revBreaks <- yMax + yMin - breakVals
  
  
  # Now, 'revBreaks' contains the "pre-transformation" breakpoints
  
  # If we applied these breaks without transforming the streamflow data back
  # from the reversed y-axis, the axis would have some not-so-pretty numbers
  
  # But, post-transformation, we would get the nice round numbers in 'breakVals'
  
  
  # Example: 
  
  # If 'breakVals' had nice numbers like "0", "50", and "100", these would be
  # the numbers we would see after flipping the reversed streamflow data back
  # to normal
  
  # But 'revBreaks' is what would go into the plot 
  
  # If the maximum and minimum streamflow values were "88" and "0", then
  # 'breakVals' would contain "88", "38", and "-12"
  
  # These values will be input into the plot, and after reversing the streamflow
  # data back to normal, we would also have to transform the axis  
  
  # The result of applying the transformation ('yMax' + 'yMin' - 'val') would
  # be "0", "50", and "100"--the nice numbers we wanted in the first place
  
  
  # Return these reversed breaks
  return(revBreaks)
  
}



setPrecipColumnWidths <- function (is.daily, numRecords) {
  
  # Depending on the size and type of the precipitation dataset,
  # use a different column width in the plots
  
  # It would be best to keep column widths at "1.0" (their true size),
  # but they become really hard to see in larger plots
  
  # For monthly data, the columns are more spaced out too
  # (since they are technically plotted on the first of each month)
  # Larger columns help with that
  
  
  # If daily precipitation data is plotted
  if (is.daily) {
    
    # 1 year or less of data
    if (numRecords <= 365) {
      
      return(1)
      
      # 5 years or less of data
    } else if (numRecords <= 365 * 5) {
      
      return(1.5)
      
      # 10 years or less of data
    } else if (numRecords <= 365 * 10) {
      
      return(2.8)
      
      # More than 10 years of data
    } else {
      
      return(3.8)
      
    }
    
    # Otherwise, for monthly precipitation,
  } else {
    
    # 2 years of data or less
    if (numRecords <= 12 * 2) {
      
      return(1.5)
      
      # 5 years of data or less
    } else if (numRecords <= 12 * 5) {
      
      return(3)
      
      # 10 years of data or less
    } else if (numRecords <= 12 * 10) {
      
      return(4.5)
      
      # More than 10 years of data
    } else {
      
      return(5.5)
      
    }
    
  }
  
}



generateComparisonScatterplot <- function (monthlyDF, writePath, xCol, yCol,
                                           xLab = "", yLab = "") {
  
  
  # Generate a scatterplot that compares streamflow data for the same month
  # The x-axis will contain one flow source, and the y-axis will plot the other 
  
  # A dashed line will be added in the middle to differentiate between
  # model under-predictions and over-predictions
  
  
  # Before making the plot, check which of the two datasources ('xCol' or 'yCol') 
  # has the largest value
  # This will determine which column is used to create the dashed line
  if (max(monthlyDF[xCol]) > max(monthlyDF[yCol])) {
    
    lineSource <- xCol
    
  } else {
    
    lineSource <- yCol
    
  }
  
  
  # Also get the extreme values among 'xCol' and 'yCol'
  # The limits for the x-axis and y-axis must be the same for the dashed line
  # to produce the proper effect (i.e., dividing the chart into sections for
  # over-predictions and under-predictions)
  chartLim <- c(monthlyDF[xCol], monthlyDF[yCol]) |>
    range()
  
  
  # Prepare the scatterplot with bisecting dashed line
  comparisonPlot <- monthlyDF |>
    
    ggplot() +
    
    geom_point(mapping = aes(x = get(xCol), y = get(yCol)), color = "blue") +
    # Plot 'xCol' and 'yCol' as a scatterplot with blue dots
    
    geom_line(mapping = aes(x = get(lineSource), y = get(lineSource)),
              linetype = 2, color = "black", lwd = 1) + 
    # Plot the dividing line as a black dashed line with a slightly increased
    # linewidth 
    
    coord_cartesian(xlim = chartLim, ylim = chartLim) + 
    # Make the x-axis and y-axis have the same bounds
    
    labs(x = xLab, y = yLab) +
    # Apply 'xLab' and 'yLab' as the axis labels
    
    theme_gray(base_size = 20)
  # Set the base font size to 20 units
  
  
  # 'comparisonPlot' now contains the desired chart specifications
  # The last step is to save it to 'writePath'
  comparisonPlot |>
    save_chart(writePath, width.factor = 8, height.factor = 6)
  
  
  # Return nothing
  return(nothing())
  
}



calcMetrics <- function (statDF, dailyDF, monthlyDF) {
  
  # Calculate five different statistical metrics on daily and monthly timescales
  
  # There should be a "METRIC" column in 'statDF' that identifies different measures
  # (Nash-Sutcliffe, P-Bias, etc.)
  
  # The "DAILY_RESULT" and "MONTHLY_RESULT" columns will be updated with calculations
  # based on the value present in "METRIC" for each row
  
  # "DAILY_NOTES" and "MONTHLY_NOTES" columns are required too for P-Bias 
  # (to help clarify "overestimation" and "underestimation")
  
  
  # Calculate the daily results first
  if (nrow(dailyDF) > 0) {
    
    statDF <- statDF |>
      mutate(DAILY_RESULT = 
               case_when(
                 grepl("^Nash", METRIC) ~ calc_nse(dailyDF$GAGE, dailyDF$MODEL),
                 grepl("^P.Bias$", METRIC) ~ calc_pbias(dailyDF$GAGE, dailyDF$MODEL),
                 grepl("^Root", METRIC) ~ calc_rsr(dailyDF$GAGE, dailyDF$MODEL),
                 grepl("^Modif", METRIC) ~ calc_mkge(dailyDF$GAGE, dailyDF$MODEL),
                 grepl("^R Sq", METRIC) ~ calc_r_sqrd(dailyDF$GAGE, dailyDF$MODEL),
                 .default = NA_real_
               ))
    
    
    # For P-Bias, add to the "DAILY_NOTES" column whether the result is an
    # overprediction or underprediction 
    # (this interpretation varies depending on the exact P-Bias formula used)
    if ("P-Bias" %in% statDF$METRIC) {
      
      statDF$DAILY_NOTES[statDF$METRIC == "P-Bias"] <- 
        calc_pbias(dailyDF$GAGE, dailyDF$MODEL) |> 
        attributes() |> pluck(1)
      
    }
    
    # If no data is available, simply set the result values to "NA"
  } else {
    
    statDF$DAILY_RESULT <- NA_real_
    
  }
  
  
  # Do a similar procedure with the monthly values
  if (nrow(monthlyDF) > 0) {
    
    statDF <- statDF |>
      mutate(MONTHLY_RESULT = 
               case_when(
                 grepl("^Nash", METRIC) ~ calc_nse(monthlyDF$GAGE, monthlyDF$MODEL),
                 grepl("^P.Bias$", METRIC) ~ calc_pbias(monthlyDF$GAGE, monthlyDF$MODEL),
                 grepl("^Root", METRIC) ~ calc_rsr(monthlyDF$GAGE, monthlyDF$MODEL),
                 grepl("^Modif", METRIC) ~ calc_mkge(monthlyDF$GAGE, monthlyDF$MODEL),
                 grepl("^R Sq", METRIC) ~ calc_r_sqrd(monthlyDF$GAGE, monthlyDF$MODEL),
                 .default = NA_real_
               ))
    
    
    # Once again, for P-Bias, specify in the "MONTHLY_NOTES" column whether 
    # the result is an overprediction or underprediction 
    # (this interpretation varies depending on the exact P-Bias formula used)
    if ("P-Bias" %in% statDF$METRIC) {
      
      statDF$MONTHLY_NOTES[statDF$METRIC == "P-Bias"] <- 
        calc_pbias(monthlyDF$GAGE, monthlyDF$MODEL) |> 
        attributes() |> pluck(1)
      
    }
    
    # If no data is available, all metrics should be "NA"
  } else {
    
    statDF$MONTHLY_RESULT <- NA_real_
    
  }
  
  
  # Return 'statDF'
  return(statDF)
  
}



generate_flow_duration_curve <- function (dailyDF, writePath) {
  
  # Generate a Flow Duration Curve
  
  # The standard definition uses exceedance probabilities on the x-axis
  # (this is the approximate probability of a greater or equal value being observed)
  
  # Instead, this function uses percentile ranks (based on the total number of 
  # smaller values divided by the number of observations minus one)
  
  # These ranks will be calculated separately for both model and gage values
  
  # Then, on a logarithmic graph, the ranks and streamflow values will be plotted 
  
  
  # Data Validation
  validate_parameter(dailyDF, class = "data.frame",
                     col.names = c("DATE", "GAGE", "MODEL"),
                     col.types = c("Date", "numeric", "numeric"))
  
  validate_parameter(writePath, type = "character", length = 1)
  
  
  # Create two intermediate data frames for "GAGE" and "MODEL"
  # Each one will have the streamflow data and the calculated percentile ranks
  gageDF <- dailyDF |>
    reformat_by_flow_percentile("GAGE")
  
  modelDF <- dailyDF |>
    reformat_by_flow_percentile("MODEL")
  
  # These data frames drop everything from 'dailyDF' except "GAGE" or "MODEL"
  # Then, a "RANK" column is developed using the remaining column
  # After that, duplicate rows are removed from the data frame using `unique`
  # "GAGE" and "MODEL" are renamed to a generic shared name ("FLOW")
  # Then, a new column called "TYPE" is added to preserve the identity of the data
  
  
  # Next, 'gageDF' and 'modelDF' will be combined again into one data frame
  combinedDF <- bind_rows(gageDF, modelDF)
  
  # There are three columns in this data frame:
  #  (*) "TYPE" distinguishes between "GAGE" and "MODEL" data
  #  (*) "FLOW" gives the daily streamflow value (either modeled or measured)
  #  (*) "RANK" gives the ranking of "FLOW" (relative to either modeled or gage values)
  
  
  # Using these values, a Flow Duration Curve can be constructed
  
  
  # To help with the chart, prepare the labels and colors in advance
  xLab <- paste0("Percentile  [", min(dailyDF$DATE), " to ", max(dailyDF$DATE), "]")
  yLab <- "Flow (AF/d)  [LOG-10]"
  
  # The percentile rank will be plotted on the x-axis
  # This label will also mention the range of dates used to construct the plot
  #
  # The streamflow will be plotted on a base-10 logarithmic scale on the y-axis
  
  
  # Set the planned colors for the streamflow values too
  flowColors <- c("GAGE" = "blue", "MODEL" = "red")
  
  # Gage data will be blue, and model values will be red
  
  
  # Use these labels to construct the initial appearance of the Flow Duration Curve
  plot <- combinedDF |>
    ggplot() + 
    geom_line(mapping = aes(x = RANK, y = FLOW, color = TYPE, linetype = TYPE), 
              lwd = 1) +
    scale_y_log10(labels = label_comma()) +
    scale_color_manual(values = flowColors) +
    labs(x = xLab, y = yLab, color = "Flow Type", linetype = "Flow Type")
  
  # In this initial setup, a line is established with "RANK" and "FLOW" of 'combinedDF'
  # "TYPE" changes the color and linetype for "GAGE" and "MODEL" values
  # 
  # The y-axis is set to be logarithmic
  # 
  # Colors are manually assigned to "GAGE" and "MODEL" values ("blue" and "red")
  #
  # Labels are assigned for the x- and y-axes using 'xLab' and 'yLab'
  #
  # Also, the "color"/"linetype" legend title is set to "Flow Type"
  # (otherwise, the default name would be "TYPE", like the column)
  
  
  # Although this FDC is generated using streamflow data from the start of 
  # 'dailyDF' to its last date, there can be missing data in this range
  
  
  # Check if the tibble is missing any dates
  missingDF <- dailyDF$DATE |>
    get_missing_dates()
  
  
  # If there are any missing values, add a label for that on the chart
  if (nrow(missingDF) > 0) {
    
    # Calculate the percentage of dates in this range that are missing
    missingPercent <- 100 * nrow(missingDF) / (nrow(missingDF) + nrow(dailyDF))
    
    # Adding the number of rows in 'missingDF' and 'dailyDF' together gives 
    # the total number of dates that should be in the date range
    
    
    # Construct a message to add to the chart with this percentage included
    missingLabel <- paste0("Missing ", round(missingPercent, digits = 1), "% ",
                           "of data")
    
    
    # Add this label to the plot
    plot <- plot +
      annotate("label", x = 50, y = 0.75 * max(combinedDF$FLOW), 
               label = missingLabel, fontface = "bold", size = 12 / .pt)
    
    # Position it in the center of the chart, close to the top
    # 
    # Note: Since the y-axis uses a logarithmic scale, taking 75% of the largest
    #       value as the label's y-coordinate usually puts it higher than three 
    #       quarters of the way up
    
  }
  
  
  # The final step is to add points at key percentile values
  # (0%, 25%, 50%, 75%, 100%)
  
  # These points will be labeled with their actual flow values to help with 
  # interpreting differences between the gage and model values
  
  
  # Get the corresponding gage and model streamflow values that correspond 
  # to these key percentile values
  flowPoints <- get_flow_percentiles(dailyDF$GAGE, gageDF$TYPE[1]) |>
    bind_rows(get_flow_percentiles(dailyDF$MODEL, modelDF$TYPE[1]))
  
  # `get_flow_percentiles` returns a three-column tibble containing the 
  # five percentiles (as "RANK"), their corresponding streamflow values (as "FLOW"),
  # and an identifying label for the streamflow data source (as "TYPE")
  
  # This function is applied to both the gage and model data
  # The resultant tibbles are bound together in a single table called 'flowPoints'
  
  
  # Before proceeding, the streamflow values must be adjusted for the logarithmic scale
  flowPoints <- flowPoints |>
    mutate(FLOW = prep_streamflow_for_log(FLOW))
    
  
  # After that, update the plot with both 'flowPoints' and labels of 
  # their streamflow values
  plot <- plot +
    geom_point(data = flowPoints, 
               mapping = aes(x = RANK, y = FLOW, color = TYPE), 
               shape = 1, size = 4) +
    geom_label_repel(data = flowPoints, 
                     mapping = aes(x = RANK, y = FLOW, 
                                   label = round(FLOW, digits = 2)), 
                     fill = fill_alpha("white", 0.55), label.size = 0.1, 
                     direction = "y", label.padding = 0.3, force = 5, nudge_y = 0.05)
  
  # 'flowPoints' is added to the chart as slightly enlarged points that have no fill
  #
  # Their outline colors are set by "TYPE" (matching the color assignments 
  # already specified in 'plot' by `scale_color_manual` from earlier)
  #
  # Labels of the streamflow values (rounded to two decimal places) are included as well
  #
  # The white label background is made somewhat transparent
  #
  # The size of the border is increased slightly too (using 'label.padding')
  #
  # 'force' is the repulsion factor for overlapping text labels
  # 
  # A higher value discourages the random algorithm from letting labels overlap
  # with each other
  #
  # Finally, 'nudge_y' sets the initial label position to be slightly above 
  # the actual streamflow points 
  
  
  # After that, save 'plot' to a file
  plot |>
    save_chart(writePath, width.factor = 5.5, height.factor = 4)
  
  
  # Return nothing
  return(nothing())
  
}



reformat_by_flow_percentile <- function (dailyDF, flowCol) {
  
  # In preparation for a flow duration curve, reformat either gage or modeled
  # streamflow data that was provided on a daily timescale
  
  # 'flowCol' contains the name of the column that contains streamflow data
  # (i.e., either "GAGE" or "MODEL")
  
  
  # This function will produce a three-column data frame
  
  # The streamflow data will be stored in a generic "FLOW" column
  
  # An extra variable called "TYPE" will distinguish whether the data was 
  # gage or streamflow data
  
  # Finally, a "RANK" column will have percentile ranks for these streamflow values
  
  
  # The function `percent_rank` will calculate ranks on a scale from 0 to 1
  # Smaller values will have smaller ranks
  
  # The exact formula for the rank of a given value x is: 
  # (# of values less than x) / (number of observations minus 1)
  
  # NOTE: Duplicates for a given streamflow value will produce gaps in the ranks
  #       This is important and necessary
  
  
  validate_parameter(flowCol, type = "character", length = 1)
  validate_parameter(dailyDF, class = "data.frame", 
                     col.names = flowCol, col.types = "numeric")
  
  
  # First, extract just the gage or model streamflow data from 'dailyDF'
  # Apply `percent_rank` to those values too
  extractDF <- dailyDF |>
    select(all_of(flowCol)) |>
    mutate(RANK = percent_rank(get(flowCol)) * 100)
  
  # The result of `percent_rank` is multiplied by 100 to change the range of 
  # values from [0, 1] to [0, 100]
  
  
  # Before proceeding, check if there are any large gaps in "RANK" values
  # If there is a gap greater than 5%, add artificial values to smooth out the line
  extractDF <- extractDF |>
    fill_large_percentile_gaps(flowCol)
  
  
  # After that, remove duplicates from 'extractDF'
  # They were preserved in the previous step to let them affect the rank calculations
  # But now, they can be removed
  extractDF <- extractDF |>
    unique()
  
  # Basically, duplicate values increase the percentile gap between neighboring 
  # values, which should be done since they are less frequent values
  #
  # Look at how the ranks change in these two examples:
  #
  # c(1, 2, 3, 4) |> percent_rank()      # Results in 0.00, 0.333, 0.667, and 1.00
  #
  # c(1, 2, 3, 3, 4) |> percent_rank()   # Results in 0.00, 0.250, 0.500, 0.500, and 1.00
  #
  # If "3" is a more frequent value compared to the others, it should occupy a 
  # greater proportion of the percentile range, and other values should have a smaller share
  # 
  # The probability of observing "3" is higher, so the curve should reflect that too
  
  
  # The next step is to rename the streamflow column to "FLOW"
  # (stripping the identity of the data source from the column name)
  
  # Instead, a new column called "TYPE" will distinguish streamflow and gage data
  extractDF <- extractDF |>
    rename(FLOW = all_of(flowCol)) |>
    mutate(TYPE = flowCol)
  
  # "TYPE" contains the original name of the column (i.e., either "GAGE" or "MODEL")
  
  # This data frame will eventually be merged for both gage and streamflow data
  # All flow values will be in the same column ("FLOW"), but they can still be
  # distinguished by "TYPE" where needed
  
  
  # The final step is to adjust the streamflow data in preparation for 
  # the modified Flow Duration Curve 
  
  # It will use a logarithmic scale for streamflow, but zero and negative flow
  # values will not be displayed properly there
  
  # For this chart, those values will be replaced by very small positive number
  extractDF <- extractDF |>
    mutate(FLOW = prep_streamflow_for_log(FLOW))
  
  
  # Finally, return 'extractDF'
  return(extractDF)
  
}



fill_large_percentile_gaps <- function (extractDF, flowCol, threshold = 5) {
  
  # Previously, streamflow values were assigned percentile ranks
  
  # However, there may be large gaps in ranks if there are many instances of 
  # repeated values
  
  # (e.g., for Gage 11465700 on a full timescale, because there are so many 
  #  records of "0", there is a percentile gap more than 30% wide)
  
  # If there is a large gap, there will be a straight line across that gap in 
  # the Flow Duration Curve that is likely inappropriate and misleading 
  
  
  # Instead, it would be better to take the existing values and calculate 
  # interpolations to fill in those gaps 
  
  
  # Data Validation
  validate_parameter(threshold, type = "numeric", length = 1)
  validate_parameter(flowCol, type = "character", length = 1)
  validate_parameter(extractDF, class = "data.frame", 
                     col.names = c(flowCol, "RANK"), col.types = "numeric")
  
  
  # Calculate the maximum gap in percentile ranks in 'extractDF'
  maxGap <- extractDF$RANK |>
    unique() |> sort() |>
    diff() |>
    abs() |> max()
  
  # The above code takes all percentile ranks in 'extractDF', 
  # removes duplicates, sorts data from least to greatest rank,
  # and calculates the differences between adjacent values
  # Then, the (absolute value) maximum difference is returned as 'maxGap'
  
  
  # If 'maxGap' is below 5%, return 'extractDF' without any edits
  if (maxGap < threshold) {
    return(extractDF)
  }
  
  
  # Otherwise, synthetic data will be added to 'extractDF'
  
  # Create a vector of candidate percentile ranks to estimate streamflow values for
  candidatePercentiles <- seq(from = 0, to = 100, by = threshold)
  
  # This vector contains percentile ranks from 0% to 100% (in steps of 5%)
  
  # From these options, values will only be included if there is a sizable gap 
  # in 'extractDF' around these ranks
  
  
  # Before proceeding, use `quantile` to calculate streamflow values
  # that correspond to each of these percentiles
  candidateFlows <- quantile(extractDF[[flowCol]], 
                             probs = candidatePercentiles / 100, type = 7)
  
  # The candidate percentiles must be given as values between 0 and 1, so they 
  # are divided by 100 when inputting them into the function
  
  # Note: Quantile formulation Type 7 is equivalent to the formula in `percent_rank`
  
  
  # Next, iterate through each candidate percentile
  # Include an entry in 'extractDF' for it if there is a gap around that value
  
  for (i in 1:length(candidatePercentiles)) {
    
    # Calculate the minimum gap between this percentile and other ranks in 'extractDF'
    minGap <- c(extractDF$RANK - candidatePercentiles[i]) |>
      abs() |> min()
    
    
    # If 'minGap' is smaller than half of 'threshold' (i.e., 2.5%), 
    # skip the iteration
    if (minGap < threshold / 2) {
      next
    }
    
    # The artificial streamflow data is not used in the above case because 
    # there already is real data that is close to this percentile rank
    #
    # Thus, artificial data would be unnecessary in that case
    
    
    # 'threshold' is divided by 2 for this check because the candidate percentile
    # rank is not necessarily aligned with the large gap(s) that was/were observed
    # 
    # For example, let's say 'threshold' is 5% and 'extractDF' contains a gap
    # between percentile rank 11% and 18% (a gap of 7%)
    #
    # The candidate percentiles will include 15%, which is in the middle of this
    # gap, but it is 4% away from 11% and 3% away from 18%
    #
    # So, the gap must be filled, but the candidate is less than 5% away from 
    # both of the real values
    #
    # By using half of 'threshold' as the threshold for these candidate percentiles,
    # even if the candidate is not perfectly in the middle of the gap, it should 
    # still be at least half of 'threshold' away from at least one of the two 
    # boundaries
    # 
    # In the example, the minimum gap between 15% and the actual ranks in the 
    # dataset is 3% (from 18%), which is greater than 2.5%, so it would be 
    # incorporated into 'extractDF' 
    
    
    # If the code reaches this point, the artificial streamflow data should 
    # be added to 'extractDF'
    
    
    # Create a new row with the candidate percentile and streamflow values
    # Their names and formatting should match 'extractDF'
    newRow <- tibble(X1 = candidateFlows[i], RANK = candidatePercentiles[i]) |>
      set_names(c(flowCol, "RANK"))
    
    
    # Add the new row to 'extractDF'
    extractDF <- extractDF |>
      bind_rows(newRow)

  }
  
  
  # After these edits, return 'extractDF'
  return(extractDF)
  
}



prep_streamflow_for_log <- function (streamflow) {
  
  # Given streamflow values, perform some minor adjustments
  
  # Since this data will be displayed on a logarithmic scale, 
  # 0 and negative values should be replaced by a very small positive number
  
  
  # Start with data validation
  validate_parameter(streamflow, type = "numeric")
  
  
  # Check for zero or negative streamflow values
  if (any(streamflow <= 0)) {
    
    # There are two potential replacement options
    
    # The default is to replace these values with 10^-5 (0.00001)
    
    # However, just in case the dataset contains values smaller than 10^-5, 
    # also consider the minimum non-zero streamflow value in the dataset divided by 10
    option1 <- 10^-5
    option2 <- min(streamflow[streamflow > 0]) / 10
    
    
    # Assign the smaller of the two values as the replacement for zero and negative
    # streamflow values
    streamflow[streamflow <= 0] <- c(option1, option2) |> min()
    
  }
  
  
  # Return the streamflow values (regardless of whether changes were made)
  return(streamflow)
  
}



get_flow_percentiles <- function (streamflow, type) {
  
  # Generate a three-column tibble with key percentiles' values 
  # for a streamflow vector 
  
  # The 0%, 25%, 50%, 75%, and 100% percentiles will be calculated
  
  # The resultant tibble will contain the corresponding streamflow values 
  # for each of these percentiles (in a column called "FLOW")
  
  # A second column called "TYPE" will contain the label given in 'type'
  
  # Finally, the actual percentiles (0, 25, 50, 75, 100) will be stored in 
  # a column called "RANK"
  
  
  # Data Validation
  validate_parameter(streamflow, type = "numeric")
  validate_parameter(type, type = "character", length = 1)
  
  
  # This vector contains all five target percentiles
  percentiles <- c(0, 25, 50, 75, 100)
  
  
  # Calculate the corresponding flow values in 'streamflow' using the 
  # `quantile` function
  streamVals <- quantile(streamflow, probs = percentiles / 100, type = 7)
  
  # The target percentiles must be given as values between 0 and 1, so they 
  # are divided by 100 when inputting them into the function
  
  # Note: Quantile formulation Type 7 is equivalent to the formula in `percent_rank`
  
  
  # Finally, construct the percentile tibble
  finalDF <- tibble(FLOW = streamVals,
                    TYPE = type, 
                    RANK = percentiles)
  
  # "RANK" contains the target percentiles
  # "FLOW" contains the streamflow values that correspond to those percentiles
  # "TYPE" contains the identifying string that was input into this function
  
  
  # Return this tibble
  return(finalDF)
  
}



save_chart <- function (plot, outPath, width.factor = 1, height.factor = 1,
                        width = 1080, height = 720, dpi = 600, units = "px") {
  
  # Save a chart to a file using `ggsave`
  
  # The default dimensions are set to 1080 * 720 px, with a resolution of 600 dpi
  
  
  # Data Validation
  validate_parameter(plot, type = "object", class = "ggplot")
  validate_parameter(outPath, type = "character", length = 1)
  validate_parameter(width.factor, type = "numeric", length = 1)
  validate_parameter(height.factor, type = "numeric", length = 1)
  validate_parameter(width, type = "numeric", length = 1)
  validate_parameter(height, type = "numeric", length = 1)
  validate_parameter(dpi, type = "numeric", length = 1)
  validate_parameter(units, type = "character", length = 1)
  
  
  # Save the plot to a file
  ggsave(filename = outPath, plot = plot, units = units, dpi = dpi,
         width = width * width.factor, height = height * height.factor)
  
  
  # If the file was written successfully, output a message
  if (file.exists(outPath)) {
    
    cat("\n\n")
    
    paste0("Saved plot to \"", outPath, "\" successfully!") |>
      errWrap() |> col_blue() |> cat()
    
    cat("\n\n")
    
  # Otherwise, output an error message if the chart could not be created
  } else {
    
    paste0("Could Not Save Chart\n\n",
           "The script failed to save a plot to \"", outPath, "\" for an ",
           "unknown reason. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Return nothing
  return(nothing())
  
}



#### Script Execution ####

# Call the procedure for multiple USGS gages
mainProcedure(gageID = "11466800")
mainProcedure(gageID = "11465500")
mainProcedure(gageID = "11465700")


# Clean up
base::remove(list = ls())
