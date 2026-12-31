# Compare streamflow data in a PRMS output file to USGS gage data at the same location
# This script is specifically designed for comparing values in the "sub_cfs" file to 
# USGS gage 11461500 (Calpella) and 11464000 (Healdsburg)
# Those comparisons would be with sub-basins 2 and 13, respectively


# Precipitation data is included in some versions of these comparison plots too

# There are two sources of precipitation data: PRISM grid cell averages and
# the average precipitation among gages in the PRMS DAT file


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")
source("W2_Russian_River/Scripts/HLP_015_Forecast_Water_Year.R")


#### Functions ####

mainProcedure <- function (gageID = "11464000", subbasin = 13) {
  
  cat("\n\n")
  cat("Starting 'RRW_014_Compare_PRMS_Output_to_USGS_Gage.R'!\n")
  
  
  # Notify the user which USGS gage is being assessed
  cat(paste0("\n\nComparing streamflow data from Sub-Basin ", subbasin, " ", 
             "to USGS Gage ", gageID, "!\n\n"))
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  cat("\n[1/3]\tGetting \"sub_cfs\" file and precipitation data...\n")
  
  
  # Confirm that the model hydrology folder exists and get its directory path
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Confirm that the "sub_cfs" file is present in the PRMS "output" folder
  # (This is the cumulative counterpart of the "sub_inq" output file)
  subPath <- paste0(dirPath, "/PRMS/Output/RR_PRMS_Output_", startDate, 
                    "_", endDate, "_sub_cfs.csv") |>
    checkForPreviousOutput()
  
  
  # Read in the CSV file
  subDF <- get_file(subPath, trim_ws = TRUE)
  
  
  # Validate the contents of 'subDF'
  # To do this, borrow the "validateSubCSV" function from the Raw Flows script
  functionStealer("W2_Russian_River/Scripts/RRW_021_Generate_Raw_Flows.R", "validateSubCSV")
  
  
  subDF <- subDF |>
    validateSubCSV(subPath, dirPath, type = "sub")
  
  
  # Rename "Date" to "DATE" in 'subDF' to help with later steps
  # In addition, rename the key sub-basin column to "Flow" so that SRP-related
  # functions can be reused ("Flow" is the parameter name in the SRP gag files)
  subDF <- subDF |>
    rename(DATE = Date,
           Flow = as.character(subbasin))
  
  
  # Gather precipitation data next
  
  
  # All of the required columns are defined in this script's counterpart,
  # "RRW_020_Compare_SRP_Output_to_USGS_Gage.R"
  
  # Import those functions and apply them
  c("gatherPrecipPRISM", "convert_prism_precip", "gatherPrecipDAT") |>
    map(~ functionStealer("W2_Russian_River/Scripts/RRW_020_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  
  # Use the average precipitation among PRISM grid cells in the PRMS model domain
  # However, this may be split between one to three files
  
  # Because of its complexity, use a separate function to gather (and archive)
  # this dataset
  prismDF <- gatherPrecipPRISM(dirPath, endDate, model = "PRMS")
  
  
  # Read in precipitation data from the PRMS DAT file too
  datDF <- gatherPrecipDAT(dirPath, startDate, endDate, model = "PRMS")
  
  
  # For consistency, both 'prismDF' and 'datDF' use "PRECIP" as the
  # name for their precipitation columns (and "Date" for dates)
  
  # Also, their precipitation units should be inches
  
  
  cat("\tDone!\n\n")
  
  
  # Next, request data from USGS 
  cat("\n[2/3]\tGetting data from USGS...\n")
  
  
  # Once again, import functions from the "SRP" script
  c("checkForValidKey", "requestUSGS", "validateUSGS") |>
    map(~ functionStealer("W2_Russian_River/Scripts/RRW_020_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  
  # Check if the user provided an API key in the control spreadsheet
  # If so, import and validate it
  apiKey <- checkForValidKey()
  
  
  # Send a HTTP GET request
  usgsDF <- requestUSGS(stationID = gageID, 
                        startDate = min(subDF$DATE), endDate = max(subDF$DATE),
                        apiKey = apiKey)
  
  
  # If 'usgsDF' is an empty tibble, that means that no streamflow data is available
  if (nrow(usgsDF) == 0) {
    
    # Notify the user
    cat("\n\n")
    paste0("No streamflow data is available at Station ", gageID, " between ",
           min(subDF$DATE), " and ", max(subDF$DATE)) |>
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
  
  
  # Import the required functions from "RRW_020_Compare_SRP_Output_to_USGS_Gage.R"
  c("compareGageAndModel", "prepNewDirectory", "generatePlotsAndTable",
    "generateStreamflowPlot", "getNiceAxisBreaks", "setPrecipColumnWidths",
    "generateComparisonScatterplot", "calcMetrics", "generate_flow_duration_curve",
    "reformat_by_flow_percentile", "fill_large_percentile_gaps",
    "prep_streamflow_for_log", "get_flow_percentiles", "save_chart") |>
    map(~ functionStealer("W2_Russian_River/Scripts/RRW_020_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  compareGageAndModel(usgsDF, subDF, dirPath, gageID, subPath, prismDF, datDF,
                      model = "PRMS")
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  "'RRW_014_Compare_PRMS_Output_to_USGS_Gage.R' is complete!\n\n" |>
    col_green() |>
    cat()
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

# Call the procedure for two sub-basins and USGS gages
mainProcedure(gageID = "11461500", subbasin = 2)
mainProcedure(gageID = "11462080", subbasin = 4)
mainProcedure(gageID = "11464000", subbasin = 13)
mainProcedure(gageID = "11465390", subbasin = 17)
mainProcedure(gageID = "11467000", subbasin = 18)
mainProcedure(gageID = "11467002", subbasin = 19)


# Clean up
base::remove(list = ls())
