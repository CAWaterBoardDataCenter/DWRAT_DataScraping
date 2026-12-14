# Compare streamflow data in an RRIHM output file to USGS gage data at the same location
# This script is specifically designed for comparing values in the "go" files to 
# USGS gage 11461500 (Calpella) and 11464000 (Healdsburg)
# Those comparisons would be with sub-basins 2 and 13, respectively


# Precipitation data is included in some versions of these comparison plots too

# There are two sources of precipitation data: PRISM grid cell averages and
# the average precipitation among gages in the RRIHM DAT file


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")


#### Functions ####

mainProcedure <- function (gageID = "11464000", subbasin = 13) {
  
  cat("\n\n")
  cat("Starting 'RRW_v2_021_Compare_RRIHM_Output_to_USGS_Gage.R'!\n")
  
  
  # Notify the user which USGS gage is being assessed
  cat(paste0("\n\nComparing streamflow data from Sub-Basin ", subbasin, " ", 
             "to USGS Gage ", gageID, "!\n\n"))
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  cat("\n[1/3]\tGetting the RRIHM \"go\" file and precipitation data...\n")
  
  
  # Confirm that the model hydrology folder exists and get its directory path
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Check for the sub-basin go file
  # It was one of the output files from RRIHM
  goPath <- paste0(dirPath, "/RRIHM/output/subbasin_", subbasin, ".go") |>
    checkForPreviousOutput()
  
  
  # Read in the "go" file
  goDF <- goPath |>
    read_gag()
  
  
  # Validate the contents of 'goDF'
  # To do this, borrow the "validateGag" function from the Raw Flows script
  functionStealer("W2_Russian_River/Scripts/RRW_017_Generate_Raw_Flows.R", "validateGag")
  
  # `validateGag` works for both .gag and .go files
  goDF <- goDF |>
    validateGag(goPath, dirPath, "RRIHM")
  
  
  # As a final step, convert the data in 'goDF' from units of m^3/s to cfs
  goDF <- goDF |>
    mutate(Flow = convert_m3s_to_cfs(Flow))
  
  
  # Gather precipitation data next
  
  
  # All of the required columns are defined in this script's SRP counterpart,
  # "HLP_011_Compare_SRP_Output_to_USGS_Gage.R"
  
  # Import those functions and apply them
  c("gatherPrecipPRISM", "validateAndSummarizePRISM",
    "gatherPrecipDAT") |>
    map(~ functionStealer("W2_Russian_River/Scripts/HLP_011_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  
  # Use the average precipitation among PRISM grid cells in the RRIHM model domain
  # However, this may be split between one to three files
  
  # Because of its complexity, use a separate function to gather (and archive)
  # this dataset
  prismDF <- gatherPrecipPRISM(dirPath, endDate, model = "RRIHM")
  
  
  # Read in precipitation data from the RRIHM DAT file too
  datDF <- gatherPrecipDAT(dirPath, startDate, endDate, model = "RRIHM")
  
  
  # For consistency, have both 'prismDF' and 'datDF' use "PRECIP" as the
  # name for their precipitation columns (and "Date" for dates)
  
  # Also, their units should be inches
  
  # 'datDF' is already setup to meet these requirements
  # 'prismDF' must be adjusted though
  # (mm = 1/25.4 in)
  prismDF <- prismDF |>
    mutate(PRECIP = `ppt (mm)` / 25.4)
  
  
  cat("\tDone!\n\n")
  
  
  # Next, request data from USGS 
  cat("\n[2/3]\tGetting data from USGS...\n")
  
  
  # Once again, import functions from the "SRP" script
  c("checkForValidKey", "requestUSGS", "validateUSGS") |>
    map(~ functionStealer("W2_Russian_River/Scripts/HLP_011_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  
  # Check if the user provided an API key in the control spreadsheet
  # If so, import and validate it
  apiKey <- checkForValidKey()
  
  
  # Send a HTTP GET request
  usgsDF <- requestUSGS(stationID = gageID, 
                        startDate = min(goDF$DATE), endDate = max(goDF$DATE),
                        apiKey = apiKey)
  
  
  # If 'usgsDF' is an empty tibble, that means that no streamflow data is available
  if (nrow(usgsDF) == 0) {
    
    # Notify the user
    cat("\n\n")
    paste0("No streamflow data is available at Station ", gageID, " between ",
           min(goDF$DATE), " and ", max(goDF$DATE)) |>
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
  
  
  # Import the required functions from "HLP_011_Compare_SRP_Output_to_USGS_Gage.R"
  c("compareGageAndModel", "prepNewDirectory", "generatePlotsAndTable",
    "generateStreamflowPlot", "getNiceAxisBreaks", "setPrecipColumnWidths",
    "generateComparisonScatterplot", "calcMetrics") |>
    map(~ functionStealer("W2_Russian_River/Scripts/HLP_011_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  compareGageAndModel(usgsDF, goDF, dirPath, gageID, goPath, prismDF, datDF,
                      model = "RRIHM")
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  "'RRW_v2_021_Compare_RRIHM_Output_to_USGS_Gage.R' is complete!\n\n" |>
    col_green() |>
    cat()
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

# Call the procedure for each pair of sub-basins and USGS gages
mainProcedure(gageID = "11461500", subbasin = 2)
mainProcedure(gageID = "11462080", subbasin = 4)
mainProcedure(gageID = "11464000", subbasin = 13)


# Clean up
base::remove(list = ls())
