# Plot the watershed streamflow values stored in the RRIHM model output file 
# (the outlet file is Sub-Basin 21's "go" file)

# Include precipitation data in these charts (using historic PRISM precipitation
# data for PRMS's model domain as well as the gage data stored in the PRMS 
# DAT input file)


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")


#### Functions ####

mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'RRW_v2_020_Plot_RRIHM_Streamflow.R'!\n")
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  # Confirm that a proper directory exists for model input and output files
  # The PRMS model outputs are stored there
  cat("\n[1/2]\tChecking directories and files...\n")
  
  
  # Get the path to that directory
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Check for the "subbasin_21.go" file
  # It was one of the output files from RRIHM
  goPath <- paste0(dirPath, "/RRIHM/output/subbasin_21.go") |>
    checkForPreviousOutput()
  
  
  # Read in the "go" file
  goDF <- goPath |>
    read_gag()
  
  
  # Validate the contents of 'goDF'
  # To do this, borrow the "validateGag" function from the Raw Flows script
  functionStealer("W2_Russian_River/Scripts/RRW_017_Generate_Raw_Flows.R", "validateGag")
  
  
  goDF <- goDF |>
    validateGag(goPath, dirPath, "RRIHM")
  
  
  # Before proceeding, adjust 'goDF' to resemble PRMS .out2 files
  goDF <- goDF |> 
    mutate(`sim (cfs)` = convert_m3s_to_cfs(Flow)) |> 
    mutate(Year = year(DATE), mo = month(DATE), day = day(DATE))
  
  # "Flow" has units of m^3/s
  # Convert it into "cfs" and use the name "sim (cfs)" 
  
  # Also add year, month, and day columns
  # (that are titled "Year", "mo", and "day")
  
  
  # Get the PRISM average precipitation dataset as well
  # We want as much data for the model domain as possible
  # That would entail relying on the historic domain CSV, the recently downloaded
  # CSV for the current water year, and additional PRISM data for gaps between
  # the files
  
  # Use functions from another script to handle that process
  c("gatherPrecipPRISM", "validateAndSummarizePRISM") |>
    map(~ functionStealer("W2_Russian_River/Scripts/HLP_011_Compare_SRP_Output_to_USGS_Gage.R", .))
  
  
  # Collect PRISM precipitation data that is averaged for 
  # the entire PRMS model domain
  prismDF <- gatherPrecipPRISM(dirPath, endDate, "RRIHM")
  
  
  # Import more precipitation data from the DAT file that was used to run PRMS
  # "HLP_011_Compare_SRP_Output_to_USGS_Gage.R" has a function for that too
  functionStealer("W2_Russian_River/Scripts/HLP_011_Compare_SRP_Output_to_USGS_Gage.R", 
                  "gatherPrecipDAT")
  
  
  datDF <- gatherPrecipDAT(dirPath, startDate, endDate, model = "RRIHM")
  
  
  # For consistency, have both 'prismDF' and 'datDF' use "PRECIP" as the
  # name for their precipitation columns (and "Date" for dates)
  
  # Also, their units should be inches, not millimeters
  # (1 in = 25.4 mm)
  prismDF <- prismDF |>
    mutate(PRECIP = convert_mm_to_in(`ppt (mm)`))
  
  
  datDF <- datDF |>
    mutate(PRECIP = convert_mm_to_in(PRECIP))
  
  
  cat("\tDone!\n\n")
  
  
  # The next step is to plot the streamflow and precipitation data
  cat("[2/2]\tPlotting streamflow and precipitation data...\n")
  
  
  # This time, functions from the PRMS streamflow plotting script are required
  c("plotModelResults", "generatePlots") |>
    map(~ functionStealer("W2_Russian_River/Scripts/HLP_010_Plot_PRMS_Streamflow.R", .))
  
  
  # Generate plots for this data
  plotModelResults(dirPath, goDF, prismDF, datDF, 
                   outName = "go_21", model = "RRIHM")
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  cat(col_green("\n'RRW_v2_020_Plot_RRIHM_Streamflow.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
