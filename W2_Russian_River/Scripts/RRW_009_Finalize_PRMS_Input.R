# This script prepares the DAT file that is input into PRMS
# The control file and batch file in PRMS are setup as well

# Earlier in the process, the downloaded meteorological dataset was formatted
# for integration into a PRMS input file

# It will now be merged into a long-running DAT file

# After that, predictions for the remainder of the water year will
# also be appended (this is an optional but enabled-by-default step)

# Depending on the time of year, the prediction method will differ:

#  (*) If 'endDate' is between October and February:
#      SPI-based predictions will be used

#  (*) If 'endDate' is between March and September:
#        (1) One of three linear regression models will be applied
#            to identify the most similar water year for the current
#            water year and the remainder of the water year 


# The script has several input files:
#  (1) "W2_Russian_River/Output/Weather_Processed_Data_[startDate]_[endDate].csv"
#      The processed weather data

#  (2) A long-running DAT file (whose filepath is present within the directory
#      specified by "MAIN_PRMS_DAT_FOLDER" of the control file)

#  (3) From the PRMS model files, the "prms_rr.control" file will be edited

#  (4) Similarly, the model's "run.bat" file will be updated as well


# A single output will be generated in all cases, and additional outputs will 
# be included whenever the "Similar WY" procedure is executed: 

#  (1) "DAT_PRMS_[startDate]_[endDate].dat"
#      The final DAT file to use in the model run
#      (This file is also copied to the "RR_PRMS" folder as "RR_PRMS_Input.dat")

#  (2) If the similar WY needs to be identified, components from that procedure
#      are generated as well

# Technically, "prms_rr.control" and "run.bat" are output by this script as well
# (Though, the copied "RR_PRMS" contents will be deleted at the end of the model
#  run procedure, so they will not stick around for long)


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("Shared_Scripts/!Shared_Functions_Importer.R")
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")
source("W2_Russian_River/Scripts/HLP_015_Forecast_Water_Year.R")


#### Functions ####

mainProcedure <- function (predictWY = TRUE) {
  
  cat("\n\n")
  cat("Starting 'RRW_009_Finalize_PRMS_Input.R'!\n")
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  # Confirm that a proper directory exists for model input and output files
  # The actual PRMS model files should have been successfully copied to
  # the "Output" folder too
  cat(paste0("[1/", if_else(predictWY, 5, 4),
             "]\tChecking directories...\n"))
  
  
  # Check for the directory that contains metadata and model input/output files
  dirPath <- validateHydroFolder(startDate, endDate)
  
  
  # Also confirm that the "RR_PRMS" folder was copied to "Output"
  prmsPath <- validate_model_copy("PRMS")
  
  
  cat("\tDone!\n\n")
  
  
  cat(paste0("[2/", if_else(predictWY, 5, 4),
             "]\tLoading meteorological data and long-running DAT file...\n"))
  
  
  # Read in two of the main input files:
  #  (*) The PRMS Meteorological CSV 
  #  (*) The primary DAT file
  # (These files are used in all cases, regardless of the value for 'predictWY')
  filePaths <- tibble("METEOROLOGICAL" = 
                        paste0("W2_Russian_River/Output/PRMS_Meteorological_", startDate,
                               "_", endDate, ".csv"),
                      "MAIN_DAT" = get_model_historic_DAT_filepath("PRMS"))
  
  
  # Read in the two files after that (Meteorological CSV and Main PRMS DAT file)
  # (while also verifying that they exist)
  meteorDF <- filePaths$METEOROLOGICAL[1] |> 
    checkForPreviousOutput() |> 
    getDelim(",")
  
  primaryDAT <- getFile(filePaths$MAIN_DAT[1], delim = ",")
  
  
  # Validate the primary DAT file next
  # (This function also adds a "DATE" column to 'primaryDAT')
  # (That column enables matching with 'meteorDF')
  primaryDAT <- validateInputDAT(primaryDAT, filePaths$MAIN_DAT[1], "PRMS", 
                                 names(meteorDF)[names(meteorDF) != "DATE"],
                                 startDate, endDate, datType = "Main")
  
  
  # Output messages
  cat("\tDone!\n\n")
  
  
  cat(paste0("[3/", if_else(predictWY, 5, 4),
             "]\tMerging the two files together...\n"))
  
  
  # Merge 'primaryDAT' with 'meteorDF'
  # (Overlapping dates with 'startDate' are removed from 'primaryDAT')
  # (Also, "YEAR", "MONTH", "DAY", "HOUR", "MINUTE", and "SECOND" are 
  #  added to 'meteorDF')
  # (The "RUNOFF" columns are added as well, and they may contain "NA" initially)
  mergedDAT <- primaryDAT |> 
    filter(DATE < startDate) |>
    bind_rows(meteorDF |>
                mutate(YEAR = year(DATE), MONTH = month(DATE), DAY = day(DATE),
                       HOUR = 0, MINUTE = 0, SECOND = 0)) |>
    mutate(across(starts_with("RUNOFF"), ~replace_na(., 1)))
  
  
  cat("\tDone!\n\n")
  
  
  # After that, if 'predictWY' is TRUE, add predictions 
  # for the current water year
  if (predictWY) {
    
    cat(paste0("[4/5]\tAppending weather predictions for the ",
               "current water year...\n"))
    
    
    mergedDAT <- predict_current_WY(mergedDAT,
                                    startDate, endDate, "PRMS",
                                    names(meteorDF)[names(meteorDF) != "DATE"],
                                    dirPath, filePaths$MAIN_DAT[1])
    
    
    cat("\tDone!\n\n")
    
    
    # Even if predictions will not be used, 
    # update metadata in the hydrology folder
  } else {
    
    update_metadata_DAT(dirPath, datStartDate = min(mergedDAT$DATE),
                        modelEndDate = endDate, 
                        predictionMethod = NA_character_, filePaths$MAIN_DAT[1],
                        model = "PRMS")
    
  }
  
  
  # As a final step before writing 'mergedDAT' to a file, 
  # make sure that it contains the correct number of 
  # precipitation and temperature stations
  mergedDAT |>
    validate_num_stations(prmsPath, "PRMS")
  
  
  cat(paste0("[", if_else(predictWY, "5/5", "4/4"),
             "]\tSaving output...\n"))
  
  
  # Finally, write 'mergedDAT' to a file
  # It will be stored in both the "RR_PRMS" folder and the model run 
  # output folder 
  mergedDAT |>
    outputDAT(startDate, endDate, dirPath, prmsPath, predictWY, "PRMS")
  
  
  # Archive the historic DAT file too
  copy_file_to_archive(filePaths$MAIN_DAT, dirPath, "PRMS")
  
  
  cat("\tDone!\n\n")
  
  
  # Output a completion message
  cat(col_green("\n'RRW_009_Finalize_PRMS_Input.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



validate_num_stations <- function (mergedDAT, modelPath, model) {
  
  # Check the model's parameter configuration file
  
  # It contains information on the number of 
  # precipitation and temperature stations
  
  # Make sure these values match the number of weather columns in 'mergedDAT'
  
  
  # First, get the path to the configuration file
  paramPath <- paste0(modelPath , "/", 
                      list_model_components(model)[["PARAM"]])
  
  
  # Read it in as 'paramVec'
  paramVec <- paramPath |>
    getFile(fileType = "OTHER")
  
  
  # Based on the model name, get the parameter names that specify 
  # the number of each type of station
  if (model %in% c("PRMS", "SRP", "RRIHM", "SRPHM")) {
    
    # For PRMS and SRP, these parameters are called "nrain" and "ntemp"
    precipParam <- "nrain"
    
    tempParam <- "ntemp"
    
    # If a model has not had this parameter information specified yet,
    # output an error message
  } else {
    
    stop_script(paste0("No parameter names given for \"", model, "\". ",
                       "Please revise the script!"))
    
  }
  
  
  # Get the number of precipitation stations according to 'precipParam'
  
  # First, locate the precipitation parameter in 'paramVec' 
  matchIndex <- paramVec |> 
    find_matches(precipParam, 
                 minMatches = 1, maxMatches = 1, 
                 filePath = paramPath)
  
  
  # Extract the number of precipitation stations using 'matchIndex'
  if (model %in% c("PRMS", "SRP", "RRIHM", "SRPHM")) {
    
    # The line immediately after 'matchIndex' contains the number of precipitation stations
    expectedPrecip <- paramVec[matchIndex + 1] |>
      trimws() |> as.numeric()
    
    
    # Output an error if it cannot be found
    error_if(length(expectedPrecip) == 0 || is.na(expectedPrecip),
             paste0(model, " Configuration File - Precipitation Stations\n\n",
                    "The parameter \"", precipParam, "\" should contain the ",
                    "number of precipitation stations used by the model. ",
                    "However, a number could not be extracted from its ",
                    "parameter file. Please investigate.\n\n",
                    "(This error occurred for \"", paramPath, "\")"))
    
    # If a model does not have this information specified,
    # output an error message
  } else {
    
    paste0("No method specified to locate \"", precipParam, "\" for model \"", 
           model, "\". ",
           "Please revise the script!") |>
      stop_script()
    
  }
  
  
  # Confirm that the number of precipitation stations in 'mergedDAT' matches
  # the value in 'expectedPrecip'
  error_if(expectedPrecip != 
             names(mergedDAT) |> str_subset("PRECIP") |> length(),
           paste0(model, " Configuration File - Precipitation Mismatch\n\n",
                  "The model parameter file states that ", expectedPrecip, " ",
                  "station(s) are required to supply precipitation data. However, ",
                  "the DAT file appears to have ", 
                  names(mergedDAT) |> str_subset("PRECIP") |> length(), " ", 
                  "precipitation stations. Please investigate.\n\n",
                  "(This error occurred for \"", paramPath, "\")"))
  
  
  # Check the required number of temperature stations next
  matchIndex <- paramVec |> 
    find_matches(tempParam, 
                 minMatches = 1, maxMatches = 2, 
                 filePath = paramPath)
  
  
  # Extract the number of temperature stations using 'matchIndex'
  if (model %in% c("PRMS", "SRP", "RRIHM", "SRPHM")) {
    
    # The line immediately after 'matchIndex' contains the number of precipitation stations
    expectedTemp <- paramVec[matchIndex[1] + 1] |>
      trimws() |> as.numeric()
    
    
    # Output an error if it cannot be found
    error_if(length(expectedTemp) == 0 || is.na(expectedTemp),
             paste0(model, " Configuration File - Temperature Stations\n\n",
                    "The parameter \"", tempParam, "\" should contain the ",
                    "number of temperature stations used by the model. ",
                    "However, a number could not be extracted from its ",
                    "parameter file. Please investigate.\n\n",
                    "(This error occurred for \"", paramPath, "\")"))
    
    # If a model does not have this information specified,
    # output an error message
  } else {
    
    paste0("No method specified to locate \"", tempParam, "\" for model \"", 
           model, "\". ",
           "Please revise the script!") |>
      stop_script()
    
  }
  
  
  # Confirm that the number of temperature stations in 'mergedDAT' matches
  # the value in 'expectedTemp'
  
  # First make sure the number of "TMIN" and "TMAX" stations is equivalent
  error_if(names(mergedDAT) |> str_subset("TMIN") |> length() !=
             names(mergedDAT) |> str_subset("TMAX") |> length(),
           paste0(model, " DAT File - Temperature Issue\n\n",
                  "The prepared DAT file for ", model, " appears to have ",
                  "an inconsistent number of temperature columns. ",
                  names(mergedDAT) |> str_subset("TMIN") |> length(), " ",
                  "\"TMIN\" column(s) were detected, while ",
                  names(mergedDAT) |> str_subset("TMAX") |> length(), " ",
                  "\"TMAX\" column(s) were found. Please investigate.\n\n",
                  "(This error occurred for \"", paramPath, "\")"))
  
  
  # Then, use "TMIN" (arbitrarily) and compare it to 'expectedTemp'
  error_if(expectedTemp != 
             names(mergedDAT) |> str_subset("TMIN") |> length(),
           paste0(model, " Configuration File - Temperature Mismatch\n\n",
                  "The model parameter file states that ", expectedTemp, " ",
                  "station(s) are required to supply temperature data. However, ",
                  "the DAT file appears to have ", 
                  names(mergedDAT) |> str_subset("TMIN") |> length(), " ", 
                  "temperature stations. Please investigate.\n\n",
                  "(This error occurred for \"", paramPath, "\")"))
  
  
  # If there are no issues, return nothing
  return(invisible(NULL))
  
}



outputDAT <- function (mergedDAT, startDate, endDate, dirPath, prmsPath, 
                       predictWY, model = "PRMS", quietly = FALSE) {
  
  # Write 'mergedDAT' to two folders:
  #  (1) In the hydrology directory, store the file under "PRMS > Input"
  #  (2) In the copied PRMS model files, 
  #      under "PRMS > input > climate_scenarios" 
  
  
  # The final filename of 'mergedDAT' will contain 'startDate' and 'endDate'
  datName <- paste0("DAT_", model, "_", startDate, "_", endDate, ".dat")
  
  
  # 'datName' will appear in the hydrology folder only
  # In "RR_PRMS", a generic name will be used instead
  genericName <- paste0("RR_", model, "_Input.dat")
  
  
  # Create a finalized version of 'mergedDAT':
  #  (1) Remove the "DATE" column
  #  (2) Round every numeric value to one decimal place (at most)
  #  (3) Convert every column to character (needed for the next step)
  finalDAT <- mergedDAT |>
    select(-DATE) |>
    mutate(across(where(is.numeric), ~ round(., 1))) |>
    mutate(across(everything(), as.character))
  
  
  # Add a header to the DAT file as well
  # It mainly describes the number of columns 
  headerDAT <- tibble(YEAR = c("Originally generated by J.A.Engott",
                               paste0("precip ", names(finalDAT) |> 
                                        str_subset("PRECIP") |> length()),
                               paste0("tmax ", names(finalDAT) |> 
                                        str_subset("TMAX") |> length()),
                               paste0("tmin ", names(finalDAT) |> 
                                        str_subset("TMIN") |> length()),
                               paste0("runoff ", names(finalDAT) |> 
                                        str_subset("RUNOFF") |> length()),
                               str_dup("#", 73)))
  
  
  finalDAT <- bind_rows(headerDAT,
                        finalDAT) |>
    mutate(across(everything(), ~replace_na(., "")))
  
  
  # Write 'finalDAT' to the hydrology folder first
  finalDAT |>
    writeOutput(paste0(dirPath, "/", model, "/Input/", datName) |> 
                  normalizePath(mustWork = FALSE),
                writeFunction = "write_tsv", quietly = quietly,
                col_names = FALSE)
  
  
  # Write 'finalDAT' to the PRMS model folder next
  # The name will be fixed as "RR_PRMS_Input.dat" 
  # for ease of modeling automation
  finalDAT |>
    writeOutput(list_model_components(model)[["DAT_LOC"]] |>
                  make_abs_model_path(prmsPath, useQuotes = FALSE) |>
                  paste0("/", genericName) |> 
                  normalizePath(mustWork = FALSE),
                writeFunction = "write_tsv", quietly = quietly,
                col_names = FALSE)
  
  
  # Update the PRMS control file next
  # (Its presence was already confirmed at the beginning of the script in 
  #  `validate_model_copy`)
  updateControlFilePRMS(dirPath, prmsPath, genericName, endDate, predictWY, model)
  
  
  # Update the PRMS batch file
  update_batch_file(prmsPath, model)
  
  
  # Finally, add metadata containing 'datName'
  updateMetadataCSV(dirPath,
                    list(datName) |>
                      set_names(paste0(model, "_FINAL_DAT_FILE_NAME")))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



updateControlFilePRMS <- function (dirPath, prmsPath, datName, endDate, 
                                   predictWY, model = "PRMS") {
  
  # Update the fields in the "prms_rr" control file
  # This customizes the PRMS model run
  
  # (Some metadata will be saved at the end of this function as well)
  
  
  # First, read in the file
  controlPath <- paste0(prmsPath, "/",
                        list_model_components(model)[["CONTROL"]]) |>
    normalizePath(mustWork = TRUE)
  
  
  prmsControl <- controlPath |>
    getFile(fileType = "OTHER")
  
  
  # 'prmsControl' is a vector of strings, with each element corresponding to a 
  # line of the control file
  # The parameters in these lines will be customized in preparation 
  # for the model run
  
  
  # The first parameter to update is the end date for the model run
  
  # This value will be based on 'predictWY'
  # If 'predictWY' is FALSE, use 'endDate'
  # Otherwise, use the end of the current water year
  if (predictWY) {
    
    modelEnd <- getModeledWY(endDate)[2]
    
  } else {
    
    modelEnd <- endDate
    
  }
  
  
  # Locate "end_time" in the control file
  targetLoc <- grep("^end_time$", prmsControl)[1]
  
  
  # Three lines after "end_time", the next three lines are the components of 
  # the end date for the model run
  prmsControl[targetLoc + 3] <- modelEnd |> year()
  prmsControl[targetLoc + 4] <- modelEnd |> month() |> sprintf(fmt = "%.2d")
  prmsControl[targetLoc + 5] <- modelEnd |> day() |> sprintf(fmt = "%.2d")
  
  
  # The next parameter to update is the name of the input DAT file
  # This will be a fixed name in all cases for ease of automation
  
  # This information is stored under the "data_file" parameter
  targetLoc <- grep("^data_file$", prmsControl)[1]
  
  
  # Three lines after "data_file", the DAT filename is specified
  
  # This path should be specified relative to the batch file's location
  
  prmsControl[targetLoc + 3] <- list_model_components(model)[["DAT_LOC"]] |>
    make_abs_model_path(prmsPath, useQuotes = FALSE) |> 
    paste0("/", datName) |> 
    normalizePath(mustWork = FALSE)
  
  
  # The final parameter to change is the name of the output file
  # This is stored under "nsubOutBaseFileName"
  targetLoc <- grep("^nsubOutBaseFileName$", prmsControl)[1]
  
  
  # Three lines after "nsubOutBaseFileName", the final output name is specified
  # To make the automated process easier, the names will always start with 
  # "RR_PRMS_Output_"
  prmsControl[targetLoc + 3] <- list_model_components(model)[["OUT_LOC"]] |>
    make_abs_model_path(prmsPath, useQuotes = FALSE) |> 
    paste0("/RR_", model, "_Output_") |> 
    normalizePath(mustWork = FALSE)
  
  
  # Write 'prmsControl' back to a file (overwriting the previous version)
  writeOutput(prmsControl, controlPath, quietly = TRUE)
  
  
  # Finally, save metadata about the model start date
  updateMetadataCSV(dirPath,
                    list(prmsControl[grep("start_time", prmsControl) + 3:5] |>
                           paste0(collapse = "-") |>
                           as.Date(format = "%Y-%m-%d")) |>
                      set_names(paste0(model, "_MODEL_START_DATE")))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



update_batch_file <- function (prmsPath, model = "PRMS") {
  
  # Update the "run.bat" file that initiates PRMS (or a similar model)
  
  
  # This file contains two commands:
  # cd [LOCATION OF BATCH FILE]
  # [PATH TO EXE] [PATH TO CONTROL FILE]
  
  
  # Get the planned directory location for the batch file
  batchDir <- list_model_components(model)[["BATCH"]] |>
    extract_folder_path() |>
    make_abs_model_path(prmsPath, useQuotes = FALSE)
  
  # The above code first extracts the relative path to the folder that 
  # contains the batch file
  # Then, `make_abs_model_path` combines it with 'prmsPath' to create an absolute
  # path for the batch file's parent folder
  
  
  # After that, prepare a path for the model executable file (like gsflow.exe)
  exePath <- list_model_components(model)[["EXE"]] |>
    make_abs_model_path(prmsPath, useQuotes = FALSE) |>
    path_rel(start = batchDir) |>
    use_backslash()
  
  # At first, `make_abs_model_path` establishes an absolute path to the model
  # executable file, but `path_rel` converts it into a path that is relative
  # to 'batchDir'
  
  
  # Get a relative path to the model control file too (like prms_rr.control)
  controlPath <- list_model_components(model)[["CONTROL"]] |>
    make_abs_model_path(prmsPath, useQuotes = FALSE) |>
    path_rel(start = batchDir) |>
    use_backslash()
  
  
  # NOTE: 'exePath' and 'controlPath' are not allowed to have spaces or use 
  #       quotation marks in their paths for RRIHM
  if (model %in% c("RRIHM")) {
    
    # Output an error message if that's the case
    error_if(grepl(" ", exePath) || grepl(" ", controlPath),
             paste0("Whitespace Detected in Path\n\n",
                    "A requirement of the executable file for ", model, " is ",
                    "that \"", exePath, "\" and \"", controlPath, "\" cannot ",
                    "contain spaces in their paths. Please correct them."))
    
    # This is why using relative paths for 'exePath' and 'controlPath' is 
    # advantageous; the model files should already not use spaces in their 
    # folder names, so even if the path to this GitHub repository has spaces,  
    # the model should be fine
    
  }
  
  
  # Combine these paths together into a set of two commands for the batch file
  batchCommands <- c(paste0("cd ", shQuote(batchDir)),
                     paste0(exePath, " ", controlPath))
  
  # The first command changes the working directory to the location of the 
  # batch file in the model directory
  # The second command then calls the model executable file, using the 
  # model control file as an argument
  
  
  # Write these commands to a batch file
  batchCommands |>
    writeOutput(list_model_components(model)[["BATCH"]] |>
                  make_abs_model_path(prmsPath, useQuotes = FALSE),
                quietly = TRUE)
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
