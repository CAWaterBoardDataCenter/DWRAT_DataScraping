# Run the RRIHM model
# Use the copy of the model files in the "Output" folder 


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("Shared_Scripts/!Shared_Functions_Importer.R")
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")


#### Functions ####

mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'RRW_v2_018_Run_RRIHM.R'!\n")
  
  
  # Confirm that the "RRIHM" folder was copied to "Output"
  prmsPath <- validate_model_copy("RRIHM")
  
  
  # Get the path to the batch file stored in the root directory
  batPath <- paste0(prmsPath, "/", list_model_components("RRIHM")[["BATCH"]]) |>
    normalizePath(mustWork = TRUE)
  
  
  # Notify the user of the impending model run
  cat("[1/1]\tStarting up model...\n")
  
  
  # Get the current time (for time tracking purposes)
  startTime <- Sys.time()
  
  
  # Run the batch file
  # All output in the Command Prompt window will be saved to 'modelOutput'
  modelOutput <- system(batPath, intern = TRUE)
  
  
  # Get the current time (for time tracking purposes)
  endTime <- Sys.time()
  
  
  # Check for errors
  # There should be several output files
  check_for_model_outputs("RRIHM", prmsPath, modelOutput, 
                          includeScriptGeneratedOutput = FALSE)
  
  
  # Output a completion message
  cat("\tDone!\n\n")
  
  
  # Save the model output to a file
  modelOutput |>
    writeOutput(paste0(prmsPath, "/", 
                       list_model_components("RRIHM")[["OUT_LOC"]], "/", 
                       "RRIHM_Console_Output.txt"),
                quietly = TRUE)
  
  
  # After that, tell the user how long the model run took
  cat(paste0("\n\nThe model ran in ", 
             difftime(endTime, startTime, units = "mins") |> round(),
             " minutes!\n"))
  
  
  # Output a completion message
  cat(col_green("\n'RRW_v2_018_Run_RRIHM.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
