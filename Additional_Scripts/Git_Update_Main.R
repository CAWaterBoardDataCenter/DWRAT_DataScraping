# Make sure the "main" branch of the DWRAT_DataScraping repository is active 
# and the code is up-to-date

# This script uses a temporary batch file to perform git-related actions

# The branch is switched to "main" and all unstaged changes are cleared
# (though spreadsheets are excluded from this to prevent overwriting control files)

# Then, the main branch is updated with the latest changes from the repository


# This script is intended to be used in workflow batch files
# At the start of a process, it will refresh the repository automatically

# Do not use this script for development work


# Please note that "git" must be installed for this script to function
# (Otherwise, Command Prompt will not support these commands)

# Also note that this script is written entirely in base R in case it is used 
# before repository setup is complete 

#### Setup ####

# Clear the environment
base::remove(list = ls())


# No shared functions or packages are imported by this script
# (This is intentional as the script may be run before `renv` is setup)


#### Functions ####

mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'HLP_005_Git_Update_Main.R'!\n\n")
  
  
  cat("[1/1]\tRunning git commands to setup the repository...\n")
  
  
  # Create a temporary batch file to execute via Command Prompt
  tempBat <- "temp-git.bat"
  
  
  # Write several git commands to this bat file:
  
  c(#        (*) Label the "DWRAT_DataScraping" folder as a safe directory
    #            (to avoid dubious ownership errors)
    paste0("git config --global --add safe.directory ",
           getwd() |> normalizePath() |> shQuote(), " && ",
           
           # (*) Switch to the main branch
           "git switch main", " && ",    
           
           # (*) Temporarily stage the control file spreadsheets
           "git add \\*.xlsx", " && ", 
           
           # (*) Overwrite all unstaged files with their unchanged versions
           "git checkout .", " && ", 
           
           # (*) Move all staged files back to being unstaged 
           #     (i.e., the control spreadsheets)
           "git restore --staged .", " && ", 
           
           # (*) Pull the latest changes in "main"
           "git pull origin main"),
    
    # (*) Call "exit" to ensure that git closes properly
    "exit") |>
    writeLines(tempBat)
  
  
  # Use `system` to execute the batch file
  gitRes <- system(tempBat, intern = TRUE)
  
  
  # Delete the batch file after these operations are complete
  unlink(tempBat)
  
  
  # Finally, check 'gitRes' for errors
  cat("\n\n")
  print(gitRes)
  cat("\n\n")
  
  
  # If an error occurred, its message will appear in 'gitRes'
  if (any(grepl("(fatal)|(error)|(fail)|(abort)", gitRes, ignore.case = TRUE)) ||
      (!is.null(attr(gitRes, "status", exact = TRUE)) && 
       attr(gitRes, "status", exact = TRUE) == 1)) {
    
    # Output an error message for the user
    paste0("Could Not Execute Git Commands\n\n",
           "The procedure failed. Please investigate the messages ",
           "shown above.") |>
      stop()
    
  }
  
  
  # If there are no issues, conclude the script
  cat("\tDone!\n\n")
  
  
  cat("\n'HLP_005_Git_Update_Main.R' is complete!\n\n")
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
