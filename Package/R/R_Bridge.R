# These functions support using other R scripts in a procedure and
# using Command Prompt to run R scripts

#' @title Get an Absolute Path to Rscript.exe
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
detect_Rscript_exe <- function () {
   
  # Look for "Rscript.exe" in the active installation of R
  # (It should be in the "bin" folder)
  
  # Return a path to that exe file
  
  
  # Check the expected location of "Rscript.exe"
  exePath <- paste0(R.home(), "/bin/Rscript.exe") |>
    normalizePath(mustWork = FALSE)
  
  
  # Confirm that 'exePath' exists
  if (!file.exists(exePath)) {
    
    paste0("RScript.Exe Not Found\n\n",
           "This procedure requires the executable version of R. However, \"",
           exePath, "\" did not point to a valid file. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Return 'exePath' if there are no issues
  return(exePath)
  
}



#' @title Import Another R Script's Functions into the Environment
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' This is a wrapper for calling [toggle_and_run_script()] with 
#' the 'disable.main.call' parameter set to TRUE
#' 
#' @usage import_functions(scriptPath)
#' 
#' @param scriptPath A character string containing the path to a workflow R script
#' 
#' @returns ...
#' 
#' @seealso [toggle_and_run_script()]
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
import_functions <- function (scriptPath) {
  
  # Toggle another workflow script to temporarily disable the 
  # environment clearing commands and main function call
  
  # Then, run that script, importing its functions into the environment
  return(toggle_and_run_script(scriptPath, disable.main.call = TRUE))
  
}



#' @title Execute Another R Script
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' ...
#' 
#' @usage ...
#' 
#' @param ... ...
#' 
#' @returns ...
#' 
#' @export
#' 
#' @examples
#' # ...
#' 
toggle_and_run_script <- function (scriptPath, disable.main.call = FALSE) {
  
  # In the text of another script, temporarily disable the lines of code 
  # that call the `remove` function to clear the environment
  
  # Then, run that script
  
  # After that, enable the `remove` function calls again
  
  # If 'disable.main.call' is TRUE, the call to `mainProcedure` is disabled too
  # at the same time as `remove` (and it is restored afterwards as well)
  # (this is done if the desired action is to import all of a function's scripts
  #  into the current environment)
  
  
  # Data Validation
  validate_parameter(scriptPath, type = "character", length = 1)
  validate_parameter(disable.main.call, type = "logical", length = 1)
  
  
  # Make sure 'scriptPath' points to a real file
  error_if(!file.exists(scriptPath),
           paste0("Script Does Not Exist\n\n",
                  "The path \"", scriptPath, "\" does not point to a valid ",
                  "file. Please investigate."))
  
  
  # Disable `base::remove(list = ls())`
  toggle_env_clear(scriptPath, comment.out = TRUE)
  
  
  # If 'disable.main.call' is TRUE, toggle `mainProcedure` too
  if (disable.main.call) {
    toggle_main_function_call(scriptPath, comment.out = TRUE)
  }
  
  
  # Run the script
  res <- catch_warnings_and_errors({
    source(scriptPath)
  })
  
  # If the script fails to run successfully, this function will stop the procedure
  # (but only after returning that script back to normal)
  
  
  # Enable `base::remove(list = ls())`
  toggle_env_clear(scriptPath, comment.out = FALSE)
  
  
  # If 'disable.main.call' is TRUE, restore the call to `mainProcedure` 
  if (disable.main.call) {
    toggle_main_function_call(scriptPath, comment.out = FALSE)
  }
  
  
  # If there was an issue when running the script, 
  # 'res' will contain an error or warning message
  
  # In that case, output an error message
  if (caught_issue(res)) {
    
    cat("\n\n")
    print(res)
    cat("\n\n")
    
    
    paste0("Issue Encountered When Running Script\n\n",
           "When running the script \"", scriptPath, "\", the above message ",
           "was returned. Please investigate.") |>
      stop_script()
    
  }
  
  
  # Otherwise, return nothing
  return(nothing())
  
}



toggle_env_clear <- function (scriptPath, comment.out = TRUE) {
  
  # Edit a script to either comment or uncomment the lines that 
  # clear the working environment
  
  # This script searches for lines that contain:
  # "base::remove(list = ls())"
  
  # If 'comment.out' is TRUE, add "#" to the beginning of these lines
  
  # If 'comment.out' is FALSE, remove "#" from the beginning of these lines
  
  
  # Read the lines of 'scriptPath'
  scriptVec <- get_file(scriptPath, fileType = "OTHER")
  
  
  # Get the lines that clear the environment
  matchLines <- find_matches(scriptVec, "^[ #]*(base::)?remove\\(list = ls\\(\\)\\)\\s*$", 
                             minMatches = 1, maxMatches = Inf, filePath = scriptPath)
  
  # This regular expression checks for lines that:
  
  #  (*) Optionally start with one or more spaces and/or comment hashtags
  #  (*) Contains "base::remove(list = ls())" (with the "base::" part optional)
  #  (*) Optionally end with one or more spaces
  
  
  # If 'comment.out' is TRUE, set those lines with a "#" at the beginning
  # Otherwise, set those lines without any "#" at the beginning
  if (comment.out) {
    
    # Make sure these removal lines are commented out
    scriptVec[matchLines] <- paste0("# ", scriptVec[matchLines])
    
  } else {
    
    # Make sure these removal lines are NOT commented out
    scriptVec[matchLines] <- scriptVec[matchLines] |>
      str_remove("^[ #]*")
    
  }
  
  
  # Write 'scriptVec' back to its file
  writeOutput(scriptVec, scriptPath, "write_lines", quietly = TRUE)
  
  
  # Return nothing
  return(invisible(NULL))
  
}



toggle_main_function_call <- function (scriptPath, comment.out = TRUE, 
                                       main.name = "mainProcedure") {
  
  # Edit a script to either comment or uncomment the line that 
  # executed the primary function (commonly called "mainProcedure")
  
  # This script searches for lines that contain:
  # 'main.name' followed by a left parenthesis "("
  
  # If 'comment.out' is TRUE, add "#" to the beginning of these lines
  
  # If 'comment.out' is FALSE, remove "#" from the beginning of these lines
  
  
  # Read the lines of 'scriptPath'
  scriptVec <- get_file(scriptPath, fileType = "OTHER")
  
  
  # Get the lines that call this function
  matchLines <- main.name |>
    str_escape() |>
    paste0("^[ #]*", ... = _, "\\(") |>
    find_matches(scriptVec, pattern = _, 
                 minMatches = 1, maxMatches = 1, filePath = scriptPath)
  
  # This regular expression checks for lines that:
  
  #  (*) Optionally start with one or more spaces and/or comment hashtags
  #  (*) Contain the function name 'main.name' (e.g., "mainProcedure")
  #  (*) Followed by one opening parenthesis "("
  
  
  # If 'comment.out' is TRUE, set those lines with a "#" at the beginning
  # Otherwise, set those lines without any "#" at the beginning
  if (comment.out) {
    
    # Make sure these lines are commented out
    scriptVec[matchLines] <- paste0("# ", scriptVec[matchLines])
    
  } else {
    
    # Make sure these lines are NOT commented out
    scriptVec[matchLines] <- scriptVec[matchLines] |>
      str_remove("^[ #]*")
    
  }
  
  
  # Write 'scriptVec' back to its file
  writeOutput(scriptVec, scriptPath, "write_lines", quietly = TRUE)
  
  
  # Return nothing
  return(invisible(NULL))
  
}


