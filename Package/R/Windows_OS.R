# Functions that rely on commands from the Windows Operating System (OS)



#' @title Execute a Temporary Windows Batch File
#' 
#' @description
#' ...
#' 
#' @details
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
run_temp_bat <- function (commands, path = "temp.bat") {
  
  # Generate a temporary batch file containing Windows OS commands
  
  # After creating this file, execute it, and then delete it
  
  # This function will return the output from the run attempt
  
  
  # With the commands included in 'commands', generate the temporary batch file
  commands |>
    writeOutput(path, writeFunction = "write_lines", quietly = TRUE)
  
  
  # Execute the file and store its results
  res <- system(path, intern = TRUE)
  
  
  # Remove the temporary batch file afterwards
  unlink(path)
  
  
  # Return the Command Prompt output
  return(res)
  
}



#' @title Check if an OS Command Failed
#' 
#' @description
#' ...
#' 
#' @details
#' If a call using [system()] failed, the captured console output may have a
#' "status" attribute attached to it. 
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
command_failed <- function (commandRes, expanded.check = FALSE) {
  
  # Given the output of a call to `system`, check if errors occurred
  
  # The standard check uses the "status" attribute of 'commandRes'
  # If that status is present, and its value is 1, an error occurred
  # (If no error occurred)
  
  
  # Data Validation
  validate_parameter(commandRes, type = c("character", "numeric"))
  validate_parameter(expanded.check, type = "logical")
  
  # Note: If 'commandRes' contains only a single number as the result,
  #       it may be interpreted as a numeric vector instead of a character vector
  #       For that reason, both "character" and "numeric" are valid type options
  
  
  # This function should return TRUE if an error is detected
  
  # The standard check looks for the "status" attribute, which should not be NULL
  # and should have a value of 1 (when an error occurs)
  
  # If 'expanded.check' is TRUE, an additional search is performed
  # If the text of 'commandRes' contains words like "fatal" or "error", 
  # this function will return TRUE (even if the first check fails)
  
  return ((!is.null(attr(commandRes, "status", exact = TRUE)) && 
            attr(commandRes, "status", exact = TRUE) == 1) ||
            (expanded.check == TRUE && 
               any(grepl("(fatal)|(error)|(fail)|(abort)", commandRes, ignore.case = TRUE))))
  
}




