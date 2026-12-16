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





