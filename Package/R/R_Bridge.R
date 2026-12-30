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


