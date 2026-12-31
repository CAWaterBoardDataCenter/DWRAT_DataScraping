# These functions rely on `git` commands to perform different actions

# (Note: As a result, the user's computer must allow the use of `git` commands
#        via Command Prompt. That means having Git for Windows installed.)

#### Functions ####

#' @title Get a Git Repository's Latest Commit Hash
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' If the current working directory is part of a git repository, this function 
#' will use "[git rev-parse](https://git-scm.com/docs/git-rev-parse)" to get 
#' the latest commit hash. That hash is returned as a single string. 
#' 
#' The exact git command used by this function is: `git rev-parse --short HEAD`
#' 
#' This means getting a shortened version of the hash for the latest commit
#' in the current branch.
#' 
#' This function uses a temporary batch file to execute the command, so a Windows
#' Operating System (OS) is expected. In addition, for the OS to be able to 
#' recognize this git command, the program 
#' [Git for Windows](https://git-scm.com/install/windows) must be installed.
#' 
#' @usage get_git_hash()
#' 
#' @returns A [character] string containing a git commit hash
#' 
#' @export
#' 
#' @examples
#' # If DWRAT_DataScraping was cloned from GitHub, 
#' # and the current working directory is somewhere in that repository's folders, 
#' # this function can return the latest commit hash, 
#' # indicating when it was last updated
#' print(get_git_hash())
#' 
get_git_hash <- function () {
  
  # Generate a temporary batch file that calls "git rev-parse"
  # to get the short hash of the current commit in the repository
  
  # Obtain the hash string from that command and return it
  
  
  # First, start by generating and running a temporary batch file
  # that contains the necessary git command
  hashRes <- c("git rev-parse --short HEAD",
               "exit") |>
    run_temp_bat()
  
  
  # Check for errors in executing the command
  hashRes <- check_for_git_errors(hashRes)
  
  
  # If 'hashRes' has been replaced with a single string that says "RETRY",
  # `check_for_git_errors` encountered an issue and attempted to resolve it
  # This funcion should now be reattempted 
  if (length(hashRes) == 1 && is.character(hashRes) && hashRes == "RETRY") {
    return(get_git_hash())
  }
  
  
  # Otherwise, if 'hashRes' is unchanged, continue with the procedure
  
  
  # The commit hash will be located on a line by itself 
  # immediately after the "rev-parse" call
  hashLoc <- find_matches(hashRes, "rev-parse")[1] + 1
  
  
  # If no issues occurred, extract the hash string from 'hashRes'
  hashRes <- hashRes[hashLoc]
  
  
  # Return the short commit hash
  return(hashRes)
  
}



check_for_git_errors <- function (commandRes) {
  
  # Given the results of executing git command(s), check for errors
  
  
  # For certain errors, perform special handling
  # (then retry the function that called it with the same original inputs)
  
  
  # First check for dubious ownership errors in 'commandRes'
  # This can be resolved automatically
  if (any(grepl("fatal", commandRes)) &&
      any(grepl("dubious ownership", commandRes))) {
    
    # If multiple users interact with the same local copy of a git repository,
    # an error message like this may appear:
    # "fatal: detected dubious ownership in repository at '[PATH]'"
    
    # The solution is to reconfigure git and mark this location as a safe directory
    
    
    # Notify the user about this attempt
    cat("\n\n")
    print(commandRes)
    cat("\n\n")
    cat("Attempting to correct a dubious ownership error!")
    cat("\n\n")
    
    
    # Submit a corrective git command using a temporary batch file
    dubiousRes <- c(paste0("git config --global --add safe.directory ",
                           getwd() |> normalizePath() |> shQuote()),
                    "exit") |>
      run_temp_bat()
    
    
    # Call this function to make sure there were no errors with that command
    check_for_git_errors(dubiousRes)
    
    
    # If there were no issues, retry the function that called this one
    # Now, there should be no dubious ownership errors
    return("RETRY")
    
    # Return a string containing the word "RETRY" to signify that 
    # the procedure should be attempted again
    
    
    # That function will eventually call this function again, but 
    # hopefully the dubious ownership issue is now resolved
    
    # Otherwise this process would repeat indefinitely
    
    # There are safeguards to prevent that occurrence, though
    # (e.g, that's why 'dubiousRes' is checked)
    
    # Plus, messages will be logged, so unintentional recursion should be noticeable
    
  }
  
  
  # Next, check the text of 'commandRes'
  # Look for indicators of failure (e.g., words like 'fatal' and 'error')
  
  # Also check if 'commandRes' has a "status" attribute attached
  # (with an exit status of '1')
  if (command_failed(commandRes, expanded.check = TRUE)) {
    
    # Print the full set of text in 'commandRes'
    cat("\n\n")
    print(commandRes)
    cat("\n\n")
    
    
    # Then, output an error message for the user
    paste0("Could Not Execute Git Commands\n\n",
           "The procedure failed. Please investigate the messages ",
           "shown above.") |>
      stop_script()
    
  }
  
  
  # If there are no issues, return 'commandRes'
  return(commandRes)
  
}
