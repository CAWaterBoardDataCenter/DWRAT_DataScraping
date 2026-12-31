# Many of these functions condense repetitive actions into function calls



#' @title Case-Insensitive %in% Operator
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' ...
#' 
#' @usage x %case_in% y 
#' 
#' @param ... ...
#' 
#' @returns A single Boolean ('TRUE' if the left-hand value is present within
#' the right-hand value when ignoring case) 
#' 
#' @export
#' 
#' @examples
#' # Lowercase and uppercase letters are equivalent with %case_in%
#' "a" %case_in% "A"
#' 
#' "B" %case_in% letters
#' 
#' # All other characteristics of the operator match %in%
#' 2:5 %case_in% 4:9
#' 
#' # NA is handled the same way as %in%
#' NA %case_in% letters
`%case_in%` <- function (l, r) {
  
  # Case-insensitive %in% operator
  
  # Returns TRUE or FALSE depending on whether 'l' is contained within 'r'
  
  # The main difference is that the comparison is case-insensitive
  
  return(tolower(l) %in% tolower(r))
  
}



#' @title Case-Insensitive %notin% Operator
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' ...
#' 
#' @usage x %case_notin% y 
#' 
#' @param ... ...
#' 
#' @returns A single Boolean ('TRUE' if the left-hand value is NOT present within
#' the right-hand value when ignoring case) 
#' 
#' @export
#' 
#' @examples
#' # ...
`%case_notin%` <- function (l, r) {
  
  # Case-insensitive %notin% operator
  
  # Returns TRUE or FALSE depending on whether 'l' is not present within 'r'
  
  # The main difference is that the comparison is case-insensitive
  
  return(!(tolower(l) %in% tolower(r)))
  
}



#' @title Bind Data Frames by Row (with Type Mismatch Handling)
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' This function applies [dplyr::bind_rows()] with handling for mismatched types
#' 
#' If two columns have the same name, but different types, they are both coerced
#' into [character]-type columns
#' 
#' ...
#' 
#' @usage ... 
#' 
#' @param x A data frame (or equivalent)
#' 
#' @param y A data frame (or equivalent)
#' 
#' @returns ... 
#' 
#' @export
#' 
#' @examples
#' # ...
bind_rows_sda <- function (x, y) {
  
  # Bind two data frames together using `bind_rows`
  
  # However, before performing the append operation,
  # check the columns shared between 'x' and 'y'
  
  # Make sure they are the same type (otherwise `bind_rows` may fail)
  
  
  # Get the shared columns between the two data frames
  sharedCols <- base::intersect(names(x), names(y))
  
  
  # Iterate through all shared columns, if there are any
  if (length(sharedCols) > 0) {
    
    for (i in 1:length(sharedCols)) {
      
      # If the types of the shared column match, skip to the next iteration
      if (typeof(x[[sharedCols[i]]]) == 
          typeof(y[[sharedCols[i]]])) {
        next
      }
      
      
      # Otherwise, convert the column to "character" in both variables
      x[[sharedCols[i]]] <- x[[sharedCols[i]]] |>
        as.character()
      
      y[[sharedCols[i]]] <- y[[sharedCols[i]]] |>
        as.character()
      
    }
    
  }
  
  
  # Bind 'x' and 'y' together
  # Return this result
  return(dplyr::bind_rows(x, y))
  
}



#' @title ...
#' 
#' @description
#' ...
#' 
#' @details
#' 
#' ...
#' The 'expr' parameter should be encased in curly braces ("{" and "}"), if it 
#' consists of multiple R code expressions
#' 
#' @usage ... 
#' 
#' @param expr The line(s) of R code that will be attempted
#' 
#' @returns ... 
#' 
#' @export
#' 
#' @examples
#' # ...
catch_warnings_and_errors <- function (expr) {
  
  # This function is a wrapper for `tryCatch`
  # It will attempt to execute the R code expression ('expr')
  
  # The function will return either the result of `expr`, 
  # or a warning/error message that was encountered while running the code
  
  tryCatch(expr,
           error = function (e) e,
           warning = function (w) w)
  
}



#' @title ...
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
#' @returns A single Boolean ('TRUE' if an error or warning occurred) 
#' 
#' @export
#' 
#' @examples
#' # ...
caught_issue <- function (tryCatchRes) {
  
  # After `tryCatch` has been applied, this function can help check the result
  
  # If an error or warning occurred, this function will return TRUE
  # Otherwise, if there are no issues, it returns FALSE
  
  return(any(c("error", "warning") %in% class(tryCatchRes)))
  
}



#' @title Extract a File Name from a File Path 
#' 
#' @description
#' This function is a shortcut for applying [stringr::str_remove()] to remove 
#' all folders from a file path. For example, given a path like 
#' "C:/Users/.../example.txt" or "C:\\Users\\...\\example.txt", this function 
#' can return "example.txt". 
#' 
#' @details
#' 
#' This function relies on the default greedy behavior of pattern matching with 
#' [stringr::str_remove()]. The regular expression in `extract_filename` matches 
#' with everything in a string from its beginning to a backslash or forward slash. 
#' With a [greedy approach](https://stackoverflow.com/questions/2301285/what-do-lazy-and-greedy-mean-in-the-context-of-regular-expressions),
#' this will match everything in a file path until the final slash. The end result
#' of [stringr::str_remove()] will be the remnants of the string after that slash; 
#' this should be just the filename. 
#' 
#' @usage extract_filename(path) 
#' 
#' @param path A [character] vector containing one or more file paths.
#' 
#' @returns A [character] [vector] with the same size as `path`.
#' 
#' @export
#' 
#' @examples
#' # Given a vector of paths, extract the filename portion
#' paths <- c("test.txt", "example/test.txt", "example_2\\test.txt")
#' 
#' # The function works with either a single string or multiple elements
#' extract_filename(paths[1])
#' 
#' extract_filename(paths)
extract_filename <- function (path) {
  
  # Extract a filename from a file path
  
  # (e.g., getting "example.txt" from "C:/Users/.../example.txt")
  
  return(path |>
           stringr::str_remove("^.+[/\\\\]"))
  
  # This regular expression removes everything from the beginning of the string
  # to a forward slash or backslash 
  # (since the search is greedy by default, it will stop at the final slash)
  
  
  # Should this approach be replaced with `basename`?
  
}



#' @title Extract a Folder Path from a File Path 
#' 
#' @description
#' This function relies on [basename()] to extract the path to a file's parent
#' folder
#' 
#' @details
#' 
#' In general, this function is simply a wrapper for [basename] with a
#' name that is slightly clearer about the intended outcome. 
#' 
#' @usage extract_folder_path(path) 
#' 
#' @param path A [character] vector containing one or more file paths.
#' 
#' @returns A [character] [vector] with the same size as `path`.
#' 
#' @export
#' 
#' @examples
#' # Given a vector of paths, extract the folder path
#' # (This is essentially everything except for the filename portion)
#' paths <- c("test.txt", "example/test.txt", "example_2\\test.txt")
#' 
#' # The function works with either a single string or multiple elements
#' extract_folder_path(paths[1])
#' 
#' extract_folder_path(paths)
extract_folder_path <- function (path) {
  
  # Extract a folder path from a file path
  
  # (e.g., getting "C:/Users/.../" from "C:/Users/.../example.txt")
  
  return(dirname(path))
  
}



#' @title Find a Match in a Vector
#' 
#' @description
#' This function is a wrapper for the process of using [grep()] to find matches
#' in a vector. It includes an optional error handling procedure related to the 
#' number of matches found for a pattern. 
#' 
#' @details
#' 
#' `find_matches` helps find elements in a vector that satisfy a specified pattern 
#' requirement. Just like [grep()], it can return either a numeric vector of indices 
#' or a character vector with strings that match `pattern`. 
#' 
#' Please note that, aside from `ignore.case`, `fixed`, and `value`, this function 
#' relies on the default values of optional parameters in [grep()]. 
#' 
#' `minMatches` and `maxMatches` can help validate the results. With their default 
#' values, a `pattern` should result in exactly one match in `x`. If not, the function
#' outputs an error message. To disable the error handling procedure, consider 
#' setting `minMatches` and `maxMatches` to `-Inf` and `Inf`, respectively. 
#' 
#' `filePath` is an optional argument that only affects error messages. If `x`
#' originated from a file, the path to that file can be specified here. Then, if 
#' an error occurs, the output message will include this string. This can help 
#' with debugging. 
#' 
#' @usage find_matches(x, pattern, minMatches = 1, maxMatches = 1, 
#'              returnIndex = TRUE, filePath = NULL, 
#'              ignore.case = FALSE, fixed = FALSE) 
#' 
#' @param x A [character] vector that will be searched for matches.
#' 
#' @param pattern A [character] string that contains a regular expression. This
#' will be applied to `x` to search for matches.
#' 
#' @param minMatches An [integer] that identifies the minimum number of acceptable
#' matches that can be found by `pattern` in `x`.
#' 
#' @param maxMatches An [integer] that identifies the maximum number of acceptable
#' matches that can be found by `pattern` in `x`.
#' 
#' @param returnIndex A [logical] value that toggles whether a [numeric] or 
#' [character] vector is returned by the function. If TRUE (the default), matching elements' 
#' indices will be returned by the function. Otherwise, the function will return 
#' the actual elements within `x` that match `pattern`. (This is the complement of 
#' the `value` argument in [grep()])
#' 
#' @param filePath An optional `character` string (with default value `NULL`). This should 
#' be the path to the file that is the source of `x`. See 'Details' for more information. 
#' 
#' @param ignore.case A [logical] value that affects case sensitivity in the pattern 
#' matching algorithm. Exactly like [grep()], this argument is FALSE by default, 
#' causing `pattern` to be case sensitive in its search (e.g., "A" and "a" are 
#' treated differently). If this argument is TRUE, case is ignored during matching 
#' (e.g., "A" and "a" are equivalent). 
#' 
#' @param fixed A [logical] value that determines whether `pattern` is treated like 
#' a regular expression. Just like [grep()], this parameter is FALSE by default, 
#' and `pattern` is applied in matching as a regular expression. Specify `TRUE` if 
#' literal matches are desired (when TRUE, `fixed` can override other arguments). 
#' 
#' @returns Either a [character] or [integer] [vector]. Empty vectors are possible.
#' 
#' @export
#' 
#' @examples
#' # Given a vector of strings, find the index or indices that match a pattern
#' find_matches(month.abb, "o")
#' 
#' # To return the actual strings instead of their indices, use 'returnIndex'
#' find_matches(month.abb, "D", returnIndex = FALSE)
#' 
#' # Adjust expectations for results using 'minMatches' and 'maxMatches'
#' find_matches(month.abb, "e", minMatches = 3, maxMatches = 3)
#' 
#' # Disable error-checking entirely by setting 'minMatches' and 'maxMatches' to extreme values
#' find_matches(month.abb, "z", minMatches = -Inf, maxMatches = Inf)
find_matches <- function (x, pattern, minMatches = 1, maxMatches = 1, 
                         returnIndex = TRUE, filePath = NULL, 
                         ignore.case = FALSE, fixed = FALSE) {
  
  
  # Given a regular expression pattern, search a character vector for matches
  
  # If the number of matches does not match expectations, throw an error
  
  # Otherwise, return either the index of the match(es) or the values themselves
  # (based on the value of 'returnIndex')
  
  
  # First, apply `grep` to get the number of matches in 'x'
  matchIndex <- grep(pattern = pattern, x = x, value = !returnIndex, 
                     ignore.case = ignore.case, fixed = fixed)
  
  # 'ignore.case' and 'fixed' are the exact same arguments as their `grep` counterparts
  
  # When 'returnIndex' is TRUE, the 'value' argument is set to FALSE (returning index values)
  # When 'returnIndex' is FALSE, 'value' is TRUE, returning the matching string(s) instead
  
  
  # Next, check if the number of results is as expected
  
  
  # Make sure 'minMatches' and 'maxMatches' have reasonable values
  if (minMatches > maxMatches) {
    paste0("Argument 'minMatches' is greater than argument 'maxMatches'") |>
      stop_script()
  }
  
  
  # Check if 'matchIndex' has fewer matches than 'minMatches'
  if (length(matchIndex) < minMatches) {
    
    paste0("Expected ", minMatches, " match", 
           dplyr::if_else(minMatches != 1, "es", ""),
           ", but \"", pattern, "\" had only ", length(matchIndex), 
           " match", dplyr::if_else(length(matchIndex) != 1, "es", ""), ".", 
           dplyr::if_else(is.null(filePath), 
                   "",
                   paste0("\n\nPlease investigate \"", filePath, "\""))) |>
      stop_script()
    
  }
  
  
  # Alternatively, check if the length of 'matchIndex' exceeds 'maxMatches'
  if (length(matchIndex) > maxMatches) {
    
    paste0("Expected at most ", maxMatches, " match", 
           dplyr::if_else(maxMatches > 1, "es", ""),
           ", but \"", pattern, "\" had ", length(matchIndex), 
           " match", dplyr::if_else(length(matchIndex) > 1, "es", ""), " instead.",
           dplyr::if_else(is.null(filePath), 
                   "",
                   paste0("\n\nPlease investigate \"", filePath, "\""))) |>
      stop_script()
    
  }
  
  
  # Return 'matchIndex' if there are no issues
  return(matchIndex)
  
}



#' @title ...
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
generate_workflow_bat <- function (masterScriptPath, batName, archiveScriptPath) {
  
  # For one of the repository's workflows, generate a batch file that can
  # trigger it automatically
  
  # 'masterScriptPath' points to the workflow's master script that will be executed
  # (it should be relative to the working directory or an absolute path)
  
  # Based on this path, the destination for the batch file and log file 
  # will be inferred
  
  # 'batName' is the name of the batch file that will be generated
  # It will also be used in the name of the log file
  
  # And 'archiveScriptPath' is the workflow-specific script that will copy a log
  # file to the model archive folder
  
  
  # Start with some data validation
  
  validate_parameter(masterScriptPath, type = "character", length = 1)
  validate_parameter(batName, type = "character", length = 1)
  validate_parameter(archiveScriptPath, type = "character", length = 1)
  
  
  # Remove any file extension portion that may appear in 'batName'
  batName <- batName |> stringr::str_remove("\\..+$")
  
  
  # Output an error if 'masterScriptPath' or 'archiveScriptPath' is invalid
  error_if(!file.exists(masterScriptPath),
           paste0("Invalid Path Specification\n\n",
                  "The workflow master script does not appear to exist. The ",
                  "path \"", masterScriptPath, "\" seems to be invalid. Please ",
                  "investigate and make revisions."))
  
  
  error_if(!file.exists(archiveScriptPath),
           paste0("Invalid Path Specification\n\n",
                  "The script that archives workflow log files does not appear to ",
                  "exist. The path \"", masterScriptPath, "\" seems to be ",
                  "invalid. Please investigate and make revisions."))
  
  
  # Next, prepare file paths for the batch commands
  
  
  # Given the file path in 'masterScriptPath', create the path to the "Workflow_Bin" 
  # folder for that workflow
  # This is where the batch file and log file will be stored
  outDir <- masterScriptPath |> extract_folder_path() |>
    stringr::str_replace("[/\\\\].+?$", "/Workflow_Bin") |>
    normalizePath(mustWork = FALSE)
  
  # To get 'outDir', the folder path from 'masterScriptPath' is extracted
  # Then, the last folder name in that path is replaced by "Workflow_Bin"
  #
  # The regular expression looks for a forward slash or backslash, followed by 
  # one or more characters until the end of the string
  #
  # There is a "?" after the "+" in this expression that causes the pattern matching 
  # to be lazy instead of greedy
  # This means that matching is only done with the bare minimum of the string
  # Thus, the regular expression only selects the last folder name in the path
  #
  # After that, `normalizePath` converts 'outDir' into an absolute path
  
  
  # Before proceeding, make sure 'outDir' exists
  error_if(!dir.exists(outDir),
           paste0("Could Not Find \"Workflow_Bin\" Folder\n\n",
                  "Every workflow in the repository should have a \"Workflow_Bin\" ",
                  "folder. However, the script failed to locate it. This folder ",
                  "should have been a sibling to the master script's folder (\"", 
                  masterScriptPath, "\").\n\n",
                  "Unfortunately, \"", outDir, "\" does not appear to exist. ",
                  "Please investigate.") )
  
  
  # Use 'outDir' to construct the paths to the batch file and the log file
  batPath <- paste0(outDir, "/", batName, ".bat") |>
    normalizePath(mustWork = FALSE)
  
  logPath <- paste0(outDir, "/", batName, ".log") |>
    normalizePath(mustWork = FALSE)
  
  
  # This batch file requires a path to "Rscript.exe"
  rPath <- detect_Rscript_exe()
  
  
  # Customize the call to R with these options
  # https://rstudio.github.io/r-manuals/r-intro/Invoking-R.html
  rOpts <- " --no-save --no-restore --no-Rconsole "
  
  # There will be no .RData files and .RHistory files saved or imported 
  # There won't be a console for user interactions either
  
  
  # Write several commands to this bat file:
  
  c(# Switch to the repository's working directory
    paste0("cd ", getwd() |> normalizePath() |> shQuote()),
    
    # Run a series of commands in succession (and dependence)
    # (i.e., a command won't run unless the previous one succeeds)
    paste0("(",
           
           # Run "Git_Update_Main.R" to ensure the scripts are up-to-date
           shQuote(rPath), rOpts, 
           shQuote("Additional_Scripts\\Git_Update_Main.R"),
           
           " && ",
           
           # Execute the master script to run the entire workflow process
           shQuote(rPath), rOpts, 
           shQuote(masterScriptPath),
           
           # All output is stored in a new log file established at 'logPath'
           ") > ", shQuote(logPath), " 2>&1 "),
    
    # Copy the log file to the model archive folder
    paste0(shQuote(rPath), rOpts, 
           shQuote(archiveScriptPath)),
    
    # Call "exit" to ensure that the batch file closes properly
    "exit") |>
    writeOutput(batPath, writeFunction = "write_lines")
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#' @title ...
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
make_year_month_col <- function (year = NA_real_, month = NA_real_, as.date = FALSE, date = NA_Date_) {
  
  # Given vectors containing years and months, create a vector of strings
  # that combine them in a "year-month" format
  
  # If 'as.date' is TRUE, these values will be returned as a Date vector instead
  
  # (This is a function to ensure consistency in the separator that's used
  #  to construct this data)
  
  
  # Alternatively, instead of 'year' and 'month', 'date' can be specified instead
  # This should be a vector of date values, and the "year-month" column can be
  # prepared using that data
  
  
  if (any(is.na(date))) {
    
    validate_parameter(year, type = c("integer", "double", "character"))
    validate_parameter(month, type = c("integer", "double", "character"))
    
  } else if (all(is.na(year)) && all(is.na(month))) {
    
    validate_parameter(date, class = "date")
    
  } else {
    
    paste0("Either both 'year' and 'month' must be specified, or 'date' ",
           "must be provided") |>
      stop_script()
    
  }
  
  
  validate_parameter(as.date, type = "logical")
  
  
  # If 'date' is NA, use 'year' and 'month'
  if (all(is.na(date))) {
    
    # Combine the two variables and return a vector
    if (as.date[1] == FALSE) {
      
      # Hyphens are used to separate the years and months
      return(paste0(year, "-", twoDigitText(month)))
      
    } else {
      
      # If 'as.date' is TRUE, the strings will be converted into Date values
      return(paste0(year, "-", month) |>
               lubridate::as_date(format = "%Y-%m"))
      
    }
    
  } else {
    
    # Reformat 'date' and return it
    if (as.date[1] == FALSE) {
      
      # Hyphens are used to separate the years and months
      return(format(date, "%Y-%m"))
      
    } else {
      
      # If 'as.date' is TRUE, the strings will be converted into Date values
      return(format(date, "%Y-%m") |>
               lubridate::as_date(format = "%Y-%m"))
      
    }
    
  }
  
}



#' @title A Silent NULL
#' 
#' @description
#' For Functions with Nothing to Return
#' 
#' @details
#' 
#' Many functions have no intended return value. But every function has to end 
#' with something being returned (if this is not specified, the last statement 
#' in the function is used to determine the return value, but we should be specific
#' and intentional in our functions). When there is nothing specific to be returned,
#' [NULL] is a good option to return in those cases. 
#' 
#' However, we don't want it to be that prominent when the function is called. By 
#' default, if we just returned NULL, it could be printed to the console each time 
#' the function is used. For that reason, we apply [invisible()] to NULL, hiding
#' it from the console when the function is used and generally keeping it silent.
#' 
#' NULL is still there, so if you do things like assign the function's result 
#' to a variable, you will still see that NULL is being returned. But this keeps
#' it more subtle and out of the way.
#' 
#' This function can help distinguish between cases where a function returning 
#' NULL actually means something (or is a sign of an error) and a function has
#' nothing in particular to return. 
#' 
#' @usage nothing() 
#' 
#' @returns [NULL] wrapped by [invisible()]
#' 
#' @export
#' 
#' @examples
#' 
#' # Let's compare a function that returns NULL to one that uses `nothing()`
#' 
#' # Return NULL
#' void_fun_1 <- function () {
#'   return(NULL)
#' }
#' 
#' 
#' # Return an invisible NULL (using `nothing`)
#' void_fun_2 <- function () {
#'   return(nothing())
#' }
#' 
#' 
#' # Run both functions
#' 
#' 
#' # NULL is printed
#' void_fun_1()
#' 
#' 
#' # NULL is returned, but not printed
#' void_fun_2()
#' 
#' 
#' # If you assign the result of the function to a variable, 
#' # or if you apply `print` to the function, NULL will become visible
#' print(void_fun_2())
#' 
nothing <- function () {
  
  # This is a silent NULL
  
  return(invisible(NULL))
  
}



#' @title Convert Forward Slashes to Backslashes in a Path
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
#' # Given a file or folder path, replace every instance of "/" with "\"
#' myPath <- "example/path/to/somewhere"
#' 
#' # Each forward slash will become a backslash
#' print(use_backslash(myPath))
#' 
#' 
#' # If there's no forward slash, the string will not change
#' print(use_backslash("no_slash"))
#' 
#' 
#' # If there's just one slash, only that forward slash will be changed
#' print(use_backslash("one/slash"))
use_backslash <- function (path) {
  
  # Replace every instance of a forward slash with a backslash
  return(stringr::str_replace_all(path, "/", "\\\\"))
  
}
