# This is a raw import of the remaining shared scripts' functions

# All of them must still be adjusted and sorted


#### CONTROL BRIDGE ####

# These functions connect to the various control file spreadsheets stored within
# the repository:

#   (*) Master_Control_File.xlsx
#   (*) Watershed_Demand_Dataset_Paths.xlsx
#   (*) RR_Workflow_Control_File.xlsx
#   (*) LSPC_Weather_Control.xlsx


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
#' 
getFromMasterControl <- function (fieldName) {
  
  # Extract a value from the main control file for the repository
  # ("Master_Control_File.xlsx")
  
  
  # 'fieldName' should appear in a row under the table's "FIELD" column
  # The corresponding "VALUE" string will be returned
  
  
  # First, read in the primary spreadsheet
  controlDF <- get_xlsx("Master_Control_File.xlsx")
  
  
  # Find a match for 'fieldName' in the "FIELD" column
  if (!(fieldName %in% controlDF[["FIELD"]])) {
    
    stop(paste0("Field Does Not Exist\n\n",
                "'", fieldName, "' does not appear in the 'FIELD' column of the Master ",
                "Control File\n\n",
                "Please ensure that the scripts are up-to-date\n\n",
                "Also, please confirm that the correct version of ",
                "'../Master_Control_File.xlsx' is in use") |>
           errWrap())
    
  }
  
  
  # If the control file has a blank entry for this field, notify the user
  # For most fields, this will be an error message
  # SharePoint-related fields will be an exception
  if (is.na(controlDF[["VALUE"]][fieldName == controlDF[["FIELD"]]][1])) {
    
    # For "INITIAL_SHAREPOINT_FILE_PORTION", it will just be a message
    if (fieldName == "INITIAL_SHAREPOINT_FILE_PORTION") {
      
      # This message will only display once per day
      # It does that using a custom option called "sda_displayed_sharepoint_warning"
      
      # This option's value will either be NULL or a date
      optionRes <- getOption("sda_displayed_sharepoint_warning")
      
      
      # Check if 'optionRes' exists (if not, this is first message of the session)
      # If 'optionRes' does exist, check if the date is earlier than today
      if (is.null(optionRes) || Sys.Date() > optionRes) {
        
        cat("\n\n")
        paste0("Empty SharePoint Field in Control File\n\n",
               "SharePoint connectivity is disabled because the corresponding ",
               "'VALUE' entry for the field '", fieldName, "' is empty\n\n",
               "Please consider updating 'Master_Control_File.xlsx'\n\n",
               "\n\n_______\n\n",
               "(This message will only display once per session/day)") |>
          errWrap() |>
          message()
        cat("\n\n")
        
        
        # After the message has been displayed, update the custom option 
        # with today's date
        options(sda_displayed_sharepoint_warning = Sys.Date())
        
        
        # After that, do not stop the code and allow the function to return 
        # "NA" for "INITIAL_SHAREPOINT_FILE_PORTION"
        
      }
      
      
      # For other SharePoint-related fields, do nothing
    } else if (fieldName %in% c("SHAREPOINT_DEMAND_CONTROL_FILE",
                                "SHAREPOINT_RR_WORKFLOW_CONTROL_FILE",
                                "SHAREPOINT_LSPC_WORKFLOW_CONTROL_FILE")) {
      
      # No messages or errors
      # Since these are optional fields, let the regular procedure return NA
      
    } else {
      
      stop(paste0("Empty Field in Control File\n\n",
                  "The corresponding 'VALUE' entry for the field '", fieldName, 
                  "' is empty\n\n",
                  "Please update 'Master_Control_File.xlsx'") |>
             errWrap())
      
    }
    
  }
  
  
  # Extract a string from the "VALUE" column based on the row where
  # 'fieldName' matches the string in "FIELD"
  return(controlDF[["VALUE"]][fieldName == controlDF[["FIELD"]]][1])
  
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
#' 
getFromControl_RR <- function (fieldName) {
  
  # Return a value from the RR Workflow control file
  
  # The name of the parameter is given in 'fieldName'
  # The "FIELD" column of the spreadsheet should have a matching value
  # Return the corresponding string in the "VALUE" column
  
  
  # The first step is to read in the spreadsheet
  # It can either be a SharePoint version or a local copy
  
  # For SharePoint paths to be usable, both "INITIAL_SHAREPOINT_FILE_PORTION"
  # and "SHAREPOINT_RR_WORKFLOW_CONTROL_FILE" must be specified in 
  # "Master_Control_File.xlsx"
  if (!is.na(getFromMasterControl("INITIAL_SHAREPOINT_FILE_PORTION"))) {
    
    # Try and read the SharePoint fragment for the RR Worfklow control file
    controlPath <- getFromMasterControl("SHAREPOINT_RR_WORKFLOW_CONTROL_FILE")
    
    
    # If that value is indeed specified, read it in as 'controlDF'
    if (!is.na(controlPath)) {
      
      controlDF <- controlPath |>
        makeSharePointPath() |>
        get_xlsx()
      
    }
    
  }
  
  
  # In all other cases, use the local version of the control file
  if (!exists("controlDF")) {
    
    controlPath <- "W2_Russian_River/Input/RR_Workflow_Control_File.xlsx"
    
    controlDF <- get_xlsx(controlPath)
    
  }
  
  
  # Find a match for 'fieldName' in the "FIELD" column
  if (!(fieldName %in% controlDF[["FIELD"]])) {
    
    stop(paste0("Field Does Not Exist\n\n",
                "'", fieldName, "' does not appear in the 'FIELD' column of the ",
                "RR Workflow Control File\n\n",
                "Please ensure that the scripts are up-to-date\n\n",
                "Also, please confirm that the correct version of '",
                controlPath, "' is in use") |>
           errWrap())
    
  }
  
  
  # If the control file has a blank entry for this field, notify the user
  if (is.na(controlDF[["VALUE"]][fieldName == controlDF[["FIELD"]]][1])) {
    
    # Exceptions:
    if (fieldName %in% c("ADDITIONAL_ARCHIVE_LOCATION", 
                         "CIMIS_LOGIN_CREDENTIALS",
                         "LONG-RUNNING_METADATA_FILE_LOCATION",
                         "USGS_API_KEY")) {
      
      # These fields are optional, so it is okay if they are "NA"
      
    } else {
      
      stop(paste0("Empty Field in Control File\n\n",
                  "The corresponding 'VALUE' entry for the field '", fieldName, 
                  "' is empty\n\n",
                  "Please update '", controlPath, "'") |>
             errWrap())
      
    }
    
  }
  
  
  # Extract a string from the "VALUE" column based on the row where
  # 'fieldName' matches the string in "FIELD"
  return(controlDF[["VALUE"]][fieldName == controlDF[["FIELD"]]][1])
  
}



#### FILE HANDLING ####

# This script contains functions related to input and output files

# Many of these scripts read or write a file


#### Dependencies ####


# This script DOES NOT call all required packages and dependencies

# Please use "!Shared_Functions_Importer.R"


#### Functions ####


##### File Reading #####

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
#' 
get_file <- function (filePath, fileType = NULL, largeFile = FALSE, delim = NULL,
                      select = NULL, trim_ws = FALSE, 
                      worksheet = NULL, range = NULL, col_names = TRUE,
                      col_types = NULL, skip = 0, n_max = Inf, 
                      guess_max = min(10^6, n_max),
                      layer = NULL, proxy = getOption("stars.n_proxy") %||% 1e+08) {
  
  # Given the path to a file, read it into a tibble
  
  # There are several optional arguments as well:
  #   (*) 'fileType' is the type of the file
  #       It can have these values: "XLSX", "CSV", "TSV", "DELIM", or "OTHER"
  #       If 'fileType' is NULL, this function will guess the type
  
  #   (*) 'largeFile' is a boolean that applies to "CSV" and "DELIM" files only
  #       If this value is TRUE, fread() from the 'data.table' package will 
  #       be used instead of read_delim() from the 'readr' package
  
  #   (*) The remaining arguments can be supplied to the different file-reading
  #       functions (like `read_xlsx`, `fread`, `read_delim`, and `read_lines`)
  
  
  # First make sure that 'filePath' is not NA or NULL
  # This is a sign of a missing input
  validate_parameter(filePath, type = "character")
  
  
  # Check if 'fileType' is NULL
  # If so, guess the type
  if (is.null(fileType)) {
    
    fileType <- guessFileType(filePath, delim)
    
  }
  
  
  # Make sure 'fileType' is valid too
  validate_parameter(fileType, type = "character")
  
  
  # Make sure 'fileType' is one of the accepted values
  acceptedTypes <- c("XLSX", "CSV", "TSV", "DELIM", "OTHER", 
                     "GIS_RASTER", "GIS_VECTOR")
  
  if (fileType %notin% acceptedTypes) {
    
    stop(paste0("Unknown File Type\n\n",
                "The file type specified in `get_file()` should only be one of ",
                "these strings: ", vec2QuotedStr(acceptedTypes)) |>
           errWrap() |>
           stringr::str_replace_all("\"(.+)\"", paste0("\"", cli::col_green("\\1"), "\"")))
    
  }
  
  
  # Next, check if 'filePath' contains a SharePoint path
  # If it is, modify 'filePath' to be a complete SharePoint path
  filePath <- sharepointPathCheck(filePath, isFolder = FALSE)
  
  
  # If it is not a SharePoint path, and the file still does not exist,
  # output an error message
  if (!file.exists(filePath)) {
    
    stop(paste0("File Does Not Exist\n\n",
                "The specified file could not be found\n\n",
                "Please confirm that this path is correct: '", 
                normalizePath(filePath, mustWork = FALSE), "'") |>
           errWrap() |>
           stringr::str_replace("(could not be found)", cli::col_red("\\1")))
    
  }
  
  
  # Finally, call different functions to read in the file
  if (fileType == "XLSX") {
    
    return(get_xlsx(filePath, worksheet = worksheet, range = range, 
                   col_names = col_names, col_types = col_types, skip = skip,
                   n_max = n_max, guess_max = guess_max))
    
  } else if (fileType == "CSV") {
    
    return(getDelim(filePath, delim = ",", largeFile, select = select,
                    col_types = col_types, skip = skip, trim_ws = trim_ws,
                    n_max = n_max, guess_max = guess_max, col_names = col_names))
    
  } else if (fileType == "TSV") {
    
    return(getDelim(filePath, delim = "\t", largeFile, select = select,
                    col_types = col_types, skip = skip, trim_ws = trim_ws,
                    n_max = n_max, guess_max = guess_max, col_names = col_names))
    
  } else if (fileType == "DELIM") {
    
    return(getDelim(filePath, delim = delim, largeFile, select = select,
                    col_types = col_types, skip = skip, trim_ws = trim_ws,
                    n_max = n_max, guess_max = guess_max, col_names = col_names))
    
  } else if (fileType == "GIS_RASTER") {
    
    return(stars::read_stars(filePath, proxy = proxy))
    
  } else if (fileType == "GIS_VECTOR") {
    
    return(get_gis_file(filePath, layer = layer, select = select))
    
  } else {
    
    # For files labeled as "OTHER", just use read_lines()
    return(readr::read_lines(filePath, n_max = n_max, skip = skip))
    
  }
  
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
#' 
get_xlsx <- function (filePath, worksheet = NULL, 
                     range = NULL, col_names = TRUE, col_types = NULL, skip = 0,
                     n_max = Inf, guess_max = min(1000, n_max)) {
  
  # This function is a wrapper for readxl's read_xlsx() function
  
  # It has additional error handling processes
  
  
  # First, make sure 'filePath' is a character variable
  validate_parameter(filePath, type = "character")
  
  
  sheetDF <- try(readxl::read_xlsx(filePath, sheet = worksheet, range = range,
                                   col_names = col_names, col_types = col_types,
                                   skip = skip, n_max = n_max, guess_max = guess_max), 
                 silent = TRUE)
  
  
  if ("try-error" %in% class(sheetDF)) {
    
    # In every case, output the actual error message first
    cat("\n\n")
    message(sheetDF)
    cat("\n\n")
    
    
    # Next, address different errors with custom messages
    if (grepl("zip file .+ cannot be opened", sheetDF, ignore.case = TRUE)) {
      
      # There are at least two different situations where this error can occur
      
      # This error can occur when trying to read in a file that is NOT 
      # an Excel spreadsheet
      if (!grepl("\\.xls.?$", filePath)) {
        
        stop(paste0("Incorrect File Issue\n\n",
                    "The input file '", filePath, "' does not appear to be ",
                    "an Excel spreadsheet. Please investigate.") |>
               errWrap())
        
        # Alternatively, it can happen when trying to read a SharePoint 
        # spreadsheet that is already open locally
      } else {
        
        stop(paste0("Inaccessible File Issue\n\n",
                    "The above error message usually occurs if the target ",
                    "spreadsheet is open in Excel.\n\nPlease close '", filePath, 
                    "' and try again.") |>
               errWrap() |>
               stringr::str_replace("(open)", cli::col_red("\\1")) |>
               stringr::str_replace("(close)", cli::col_green("\\1")))
        
      }
      
    } else if (grepl("path. does not exist", sheetDF, ignore.case = TRUE)) {
      
      stop(paste0("File Does Not Exist\n\n",
                  "The above error message usually occurs if the filepath ",
                  "is incorrect.\n\nPlease double-check that '", 
                  normalizePath(filePath, mustWork = FALSE), 
                  "' is a valid path.") |>
             errWrap() |>
             stringr::str_replace("(incorrect)", cli::col_red("\\1")))
      
    } else if (grepl("Error in UseMethod..as.cell_limits", sheetDF, ignore.case = TRUE)) {
      
      stop(paste0("Worksheet Name Issue\n\n",
                  "The above error message usually occurs if the specified ",
                  "worksheet name is incorrect.\n\nPlease double-check '", 
                  filePath, "' and verify that the worksheet name '",
                  worksheet, "' is correct.") |>
             errWrap() |>
             stringr::str_replace("(incorrect)", cli::col_red("\\1")))
      
    } else {
      
      stop(paste0("Please resolve the error specified above\n\n",
                  "If the issue persists, definitely reach out for assistance") |>
             errWrap())
      
    }
    
  }
  
  
  # If there are no errors, return 'sheetDF'
  return(sheetDF)
  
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
#' 
getDelim <- function (filePath, delim, largeFile = FALSE, 
                      select = NULL, col_types = NULL, skip = 0,
                      trim_ws = FALSE, n_max = Inf, guess_max = min(5000, n_max),
                      col_names = TRUE) {
  
  # Use `read_delim` or `fread` to import a file as a data frame
  
  
  # First, make sure 'filePath' is a character variable
  validate_parameter(filePath, type = "character")
  
  
  # If 'largeFile' is TRUE, use fread() and import the file as a data frame
  # Otherwise, use read_delim() and read in the file as a tibble
  if (largeFile) {
    
    fileDF <- try(data.table::fread(filePath, sep = delim, select = select,
                                    strip.white = trim_ws, nrows = n_max,
                                    header = col_names), silent = TRUE)
    
  } else {
    
    # Both options use `read_delim` here
    
    # However, the "col_select" argument can interpret arguments using 
    # the tidyverse mini-language, and that causes an error when it tries 
    # to interpret the input value "select", even if it's NULL
    
    # For that reason, a value is specified for "col_select" only when it's
    # actually intended to be used
    if (is.null(select)) {
      
      fileDF <- try(readr::read_delim(filePath, delim = delim, 
                                      col_types = col_types, show_col_types = FALSE,
                                      skip = skip, trim_ws = trim_ws, n_max = n_max,
                                      guess_max = guess_max, col_names = col_names), 
                    silent = TRUE)
      
    } else {
      
      fileDF <- try(readr::read_delim(filePath, delim = delim, 
                                      col_types = col_types, show_col_types = FALSE,
                                      skip = skip, trim_ws = trim_ws, n_max = n_max,
                                      col_names = col_names, guess_max = guess_max,
                                      col_select = select), 
                    silent = TRUE)
      
    }
    
  }
  
  
  # Check for errors in 'fileDF'
  if ("try-error" %in% class(fileDF)) {
    
    # In every case, output the actual error message first
    cat("\n\n")
    message(fileDF)
    cat("\n\n")
    
    
    # Next, address different errors with custom messages
    if (grepl("does not exist", fileDF, ignore.case = TRUE)) {
      
      stop(paste0("File Does Not Exist\n\n",
                  "The above error message usually occurs if the filepath ",
                  "is incorrect.\n\nPlease double-check that '", filePath, 
                  "' is a valid path.") |>
             errWrap() |>
             stringr::str_replace("(incorrect)", cli::col_red("\\1")))
      
    } else {
      
      stop(paste0("Please resolve the error specified above\n\n",
                  "If the issue persists, definitely reach out for assistance") |>
             errWrap())
      
    }
    
  }
  
  
  # If there are no issues, return 'fileDF'
  return(fileDF)
  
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
#' 
get_gis_file <- function (path, layer = NULL, select = NULL) {
  
  # Use `st_read` to import a GIS file (denoted by 'path')
  
  # Depending on whether 'layer' and 'select' are specified, 
  # modify the function call
  
  # 'layer' should contain the name of a geospatial layer 
  # 'select' should be a SQL query to select a subset of a layer
  
  
  # Start with data validation
  validate_parameter(path, type = "character")
  validate_parameter(layer, type = "character", null.okay = TRUE)
  validate_parameter(select, type = "character", null.okay = TRUE)
  
  
  # Then, call `st_read` with 'layer' and 'select' potentially included
  
  
  # If 'layer' is NULL, do not include it in the function call
  if (is.null(layer)) {
    
    # If 'select' is NULL, do not include it in the function call
    if (is.null(select)) {
      
      return(sf::st_read(path))
      
    # If 'select' is not NULL, include it
    } else {
      
      return(sf::st_read(path, query = select))
      
    }
    
  # If 'layer' is not NULL, include it in the function call
  } else {
    
    # If 'select' is NULL, do not include it
    if (is.null(select)) {
      
      return(sf::st_read(path, layer = layer))
      
      # If 'select' is not NULL, both 'layer' and 'select' should be specified
    } else {
      
      return(sf::st_read(path, layer = layer, query = select))
      
    }
    
  }
  
}


###### Non-Standard Files ######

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
#' 
read_out2 <- function (outPath) {
  
  # Given the path to a .out2 file, 
  # read it in and format it as a proper tibble
  
  # The data is space-delimited
  
  # However, the column headers are trapped between rows of metadata
  
  # In addition, sometimes, data entries don't have any spaces between them
  # (generally it can happen when there's a negative number)
  
  
  # First, use read_lines() to read in the file
  outDF <- readr::read_lines(outPath)
  
  
  # Remove empty strings from the vector
  outDF <- outDF |> 
    stringr::str_subset("^$", negate = TRUE)
  
  
  # Find the row containing the headers
  headerRow <- grep("Year\\s+mo", outDF, ignore.case = TRUE)
  
  
  if (length(headerRow) != 1) {
    
    stop(paste0("Could Not Find Header Row of Out2 File\n\n",
                "The header was expected to be a line that uniquely starts with ",
                "\"Year\", followed by spaces, and then \"mo\". However ",
                length(headerRow), " matches were found with this pattern. ",
                "Please investigate the file and update the script if ",
                "needed.\n\n",
                "(This error occurred for \"", outPath, "\")") |>
           errWrap())
    
  }
  
  
  # Remove the rows before 'headerRow' in 'outDF'
  outDF <- outDF[headerRow:length(outDF)]
  
  
  # Get a vector of the header names
  columnNames <- outDF[1] |>
    spaceSplit()
  
  
  # If the second row contains units for the columns,
  # append them to 'columnNames'
  if (grepl("\\s+\\(in\\)\\s+", outDF[2], ignore.case = TRUE)) {
    
    unitVec <- outDF[2] |>
      spaceSplit() |>
      stringr::str_split("[\\(\\)]") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE)
    
    
    # The "Year", "mo", and "day" variables at the beginning do not have any units
    # Add three empty strings to the start of 'unitVec'
    unitVec <- c("", "", "",
                 unitVec)
    
    
    if (length(unitVec) != length(columnNames)) {
      
      stop(paste0("Could Not Assign Units in Out2 File\n\n",
                  "There are ", length(columnNames), " columns in this file, ",
                  "and units were detected in the second row. However, they ",
                  "could not be properly matched to their corresponding ",
                  "headings. Please investigate the file and update the ",
                  "script if needed.\n\n",
                  "(This issue occurred for \"", outPath, "\")") |>
             errWrap())
      
    }
    
    
    # Paste these units at the end of 'columnNames'
    columnNames <- purrr::map2_chr(columnNames, unitVec,
                                   ~ dplyr::if_else(.y == "", .x, paste0(.x, " (", .y, ")")))
    
  }
  
  
  # The last non-data row contains the value "initial"
  # Find its index
  removalIndex <- grep("^\\s*initial", outDF)
  
  
  if (length(removalIndex) != 1) {
    
    stop(paste0("Could Not Find Data Cutoff Row of Out2 File\n\n",
                "The non-data rows were expected to end with a line that ",
                "uniquely starts with \"initial\" (and maybe some spaces at ",
                "the beginning). However, ", length(removalIndex), " matches ",
                "were found with this pattern. Please investigate the file ",
                "and update the script if needed.\n\n",
                "(This error occurred for \"", outPath, "\")") |>
           errWrap())
    
  }
  
  
  # Remove all rows up to 'removalIndex'
  outDF <- outDF[-c(1:removalIndex)]
  
  
  # Remove the "Execution elapsed time" row at the end as well
  outDF <- outDF |>
    stringr::str_subset("^\\s*Execution elapsed time", negate = TRUE)
  
  
  # The only rows left in 'outDF' should be the data now
  # Within each row, split the data at the spaces
  outDF <- outDF |>
    purrr::map(spaceSplit)
  
  
  # Get a vector of lengths for each row
  # Check for rows that do not have the expected length 
  # (there should be one element per column heading)
  rowLens <- lengths(outDF)
  
  
  # Check for entries that have the incorrect number of elements
  problemRows <- which(rowLens != length(columnNames))
  
  
  # Iterate through the problematic rows
  # Try to fix them
  if (length(problemRows) > 0) {
    
    for (i in 1:length(problemRows)) {
      
      # Issue Type #1
      # One potential error comes from having a number followed by 
      # a negative number with no space in-between
      if (sum(grepl("^\\-?[0-9\\.]+\\-[0-9\\.]+$", outDF[[problemRows[i]]])) > 0) {
        
        # Iterate through the entries in this row of 'outDF'
        for (j in 1:length(outDF[[problemRows[i]]])) {
          
          # If this is a row with both a number and a negative number, separate them
          if (grepl("^\\-?[0-9\\.]+\\-[0-9\\.]+$", outDF[[problemRows[i]]][j])) {
            
            # Use a positive look-ahead regex to split the numbers 
            # (while preserving the negative sign)
            outDF[[problemRows[i]]][j] <- outDF[[problemRows[i]]][j] |>
              stringr::str_split("(?=\\-)")
            
          }
          
        }
        
        
        # Splitting operations within the list element may create a sub-list there
        # Remove any sub-lists
        outDF[[problemRows[i]]] <- outDF[[problemRows[i]]] |>
          unlist() |> 
          stringr::str_subset("^$", negate = TRUE)
        
      } # End of Issue Type #1 resolution
      
    } # End of loop through 'problemRows'
    
  }
  
  
  # Make sure that every row has the proper length now
  rowLens <- lengths(outDF)
  
  
  # Output an error if there are still issues
  if (unique(rowLens) |> length() != 1) {
    
    problemRows <- which(rowLens != length(columnNames))
    
    stop(paste0("Problematic Data in the Out2 File\n\n",
                "Each row is expected to have ", length(columnNames),
                " values. However, ", length(problemRows), " row",
                dplyr::if_else(length(problemRows) > 1, "s have ", " has "),
                "an issue: \n\n", 
                outDF[problemRows] |>
                  purrr::map_chr(~ paste0(., collapse = " ")) |>
                  vec2QuotedStr(), 
                "\n\n",
                "Please investigate the file and update the script if ",
                "needed.\n\n",
                "(This error occurred for \"", outPath, "\")") |>
           errWrap())
    
  } else if (unique(rowLens) != length(columnNames)) {
    
    stop(paste0("Problematic Data in the Out2 File\n\n",
                "Each row is expected to have ", length(columnNames),
                " values. However, every row has ", unique(rowLens),
                dplyr::if_else(unique(rowLens) > 1, " entries", " entry"), ". ",
                "Please investigate the file and update the script if ",
                "needed.\n\n",
                "(This error occurred for \"", outPath, "\")") |>
           errWrap())
    
  }
  
  
  # Convert 'outDF' into a proper tibble
  outDF <- outDF |>
    unlist() |> as.numeric() |>
    matrix(ncol = length(columnNames), byrow = TRUE) |>
    data.frame() |> tibble::tibble() |>
    rlang::set_names(columnNames)
  
  
  # After these changes, return 'outDF'
  return(outDF)
  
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
#' 
getPRISM <- function (prismPath) {
  
  # Read in the PRISM web data CSV
  
  # Because multiple lines serve as a header, first find the number of header lines
  # Then, use the proper CSV processing function to 
  
  
  prismVec <- get_file(prismPath, fileType = "OTHER", 
                       "n_max" = 50)
  
  
  # Get the line where the headers start
  
  # The line will start with "Name,Longitude,Latitude"
  headerRegex <- "^Name,Longitude,Latitude"
  
  
  headerLine <- grep(headerRegex, prismVec)
  
  
  # Return an error if 'headerLine' was not found (or if multiple matches were found)
  if (length(headerLine) == 0) {
    
    stop(paste0("PRISM Data File - Missing Column Header Issue\n\n", 
                "This script attempted to find the header row in the PRISM ",
                "CSV file containing climate data. However, the header row ",
                "could not be found.\n\n",
                "There could be data corruption issues, or the formatting of ",
                "PRISM's output files may have changed. This script may need ",
                "updates, depending on the cause of this problem.\n\n",
                "Please investigate '", prismPath, "'") |>
           errWrap())
    
  } else if (length(headerLine) > 1) {
    
    stop(paste0("PRISM Data File - Could Not Identify Column Header\n\n", 
                "This script attempted to find the header row in the PRISM ",
                "CSV file containing climate data. However, an unusual issue ",
                "was encountered.\n\n",
                "The header row is usually identified via this regular expression:\n\n",
                "(*) \"", headerRegex, "\"\n\n",
                "There should be exactly one row in the input file that has this ",
                "pattern. However, more than one match was found.\n\n", 
                "Please investigate '", prismPath, "'") |>
           errWrap())
    
  }
  
  
  # If there are no issues, read in the PRISM data again
  # This time, skip lines so that the first row is the header row (identified by 'headerLine')
  prismDF <- getDelim(prismPath, delim = ",", skip = headerLine - 1)
  
  
  # Make sure no rows that only contain "NA" are present
  # Use the "Name" column for that check
  prismDF <- prismDF |>
    filter(!is.na(Name))
  
  
  # Also, confirm that "Date" was parsed as a date column correctly
  # If not, apply that type manually
  if (is.character(prismDF$Date[1])) {
    
    if (any(grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", prismDF$Date))) {
      
      prismDF <- prismDF |>
        dplyr::mutate(Date = as.Date(Date, format = "%m/%d/%Y"))
      
    } else if (any(grepl("^[0-9]{4}-[0-9]{2}$", prismDF$Date))) {
      
      prismDF <- prismDF |>
        dplyr::mutate(Date = lubridate::as_date(Date, format = "%Y-%m"))
      
    }
    
  }
  
  
  # Return 'prismDF'
  return(prismDF)
  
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
#' 
read_dat <- function (datPath, datType = NULL) {
  
  # Read in a DAT file
  
  # It will have one of several formats depending on the model
  
  # This will affect the method of reading in the file
  
  
  # First, read in a portion of the DAT file
  # This can help determine the type of DAT file (as well as the headers)
  datPartial <- get_file(datPath, n_max = 50, fileType = "OTHER")
  
  
  # If 'datType' is NULL, try to guess the type of DAT file
  if (is.null(datType)) {
    
    datType <- guessDAT(datPartial)
    
  }
  
  
  # Make sure 'datType' is one of the expected values
  datOptions <- c("PRMS", "SRP", "RRIHM")
  
  
  # If 'datType' is something else, output an error message
  if (!(datType %in% datOptions)) {
    
    paste0("Unrecognized DAT Type\n\n", 
           "The function parameter 'datType' is expected to be 1 of ",
           length(datOptions), " different options (", vec2QuotedStr(datOptions),
           "). However, `read_dat` received \"", datType, "\" as input ",
           "instead. Please investigate the cause.\n\n", 
           "(This error occurred while reading \"", datPath, "\")") |>
      errWrap() |>
      stop()
    
  }
  
  
  # The next step is to determine the column headers
  # The method will differ depending on the type of DAT file
  # The end result should be a tibble with separate columns and headers applied
  if (datType == "SRP") {
    
    # In the row containing multiple "#", 'datPartial' will have the names of
    # its columns
    
    # Locate that row first
    headerRegex <- "^\\s*#+\\s*"
    
    # This regex says that the line should begin with:
    #   (*) 0 or more spaces
    #   (*) 1 or more "#"
    #   (*) Followed by 0 or more spaces
    
    
    # Locate the header
    headerRow <- grep(headerRegex, datPartial)
    
    
    # If 'headerRow' was not found, output an error message
    if (length(headerRow) != 1) {
      
      paste0("Header Row Not Found\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "failed to locate the header. The regular expression \"", 
             headerRegex, "\" returned ", length(headerRow), " matches instead ",
             "of a single location, as expected. Please investigate the ",
             "cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Extract the column headers from 'headerRow' 
    # Note: If "date" appears in that list, exclude it
    #       That should never have been there in the first place! ^_^'
    headers <- datPartial[headerRow] |>
      stringr::str_split("\\s") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE) |>
      stringr::str_subset("^#+$", negate = TRUE) |>
      stringr::str_subset("^date$", negate = TRUE)
    
    
    # Make sure 'headers' is not empty or NA
    if (length(headers) == 0 || anyNA(headers)) {
      
      paste0("Failed to Extract Headers\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "failed to extract the headers from Line ", headerRow, ". ",
             "Please investigate the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Extract the first row after 'headerRow' and confirm that the number 
    # of headers matches the number of elements in the row
    
    # (Though, if 'headerRow' is at the end of 'datPartial', another row
    #  must be read in for this check)
    if (headerRow == length(datPartial)) {
      
      datPartial <- get_file(datPath, fileType = "OTHER", n_max = headerRow + 1)
      
    }
    
    
    # Take the row after 'headerRow' and get the number of elements
    numCols <- datPartial[headerRow + 1] |>
      stringr::str_split("\\s") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE) |> length()
    
    
    # Raise an exception if 'numCols' does not equal the length of 'headers'
    if (length(headers) != numCols) {
      
      paste0("Header Mismatch\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "extracted column headers from Line ", headerRow, ". ",
             "However, ", length(headers), " header(s) were extracted, while ",
             numCols, " unique column(s) were identified in the subsequent ",
             "line. Please investigate the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Next, read in the entirety of the DAT file
    # (Skip the lines up until the header row)
    datDF <- get_file(datPath, fileType = "OTHER", skip = headerRow)
    
    
    # Split 'datDF' wherever spaces occur (and remove empty strings)
    datDF <- datDF |>
      stringr::str_split("\\s") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE)
    
    
    # Make sure the length of 'datDF' is divisible by 'numCols'
    if (length(datDF) %% numCols != 0) {
      
      paste0("Header Mismatch\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "extracted column headers from Line ", headerRow, ". ",
             "However, ", numCols, " header(s) were extracted, while ",
             length(datDF), " values were identified in the subsequent ",
             "rows. This number is not divisible by ", numCols, ", so the ",
             "data cannot be formatted into a tibble. Please investigate ",
             "the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Reformat 'datDF' as a matrix and then a tibble
    # After that, apply 'headers' as the column names
    datDF <- datDF |>
      matrix(ncol = numCols, byrow = TRUE) |>
      tibble::as_tibble(.name_repair = "minimal") |>
      rlang::set_names(headers)
    
    
    # This procedure is for PRMS DAT files instead
  } else if (datType == "PRMS") {
    
    # Before the row containing multiple "#", 'datPartial' will have the names 
    # of different types of columns (and the number of those columns)
    
    
    # Locate that row first
    headerRegex <- "^\\s*#+\\s*"
    
    # This regex says that the line should begin with:
    #   (*) 0 or more spaces
    #   (*) 1 or more "#"
    #   (*) Followed by 0 or more spaces
    
    
    # Locate the header
    headerCutoff <- grep(headerRegex, datPartial)
    
    
    # If 'headerCutoff' was not found, output an error message
    if (length(headerCutoff) != 1) {
      
      paste0("Header Cutoff Row Not Found\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "failed to locate the header cutoff. The regular expression \"", 
             headerRegex, "\" returned ", length(headerCutoff), " matches instead ",
             "of a single location, as expected. Please investigate the ",
             "cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Get the rows before 'headerCutoff'
    # Extract the strings that contain numbers
    # (These entries tell the number of columns of that type)
    headerInfo <- datPartial[1:headerCutoff] |>
      stringr::str_split("\t") |> unlist() |>
      stringr::str_subset("[A-Za-z]+\\s*[0-9]+")
    
    
    # Check to make sure 'headerInfo' is not empty
    if (length(headerInfo) == 0 || anyNA(headerInfo)) {
      
      paste0("Failed to Extract Header Metadata\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "failed to locate the header strings that indicate the number of ",
             "each column type within the file. These strings were expected ",
             "to appear within the first ", headerCutoff, " lines(s) of the ",
             "file. Please investigate the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Create a tibble that separates out the column label and the number
    headerTypes <- tibble::tibble(TYPE = headerInfo |> stringr::str_extract("[A-Za-z]+"),
                                  NUM = headerInfo |> stringr::str_extract("[0-9]+") |>
                                    as.numeric())
    
    
    # Make sure there are no missing entries in 'headerTypes'
    if (nrow(headerTypes) == 0 || anyNA(headerTypes)) {
      
      paste0("Failed to Extract Header Metadata\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "attempted to extract metadata that indicates the number of ",
             "each column type located within the file. However, it failed ",
             "to extract the column types and their frequencies properly. ",
             "These strings appear within the first ", headerCutoff, 
             " lines(s) of the file. Please investigate the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Create headers based on the types of headers and the number of them
    # that appear in the DAT file
    typeHeaders <- purrr::map2(headerTypes$TYPE, headerTypes$NUM, 
                               ~ paste0(.x, 1:.y)) |>
      unlist()
    
    
    # Additional headers related to the date and time are still missing
    headers <- c("year", "month", "day", "hour", "minute", "sec",
                 typeHeaders)
    
    
    # Extract the first row after 'headerCutoff' and confirm that the number 
    # of headers matches the number of elements in the row
    
    # (Though, if 'headerCutoff' is at the end of 'datPartial', another row
    #  must be read in for this check)
    if (headerCutoff == length(datPartial)) {
      
      datPartial <- get_file(datPath, fileType = "OTHER", 
                             n_max = headerCutoff + 1)
      
    }
    
    
    # Take the row after 'headerCutoff' and get the number of elements
    numCols <- datPartial[headerCutoff + 1] |>
      stringr::str_split("\t") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE) |> length()
    
    
    # Raise an exception if 'numCols' does not equal the length of 'headers'
    if (length(headers) != numCols) {
      
      paste0("Header Mismatch\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "extracted column headers from before Line ", headerCutoff, ". ",
             "However, ", length(headers), " header(s) were extracted, while ",
             numCols, " unique column(s) were identified in the subsequent ",
             "line. Please investigate the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Next, read in the entirety of the DAT file
    # (Skip the lines through the header cutoff)
    datDF <- get_file(datPath, fileType = "OTHER", skip = headerCutoff)
    
    
    # Split 'datDF' wherever tab spaces occur (and remove empty strings)
    datDF <- datDF |>
      stringr::str_split("\t") |> unlist() |>
      stringr::str_subset("^$", negate = TRUE)
    
    
    # Make sure the length of 'datDF' is divisible by 'numCols'
    if (length(datDF) %% numCols != 0) {
      
      paste0("Header Mismatch\n\n", 
             "While parsing a DAT file for ", datType, ", the function ",
             "extracted column headers from before Line ", headerCutoff, ". ",
             "However, ", numCols, " header(s) were extracted, while ",
             length(datDF), " values were identified in the subsequent ",
             "rows. This number is not divisible by ", numCols, ", so the ",
             "data cannot be formatted into a tibble. Please investigate ",
             "the cause.\n\n", 
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Reformat 'datDF' as a matrix and then a tibble
    # After that, apply 'headers' as the column names
    datDF <- datDF |>
      matrix(ncol = numCols, byrow = TRUE) |>
      tibble::as_tibble(.name_repair = "minimal") |>
      rlang::set_names(headers)
    
    
    # This code runs for RRIHM DAT files
  } else {
    
    # Not all RRIHM DAT files share the exact same format
    
    # The procedure will vary slightly based on observed patterns in 'datPartial'
    
    
    # One type of DAT file has no headers at all (e.g., the "Mark West" one)
    # Its first line starts with values right away
    if (grepl("^[0-9]+\t[0-9]+", datPartial[1])) {
      
      # If there are no headers, generic ones will be created (e.g., "X1")
      
      
      # Get the number of headers by counting the number of tab spaces in 
      # the first line of 'datPartial'
      numHeaders <- stringr::str_count(datPartial[1], "\t") + 1
      
      
      # Create headers for the DAT file
      headers <- paste0("X", 1:numHeaders)
      
      
    } else {
      
      paste0("Unknown Type of ", datType, " DAT File\n\n", 
             "While parsing an RRIHM DAT file, the function tried to ",
             "determine its sub-type (e.g., \"Mark West\" DAT style). ",
             "However, it did not match any of the sub-types in this function. ",
             "Please investigate the cause.\n\n",
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Read in the full DAT file next
    datDF <- get_file(datPath, fileType = "OTHER")
    
    
    # Split 'datDF' at the tab spaces
    datDF <- datDF |>
      strsplit("\t")
    
    
    # Double-check that every line in 'datDF' has a matching number of columns
    if (any(lengths(datDF) != numHeaders)) {
      
      cat("\n\n")
      cat("Line(s) with a Different Number of Columns:\n")
      print(which(lengths(datDF) != numHeaders))
      cat("\n\n")
      
      paste0("Inconsistent Number of Colums\n\n", 
             "While parsing a ", datType, " DAT file, the function tried to ",
             "split the data rows into ", numHeaders, " columns each. However, ",
             "one or more rows had a different number of columns (see the ",
             "indices printed above). Please investigate the cause.\n\n",
             "(This error occurred while reading \"", datPath, "\")") |>
        errWrap() |>
        stop()
      
    }
    
    
    # Reformat 'datDF' into a matrix and then a tibble
    datDF <- datDF |> unlist() |> 
      matrix(ncol = numHeaders, byrow = TRUE) |>
      tibble::as_tibble(.name_repair = "minimal") |>
      rlang::set_names(headers)
    
    
    # Check if a column contains a "#" followed by a date 
    # (i.e., a commented datestamp)
    commentedDateRegex <- "^#[0-9]{4}-[0-9]{2}-[0-9]{2}$"
    
    
    # Use that to add a "DATE" column to 'datDF'
    if (any(purrr::map_lgl(datDF[1, ], ~ grepl(commentedDateRegex, .)))) {
      
      # Locate the column that contains a commented-out date
      # Get the index, and if there are multiple matches, take the first one
      dateCol <- datDF[1, ] |>
        purrr::map_lgl(~ grepl(commentedDateRegex, .)) |>
        which() |> head(1)
      
      
      # Define a "DATE" column using the values in that column
      datDF <- datDF |>
        dplyr::mutate(DATE = get(names(datDF)[dateCol]) |>
                        stringr::str_remove("^#") |>
                        as.Date(format = "%Y-%m-%d"))
      
    }
    
  }
  
  
  # Once 'datDF' is formatted into a tibble, try to convert numeric columns
  # into numbers
  
  # Iterate through the columns in 'datDF'
  for (j in 1:ncol(datDF)) {
    
    # Check if at least 90% of a column appear to be numeric
    # If yes, convert the column type
    if (sum(numDetector(datDF[[j]])) > 0.90 * nrow(datDF)) {
      
      datDF[[j]] <- datDF[[j]] |> as.numeric()
      
    }
    
  }
  
  
  # Return 'datDF'
  return(datDF)
  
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
#' 
read_gag <- function (gagPath) {
  
  # Read in a ".gag" file as a tibble
  # (These files are outputs from SRP)
  
  
  # Read in the lines of the file
  gagVec <- get_file(gagPath, fileType = "OTHER")
  
  
  # GAG files start with metadata
  
  # Find the actual headers using the "DATA" text string 
  # that starts the header row
  headerRegex <- "\"DATA:"
  
  
  headerLine <- grep(headerRegex, gagVec)
  
  
  # Return an error if 'headerLine' was not found (or if multiple matches were found)
  if (length(headerLine) == 0) {
    
    paste0("GAG Data File - Missing Column Header Issue\n\n", 
           "This script attempted to find the header row in an SRP ",
           "GAG output file. However, the header row could not be ",
           "found.\n\n",
           "There could be data corruption issues, or the formatting of ",
           "the GAG files may have changed. This script may need ",
           "updates, depending on the cause of this problem.\n\n",
           "Please investigate \"", gagPath, "\"") |>
      errWrap() |>
      stop()
    
  } else if (length(headerLine) > 1) {
    
    paste0("GAG Data File - Could Not Identify Column Header\n\n", 
           "This script attempted to find the header row in an SRP ",
           "GAG output file. However, an unusual issue was ",
           "encountered.\n\n",
           "The header row is usually identified via this regular ",
           "expression:\n\n",
           "(*) \"", headerRegex, "\"\n\n",
           "There should be exactly one row in the input file that has ",
           "this pattern. However, more than one match was found.\n\n", 
           "Please investigate \"", gagPath, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # If there are no issues, remove the metadata from 'gagVec'
  gagVec <- gagVec[headerLine:length(gagVec)]
  
  
  # The actual data of the GAG file is stored in a fixed-width format
  # Remove 'headerRegex' and any quotation marks in the dataset 
  # Then, break apart rows at the spaces
  gagDF <- gagVec |>
    stringr::str_remove(headerRegex) |>
    stringr::str_remove_all("\"") |>
    trimws() |>
    stringr::str_split("\\s+") |> unlist()
  
  
  # Make sure that the length of 'gagDF' is divisible by the length of 'gagVec'
  # If there is no remainder, that means that an equal number of columns 
  # were detected in each row of 'gagVec'
  if (length(gagDF) %% length(gagVec) != 0) {
    
    paste0("GAG Data File - Data Parsing Issue\n\n", 
           "This script attempted to split each row of data in an SRP ",
           "GAG output file. However, a consistent number of columns ",
           "per row could not be identified\n\n",
           "Please investigate \"", gagPath, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Convert 'gagDF' into a matrix and then a data frame
  gagDF <- gagDF |>
    matrix(nrow = length(gagVec), byrow = TRUE) |>
    data.frame()
  
  
  # Use the first row of 'gagDF' as headers
  # Then, reformat 'gagDF' into a tibble
  gagDF <- gagDF[-1, ] |>
    rlang::set_names(gagDF[1, ] |> unlist(use.names = FALSE)) |>
    tibble::tibble()
  
  
  # Finally, convert columns in 'gagDF' into numeric if they contain numbers
  for (j in 1:ncol(gagDF)) {
    
    # Check if at least 90% of a column match this regular expression
    # If yes, convert the column into numeric
    if (sum(numDetector(gagDF[[j]])) > 0.90 * nrow(gagDF)) {
      
      gagDF[[j]] <- gagDF[[j]] |> as.numeric()
      
    }
    
  }
  
  
  # Return 'gagDF'
  return(gagDF)
  
}


##### File Writing #####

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
#' 
writeOutput <- function (x, outPath, writeFunction = NULL, quietly = FALSE,
                         col_names = TRUE, delim = NA_character_, na = "",
                         sep = "\n") {
  
  # Write a variable 'x' to 'outPath'
  
  # Use "write_csv", "write_tsv", "write_delim", "write_xlsx", or "write_lines" 
  # depending on the specification in 'writeFunction'
  
  # 'quietly' is a Boolean for whether an output message will be given
  
  # If 'col_names' is TRUE, column names will be written in the output for 
  # "write_csv" and "write_tsv"
  
  
  # If 'writeFunction' is not specified, infer it from the file extension
  if (is.null(writeFunction)) {
    
    # Guess the type of file using 'outPath'
    fileType <- guessFileType(outPath, delim = delim)
    
    
    # For spreadsheets, use `write_xlsx`
    if (fileType == "XLSX") {
      
      writeFunction <- "write_xlsx"
      
      # For CSV files, use `write_xlsx`
    } else if (fileType == "CSV") {
      
      writeFunction <- "write_csv"
      
      # For TSV files, use `write_tsv`
    } else if (fileType == "TSV") {
      
      writeFunction <- "write_tsv"
      
      # For other delimited files, use `write_delim`
    } else if (fileType == "DELIM") {
      
      writeFunction <- "write_delim"
      
      # For all other file types, use `write_lines`
    } else if (fileType == "OTHER") {
      
      writeFunction <- "write_lines"
      
    } else {
      
      paste0("Unrecognized File Type\n\n",
             "The file type returned by `guessFileType` should have been one of ",
             "these strings: ",
             "\"XLSX\", \"CSV\", \"TSV\", \"DELIM\", or \"OTHER\".\n\n",
             "However, it returned an unknown value '", fileType, "'.") |>
        errWrap() |>
        stringr::str_replace_all("\"(.+)\"", paste0("\"", cli::col_green("\\1"), "\"")) |>
        stop()
      
    }
    
  }
  
  
  # If 'writeFunction' is "write_csv" or a similar function, 
  # 'x' has to be a data frame
  if (!is.data.frame(x) && writeFunction %in% c("write_csv", "write_tsv", 
                                                "write_delim", "write_xlsx")) {
    
    stop(paste0("Improper Input For `writeOutput()`\n\n",
                "If `write_csv`, `write_tsv`, `write_delim`, or `write_xlsx` ",
                "will be called to write this output, ",
                "the input variable has to be a data frame. Please revise ",
                "the procedure.\n\n",
                "(Note: Nothing was written to \"", outPath, "\")") |>
           errWrap())
    
  }
  
  
  # Try to apply the file writing functions next
  if (writeFunction == "write_csv") {
    
    writeRes <- try(readr::write_csv(x, outPath, col_names = col_names, na = na))
    
  } else if (writeFunction == "write_lines") {
    
    writeRes <- try(readr::write_lines(x, outPath, na = na, sep = sep))
    
  } else if (writeFunction == "write_xlsx") {
    
    writeRes <- try(writexl::write_xlsx(x, outPath, col_names = col_names))
    
  } else if (writeFunction == "write_tsv") {
    
    writeRes <- try(readr::write_tsv(x, outPath, col_names = col_names, na = na))
    
  } else if (writeFunction == "write_delim") {
    
    writeRes <- try(readr::write_delim(x, outPath, delim = delim, col_names = col_names, na = na))
    
  } else {
    
    stop(paste0("Improper Input For `writeOutput()`\n\n",
                "\"", writeFunction, "\" is not a recognized value for ",
                "the function argument 'writeFunction'. Please revise it.\n\n",
                "\"write_csv\", \"write_tsv\", \"write_delim\", \"write_xlsx\", ",
                "and \"write_lines\" are the only acceptable values.\n\n",
                "(Note: Nothing was written to \"", outPath, "\")") |>
           errWrap())
    
  }
  
  
  # Check for any errors in the process
  if ("try-error" %in% class(writeRes)) {
    
    # Output the actual error message first
    message(writeRes)
    
    
    if (grepl("Cannot open file for writing", writeRes, ignore.case = TRUE)) {
      
      # There are two different reasons this error can happen:
      # Either the file is on a shared network path, and it's open, or
      # the directories don't exist
      
      # Check if the directory of the file exists
      if (outPath |> dirname() |> dir.exists()) {
        
        stop(paste0("Inaccessible File Issue\n\n",
                    "The above error message usually occurs if the file already ",
                    "exists and is open in a program like Excel. This prevents ",
                    "the script from overwriting the file.\n\nPlease close '", 
                    outPath, "' and try again.") |>
               errWrap() |>
               stringr::str_replace("(open)", cli::col_red("\\1")) |>
               stringr::str_replace("(close)", cli::col_green("\\1")))
        
        # The `if` condition has two steps in its calculation:
        
        # (1) `dirname` extracts the folder path from 'outPath'
        
        # (2) `dir.exists` is applied to check if the parent folder actually exists
        
        #     If yes, then the error may be due to local cloud path restrictions instead
        
      } else {
        
        paste0("Parent Directory Does Not Exist\n\n",
               "The above error likely occurred because the folder that would ",
               "have contained the file does not appear to exist.\n\n",
               "(Please investigate \"", 
               normalizePath(outPath, mustWork = FALSE), "\")") |>
          stop_script()
        
      }
      
      # In all other cases, output a custom acknowledgement 
    } else {
      
      stop(paste0("Please resolve the error specified above\n\n",
                  "If the issue persists, definitely reach out for assistance") |>
             errWrap())
      
    }
    
  }
  
  
  # As a penultimate step, confirm that the output file was generated
  if (!file.exists(outPath)) {
    
    stop(paste0("File Output Failed\n\n",
                "The output file was not detected in the expected location. ",
                "`", writeFunction, "` may have failed, please investigate ",
                "this issue.\n\n",
                "(Note: Nothing was written to \"", outPath, "\")") |>
           errWrap() |>
           stringr::str_replace("(not)", cli::col_red("\\1")) |>
           stringr::str_replace("(investigate)", cli::col_green("\\1")))
    
  }
  
  
  # Output a message to the user about the result (if 'quietly' is FALSE)
  if (!quietly) {
    
    cat(paste0("\nWrote data to \"", normalizePath(outPath), "\"!\n\n") |>
          cli::col_cyan())
    
  }
  
  
  # Return nothing if there are no issues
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
#' 
copyFile <- function (from, to, overwrite = TRUE, quietly = FALSE) {
  
  # Copy a file to a new location
  
  # This is a wrapper for `file.copy` with a custom error message
  
  
  # First, confirm that the file 'from' actually exists
  if (!file.exists(from)) {
    
    paste0("Attempting to Copy Non-Existent File\n\n",
           "The script attempted to copy a file (\"", from, "\") to a new ",
           "location. However, the original file does not appear to exist! ",
           "Please investigate.\n\n",
           "The intended new file was: \"", to, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Also, make sure the directory that will contain 'to' already exists
  # (This function will not create that folder)
  if (!dir.exists(extract_folder_path(to))) {

    paste0("Destination Folder Does Not Exist\n\n",
           "The script attempted to copy a file (\"", from, "\") to a new ",
           "location. However, the target directory (\"", extract_folder_path(to),
           "\") was not found! Please investigate.\n\n",
           "The intended new file was: \"", to, "\"") |>
      errWrap() |>
      stop()

  }
  
  
  # If there is no issue with 'from', attempt to copy it
  copyRes <- file.copy(from = from, to = to, overwrite = overwrite)
  
  
  # Confirm that the file was copied successfully
  if (!copyRes || !file.exists(to)) {
    
    paste0("Could Not Copy File\n\n",
           "The script attempted to copy a file (\"", from, "\") to a new ",
           "location. However, the processed failed for an unknown reason ",
           "(possibly a permission issue). Please investigate.\n\n",
           "The intended new file was: \"", to, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Output a message too if 'quietly' is FALSE
  if (!quietly) {
    
    cat(paste0("Copied \"", from, "\" to \"", to, "\"!\n\n") |>
          cli::col_cyan())
    
  }
  
  
  # Return nothing
  return(invisible(NULL))
  
}


##### Cloud-Based Drive Functions #####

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
#' 
makeSharePointPath <- function (filePathFragment) {
  
  # Given 'filePathFragment' (most of the filepath), 
  # write a complete filepath to the file
  
  # 'filePathFragment' should continue from the SharePoint drive onwards 
  # Everything up to the SharePoint directory name (inclusive) will already be 
  # specified by this function
  # The rest of the path is needed as input
  
  # (This function assumes that the SharePoint filepath is 
  #  "C:/Users/[username]/[Initial SharePoint Path String]/...")
  
  return(paste0("C:/Users/", Sys.info()[["user"]], "/", 
                getFromMasterControl("INITIAL_SHAREPOINT_FILE_PORTION"), 
                filePathFragment) |>
           normalizePath(mustWork = FALSE))
  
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
#' 
sharepointPathCheck <- function (path, isFolder = FALSE) {
  
  # Check if a file/folder is a SharePoint file/folder
  
  # Use its path ('path') to make this assessment
  
  # If yes, return 'path' as a full SharePoint path
  # Otherwise, just return the path as-is
  
  
  # 'isFolder' is TRUE if the input path is for a folder
  # Otherwise, it should be FALSE for files
  
  
  # Note: 'path' can be either a single file path or a vector of paths
  
  
  # Make a SharePoint version of 'path'
  sharepointPath <- makeSharePointPath(path)
  
  
  # Based on 'isFolder', use either `file.exists` or `dir.exists`
  if (isFolder) {
    
    # Check if the folder exists on SharePoint
    # If yes, return the SharePoint path; otherwise, return the original path
    return(dplyr::if_else(dir.exists(sharepointPath), sharepointPath, path))
    
  } else {
    
    # Check if the file exists on SharePoint
    # If yes, return the SharePoint path; otherwise, return the original path
    return(dplyr::if_else(file.exists(sharepointPath), sharepointPath, path))
    
  }
  
}


##### Path Extraction #####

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
#' 
getLatestFile <- function (dir, filePattern, title = "File") {
  
  # Given a directory ('dir'), get the path to a file 
  # that can be identified using the regular expression in 'filePattern'
  
  # The list of files that match 'filePattern' will be sorted and the 
  # last option in the list will be returned
  
  # (This generally corresponds to the most recent version of a file
  #  when sorted by date)
  
  
  # First, check whether 'dir' contains a SharePoint path
  dir <- dir |>
    sharepointPathCheck(isFolder = TRUE)
  
  
  # Get the latest file among those that have the format 'filePattern'
  latestFile <- list.files(dir, full.names = TRUE,
                           pattern = filePattern) |>
    sort() |> tail(1)
  
  
  # Output an error message if no files are found at all
  if (length(latestFile) == 0) {
    
    paste0(title, " Not Found\n\n",
           "The directory \"", dir, "\" does not appear to have any file that ",
           "satisfies this regular expression: \"", filePattern, "\". ",
           "Please make the necessary adjustments and try again.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # If there are no issues, return 'latestFile'
  return(latestFile)
  
}


##### File Classification #####

guessFileType <- function (filePath, delim = NULL) {
  
  # Guess the type of file input by the user
  
  # The returned string will be one of these values:
  # "XLSX", "CSV", "TSV", "DELIM", or "OTHER"
  
  
  # If the filepath ends in something akin to ".xlsx", assume it is a spreadsheet
  if (grepl("\\.xls[xm]?$", filePath, ignore.case = TRUE)) {
    
    return("XLSX")
    
    # If the file extension is ".csv", return "CSV"
  } else if (grepl("\\.csv$", filePath, ignore.case = TRUE)) {
    
    return("CSV")
    
    # If the file extension is ".tsv", return "TSV" instead
  } else if (grepl("\\.tsv$", filePath, ignore.case = TRUE)) {  
    
    return("TSV")
    
    # If the filepath has a value for 'delim' specified, assume it is delimited
  } else if (!is.null(delim) && !is.na(delim)) {
    
    return("DELIM")
    
    # For all other cases, return "OTHER"
  } else {
    
    return("OTHER")
    
  }
  
}



guessDAT <- function (datPartial) {
  
  # Try to guess the type of DAT file based on the first couple of lines
  # contained within 'datPartial'
  
  # DAT files can be for PRMS, SRP, and RRIHM
  
  
  # If no tab spaces are detected, it is likely a DAT file for SRP
  if (!any(grepl("\t", datPartial))) {
    
    return("SRP")
    
  }
  
  
  # If there is a line with many hashtags "#" in a row as well as "runoff" columns, 
  # it is probably a DAT file for PRMS
  if (any(grepl("#{2,}", datPartial)) && any(grepl("runoff\\s", datPartial))) {
    
    return("PRMS")
    
    # In all other cases, assume it is a DAT file for RRIHM
  } else {
    
    return("RRIHM")
    
  }
  
}



#### PYTHON BRIDGE ####

# These functions help interface this repository's R scripts with Python scripts
# (via Anaconda)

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
#' 
detectAnacondaBat <- function () {
  
  # Locate an installation of "Anaconda" on the user's device
  # Get the path to "activate.bat", which is located under "Scripts"
  
  # Return that path as a string to the user
  
  
  # First, check for for "Anaconda" in the "ProgramData" folder
  anacondaInstallation <- list.files("C:/ProgramData", pattern = "[Aa]naconda",
                                     full.names = TRUE) |>
    sort() |> tail(1)
  
  
  # If no match was found, check for an "Anaconda" folder in the C: drive
  if (length(anacondaInstallation) == 0) {
    
    anacondaInstallation <- list.files("C:/", pattern = "[Aa]naconda",
                                       full.names = TRUE) |>
      sort() |> tail(1)
    
  }
  
  
  # If no match was found, throw an error
  if (length(anacondaInstallation) == 0) {
    
    paste0("Anaconda Not Found\n\n",
           "This procedure requires an installation of Anaconda. However, ",
           "the program was not found. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Otherwise, look for "activate.bat"
  batPath <- paste0(anacondaInstallation, "/Scripts/activate.bat") |>
    normalizePath(mustWork = FALSE)
  
  
  # Confirm that 'batPath' exists
  if (!file.exists(batPath)) {
    
    paste0("Anaconda Prompt Batch File Not Found\n\n",
           "This procedure executes Python scripts using Anaconda Prompt. ",
           "However, the required batch file was not found in \"", 
           anacondaInstallation, "\". Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # If no issues were encountered, return 'batPath'
  return(batPath)
  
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
#' 
installAnacondaEnv <- function (batPath, envPath) {
  
  # Given the path to an Anaconda installation's "activate.bat" file,
  # install a new environment using the file referenced in 'envPath'
  
  
  # Double-check that 'envPath' exists
  if (!file.exists(envPath)) {
    
    paste0("Environment File Not Found\n\n",
           "The input variable 'envPath' (", envPath, ") is invalid. It ",
           "does not point to a real file. Please investigate.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Create a new Anaconda environment using the requirements in 'envPath'
  envRes <- system(paste0(shQuote(batPath), " && ",
                          "conda env create -f ", shQuote(envPath)), 
                   intern = TRUE)
  
  
  # The output of the environment creation command is stored in 'envRes'
  # Check for process errors using this variable
  
  
  # If the final "To activate this environment, use..." message does not
  # appear in 'envRes', that means that the environment was NOT created
  # successfully
  if (!any(grepl("To activate this environment, use", envRes))) {
    
    cat("\n\n")
    print(envRes)
    cat("\n\n")
    
    
    # If an authentication error occurs and a token is required, 
    # perform that update automatically here
    if (any(grepl("AnacondaAuthError", envRes)) &&
        any(grepl("anaconda token install", envRes))) {
      
      cat("\n\n")
      paste0("It appears that a token is required! Attempting install...") |>
        errWrap() |>
        stringr::str_replace("Attempting install...", cli::col_green("Attempting install...")) |>
        cat()
      cat("\n\n")
      
      
      # Create a temporary batch file to initiate this process
      # It will try to install the token using the command `anaconda token install`
      
      tokenRes <- paste0("echo y | (", shQuote(batPath),  " && anaconda token install)") |>
        run_temp_bat(path = "temp-token.bat")
      
      # "echo y" provides the "yes" input needed to confirm token installation
      
      
      # Output the results of the attempt
      cat("\n\n")
      print(tokenRes)
      cat("\n\n")
      
      
      # If the process is successful, retry this function
      if (any(grepl("Success!", tokenRes))) {
        
        paste0("The token was installed successfully! Retrying the ",
               "environment creation process...") |>
          errWrap() |>
          cat()
        cat("\n\n")
        
        
        # Recursively call this function
        return(installAnacondaEnv(batPath, envPath))
        
        # If the token installation process failed, return an error message 
      } else if (any(grepl("Error.+Login.+required", tokenRes))) {
        
        paste0("Could Not Install Token\n\n",
               "Login credentials are required to install the token. Please ",
               "prepare it manually.\n\n",
               "You will need to visit \"www.anaconda.com/\" and sign in to ",
               "obtain a token. In Anaconda Navigator, you can save this token.\n\n",
               "For more options, try running \"anaconda token install\" in Anaconda ",
               "Prompt.") |>
          errWrap() |>
          stop()
        
        # For all other types of issues, return a generic error message
      } else {
        
        paste0("Could Not Install Token\n\n",
               "The procedure failed for an unknown reason. Please ",
               "investigate the messages from Anaconda shown above.") |>
          errWrap() |>
          stop()
        
      }
      
      # Another potential issue is needing to accept the Terms of Service first
    } else if (any(grepl("CondaToSNonInteractiveError", envRes)) &&
               any(grepl("conda tos accept", envRes))) {
      
      # For each Anaconda channel, the Terms of Service must be accepted
      # The error message contains the commands that are required for that
      
      cat("\n\n")
      paste0("It appears that the Terms of Service must be accepted for ",
             "one or more Anaconda channels! Attempting that now...") |>
        errWrap() |>
        cat()
      cat("\n\n")
      
      
      # There will be one or more ToS to accept
      # Every missing confirmation is contained within 'envRes'
      
      # All of the required command inputs start with `conda tos accept`
      # (with potential spaces at the beginning)
      acceptCommand <- envRes |>
        stringr::str_subset("^\\s*conda tos accept") |>
        trimws() |>
        paste0(collapse = " && ")
      
      # If multiple channels' ToS must be accepted, the above code will combine
      # them into a single string (with each command separated by " && ")
      
      
      # Create a temporary batch file to initiate this process
      # It will try to apply all of the commands in 'acceptCommand'
      
      tosRes <- paste0(shQuote(batPath),  " && ", acceptCommand) |>
        run_temp_bat(path = "temp-tos.bat")
      
      
      # Output the results of the attempt
      cat("\n\n")
      print(tosRes)
      cat("\n\n")
      
      
      # If the process failed, 'tosRes' would contain an exit status of 1
      # Return an error message if that occurred
      if (command_failed(tosRes)) {
        
        paste0("Could Not Accept Channel Terms of Service\n\n",
               "The procedure failed for an unknown reason. Please ",
               "investigate the messages from Anaconda shown above.") |>
          errWrap() |>
          stop()
        
        # If the process is successful, retry this function
      } else {
        
        cat("\n\n")
        paste0("The Terms of Service was accepted successfully! Retrying the ",
               "environment creation process...") |>
          errWrap() |>
          cat()
        cat("\n\n")
        
        
        # Recursively call this function
        return(installAnacondaEnv(batPath, envPath))
        
      }
      
      # In all other cases, output a generic error message
    } else {
      
      paste0("Could Not Create Environment\n\n",
             "The procedure failed for an unknown reason. Please ",
             "investigate the messages from Anaconda shown above.") |>
        errWrap() |>
        stop()
      
    }
    
  }
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### R BRIDGE ####

# This supports the use of Command Prompt to run R scripts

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
#' 
detectRScriptExe <- function () {
  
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



#### STREAMLINER ####

# Many of these functions condense repetitive actions into function calls

# Procedures that involve an "assumption" use functions from here as well

# That way, if the assumption changes, only one edit is needed in this function
# (as opposed to edits wherever the assumption is applied)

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
#' 
all_null <- function (...) {
  
  # This function returns TRUE if all inputs are NULL
  # If any input is not NULL, or no input is NULL, the function returns FALSE
  
  
  # All inputs as separate elements in a list
  args <- list(...)
  
  
  # Use `sapply` to evaluate each argument
  if (length(args) > 1) {
    
    nullRes <- sapply(args, is.null, simplify = TRUE)
    
  } else {
    
    # If there is only one input, it could be a vector or list
    # In that case, apply `sapply` directly to that argument 
    nullRes <- sapply(args[[1]], is.null, simplify = TRUE)
    
  }
  
  
  # Return TRUE if all values are TRUE in 'nullRes'
  return(all(nullRes))
  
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
#' 
any_null <- function (...) {
  
  # This function returns TRUE if any inputs are NULL
  # If all inputs are not NULL, or no input is NULL, the function returns FALSE
  
  
  # All inputs as separate elements in a list
  args <- list(...)
  
  
  # Use `sapply` to evaluate each argument
  if (length(args) > 1) {
    
    nullRes <- sapply(args, is.null, simplify = TRUE)
    
  } else {
    
    # If there is only one input, it could be a vector or list
    # In that case, apply `sapply` directly to that argument 
    nullRes <- sapply(args[[1]], is.null, simplify = TRUE)
    
  }
  
  
  # Return TRUE if any values are TRUE in 'nullRes'
  return(any(nullRes))
  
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
#' 
functionStealer <- function (scriptPath, functionName) {
  
  # Extract a function that is present in another script ('scriptPath')
  # Then, load it into the environment
  
  # WARNING
  # The function is expected to use the full notation with curly braces
  # ("{" and "}")
  
  # This function is designed with that formatting in mind
  
  # The curly braces are used to identify the start and end of the function
  
  # If there are comments in the function with "{" or "}", they can cause 
  # this function to fail
  
  
  # First, confirm that 'scriptPath' is valid
  if (!file.exists(scriptPath)) {
    
    paste0("Requested Script Does Not Exist\n\n",
           "\"", scriptPath, "\" does not point to a valid location. ",
           "`functionStealer` requires a valid target script as input for ",
           "'scriptPath'. Please investigate.") |>
      stop_script()
    
  } else if (!grepl("\\.R$", scriptPath, ignore.case = TRUE)) {
    
    paste0("Target Script Must Be An R Script\n\n",
           "\"", scriptPath, "\" is not an R script (i.e., it does not have the ",
           ".R extension). `functionStealer` requires a valid R script ",
           "as input for 'scriptPath'. Please investigate.") |>
      stop_script()
    
  }
  
  
  # Read the lines of the script
  rLines <- get_file(scriptPath)
  
  
  # Locate the function denoted by 'functionName'
  functionStart <- grep(paste0("^\\s*", stringr::str_escape(functionName), 
                               "\\s*(<-)|(=)\\s*function"),
                        rLines, ignore.case = TRUE)
  
  # The regular expression that locates the function has this pattern:
  #  (*) Starts with 0 or more spaces
  #  (*) Contains the name of the function 
  #      (escaped in case there are special characters, 
  #       though that shouldn't happen)
  #  (*) Continues with 0 or more spaces after the function name
  #  (*) Has either "<-" or "=" to define the function
  #  (*) Continues with 0 or more spaces after the operator
  #  (*) Followed by the "function" keyword
  
  
  # If no single function is found, output an error message
  if (length(functionStart) != 1) {
    
    paste0("Function Not Found in Target Script\n\n",
           "\"", scriptPath, "\" was expected to contain exactly one ",
           "function with the name \"", functionName, "\". However, it could ",
           "not be located. This input name gave ", length(functionStart), " ",
           "matches. Please investigate.") |>
      stop_script()
    
  }
  
  
  # The next step is to find the last line of a function
  # This procedure uses an algorithm based on the balance of curly braces
  # Once all open braces "{" are closed by a corresponding "}", assume that 
  # the function code has been completely located
  
  # Define several variables to help with this check: 
  
  
  # The line to check in the loop's current iteration
  checkLine <- functionStart - 1
  
  # The current balance of open and closed braces
  braceImbalance <- 0
  
  # Has the first open brace been found?
  # (This is relevant for functions whose input parameters take up multiple 
  #  lines, causing the first open brace to occur on a line after 'functionStart')
  foundFirstOpen <- FALSE
  
  # Has the end of the function (EOF) been reached?
  notAtEOF <- TRUE
  
  
  # Keep looping while not at the end of the function
  # (and while 'checkLine' has not reached the end of the script yet)
  while (notAtEOF && checkLine < length(rLines)) {
    
    # Check the next line of the script
    checkLine <- checkLine + 1
    
    
    # Store that line of 'rLines' in a temporary character variable
    tempLine <- rLines[checkLine]
    
    
    # If "#" appears in 'tempLine' (and it's not part of a quoted string),
    # remove that portion of 'tempLine' for these checks
    # (Braces within comments should not be included in the counts)
    if (grepl("#", tempLine)) {
      
      # The intention is to remove comments only (which start with "#")
      
      # The main complicating factor is that "#" can also appear in strings
      # (e.g., in filenames)
      
      # Check for several cases and apply different regular expressions 
      
      
      # In the simplest case, there are no quotation marks to worry about
      if (grepl("^[^'\"]*#", tempLine)) {
        
        # In that case, just remove everything that comes after "#"
        # (And then remove "#" as well)
        tempLine <- tempLine |>
          stringr::str_extract("^[^'\"]*#") |>
          stringr::str_remove("#")
        
        
        # Even if quotation marks are present, if none of them follow "#"
        # Then the comment can be safely removed
      } else if (grepl("^.*#[^'\"]*$", tempLine)) {
        
        # Keep only the portion of 'tempLine' that appears before the 
        # comment "#"
        tempLine <- tempLine |>
          stringr::str_replace("^(.*)#[^'\"]*$", "\\1")
        
        # There can be other "#" in this string (matched by ".*"), 
        # but only the "#" that seems to lead a comment is 
        # matched by "#" in the regex
        
        # The limitation of this regex, though, is that no quotation marks
        # can appear within the comment string
        
        # The next two checks will allow comments to have quotes in them
        # However, they have to be either single quote only or double quote only
        
        # If a string contains single quotes (and no double quotes),
        # check for "#" that do not appear between quotes
      } else if (grepl("'", tempLine) && !grepl("\"", tempLine) &&
                 grepl("^[^']*([^']*'[^']*'[^']*)*[^']*#", tempLine)) {
        
        # The regex looks complicated, but the main portion to focus on 
        # is "([^']*'[^']*'[^']*)*"
        
        # This group pattern matches strings that are encased in single quotes
        # (With optional non-single-quote characters able to appear before and 
        #  after the opening and closing of the single quotes)
        
        # Any "#" that appears within quotes will count as 
        # part of that group pattern
        
        # So the "#" at the end of the regex should belong to a comment
        
        tempLine <- tempLine |>
          stringr::str_extract("^[^']*([^']*'[^']*'[^']*)*[^']*#") |>
          stringr::str_remove("#")
        
        # Here's a more thorough breakdown of the regex:
        
        # "^[^']*([^']*'[^']*'[^']*)*[^']*#"
        
        #  (1) Start looking from the beginning of the string
        
        #  (2) Optionally starts with 0 or more non-single-quote characters
        
        #  (3) Optionally contains 0 or more instances of this group pattern:
        #       (a) Optionally starts with 0 or more non-single-quote characters
        #       (b) A single quote '
        #       (c) Optionally contains 0 or more non-single-quote characters
        #       (d) A single quote '
        #       (e) Optionally followed by 0 or more non-single-quote characters
        
        #  (4) Optionally followed by 0 or more non-single-quote characters
        
        #  (5) A "#"
        
        
        # Repeat the same procedure for instances where the string contains
        # double quotes, but no single quotes
      } else if (grepl("\"", tempLine) && !grepl("'", tempLine) &&
                 grepl("^[^\"]*([^\"]*\"[^\"]*\"[^\"]*)*[^\"]*#", tempLine)) {
        
        tempLine <- tempLine |>
          stringr::str_extract("^[^\"]*([^\"]*\"[^\"]*\"[^\"]*)*[^\"]*#") |>
          stringr::str_remove("#")
        
        # This regex is essentially the same as the previously described one
        # Just switch single quotes with double quotes
        
        
        # The previous regular expressions cover most target scenarios:
        
        # No Quotes                                        [First Check]
        
        # Single Quotes Before # Only                      [Second Check] 
        # Single Quotes After # Only                       [First Check] 
        # Single Quotes Before & After # Only              [Third Check]
        
        # Double Quotes Before # Only                      [Second Check] 
        # Double Quotes After # Only                       [First Check] 
        # Double Quotes Before & After # Only              [Fourth Check]
        
        # Single &/OR Double Quotes Before # Only          [Second Check] 
        # Single &/OR Double Quotes After # Only           [First Check] 
        # Single &/OR Double Quotes Before & After # Only  [???]
        
        
        # The next check is for strings that have both single and double quotes 
        # In addition, to reach this point, the string should have single and/or 
        # double quotes before AND after the "#"
        # (To make sure this is the worth the effort, the function also confirms
        #  whether 'pattern' may even be present after a "#")
      } else if (grepl("'", tempLine) && grepl("\"", tempLine) &&
                 grepl("#.*[\\(\\)]", tempLine)) {
        
        paste0("Rare Case Issue\n\n",
               "The function was not designed to handle this unusual border ",
               "case. Please investigate the procedure for excluding comments ",
               "(denoted by \"#\") from extracting functions via ",
               "`functionStealer`. (The line was \"", tempLine, "\").") |>
          stop_script()
        
      }
      
    }
    
    # (The above section prevents braces that appear within a comment 
    #  from being included in the counts)
    
    
    # Count the number of open braces on 'checkLine'
    # Exclude open braces in quotes (if present)
    if (grepl("\".*\\{.*\"", tempLine)) { 
      
      numOpen <- stringr::str_count(tempLine, "\\{") - 
        stringr::str_count(tempLine |> stringr::str_extract("\".*\\{.*\""), "\\{")
      
    } else if (grepl("'.*\\{.*'", tempLine)) { 
      
      numOpen <- stringr::str_count(tempLine, "\\{") - 
        stringr::str_count(tempLine |> stringr::str_extract("'.*\\{.*'"), "\\{")
      
    } else {
      
      numOpen <- stringr::str_count(tempLine, "\\{")
      
    }
    
    
    # Check for closed braces on 'checkLine'
    # Exclude any braces in double or single quotes
    if (grepl("\".*\\}.*\"", tempLine)) { 
      
      numClosed <- stringr::str_count(tempLine, "\\}") - 
        stringr::str_count(tempLine |> stringr::str_extract("\".*\\}.*\""), "\\}")
      
    } else if (grepl("'.*\\}.*'", tempLine)) { 
      
      numClosed <- stringr::str_count(tempLine, "\\}") - 
        stringr::str_count(tempLine |> stringr::str_extract("'.*\\}.*'"), "\\}")
      
    } else {
      
      numClosed <- stringr::str_count(tempLine, "\\}")
      
    }
    
    
    # Adjust 'braceImbalance'
    braceImbalance <- braceImbalance + numOpen - numClosed
    
    
    # There should never be a negative balance of braces
    # (That is a sign of an error)
    if (braceImbalance < 0) {
      
      paste0("Negative Balance of Curly Braces\n\n",
             "`functionStealer` uses the curly braces (\"{\" and \"}\") to ",
             "identify the bounds of the function. However, this procedure ",
             "failed. From Line ", functionStart, " to Line ", checkLine, ", ",
             "there appear to be more closing braces overall than open braces. ",
             "Please investigate.") |>
        stop_script()
      
    }
    
    
    # If the first open brace has not yet been found yet, 'foundFirstOpen' is FALSE
    # But, if 'numOpen' is positive, then an open brace has now been found
    # In that case, 'foundFirstOpen' should be set to TRUE
    if (!foundFirstOpen && numOpen > 0) {
      foundFirstOpen <- TRUE
    }
    
    
    # While 'braceImbalance' is not 0 
    # (or the first open curly brace has not yet been found),
    # continue this loop
    notAtEOF <- braceImbalance != 0 || !foundFirstOpen
    
  }
  
  
  # If the loop ended by reaching the end of the file, 
  # and 'notAtEOF' is still TRUE, output an error
  if (notAtEOF) {
    
    paste0("Function Extraction Failed\n\n",
           "`functionStealer` uses the curly braces (\"{\" and \"}\") to ",
           "identify the bounds of the function. However, this procedure ",
           "failed. Please investigate.") |>
      stop_script()
    
  }
  
  
  # The entire function should be contained between 
  # 'functionStart' and 'checkLine'
  # Turn those lines of code in 'rLines' into a single string
  functionStr <- paste0(rLines[functionStart:checkLine], collapse = "\n")
  
  
  # Evaluate 'functionStr' as R code
  source(textConnection(functionStr))
  
  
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
#' 
getModeledWY <- function (endDate) {
  
  # Based on the value of 'endDate', identify the water year being modeled
  # Then, return a vector of dates containing the bounds of that water year
  
  
  # (1) Determining the starting bound:
  
  #     If 'endDate' is between January and September (inclusive), the water year
  #     matches the calendar year in 'endDate'
  
  #     If that is true, then the water year starts on October 1st of the 
  #     preceding calendar year
  
  #     (e.g., if it's 2026-03-09, we are modeling WY2026, which began on 
  #      2025-10-01)
  
  #     If 'endDate' is in the October - December range, the water year is the
  #     calendar year plus one
  
  #     In addition, the start of the water year is October 1st of the same year
  #     as 'endDate'
  
  #     (e.g., if it's 2024-12-12, we are modeling WY2025, which began on 
  #      2024-10-01)
  
  
  # (2) Determining the ending bound:
  
  #     If 'endDate' is between January and September (inclusive), the water year
  #     matches the calendar year in 'endDate'
  
  #     If that is true, then the water year ends on September 30th of the 
  #     current calendar year
  
  #     (e.g., if it's 2026-03-09, we are modeling WY2026, which ends on 
  #      2026-09-30)
  
  #     If 'endDate' is in the October - December range, the water year is the
  #     calendar year plus one
  
  #     In addition, the end of the water year is September 30th of the next year
  #     after the year in 'endDate'
  
  #     (e.g., if it's 2024-12-12, we are modeling WY2025, which ends on 
  #      2025-09-30)
  
  
  # Get the start and end dates of the water year
  # Then, return them as a vector of dates
  return(c(start = dplyr::if_else(month(endDate) < 10,
                                  paste0(year(endDate) - 1, "-10-01"),
                                  paste0(year(endDate), "-10-01")),
           end = dplyr::if_else(month(endDate) < 10,
                                paste0(year(endDate), "-09-30"),
                                paste0(year(endDate) + 1, "-09-30"))) |>
           as.Date(format = "%Y-%m-%d"))
  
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
#' 
is_consistent_null <- function (...) {
  
  # For every argument provided, check if they have consistent states
  
  # This function returns TRUE if every argument is NULL or every argument
  # is not NULL
  
  # Otherwise, FALSE is returned
  
  
  # Either all arguments should be NULL, or none of the arguments should be NULL
  return(all_null(...) || !any_null(...))
  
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
#' 
notAll <- function (logVec) {
  
  # Given a logical vector, return TRUE if any of these elements are FALSE
  # (This works with single element logical variables too)
  
  return(!all(logVec))
  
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
#' 
numDetector <- function (str) {
  
  # Check a string (or vector of strings)
  # Use a regular expression to assess whether the data is numeric
  
  
  return(grepl("^-?[0-9]+(\\.[0-9]+)?([Ee][+-][0-9]+)?$", str))
  
  
  # Explanation of the regex: 
  # "^-?[0-9]+(\\.[0-9]+)?([Ee][+-][0-9]+)?$"
  
  #  (*) The string may start with a minus sign ("-")
  #  (*) The string contains some number of digits (1 or more)
  #  (*) The string may contain a decimal point, followed by more digits
  #  (*) The string may end with scientific notation 
  #      ("e" followed by a plus or minus, and then one or more digits)
  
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
#' 
spaceSplit <- function (str) {
  
  # Split a string at spaces
  # Remove empty strings and return the string
  return(str|>
           stringr::str_split("\\s") |> unlist(use.names = FALSE) |>
           stringr::str_subset("^$", negate = TRUE))
  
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
#' 
twoDigitText <- function (num) {
  
  # This function is called when a number is being written to a string
  # If it has only one digit, a zero will be added to the beginning
  
  return(sprintf("%.2d", num))
  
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
#' 
vec2QuotedStr <- function (strVec) {
  
  # Given a vector of strings, wrap each element in quotation marks
  # Then, return them in a single string as a list
  
  # Example Strings:
  # '"Element 1", "Element 2", and "Element 3"'
  # '"Element 1" and "Element 2"'
  # '"Element 1"'
  
  
  # First, add quotation marks to each element
  strVec <- paste0("\"", strVec, "\"")
  
  
  # If 'strVec' has only one element, return the string 
  # without any further changes
  if (length(strVec) == 1) {
    return(strVec)
  }
  
  
  # If 'strVec' has only two elements, return a string 
  # with the elements separated by " and "
  if (length(strVec) == 2) {
    
    return(paste0(strVec, collapse = " and "))
    
  }
  
  
  # If 'strVec' has 3 or more elements, separate the elements with commas
  # However, the final element should also have "and" after the comma
  if (length(strVec) > 2) {
    
    strVec[length(strVec)] <- paste0("and ", strVec[length(strVec)])
    
    
    return(paste0(strVec, collapse = ", "))
    
  }
  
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
#' 
updateMetadataCSV <- function (dirPath, newCols, filename = "metadata.csv") {
  
  # Update a CSV file containing metadata 
  # Add new columns to it using 'newCols'
  
  # 'newCols' should be a list or vector containing named elements
  
  
  # Start by validating 'newCols'
  # Every element should have a name
  if (is.null(names(newCols)) || anyNA(names(newCols)) || "" %in% names(newCols)) {
    
    cat("\n\nNames in 'newCols':\n")
    print(names(newCols))
    
    
    paste0("Improper Value for 'newCols'\n\n",
           "The function `updateMetadataCSV` requires a named list of new ",
           "columns to add to the metadata table. However, the input 'newCols' ",
           "does not have names for each element in the list.\n\n",
           "Please correct this issue and try again.") |>
      stop_script()
    
  }
  
  
  # In addition, every entry in 'newCols' should only have one element each
  # (One value for each new column)
  if (!all(lengths(newCols) == 1)) {
    
    cat("\n\nNumber of Elements per Entry in 'newCols':\n")
    print(lengths(newCols))
    
    
    paste0("Improper Value for 'newCols'\n\n",
           "The function `updateMetadataCSV` requires a named list of new ",
           "columns to add to the metadata table. Each element of this list ",
           "should have only one value. However, the input 'newCols' does not ",
           "abide by this requirement.\n\n",
           "Please correct this issue and try again.") |>
      stop_script()
    
  }
  
  
  # Next, read in the metadata file
  metaPath <- paste0(dirPath, "/", filename) |>
    normalizePath(mustWork = FALSE)
  
  
  # (The metadata file is likely a CSV file)
  metaDF <- get_file(metaPath)
  
  
  # Add 'newCols to 'metaDF'
  metaDF[names(newCols)] <- newCols
  
  
  # Save 'metaDF'
  writeOutput(metaDF, metaPath, quietly = TRUE)
  
  
  # Return nothing
  return(invisible(NULL))
  
}



#### VALIDATION ####

# These functions help catch problems with a dataset (e.g., missing values)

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
#' 
checkMissingCol <- function (df, colNames, sourcePath = NA_character_, 
                             infoStr = "file", msg = NULL) {
  
  # Check a named object 'df' and confirm that it contains all columns that appear
  # in the vector 'colNames'
  
  # If any are missing, output those missing values to the console 
  
  # Then output an error message
  
  # There are two options for this error message:
  #   (1) A generic message can be used 
  #       (with limited details provided using 'infoStr')
  #
  #  (2) A full custom message can be specified using 'msg'
  #      (if 'msg' is not NULL, it will take priority over using 'infoStr')
  
  
  # Check if any values in 'colNames' are missing in the names of 'df'
  if (!all(colNames %in% names(df))) {
    
    # Get the names of missing values
    missingVals <- colNames[!(colNames %in% names(df))]
    
    
    # Print those names to the console
    cat("\n\n")
    cat(paste0("Missing Name", dplyr::if_else(length(missingVals) > 1, "s", ""), ":\n"))
    print(missingVals)
    cat("\n\n")
    
    
    # Check if 'msg' is NULL
    # If yes, output a generic error message
    if (is.null(msg)) {
      
      paste0("Missing Name", 
             dplyr::if_else(length(missingVals) > 1, "s", ""), " Issue\n\n",
             "The ", infoStr, " was expected to have ", length(colNames), " ",
             "key columns. However, ", length(missingVals), " column", 
             dplyr::if_else(length(missingVals) > 1, "s are", " is"), " missing. Please ",
             "investigate the dataset for issues.\n\n",
             dplyr::if_else(is.na(sourcePath), 
                            "", 
                            paste0("(This error occurred for ", vec2QuotedStr(sourcePath), ")"))) |>
        errWrap() |>
        stop()
      
      # Otherwise, if 'msg' is NOT empty, use that as the error message
    } else {
      
      msg |>
        errWrap() |>
        stop()
      
    }
    
  }
  
  
  # Return nothing if there are no issues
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
#' 
check_if_missing_file <- function (fileVec, message = NA_character_) {
  
  # 'fileVec' should be a character vector containing one or more file paths
  
  # This function will check if any of these files are missing
  
  # If any file is missing, an error message will be displayed
  # There is a generic message that is used by default (when 'message' is NA)
  # Alternatively, a custom message can be input into the function
  
  
  # First, check whether the path(s) in 'fileVec' are SharePoint paths
  fileVec <- fileVec |>
    sharepointPathCheck(isFolder = FALSE)
  
  
  # Then, use `file.exists` to check every file in 'fileVec'
  checkRes <- file.exists(fileVec)
  
  
  # If not all files exist, output an error message
  if (!all(checkRes)) {
    
    # Identify the missing file(s)
    missingNames <- fileVec[!checkRes]
    
    
    # Paste this list to the console
    cat("\n\n")
    cat(paste0("Missing File", dplyr::if_else(length(missingNames) > 1, "s", ""), ":\n"))
    print(missingNames)
    cat("\n\n")
    
    
    if (is.na(message)) {
      
      paste0("Missing File", dplyr::if_else(length(missingNames) > 1, "s", ""), " Error\n\n",
             "Please review the list above. ", length(missingNames), " required ",
             "file", dplyr::if_else(length(missingNames) > 1, "s", ""), " could not be ",
             "found. Please investigate.") |>
        stop_script()
      
    } else {
      
      message |>
        stop_script()
      
    }
    
  }
  
  
  # If there are no errors, return nothing
  return(invisible(NULL))
  
}


