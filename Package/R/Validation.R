# This script contains functions related to data validation 



#' @title Get a One-Column Tibble Containing Missing Dates in a Sequence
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
get_missing_dates <- function (dateVec, start.date = NA_Date_, end.date = NA_Date_) {
  
  # Create a tibble of missing dates in 'dateVec'
  
  # The assumption is that 'dateVec' should be a continuous sequence of dates
  
  # The final tibble will have a single column called "DATE" that contains all 
  # missing dates in that sequence
  
  
  # 'start.date' and 'end.date' can optionally be specified to give the expected
  # range of date values
  
  # Otherwise, these parameters will be inferred from the minimum and maximum
  # values in 'dateVec'
  
  
  # Start with data validation
  validate_parameter(dateVec, class = "Date")
  validate_parameter(start.date, class = "Date", length = 1, na.okay = TRUE)
  validate_parameter(end.date, class = "Date", length = 1, na.okay = TRUE)
  
  
  # If 'start.date' is NA, set it to the minimum date in 'dateVec'
  if (is.na(start.date)) {
    
    start.date <- min(dateVec)
    
  }
  
  
  # Do a similar operation for 'end.date'
  if (is.na(end.date)) {
    
    end.date <- max(dateVec)
    
  }
  
  
  # Create a tibble containing every date from 'start.date' to 'end.date'
  missingDF <- tibble(DATE = seq(from = start.date, to = end.date, by = "days"))
  
  
  # Filter 'missingDF' to contain dates that do not already appear in 'dateVec'
  missingDF <- missingDF |>
    filter(DATE %notin% dateVec)
  
  
  # Return 'missingDF'
  return(missingDF)
  
}



#' @title Check for a Clean Sequence of Dates
#' 
#' @description
#' No missing values and no repeated dates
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
validate_date_seq <- function (dateVec, name.str = "vector") {
  
  # Given a vector of dates, confirm that it is a continuous sequence
  
  # There should be no missing dates and no repeated dates
  
  
  # Validate the input
  # It should contain only "Date" values with no instances of NA
  validate_parameter(dateVec, class = "Date")
  
  
  # After that, start with the validation process
  
  # Get a sequence of dates from the earliest date in 'dateVec' to the 
  # latest date (basically `min` to `max` date)
  expectedSeq <- seq(from = min(dateVec), to = max(dateVec),
                           by = "days")
  
  
  # If 'dateVec' and 'expectedSeq' have the same length, and every value in
  # 'expectedSeq' is present in 'dateVec', end the procedure early
  if (length(expectedSeq) == length(dateVec) &&
      all(expectedSeq %in% dateVec)) {
    
    # No issues are present in this case
    return(invisible(NULL))
    
  } 
  
  
  # If the code reaches this point, there is some issue with the date sequence
  
  
  # First check for duplicate values
  error_if(length(dateVec) != length(unique(dateVec)),
           paste0("The ", name.str, " has duplicate date values for ", 
                  dateVec[duplicated(dateVec)] |> unique() |> sort() |> vec2QuotedStr(),
                  ". Please investigate."))
  
  
  # Then, check for missing dates
  error_if(any(expectedSeq %notin% dateVec),
           paste0("The ", name.str, " is missing date entries for ",
                  expectedSeq[expectedSeq %notin% dateVec] |> vec2QuotedStr(),
                  ". Please investigate."))
  
  
  # For all other cases, output a generic error message
  paste0("The ", name.str, " has issues with its date values. Please investigate.") |>
    stop_script()
  
}



#' @title ...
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
validate_parameter <- function (input, 
                                type = NA_character_, class = NA_character_, 
                                length = NA_real_, 
                                null.okay = FALSE, na.okay = FALSE,
                                datetime.is.date = TRUE, integer.is.double = TRUE,
                                col.names = NA_character_, col.types = NA_character_) {
  
  # This function helps validate the parameters that are input into other functions
  
  # 'input' is the variable that will be inspected
  
  # This function will confirm that it has the required type, class, and/or characteristics
  
  
  # Note: Many of these comparisons are case-insensitive
  #       For example, if the type is "double", even if the input type is "Double",
  #       those are treated as equivalent 
  #       Check ?`%case_in%` and ?`%case_notin%` for more information
  
  
  # To help with potential error messages, get the name of the variable that 
  # was used as the function argument 'input' in this function
  varName <- deparse(substitute(input))
  
  # (e.g., if the function call was "validate_parameter(input = var)", the value
  #  of 'varName' would be 'var')
  
  
  # First check the parameters of this function to ensure that they are valid
  
  
  # 'type' will contain the expected type of 'input'
  # It should be either NA or one or more character strings
  # ('input' should be one of the types specified in 'type')
  error_if(is.null(type) || (!all(is.na(type)) && !is.character(type)),
           paste0("Invalid specification for parameter \"type\" - should be ",
                  "\"NA\" or a character vector containing one or more strings"))
  
  
  # 'class' will contain the expected class of 'input'
  # It should be either NA or a character vector with one or more elements
  # ('input' should have at least one of the classes specified in 'class')
  error_if(is.null(class) || (!all(is.na(class)) && !is.character(class)),
           paste0("Invalid specification for parameter \"class\" - should be ",
                  "\"NA\" or a character vector containing one or more strings"))
  
  
  # 'length' is a number indicating the expected length of the input value
  # It should be either NA or a non-negative number
  error_if(is.null(length) || base::length(length) != 1 || 
             (!is.na(length) && !is.numeric(length)) ||
             (!is.na(length) && length < 0),
           paste0("Invalid specification for parameter \"length\" - should be ",
                  "a single non-negative number"))
  
  
  # 'null.okay' is a Boolean for whether NULL is an acceptable value for 'input'
  # It should be either TRUE or FALSE
  error_if(is.null(null.okay) || base::length(null.okay) != 1 || !is.logical(null.okay),
           paste0("Invalid specification for parameter \"null.okay\" - should be ",
                  "a single logical value"))
  
  
  # 'na.okay' is a Boolean for whether NA is an acceptable value for 'input'
  # It should be either TRUE or FALSE
  error_if(is.null(na.okay) || base::length(na.okay) != 1 || !is.logical(na.okay),
           paste0("Invalid specification for parameter \"na.okay\" - should be ",
                  "a single logical value"))
  
  
  # 'datetime.is.date' is a Boolean for whether datetime values should be 
  # treated as equivalent to Date values 
  # (they have different classes, normally)
  # It should be either TRUE or FALSE
  error_if(is.null(datetime.is.date) || base::length(datetime.is.date) != 1 || 
             !is.logical(datetime.is.date),
           paste0("Invalid specification for parameter \"datetime.is.date\" - ",
                  "should be a single logical value"))
  
  
  # 'integer.is.double' is a Boolean for whether integer values should be 
  # treated as equivalent to double values 
  # (they have different types, normally)
  # It should be either TRUE or FALSE
  error_if(is.null(integer.is.double) || base::length(integer.is.double) != 1 || 
             !is.logical(integer.is.double),
           paste0("Invalid specification for parameter \"integer.is.double\" - ",
                  "should be a single logical value"))
  
  
  # 'col.names' is an optional parameter that can be either NA or a character
  # vector listing one or more required column names
  error_if(is.null(col.names) || (!all(is.na(col.names)) && !is.character(col.names)),
           paste0("Invalid specification for parameter \"col.names\" - should be ",
                  "\"NA\" or a character vector containing one or more strings"))
  
  
  # 'col.types' is an optional parameter that can be either NA or a character
  # vector listing one or more required column types
  error_if(is.null(col.types) || (!all(is.na(col.types)) && !is.character(col.types)),
           paste0("Invalid specification for parameter \"col.types\" - should be ",
                  "\"NA\" or a character vector containing one or more strings"))
  
  
  # Make sure 'col.types' is one of a limited set of variable types
  acceptedTypes <- c("double", "integer", "numeric", "logical", "character", "date")
  
  error_if(!all(is.na(col.types)) && any(col.types %case_notin% acceptedTypes),
           paste0("Invalid specification for parameter \"col.types\" - should be ",
                  "one of the following: ", 
                  acceptedTypes |> vec2QuotedStr()))
  
  # Note: The matching is case-insensitive, 
  #       so %case_notin% is used in place of %notin%
  #       Run ?`%case_notin%` for documentation, if needed
  
  
  # After that, confirm that 'col.names' and 'col.types' have the same length
  # Alternatively, 'col.types' can have a length of one 
  # (it would just be reused for checking every column in that case)
  error_if(!all(is.na(col.names)) && !all(is.na(col.types)) && base::length(col.types) != 1 && 
             base::length(col.names) != base::length(col.types),
           paste0("Invalid specification for parameters \"col.names\" and ",
                  "\"col.types\" - both should have the same length or ",
                  "\"col.types\" should have a length of one (so that it can ",
                  "be recycled for each column)"))
  
  
  # Once the parameters are confirmed to be accurate, 'input' can now be checked
  
  
  # Before proceeding, check if 'col.names' is NA
  if (!all(is.na(col.names))) {
    
    # If not, subset 'input' to focus on those specific columns
    input <- input[names(input) %in% col.names]
    
  }

  
  # Move on to actual data validation next
  
  
  # Consider 'null.okay' and 'na.okay' first 
  # If 'input' is NULL or NA, the other checks won't work correctly
  
  
  # Start with checking for NULL first
  error_if(is.null(input) && !null.okay,
           paste0("Parameter \"", varName, "\" is NULL while \"null.okay\" is ",
                  "set to FALSE"))
  
  
  # If 'input' is NULL, end the function early
  # (NULL may not work correctly with the other functions)
  if (is.null(input)) {
    return(invisible(NULL))
  }
  
  
  # Next, check 'na.okay' too
  error_if(!na.okay && is_na_compatible(input) && any(is.na(input)),
           paste0("Parameter \"", varName, "\" is NA while \"na.okay\" is ",
                  "set to FALSE"))
  
  
  # If 'input' is NA, end the function early
  # (NA may not work correctly with the other functions)
  if (is_na_compatible(input) && all(is.na(input))) {
    return(invisible(NULL))
  }
  
  
  # Next, check the attributes of 'input'
  
  
  # If 'integer.is.double' is TRUE and 'type' is "numeric", 
  # treat both "double" and "integer" as valid options
  if ("numeric" %in% type && integer.is.double == TRUE) {
    type <- c(type, "double", "integer")
  }
  
  
  # Confirm that 'input' has the right type
  error_if(!all(is.na(type)) && typeof(input) %case_notin% type,
           paste0("Parameter \"", varName, "\" has type \"", typeof(input), 
                  "\" when ", 
                  if_else(base::length(type) == 1, "", "one of "), "the following ",
                  "was expected: ", vec2QuotedStr(type)))
  
  
  # The next check is for variable class
  # 'class' can contain one or more values, and 'input' must have 
  # all of these classes
  
  
  # Just for this function, if 'datetime.is.date' is TRUE, 
  # consider "Date" and "POSIXct"/"POSIXt" to be equivalent classes
  input <- input |>
    check_date_class_exception(datetime.is.date)
  
  
  # Similarly, if 'integer.is.double' is TRUE, 
  # consider "double", "integer", and "numeric" to be equivalent 
  input <- input |>
    check_numeric_exception(integer.is.double)
  
  
  # Confirm that 'input' has the right class(es)
  error_if(!all(is.na(class)) && any(class %case_notin% base::class(input)),
           paste0("Parameter \"", varName, "\" has the following class(es): ", 
                  base::class(input) |> vec2QuotedStr(), "\n\n",
                  "It lacks at least one of the following: ",
                  class |> vec2QuotedStr()))
  
  
  # Then, consider the 'length' parameter
  # If it was specified, confirm that 'input' has the desired length
  error_if(!is.na(length) && base::length(input) != length,
           paste0("Parameter \"", varName, "\" has length \"", base::length(input), 
                  "\" when \"", length, "\" was expected"))
  
  
  # Next, if 'col.names' and/or 'col.types' are not NA, perform more checking of 'input'
  
  # First confirm that every column name in 'col.names' appears in 'input'
  if (!all(is.na(col.names))) {
    
    checkMissingCol(input, col.names, 
                    infoStr = paste0("parameter \"", varName, "\""))
    
  }
  
  
  # Then, if 'col.types' is not NA, the types of columns in 'input' will be checked 
  if (!all(is.na(col.types))) {
    
    # However, the exact checking mechanism depends on both it and 'col.names'
    
    
    # If 'col.types' has a length of one, and 'col.names' is NA, 
    # every single column in 'input' will be examined
    
    # All of them must have the exact same type as specified in 'col.types'
    if (base::length(col.types) == 1 && all(is.na(col.names))) {
      
      # Confirm that every column in 'input' matches the type in 'col.types'
      for (j in 1:ncol(input)) {
        
        check_column_type(input[j], col.types[1], varName,
                          datetime.is.date, integer.is.double)
        
      }
      
    # If 'col.types' contains multiple values, or if 'col.names' is not NA, 
    # an alternative approach is required
    } else {
      
      # If 'col.types' has only one value, redefine the variable and 
      # duplicate that single value so that there is one entry for 
      # each value in 'col.names'
      if (base::length(col.types) == 1) {
        col.types <- rep(col.types[1], base::length(col.names))
      }
      # (This allows the same exact `for` loop to be used regardless of whether 
      #  'col.types' had one specified value or one for each column name)
      
      # (In the scenario where 'col.types' had multiple values, it was already
      #  confirmed earlier to have the exact same length as 'col.names')
      error_if(base::length(col.types) != base::length(col.names),
               paste0("Invalid specification for parameters \"col.names\" and ",
                      "\"col.types\" - both should have the same length"))
      
      
      # After that, iterate through every column specified in 'col.names'
      for (j in 1:base::length(col.names)) {
        
        # Check each column name and ensure its type matches 
        # the corresponding value in 'col.types'
        check_column_type(input[col.names[j]], col.types[j], varName,
                          datetime.is.date, integer.is.double)
        
      }
      
    }
    
  }
  
  
  # If there are no issues, return nothing
  return(invisible(NULL))
  
}



check_date_class_exception <- function (input, datetime.is.date) {
  
  # If 'datetime.is.date' is TRUE, 
  # consider "Date" and "POSIXct"/"POSIXt" to be equivalent classes
  
  # For this function only, make sure all three values appear among 
  # the classes assigned to 'input'
  if (datetime.is.date == TRUE &&
      any(c("Date", "POSIXct", "POSIXt") %case_in% base::class(input))) {
    
    # If 'input' has any one of these three classes, it should have all three
    base::class(input) <- c(base::class(input), "Date", "POSIXct", "POSIXt")
    
    # (This will add a duplicate class name in at least one instance,
    #  but it's okay because the validation procedure does not change the real
    #  variable that is 'input')
    
  }
  
  
  # Either way, return 'input'
  return(input)
  
}



check_numeric_exception <- function (input, integer.is.double) {
  
  # If 'integer.is.double' is TRUE, 
  # consider "double", "integer", and "numeric" to be equivalent classes
  
  # "double" is only for types and "numeric" is only for classes, 
  # but "integer" can be both a type and a class
  
  # This function will only update the classes associated with 'input'
  
  
  # For the validation procedure only, make sure 'input' has all three classes
  # if it has at least one of them
  if (integer.is.double == TRUE &&
      any(c("double", "integer", "numeric") %case_in% base::class(input))) {
    
    base::class(input) <- c(base::class(input), "double", "integer", "numeric")
    
  }
  
  
  # Regardless of whether 'input' was altered, return it
  return(input)
  
}



check_column_type <- function (dfCol, colType, varName,
                               datetime.is.date, integer.is.double) {
  
  # Confirm that 'dfCol' has the type specified in 'colType'
  
  # 'colType' can have one of several values 
  # (specified by the variable 'acceptedTypes' in `validate_parameter`)
  
  # Side Note: This function uses case-insensitive versions of %in% and %notin%
  #            See `?%case_in%` and `?%case_notin%` for more details
  
  
  # First check for exceptions based on 'datetime.is.date' and 'integer.is.double'
  dfCol[[1]] <- dfCol[[1]] |> 
    check_date_class_exception(datetime.is.date)
  
  dfCol[[1]] <- dfCol[[1]] |> 
    check_numeric_exception(integer.is.double)
  
  
  # Next, proceed with the actual checks
  
  # For this comparison, depending on the value of 'colType',
  # either the variable type or the variable class contains the proper value
  
  # For date-related values, "integer", and "numeric", 
  # the classes of 'dfCol' will be checked
  
  # Otherwise, the types will be examined
  
  
  # In either case, first establish a vector containing the values that 
  # 'colType' will be validated against
  if (colType %case_in% c("numeric", "integer", "date", "POSIXct", "POSIXt")) {
    
    comparisonOptions <- class(dfCol[[1]])
    
  } else {
    
    # For all other column types, `typeof` can help confirm the column type
    comparisonOptions <- typeof(dfCol[[1]])
    
    
    # Though, continuing the exception with 'integer.is.double',
    # if 'colType' is "double" while this Boolean is TRUE, 
    # "integer" and "double" are both valid options
    # ("numeric" cannot be a type)
    if (integer.is.double == TRUE && colType %case_in% c("double")) {
      
      # Add 'integer' to the validation options
      comparisonOptions <- c(comparisonOptions, "integer")     
      
    }
  }
  
  
  # Once 'comparisonOptions' has been set, check if 'colType' appears in the vector
  error_if(all(colType %case_notin% comparisonOptions),
           paste0("The column \"", names(dfCol)[1], "\" in the input ",
                  "parameter \"", varName, "\" does not have the expected ",
                  "classification (\"", colType, "\")"))
  
  
  # Return nothing if there are no type issues
  return(invisible(NULL))
  
}



is_na_compatible <- function (input) {
  
  # The function `is.na` works with list or vector-like inputs
  
  # If an input variable is neither of them, do not apply `is.na` to it
  
  return(is.vector(input) || is.list(input))
  
}

