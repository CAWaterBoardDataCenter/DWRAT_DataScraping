# Several data validation functions would be useful at multiple steps in 
# the PRMS and SRP processes

# This script contains functions that will be used by multiple scripts


#### Setup ####

# Import packages
source("Additional_Scripts/Load_Packages.R")

#### Functions ####

validateStationInputFile <- function (stationDF, sourceField, dataSource) {
  
  # This function is used for initial validation of an input file that
  # identifies stations and/or locations where climate data will be downloaded
  
  # Make sure that 'stationDF' is formatted correctly
  # If there are any issues, notify the user
  
  
  # This function is intended to be used for the "PRISM", "NOAA", "CIMIS",
  # "RAWS", and "CDEC" station input files
  if (!(dataSource %in% c("PRISM", "NOAA", "CIMIS", "RAWS", "CDEC"))) {
    
    paste0("Unexpected Data Source\n\n", 
           "The name \"", dataSource, "\" is not recognized; ",
           "please fix the script\n\n",
           "The function `validateStationInputFile()` expects \"PRISM\", ",
           "\"NOAA\", \"RAWS\", \"CDEC\", or \"CIMIS\" as acceptable values.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # The expected columns differ depending on 'dataSource'
  # Most sources only require a "STATION_ID" column
  if (dataSource %in% c("PRISM")) {
    
    expectedCols <- c("LATITUDE", "LONGITUDE", "STATION_ID")
    
  } else if (dataSource %in% c("NOAA", "RAWS", "CIMIS", "CDEC")) {
    
    expectedCols <- c("STATION_ID")
    
  }
  
  
  # Check for missing columns
  missingColumns <- which(!(expectedCols %in% names(stationDF)))
  
  
  # 'stationDF' should contain all expected columns
  if (length(missingColumns) > 0) {
    
    # There are slightly different error messages depending on the data source
    paste0("Station Input File - Column Issue\n\n",
           "The input file containing ",
           list("PRISM" = "PRISM target coordinates ",
                "NOAA" = "GHCND stations ",
                "RAWS" = "RAWS stations ",
                "CIMIS" = "CIMIS stations ",
                "CDEC" = "CDEC stations ")[[dataSource]], 
           "does not have ", 
           if_else(length(expectedCols) == 1, 
                   " the required column ", "all required columns "),
           "(", vec2QuotedStr(expectedCols), "). Please correct this file ",
           "and try again.\n\n",
           list("PRISM" = paste0("The input file must contain the WGS84 ",
                                 "coordinates and unique identifiers for ",
                                 "each location."),
                "NOAA" = paste0("The input file must contain the GHCND IDs ",
                                "(e.g., 'USC00043875') for each target ",
                                "location."),
                "RAWS" = paste0("The input file must contain the IDs that ",
                                "appear in RAWS's URLs for each target ",
                                "location (e.g., 'CHAW' for 'Hawkeye')."),
                "CIMIS" = paste0("The input file must contain the numeric ",
                                 "IDs that correspond to different CIMIS ",
                                 "stations (e.g., '103' for ",
                                 "'Windsor')."),
                "CDEC" = paste0("The input file must contain the IDs that ",
                                "correspond to different CDEC stations ",
                                "(e.g., 'COY' for 'COYOTE (LAKE MENDOCINO)'",
                                ")."))[[dataSource]], " ",  
           "Also, the names of these columns must match exactly.\n\n",
           "(This error occurred for '", getFromControl_RR(sourceField),
           "')") |>
      errWrap() |>
      str_replace("(does not)", col_red("\\1")) |>
      str_replace("(exactly)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Make sure there are no missing entries in the required columns
  if (anyNA(stationDF[expectedCols])) {
    
    paste0("Station Input File - Missing Data Issue\n\n",
           "The input file containing target ", dataSource, " ",
           if_else(dataSource == "PRISM", "coordinates", "stations"), " ",
           "has one or more missing elements in its required column",
           if_else(length(expectedCols) > 1, "s", ""), " (",
           vec2QuotedStr(expectedCols), ")\n\n", 
           "Please fill in any empty entries in ",
           if_else(length(expectedCols) > 1, "these columns", "this column"),
           "\n\n",
           "(This error occurred for '", getFromControl_RR(sourceField), 
           "')") |>
      errWrap() |>
      str_replace("(missing)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Ensure that no IDs are duplicated in 'stationDF'
  if (length(stationDF$STATION_ID) != length(unique(stationDF$STATION_ID))) {
    
    paste0("Station Input File - Duplicate ID Issue\n\n",
           "The input file containing target ", dataSource, " ",
           if_else(dataSource == "PRISM", "coordinates", "stations"), " ",
           "has one or more values in its \"STATION_ID\" column that are ",
           "duplicated.\n\n", 
           "Please ensure that each row of the input file has a unique ",
           "value for this column\n\n",
           "(This error occurred for '", getFromControl_RR(sourceField), 
           "')") |>
      errWrap() |>
      str_replace("(duplicated)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Finally, check the types of different columns
  
  
  # If "LATITUDE" and "LONGITUDE" are present in 'expectedCols',
  # check if those columns are both numeric 
  if (all(c("LATITUDE", "LONGITUDE") %in% expectedCols)) {
    
    if (is.character(stationDF$LATITUDE) || is.character(stationDF$LONGITUDE)) {
      
      paste0("Station Input File - Coordinates Type Issue\n\n",
             "The \"LATITUDE\" and/or \"LONGITUDE\" columns of the input ",
             "file are being read in as character columns instead of ",
             "numeric columns\n\n", 
             "Since types are assigned automatically, this indicates ",
             "that the columns cannot be parsed as numeric columns due ",
             "to the presence of non-number-related characters (or the ",
             "absence of any values at all)\n\n",
             "Please correct these columns and ensure that they are ",
             "numeric values\n\n",
             "(This error occurred for '", 
             getFromControl_RR(sourceField), "')") |>
        errWrap() |>
        str_replace("(character)", col_red("\\1")) |>
        stop()
      
    } else if (!is.numeric(stationDF$LATITUDE) || !is.numeric(stationDF$LONGITUDE)) {
      
      paste0("Station Input File - Coordinates Type Issue\n\n",
             "The \"LATITUDE\" and/or \"LONGITUDE\" columns of the input ",
             "file are being read in as a different type of column ",
             "instead of numeric\n\n", 
             "Since types are assigned automatically, this indicates that ",
             "the columns cannot be parsed as numeric columns for some ",
             "reason, such as being empty\n\n",
             "Please correct these columns and ensure that they are ",
             "numeric values\n\n",
             "(This error occurred for '", 
             getFromControl_RR(sourceField), "')") |>
        errWrap() |>
        str_replace("(empty)", col_red("\\1")) |>
        stop()
      
    }
    
  }
  
  
  # For CIMIS, the station IDs must be numeric
  if (dataSource == "CIMIS") {
    
    if (!is.numeric(stationDF$STATION_ID)) {
      
      paste0("Station Input File - ID Type Issue\n\n",
             "The \"STATION_ID\" column of the input file is being read in ",
             "as something other than a numeric column\n\n", 
             "Since types are assigned automatically, this indicates that the ",
             "column cannot be parsed as a numeric column due to the presence ",
             "of non-number-related characters (or the absence of any value ",
             "at all)\n\n",
             "Please correct this column and ensure that it contains only ",
             "numeric values\n\n",
             "(This error occurred for '", getFromControl_RR(sourceField), 
             "')") |>
        errWrap() |>
        str_replace("(missing)", col_red("\\1")) |>
        stop()
      
    }
    
  }
  
  
  # Return nothing if there are no issues
  return(invisible(NULL))
  
}



validateStationInputs <- function (inputDF, inputPath, 
                                   model = "PRMS", numPrecipFields = 15,
                                   numTempFields = 8) {
  
  # This function is used when producing meteorological datasets
  # (which will be integrated into a long-running DAT file)
  
  # The station input files for PRISM, NOAA, RAWS, CIMIS, and CDEC were previously 
  # validated in their respective web scraping scripts
  
  # However, this script has additional requirements
  
  # This function checks specifically for the fields and formatting required 
  # in the PRMS and SRP procedures
  
  
  # Related to that requirement, make sure 'model' is "PRMS", "SRP", or something similar
  if (!(model %in% c("PRMS", "SRP", "SRPHM", "RRIHM"))) {
    
    paste0("Script Error - Unrecognized Value for 'model'\n\n", 
           "The function `validateStationInputs` checks station input ",
           "for connecting weather data to PRMS or SRP DAT files. ",
           "Therefore, the input variable 'model' should be one of: ",
           c("PRMS", "SRP", "SRPHM") |> vec2QuotedStr(),
           ". However, it was input as \"", model, "\" instead.\n\n", 
           "Please correct the script and try again.") |>
      stop_script()
    
  }
  
  
  # Next, 'numPrecipFields' and 'numTempFields' dictate the acceptable range of 
  # values for the station input file's PRMS/SRP-related fields
  
  
  # With the default values set above, the PRMS precipitation field can have 
  # values between "PRECIP1" and "PRECIP15" (inclusive)
  # Similarly, the maximum and minimum temperature fields can have values between 
  # "TMAX1"/"TMIN1" and "TMAX8"/"TMIN8" (inclusive)
  
  # "_REV#" tags are allowed at the end of these names
  # Similarly, "SUP_" or "EX_" can precede "PRECIP" (for supplemental/extra gages)
  
  
  # For this script's procedure to succeed, all input files must have these four columns:
  #    (*) STATION_ID
  #    (*) PRMS_PRECIP_NAME / SRP_PRECIP_NAME
  #    (*) PRMS_TMIN_NAME / SRP_TMIN_NAME
  #    (*) PRMS_TMAX_NAME / SRP_TMAX_NAME
  inputFieldNames <- c("STATION_ID", 
                       get_model_column_name(model, c("PRECIP", "TMIN", "TMAX")))
  
  
  # Start by confirming that the field names appear in 'inputDF'
  checkMissingCol(inputDF, inputFieldNames, inputPath, 
                  msg = paste0("Station Input File - Missing Column Issue\n\n", 
                               "For this script to work, the weather input files ",
                               "must contain ", length(inputFieldNames), " key column",
                               if_else(length(inputFieldNames) > 1, "s", ""), 
                               " (", vec2QuotedStr(inputFieldNames), ")\n\n",
                               "However, the file is missing ",
                               if_else(length(missingFields) > 1, "fields", "a field"), 
                               ":\n\n",
                               paste0("(*) ", inputFieldNames[missingFields], collapse = "\n\n"), 
                               "\n\n",
                               "Please revise the input file (\"", inputPath, "\") accordingly"))
  
  
  # Filter 'inputDF' to only rows that have non-NA values for this model
  # (A station file may have gages used by only one model, for example)
  inputDF <- inputDF |>
    filter(!is.na(get(inputFieldNames[2])) | 
             !is.na(get(inputFieldNames[3])) |
             !is.na(get(inputFieldNames[4])))
  
  
  # The station ID was previously validated in the scraping scripts
  # The next focus will be the "PRMS"/"SRP" fields
  
  
  # In the revision 1 PRMS DAT file, there are 15 precipitation fields and 8 max/min
  # temperature fields
  
  # In the revision 1 SRP DAT file, there are 2 precipitation fields and 2 max/min
  # temperature fields
  
  # The values that appear in the PRMS/SRP fields should be one of 
  # these column names (or NA)
  
  
  # Start with the precipitation fields
  # Separate out revision information
  precipNames <- inputDF[[inputFieldNames[2]]] |>
    extractRevisionInfo()
  
  # 'precipNames' will be a list with three different vectors:
  #   (1) The precipitation names (without revision information)
  #   (2) The revision strings
  #   (3) The revision numbers
  
  
  # For both models, the values should be "NA" or "PRECIP#" (from 1 up to 
  # 'numPrecipFields')
  # (Supplemental gages with "SUP_" at the start of the name are valid as well,
  #  as are extra gages, which start with "EX_")
  
  # Note: "_REV#" is removed from 'precipNames' at this point
  if (!all(precipNames[[1]] %in% c(NA, paste0("PRECIP", 1:numPrecipFields)) |
           grepl("^((SUP)|(EX))_PRECIP_?[0-9]+$", precipNames[[1]]))) { 
    
    paste0("Station Input File - Invalid ", model, " Value Issue\n\n", 
           "The file contains an invalid value for the field \"", 
           inputFieldNames[2], "\" \n\n",
           "Each row must satisfy one of these three conditions:\n\n",
           "\t(*) It can be blank (i.e., \"NA\").\n\n",
           "\t(*) It contains a text string like \"PRECIP1\" (up to \"PRECIP", 
           numPrecipFields, "\"). Revision information can appear at the end ",
           "of these strings too (e.g., \"PRECIP7_REV2\").\n\n", 
           "\t(*) It can contain a text string for supplemental or extra gages ",
           "(e.g., \"SUP_PRECIP3_REV2\" or \"EX_PRECIP70_REV2\").\n\n",
           "Please revise the input file (\"", inputPath, 
           "\") accordingly.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Make sure only one type of revision appears in 'revInfo'
  # (e.g., there shouldn't be both "REV2" and "REV3" in the same column)
  validateRevisionInfo(precipNames[[2]], precipNames[[1]], model, inputFieldNames[2])
  
  
  # Use a similar check for the minimum temperature field next
  # For PRMS REV1, the values should be "NA", or something between 
  # "TMIN1" and "TMIN8" (inclusive)--for SRP, it's up to "TMIN2"
  # Revision information may appear in these strings as well
  tminNames <- inputDF[[inputFieldNames[3]]] |>
    extractRevisionInfo()
  
  
  if (!all(tminNames[[1]] %in% c(NA, paste0("TMIN", 1:numTempFields)))) {
    
    paste0("Station Input File - Invalid ", model, " Value Issue\n\n", 
           "The file contains an invalid value ",
           "for the field \"", inputFieldNames[3], "\" \n\n",
           "Each row should either be blank, or it should contain a text ",
           "string like \"TMIN1\" (up to \"TMIN", numTempFields, "\"), ",
           "potentially with revision information attached (like \"_REV2\").\n\n",
           "Please revise the input file (\"", inputPath, 
           "\") accordingly") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Check for inconsistent revisions
  validateRevisionInfo(tminNames[[2]], tminNames[[1]], model, inputFieldNames[3])
  
  
  # Repeat the check for the "TMAX" field
  # In "REV1", the values should be "NA", or something between "TMAX1" and "TMAX8" 
  # (inclusive) for PRMS--for SRP, it's up to "TMAX2"
  tmaxNames <- inputDF[[inputFieldNames[4]]] |>
    extractRevisionInfo()
  
  
  if (!all(tmaxNames[[1]] %in% c(NA, paste0("TMAX", 1:numTempFields)))) {
    
    paste0("Station Input File - Invalid ", model, " Value Issue\n\n", 
           "The file contains an invalid value for ",
           "the field \"", inputFieldNames[4], "\" \n\n",
           "Each row should either be blank, or it should contain a text string ",
           "like \"TMAX1\" (up to \"TMAX", numTempFields, "\"), potentially ",
           "with revision information attached (like \"_REV2\").\n\n", 
           "Please revise the input file (\"", inputPath, "\") accordingly") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Check for multiple revisions in the same column
  validateRevisionInfo(tmaxNames[[2]], tmaxNames[[1]], model, inputFieldNames[4])
  
  
  # The final check is to ensure that "TMIN" and "TMAX" have corresponding 
  # values in the same row
  # If the "TMIN" value is "NA", it should be "NA" for "TMAX" too
  # Similarly, if "TMIN" has a value, "TMAX" should have an equivalent value
  # (The numbers in both labels should be the same)
  inputDF <- inputDF |>
    mutate(TEMP_MISMATCH = 
             (is.na(get(inputFieldNames[3])) & !is.na(get(inputFieldNames[4]))) |
             (!is.na(get(inputFieldNames[3])) & is.na(get(inputFieldNames[4]))) |
             (!is.na(get(inputFieldNames[3])) & !is.na(get(inputFieldNames[4])) &
                as.numeric(str_extract(tminNames[[1]], "[0-9]+$")) != 
                as.numeric(str_extract(tmaxNames[[1]], "[0-9]+$"))))
  
  # There are three different "mismatch" conditions described in the above code
  # (1) The "TMIN" field is "NA", but the "TMAX" field is NOT "NA"
  # (2) The "TMAX" field is not "NA", but the "TMAX" field IS "NA"
  # (3) Both "TMIN" and "TMAX" do not contain "NA", but the numbers at the end
  #     of their values do not match (e.g., "TMIN7" and "TMAX8")
  if (TRUE %in% inputDF$TEMP_MISMATCH) {
    
    paste0("Station Input File - Invalid ", model, " Value Issue\n\n", 
           "The file contains ", 
           sum(inputDF$TEMP_MISMATCH),
           " instance", if_else(sum(inputDF$TEMP_MISMATCH) > 1, "s", ""), " ",
           "where \"", inputFieldNames[3], "\" and \"", inputFieldNames[4], 
           "\" do not contain matching values\n\n",
           "Either both ", model, " temperature columns should be empty, or ",
           "they should have corresponding values (e.g., \"TMIN3\" and ",
           "\"TMAX3\" in the same row)\n\n",
           "Please revise the input file (\"", inputPath, "\") accordingly") |>
      stop_script()
    
  }
  
  
  # Return nothing if there are no issues
  return(invisible(NULL))
  
}



extractRevisionInfo <- function (colVals) {
  
  # From the values of a column, extract revision information
  
  # For example, "PRECIP3_REV1" contains "REV1", while "TMIN7_REV2" contains "REV2"
  
  # This function will split the values and revision information, returning a
  # list with three elements:
  
  #  (*) The names without revision information (e.g., "PRECIP3")
  #  (*) The revision information (e.g., "REV2")
  #  (*) The revision information as numbers (e.g., "2")
  
  
  # Split the revision information into 'revInfo'
  # Then, remove that data from 'colVals'
  revInfo <- colVals |>
    str_extract("_REV[0-9]+$")
  
  colVals <- colVals |>
    str_remove("_REV[0-9]+$")
  
  
  # Try to get the version numbers stored within 'revInfo' too
  revNum <- revInfo |>
    str_extract("[0-9]+") |>
    as.numeric()
  
  
  # Return a list of these three vectors
  return(list(colVals, revInfo, revNum))
  
  # Note: If a column does not have any revision information, both 'revInfo'
  #       and 'revNum' will just be vectors containing "NA"
  #       'colVals' will be unchanged too
  
}



validateRevisionInfo <- function (revInfo, colVals, model, colName) {
  
  # Given the extracted revision information from the names of model parameters,
  # check for errors
  
  # For precipitation, minimum temperature, and maximum temperature parameters,
  # different stations' roles are specified in their respective columns ('colVals')
  
  # Each station can be "NA" (meaning not used for that parameter), or they 
  # can have an assigned number (like "PRECIP1" or "TMAX4")
  
  # These assignments can also mention the model revision version (like "REV4")
  
  
  # 'revInfo' contains the extracted revision versions (or "NA" if there are none)
  # For each station, it will contain either "NA" or something equivalent to "_REV#"
  
  
  # One important check is whether multiple model revisions are stated in the 
  # same model parameter column
  
  # This is not allowed because each revision of a model has different
  # required stations
  # Later scripts are agnostic to the revision, so stations would be mixed together
  
  
  # Omit all entries in 'revInfo' where 'colVals' is NA
  revInfo <- revInfo[!is.na(colVals)]
  
  # The revision information for all of these rows is NA because they have 
  # no relevance to begin with
  
  # It is important to distinguish this case from another source of NA in 'revInfo'
  # (i.e., stations can have names like "PRECIP1", which contain no revision information
  #  to begin with). 
  # The latter case is only a problem if it is mixed in with stations that *do* have
  # revision information 
  # (As discussed above, having multiple revisions in the same set of values is an issue)
  
  
  # Then, get all unique values in 'revInfo'
  revInfo <- unique(revInfo)
  
  
  # Output an error message if 'revInfo' has a length greater than one
  # (That means that more than one revision type is specified)
  if (length(revInfo) > 1) {
    
    paste0("Station Input File - Invalid ", model, " Value Issue\n\n", 
           "The file contains an invalid value for the field \"", 
           colName, "\" \n\n",
           "Different revisions of the model (identified by \"_REV#\") ",
           "cannot appear within the same column. That is, all strings must ",
           "be for the same model version. Please revise the file.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Note: If every entry in 'revInfo' is NA, 'revInfo' will contain `character(0)`,
  #       which has a length of 0
  
  
  # Return nothing
  return(invisible(NULL))
  
}



validateWebData <- function (climateDF, dataSource, inputPath, stationVec, 
                             siPRISM = TRUE) {
  
  # Check for errors in the downloaded web data
  
  # This function mainly checks for expected column names and "NA" values
  
  
  # Make sure that procedure was successful
  if (!(dataSource %in% c("PRISM", "NOAA", "CIMIS", "RAWS", "CDEC"))) {
    
    paste0("Unexpected Data Source\n\n", 
           "The name \"", dataSource, "\" is not recognized; ",
           "please fix the script\n\n",
           "The function `validateWebData()` expects \"PRISM\", \"NOAA\", ",
           "\"RAWS\", \"CIMIS\", or \"CDEC\" as acceptable values.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # After that, get a vector of the expected column names for this dataset
  colVec <- validateWebData_expectedColumnNames(dataSource, siPRISM = siPRISM)
  
  
  # Confirm that all of these column names appear in 'climateDF'
  if (!all(colVec %in% names(climateDF))) {
    
    # Identify which columns are missing
    missingVals <- which(!(colVec %in% names(climateDF)))
    
    
    paste0("Web Data Output File - Formatting Issue\n\n",
           if_else(length(colVec) > 1,
                   paste0(length(missingVals), " of the ", 
                          length(colVec), " expected columns"),
                   "The expected column "),
           " could not be found in the \"", dataSource, "\" file (",
           vec2QuotedStr(colVec[missingVals]),
           ")\n\n",
           "The formatting of the data may have changed (this would require ",
           "revisions to the script). ",
           "Alternatively, there may be an issue with the downloaded file.\n\n",
           "Please investigate \"", inputPath, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # For ease of investigating 'climateDF' further, apply the column name updates
  # using the element names in 'colVec'
  # Since the revised names are the same in all cases ("STATION_ID", "DATE", etc.),
  # the code is simpler to write
  climateDF <- climateDF |> rename(all_of(colVec))
  
  
  # After that, confirm that every station that appears in 'climateDF' 
  # has a corresponding entry in the input list of stations ('stationVec')
  if (!all(unique(climateDF$STATION_ID) %in% stationVec)) {
    
    # Identify the unexpected stations
    extraStations <- which(!(unique(climateDF$STATION_ID) %in% stationVec))
    
    
    paste0("Web Data Output File - Unrecognized Station(s)\n\n",
           "The \"", dataSource, "\" file has one or more stations ",
           "that do not appear in its corresponding input file (",
           vec2QuotedStr(unique(climateDF$STATION_ID)[extraStations]), 
           ")\n\n", 
           "Please investigate \"", inputPath, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Note: The reverse is not required because some stations may lack data 
  #       for the user-specified date range and be missing from the output
  
  
  # Return nothing
  return(invisible(NULL))
  
}



validateWebData_expectedColumnNames <- function (dataSource, siPRISM = TRUE) {
  
  # Different websites return climate data in different formats
  # As a result, the expected column names will differ in formatting
  
  # To make it easier to address changes to column names in the future, 
  # this function has the "hard-coded" column names for each data source
  
  # Scripts that call the `validateWebData` function will use this function 
  # to get this information
  
  
  # This function returns a named vector
  # The element names are the desired column names
  # The actual elements themselves are the names that appear in the 
  # weather data files
  
  # Note: In all cases, the expected revised column names are "STATION_ID", 
  # "DATE", "PRECIP", "TMIN", and "TMAX" (i.e., these should all appear 
  # as the element names)
  
  
  # 'siPRISM' is just a Boolean variable that tells whether the PRISM data is 
  # given in SI units or US Customary units (this affects the column names)
  
  
  if (dataSource == "PRISM") {
    
    nameVec <- c("STATION_ID" = "Name",
                 "DATE" = "Date",
                 "PRECIP" = if_else(siPRISM, 
                                    "ppt (mm)", "ppt (inches)"),
                 "TMIN" = if_else(siPRISM, 
                                  "tmin (degrees C)", "tmin (degrees F)"),
                 "TMAX" = if_else(siPRISM, 
                                  "tmax (degrees C)", "tmax (degrees F)"))
    
  } else if (dataSource == "NOAA") {
    
    nameVec <- c("STATION_ID" = "STATION",
                 "DATE" = "DATE",
                 "PRECIP" = "PRCP",
                 "TMIN" = "TMIN",
                 "TMAX" = "TMAX")
    
  } else if (dataSource == "RAWS") {
    
    nameVec <- c("STATION_ID" = "STATION_ID",
                 "DATE" = "DATE",
                 "PRECIP" = "PRECIPITATION",
                 "TMIN" = "TMIN",
                 "TMAX" = "TMAX")
    
  } else if (dataSource == "CIMIS") {
    
    nameVec <- c("STATION_ID" = "STATION_ID",
                 "DATE" = "DATE",
                 "PRECIP" = "PRECIP",
                 "TMIN" = "TMIN",
                 "TMAX" = "TMAX")
    
  } else if (dataSource == "CDEC") {
    
    nameVec <- c("STATION_ID" = "STATION_ID",
                 "DATE" = "DATE TIME",
                 "PRECIP" = "VALUE",
                 "TMIN" = "NA_1",
                 "TMAX" = "NA_2")
    
  } else {
    
    # An error message will appear for any unrecognized input
    paste0("Misuse of `validateWebData_expectedColumnNames()`\n\n", 
           "The input \"", dataSource, "\" is not recognized; ",
           "please fix the script\n\n",
           "The function `validateWebData_expectedColumnNames()` requires a data ",
           "source's name as input (either \"PRISM\", \"NOAA\", ",
           "\"RAWS\", \"CIMIS\", or \"CDEC\")\n\n") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Check that the developer coded this vector correctly
  # (All vectors should have the same length and the same replacement names)
  if (length(nameVec) != 5 ||
      !all(c("STATION_ID", "DATE", "PRECIP", "TMIN", "TMAX") %in% 
           names(nameVec))) {
    
    paste0("Issue in `validateWebData_expectedColumnNames()`\n\n", 
           "The name vector for ", dataSource, " may contain an issue\n\n",
           "Regardless of source, 5 specific columns are expected (",
           vec2QuotedStr(c("STATION_ID", "DATE", "PRECIP", "TMIN", "TMAX")),
           ")\n\n",
           "The name vector should contain the corresponding raw data names ",
           "(and link them to one of these columns)") |>
      errWrap() |>
      stop()
    
  }
  
  
  # For CDEC, now that the final validation check has passed, 
  # remove the two dummy temperature columns from 'nameVec'
  if (dataSource == "CDEC") {
    
    nameVec <- nameVec[names(nameVec) %notin% c("TMIN", "TMAX")]
      
  }
  
  
  # If there are no issues, return 'nameVec'
  return(nameVec)
  
}



validateInputDAT <- function (datFile, sourcePath, model, modelCols,
                              startDate, endDate, datType) {
  
  # Verify the formatting of a DAT file for PRMS, SRP, or similar models
  # This function will be applied to the long-running meteorological
  # DAT file, the SPI DAT file, and the final DAT file
  
  # DAT files run through this function gain a "DATE" column
  
  # 'model' and 'modelCols' are specific to either PRMS or SRP
  
  # 'datType' will be used if certain checks are specific to 
  # the main DAT file, the SPI DAT file, or the final DAT file
  
  
  if (!(model %in% c("PRMS", "SRP", "SRPHM", "RRIHM"))) {
    
    paste0("Script Error - Unknown Value for 'model'\n\n",
           "The input variable 'model' must be one of these ",
           "values (", vec2QuotedStr(c("PRMS", "SRP", "SRPHM", "RRIHM")), 
           "). \"", model, "\" is not a recognized value. ",
           "Please revise the script.") |>
      errWrap() |>
      stop()
    
  }
  
  
  if (!(datType %in% c("Main", "SPI", "Final"))) {
    
    paste0("Script Error - Unknown Value for 'datType'\n\n",
           "The input variable 'datType' must be one of three ",
           "values (", 
           vec2QuotedStr(c("Main", "SPI", "Final")), "). \"",
           datType, "\" is not a recognized value. Please revise ",
           "the script.") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Define a list that defines the final portion of the error messages
  # based on the value of 'datType'
  if (datType == "Main") {
    
    finalMessage <- paste0("(This error occurred for '", 
                           sourcePath, "')")
    
  } else if (datType == "SPI") {
    
    finalMessage <- paste0("Please investigate the SPI prediction procedure.")
    
  } else {
    
    finalMessage <- paste0("Please investigate the component DAT files.")
    
  }
  
  
  # First, check that the date- and time-related fields are present
  datetimeCols <- c("YEAR", "MONTH", "DAY", "HOUR", "MINUTE", "SECOND")
  
  
  if (!all(datetimeCols %in% names(datFile))) {
    
    # Identify the missing columns
    missingCols <- which(!(datetimeCols %in% names(datFile)))
    
    
    paste0("DAT File - Column Issue\n\n",
           "The ", datType, " input file for ", model, " does not have ",
           "all of the required datetime columns (",
           vec2QuotedStr(datetimeCols[missingCols]), ").\n\n",
           "The DAT file must contain headers that match the names in ",
           "the meteorological CSV (\"", model, "_Meteorological_",  
           startDate, "_", endDate, ".csv\"). Please correct this file ",
           "and try again.\n\n", 
           finalMessage) |>
      errWrap() |>
      str_replace("(does not)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # After that, perform a similar check for the model-specific columns
  if (!all(modelCols %in% names(datFile))) {
    
    # Identify the missing columns
    missingCols <- which(!(modelCols %in% names(datFile)))
    
    
    paste0("DAT File - Column Issue\n\n",
           "The ", datType, " input file for ", model, " does not have ",
           "all of the required ", model, " columns (",
           vec2QuotedStr(modelCols[missingCols]), ").\n\n",
           "The number of precipitation and temperature columns (and their ",
           "names) must match exactly with the meteorological CSV ",
           "(\"", model, "_Meteorological_", startDate, "_", endDate, 
           ".csv\"). Please correct this file and try again.\n\n", 
           finalMessage) |>
      errWrap() |>
      str_replace("(does not)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Make sure all fields are numeric next ("DATE" is an allowable exception)
  if (!all(map_lgl(datFile[names(datFile) != "DATE"], is.numeric))) {
    
    # Identify the non-numeric columns
    nonNumCols <- which(!map_lgl(datFile, is.numeric))
    
    
    # Exclude the "DATE" column from this list, if it's present in 'datFile'
    if ("DATE" %in% names(datFile)) {
      
      nonNumCols <- nonNumCols |>
        base::setdiff(which(names(datFile) == "DATE"))
      
    }
    
    
    paste0("DAT File - Column Type Issue\n\n",
           "Every column in the ", datType, " input file for ", model, 
           " is expected to be numeric. However, ", length(nonNumCols),
           " column", if_else(length(nonNumCols) > 1, "s have", " has"), 
           " a different type (",
           vec2QuotedStr(names(datFile)[nonNumCols]), ").\n\n",
           "Please correct this file and try again.\n\n", 
           finalMessage) |>
      errWrap() |>
      str_replace("(does not)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # For the next checks, give 'datFile' a "DATE" column
  datFile <- datFile |>
    mutate(DATE = paste0(YEAR, "-", MONTH, "-", DAY) |> 
             as.Date(format = "%Y-%m-%d"))
  
  
  # Next, get the start and end dates of the DAT file
  datRange <- datFile |>
    pull(DATE) |>
    range()
  
  
  # Make sure there are no missing dates in 'datFile'
  expectedDates <- seq(from = datRange[1],
                       to = datRange[2],
                       by = "days")
  
  
  # Check for missing dates
  if (!all(expectedDates %in% datFile$DATE)) {
    
    # Identify the missing dates
    missingDates <- which(!(expectedDates %in% datFile$DATE))
    
    
    paste0("DAT File - Date Issue\n\n",
           "The ", datType, " input file for ", model, " is missing data for ", 
           length(missingDates), " day",
           if_else(length(missingDates) > 1, "s", ""), " (", 
           vec2QuotedStr(expectedDates[missingDates]), "). Please correct ",
           "this file and try again.\n\n", 
           finalMessage) |>
      errWrap() |>
      str_replace("(does not)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Similarly, check for mismatches between 'datFile' and 'expectedDates'
  # (Because of the previous check, this error will likely occur if a date is 
  #  duplicated in the DAT file)
  if (nrow(datFile) != length(expectedDates)) {
    
    # If the cause is a duplicate error, identify the duplicated dates
    dupDates <- table(datFile$DATE)
    
    dupDates <- dupDates[dupDates > 1]
    
    
    if (length(dupDates) > 0) {
      
      paste0("DAT File - Date Issue\n\n",
             "The ", datType, " input file for ", model, 
             " has multiple rows for the same date",
             if_else(length(dupDates) > 1, "s", ""), " (",
             vec2QuotedStr(names(dupDates)), ").\n\n", 
             "Please correct this issue. Every date should have exactly ",
             "one row in the DAT file.\n\n", 
             finalMessage) |>
        errWrap() |>
        str_replace("(does not)", col_red("\\1")) |>
        stop()
      
      # If this error occurred because of some other unknown issue,  
      # use this error message instead
    } else {
      
      paste0("DAT File - Data Issue\n\n",
             "The ", datType, " input file for ", model, " has an ",
             "unknown data issue. The number of rows in the dataset does ",
             "not match the number of days between the start and end ",
             "dates in that file. Please investigate.\n\n", 
             finalMessage) |>
        errWrap() |>
        str_replace("(unknown)", col_red("\\1")) |>
        stop()
      
    }
    
  }
  
  
  # If there are missing entries in the DAT file, alert the user
  if (anyNA(datFile)) {
    
    # Output the locations of missing values
    cat("\n\n\"NA\" Entries:\n")
    print(which(is.na(datFile), arr.ind = TRUE))
    
    paste0("DAT File - Missing Data Issue\n\n",
           if_else(sum(is.na(datFile)) > 1, 
                   "Missing values were ",
                   "A missing value was "), 
           " detected in the ", datType, " DAT file (see the above message ",
           "for locations). Please correct the file.\n\n", 
           finalMessage) |>
      errWrap() |>
      stop()
    
  }
  
  
  # For the next check, look for a logistical issue for the primary DAT file
  # (The one with long-running meteorological data)
  # 'startDate' can overlap with 'datFile', but if not, there should be no gaps
  # 'startDate' for the meteorological dataset should be, at most, on the next day
  # after the end of the dates in 'primaryDAT'
  if (datType == "Main" && startDate > max(datFile$DATE) + 1) {
    
    paste0("Main DAT File and 'startDate' - Data Gap Issue\n\n",
           "Because the meteorological dataset starts at ", startDate,
           ", there will be a data gap issue with this DAT file. Its ",
           "latest date is ", max(datFile$DATE), ", which means ",
           "that not all dates will have data when running ", model, 
           " with these files. Please adjust either the DAT file or ",
           "'startDate' in the control script.\n\n",
           finalMessage) |>
      errWrap() |>
      stop()
    
  }
  
  
  # The final checks are specific to the SPI DAT file 
  if (datType == "SPI") {
    
    # Get the bounds of the water year being modeled
    wyBounds <- getModeledWY(endDate)
    
    
    # The predicted values in 'datFile' must extend to the end of the water year
    if (max(datFile$DATE) < wyBounds[2]) {
      
      paste0("Incomplete SPI DAT File - End of Water Year\n\n",
             "The DAT file that contains predictions for the current water ",
             "year is missing data. It does not extend to the end of the ",
             "water year (\"", wyBounds[2], "\"). Please adjust ",
             "this file.\n\n",
             finalMessage) |>
        errWrap() |>
        stop()
      
      # Similarly, if 'endDate' is an earlier date than the start of 'datFile', 
      # there should be no gap between then
    } else if (endDate + 1 < min(datFile$DATE)) {
      
      paste0("SPI DAT File and 'endDate' - Data Gap Issue\n\n",
             "Because the meteorological dataset ends at ", endDate,
             ", there will be a data gap issue with this DAT file. Its ",
             "earliest date is ", min(datFile$DATE), ", which means ",
             "that not all dates will have data when running ", model,
             " with these files. Please adjust either the DAT file or ",
             "'endDate' in the control script.\n\n",
             finalMessage) |>
        errWrap() |>
        stop()
      
    }
    
  }
  
  
  # If there are no issues, return 'datFile'
  # (It now has a "DATE" column)
  return(datFile |> arrange(DATE))
  
}



validate_rrihm_dat <- function (datDF, datPath, datName = "Mark West") {
  
  # Validate a DAT file for RRIHM
  
  # Mark West, Lake Sonoma, Lake Mendocino, and similar have a unique structure 
  # for their DAT files
  
  # The original file should contain three columns 
  # (And `read_dat` can add a "DATE" column)
  
  
  # Return 'datDF' with column name edits (and potentially a new "DATE" column)
  
  
  # These are the columns that should have been imported from 'datDF'
  # ("X1", "X2", and "X3" are the expected names)
  # (The other strings are what they would be renamed to)
  expectedCols <- c("Time" = "X1", "Flow" = "X2", "Date" = "X3")
  
  
  # Check if any columns are missing
  if (!all(expectedCols %in% names(datDF))) {
    
    paste0("DAT File - Column Issue\n\n",
           "The ", datName, " DAT file for RRIHM does not have all ", 
           length(expectedCols), " of the required columns (missing ",
           vec2QuotedStr(expectedCols[!(expectedCols %in% names(datDF))]), 
           "). Please investigate this file.\n\n", 
           "(This error occurred for \"", datPath, "\")") |>
      stop_script()
    
  }
  
  
  # Make sure no "NA" values are present in 'datDF'
  if (anyNA(datDF)) {
    
    # Output the indices of the rows and columns where "NA" values were detected
    cat("\n\n")
    cat("Missing Value Indices:\n")
    print(which(is.na(datDF), arr.ind = TRUE))
    cat("\n\n")
    
    
    paste0("DAT File - Missing Data Issue\n\n",
           "The ", datName, " DAT file for RRIHM has one or more entries with ",
           "\"NA\" values. Please check the entries noted above and investigate ",
           "the file.\n\n", 
           "(This error occurred for \"", datPath, "\")") |>
      stop_script()
    
  }
  
  
  # Next, update the column names in 'datDF'
  # (These renames are meant to match the naming conventions in GAG files)
  datDF <- datDF |>
    rename(all_of(expectedCols))
  
  
  # Check the "Time", "Flow", and "Date" columns for proper formatting
  
  
  # The "Time" column should contain integers that increment from 0 onwards
  # The final number should be one less than the total number of rows in 'datDF'
  # (e.g., if 'datDF' contains 100 rows, the "Time" column should go from 0 to 99)
  if (!all(0:(nrow(datDF) - 1) == datDF[["Time"]]) ||
      !is.numeric(datDF[["Time"]])) {
    
    paste0("DAT File - Time Increment Issue\n\n",
           "The first column in the ", datName, " DAT file should contain integers ",
           "that start from 0 and end at ", nrow(datDF) - 1, ". Its type should ",
           "be numeric too. However, this was not the case. Please investigate ",
           "the file.\n\n", 
           "(This error occurred for \"", datPath, "\")") |>
      stop_script()
    
  }
  
  
  # The "Flow" column should contain non-negative numbers
  if (!is.numeric(datDF[["Flow"]]) || any(datDF[["Flow"]] < 0)) {
    
    paste0("DAT File - Flow Column Issue\n\n",
           "The second column in the ", datName, " DAT file should contain ",
           "non-negative flow volumes (in m^3/s). However, this was not the ",
           "case. Please investigate.\n\n", 
           "(This error occurred for \"", datPath, "\")") |>
      stop_script()
    
  }
  
  
  # The "DATE" column should go from 1990-01-01 to 2099-12-31
  if (min(datDF[["DATE"]]) != "1990-01-01" ||
      max(datDF[["DATE"]]) != "2099-12-31") {
    
    paste0("DAT File - Date Column Issue\n\n",
           "The dates in the ", datName, " DAT file should extend from January 1, ",
           "1990 to December 31, 2099 (1990-01-01 to 2099-12-31). However, that ",
           "was not the case. Please investigate.\n\n", 
           "(This error occurred for \"", datPath, "\")") |>
      stop_script()
    
  }
  
  
  
  # If there are no issues, return 'datDF'
  # (It now has updated column names)
  return(datDF)
  
}



validateHistoricPrecipFile <- function (precipDF, sourcePath, wyStart) {
  
  # For both PRMS and SRP DAT files, calculations are performed 
  # based on average precipitation data from PRISM
  
  # These daily precipitation values are averaged from grid cells located 
  # entirely within the watershed boundary 
  # (they correspond to the model domains of PRMS and SRP)
  
  # This function verifies that continuous precipitation data is present 
  # from "1981-01-01" (PRISM daily data start date) to within two water years 
  # of the modeled water year
  # (e.g., For WY2026, there should be data through at least WY2024)
  
  
  # First, confirm that both expected columns are present
  expectedCols <- c("Date" = "Date", "numeric" = "ppt (mm)")
  
  # (This is a named vector where the actual character elements are 
  #  the expected column names and the name assignments are the expected class 
  #  types of the columns)
  
  
  if (!all(expectedCols %in% names(precipDF))) {
    
    # Identify the missing column(s)
    missingFields <- which(!(expectedCols %in% names(precipDF)))
    
    
    paste0("Historic Precipitation File - Missing Column Issue\n\n", 
           "For this script to work, the historic precipitation CSV must ",
           "contain ", length(expectedCols), " key column",
           if_else(length(expectedCols) > 1, "s", ""), " (",
           vec2QuotedStr(expectedCols), "). However, the file is missing ",
           if_else(length(missingFields) > 1, "fields", "a field"), ":\n\n",
           paste0("(*) ", expectedCols[missingFields], collapse = "\n\n"), 
           "\n\n",
           "Please revise this file accordingly.\n\n",
           "(This error occurred for '", sourcePath,
           "')") |>
      errWrap() |>
      stop()
    
  }
  
  
  # There should be no empty entries in 'precipDF' either
  if (anyNA(precipDF)) {
    
    paste0("Historic Precipitation File - Missing Value Issue\n\n", 
           "One or more missing elements were noted in the historic ",
           "precipitation CSV file. All data columns should have a value. ",
           "Please revise this file accordingly.\n\n",
           "(This error occurred for '", sourcePath,
           "')") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Confirm the typing of the columns in 'precipDF'
  validate_parameter(precipDF, class = "data.frame",
                     col.names = expectedCols, col.types = names(expectedCols),
                     datetime.is.date = FALSE)
  
  
  # After that, check for missing dates in 'precipDF'
  dateSeq <- seq(from = prism_start(), 
                 to = max(precipDF$Date), 
                 by = "days")
  
  
  # Every date in 'dateSeq' should appear in 'precipDF' 
  # If that is the case, 'missingDates' will be empty
  missingDates <- dateSeq[!(dateSeq %in% precipDF$Date)]
  
  
  if (length(missingDates) > 0) {
    
    paste0("Historic Precipitation File - Missing Data Issue\n\n", 
           "The historic precipitation CSV is expected to contain ",
           "daily precipitation data from ", dateSeq[1], " to ", 
           wyStart - 1, ". However, ", length(missingDates), " ",
           "date", if_else(length(missingDates) > 1, "s are", " is"), " ",
           "missing. Please revise this file accordingly.\n\n",
           "(This error occurred for '", sourcePath,
           "')") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Check for duplicated dates next
  if (nrow(precipDF) != length(unique(precipDF[[expectedCols[1]]]))) {
    
    paste0("Historic Precipitation File - Duplicate Date Issue\n\n", 
           "The historic precipitation CSV file is expected to contain ",
           "one precipitation value per day (an average daily value for ",
           "the entire watershed domain). However, one or more dates in ",
           "this file are duplicated. Please revise this file.\n\n",
           "(This error occurred for '", sourcePath,
           "')") |>
      errWrap() |>
      stop()
    
  }
  
  
  # 'precipDF' should extend at least until within two water years 
  # of the modeled water year
  if (!any(c(paste0(year(wyStart), "-09-30"), 
             paste0(year(wyStart) - 1, "-09-30")) %in% precipDF$Date)) {
    
    # Example
    # For WY2026, 'wyStart' is "2025-10-01"
    # The precipitation CSV should have data through "2025-09-30" or "2024-09-30"
    # These correspond to the ends of WY2025 and WY2024, respectively
    
    
    paste0("Historic Precipitation File - Insufficient Data Issue\n\n", 
           "Because WY", year(wyStart) + 1, " is being modeled, the historic ",
           "precipitation CSV file should extend until at least the end of WY",
           year(wyStart) - 1, " or WY", year(wyStart), ". However, the file ",
           "only extends until ", max(precipDF$Date), ". Please revise this ",
           "file.\n\n",
           "(This error occurred for '", sourcePath, "')") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Finally, ensure that the precipitation data is numeric
  if (!is.numeric(precipDF[[expectedCols[2]]])) {
    
    paste0("Historic Precipitation File - Non-Numeric Data Issue\n\n",
           "The precipitation column of this CSV file (\"", expectedCols[2],
           "\") is not being parsed as a numeric column. Since types ",
           "are assigned automatically, this indicates that the column ",
           "either contains non-number-related characters or is completely ",
           "empty.\n\n",
           "Please adjust this file and ensure that this column contains only ",
           "numeric values.\n\n",
           "(This error occurred for '", 
           sourcePath, "')") |>
      errWrap() |>
      str_replace("(not)", col_red("\\1")) |>
      stop()
    
  }
  
  
  # Return nothing if there are no issues
  return(invisible(NULL))
  
}



checkForPreviousOutput <- function (filePath) {
  
  # Check for a file that was generated at a prior step in the workflow
  
  # 'filePath' can be a single string or a vector of paths
  
  
  if (!all(file.exists(filePath))) {
    
    # Identify which files in 'filePath' are missing
    missingFiles <- which(!file.exists(filePath))
    
    
    # Use that in an error message
    paste0("File", if_else(length(missingFiles) > 1, "s", ""), " ",
           "From Previous Script Not Found\n\n",
           "The file", if_else(length(missingFiles) > 1, "s", ""), " ",
           vec2QuotedStr(filePath[missingFiles]), " should have been ",
           "generated by ", if_else(length(missingFiles) > 1, "", "a"), " ",
           "preceding script", if_else(length(missingFiles) > 1, "s", ""), " ",
           "in this process. However, ",
           if_else(length(missingFiles) > 1, "they were ", "it was "),
           "not found. Please run the previous scripts to completion before ",
           "running this one.\n\n") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Return the normalized filepath if there are no issues
  return(filePath |> normalizePath(mustWork = TRUE))
  
}



validateSourceModelDirectory <- function (sourceDir, sourceField, model) {
  
  # Ensure that the user-provided directory containing model files is valid
  # For the PRMS and SRP models, certain files and folders are expected
  
  # If there are no errors, this function will return the normalized path to  
  # the model directory at the end
  
  
  # Given 'model', get lists of required folders and files
  # (and turn them into named vectors)
  reqFolders <- list_model_folders(model) |>
    unlist()
  
  reqFiles <- list_model_components(model) |>
    unlist()
  
  
  # After that, check if the directory is a SharePoint fragment
  # If it exists on SharePoint, convert 'sourceDir' into a SharePoint path
  sourceDir <- sourceDir |> 
    sharepointPathCheck(isFolder = TRUE)
  
  
  # If the directory cannot be found, notify the user
  if (!dir.exists(sourceDir)) {
    
    paste0("Cannot Find the Specified ", model, " Directory\n\n",
           "In the RR Workflow Control File, the location of the ", model, 
           " model files was specified in \"", sourceField, "\". ",
           "However, \"", sourceDir, "\" does not appear to exist.\n\n",
           "Please correct the value specified for \"", sourceField,
           "\" in the control spreadsheet.") |>
      errWrap() |> 
      stop()
    
  }
  
  
  # Next, check that the folders specified in 'reqFolders' are present
  folderExists <- paste0(sourceDir, "/", reqFolders) |>
    normalizePath(mustWork = FALSE) |>
    dir.exists()
  
  
  if (!all(folderExists)) {
    
    paste0("Missing Components in the ", model, " Model Folder\n\n",
           "In the RR Workflow Control File, the location of the ", model, 
           " model files was set to be \"", sourceDir, "\"\n\n", 
           "However, this directory does not contain of all the required ",
           "folders that a proper installation of ", model, " would have ", 
           "(", vec2QuotedStr(reqFolders[!folderExists]), "). Please obtain ",
           "a proper installation of ", model, " and/or correct the value ",
           "given in the control spreadsheet for \"", sourceField, "\".") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Repeat a similar check for files rather than folders this time
  # Every file in 'reqFiles' should appear in the model folder
  fileExists <- paste0(sourceDir, "/", reqFiles) |>
    normalizePath(mustWork = FALSE) |>
    file.exists()
  
  
  if (!all(fileExists)) {
    
    paste0("Missing Components in the ", model, " Model Folder\n\n",
           "In the RR Workflow Control File, the location of the ", model, 
           " model files was set to be \"", sourceDir, "\"\n\n", 
           "However, this directory does not contain of all the required ",
           "files that a proper installation of ", model, " would have ", 
           "(", vec2QuotedStr(reqFiles[!fileExists]), "). Please obtain ",
           "a proper installation of ", model, " and/or correct the value ",
           "given in the control spreadsheet for \"", sourceField, "\".") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Return 'sourceDir' if there are no issues
  # (If 'sourceDir' points to a SharePoint location, it has been updated 
  #  in this function to reflect that)
  return(sourceDir |> normalizePath())
  
}



validateHydroFolder <- function (startDate, endDate) {
  
  # Verify that previous scripts were run successfully and that a hydrology 
  # folder was created to store metadata and model files
  
  # This function can also return the directory path
  
  
  return(get_archive_path(startDate, endDate, "W2_Russian_River/Output", 
                          nameStr = "Archive_Location_"))
  
}



get_model_dir_name <- function (model) {
  
  # Before running a model, its files will be copied from a source location 
  # to the workflow's "Output" folder
  
  # This function returns the planned name of its main folder 
  # (i.e., the name that comes after "Output" in the path)
  
  
  if (model == "PRMS") {
    
    return("RR_PRMS")
    
  } else if (model == "SRP") {
    
    return("SRPHM_update_ag")
    
  } else if (model == "RRIHM") {
    
    return("RRIHM")
    
  } else if (model == "SRPHM") {
    
    return("SRPHM")
    
  } else {
    
    stop_script(paste0("Unknown model \"", model, "\". Please revise the script!"))
    
  }
  
}



list_model_folders <- function (model) {
  
  # Given the name of a model,
  # return a vector containing key model folders
  
  
  if (model == "PRMS") {
    
    return(list("bin", "PRMS", "windows", 
                "PRMS/input/climate_scenarios"))
    
  } else if (model == "SRP") {
    
    return(list("basin", "External Files", 
                "input", "nsub", "output"))
    
  } else if (model == "RRIHM") {
    
    return(list("modflow", "prms", "windows",
                "modflow/input", "prms/input",
                "modflow/output", "prms/output"))
    
  } else if (model == "SRPHM") {
    
    return(list("external_files", "bin", "output"))
    
  } else {
    
    paste0("Unknown model \"", model, "\". Please revise the script!") |>
      stop_script()
    
  }
  
}



list_model_components <- function (model) {
  
  # Given the name of a model, 
  # generate a list containing paths to key model files
  
  # These paths are all relative to the root model directory
  
  
  # Most models will contain these four key components:
  #   (*) Control File
  #   (*) Parameter File (for precipitation, temperature, etc)
  #   (*) Batch File
  #   (*) Exe File
  
  # Some models may  have other key files too (e.g., Nam File for RRIHM and SRPHM)
  
  modelList <- list(CONTROL = NULL,
                    PARAM = NULL,
                    BATCH = NULL,
                    EXE = NULL,
                    NAM = NULL,
                    DAT_LOC = NULL,
                    OUT_LOC = NULL,
                    OUT_LOC_2 = NULL)
  
  
  # Based on the value of 'model', return a different set of relative file paths
  if (model == "PRMS") {
    
    modelList$CONTROL <- "windows/prms_rr.control"
    modelList$PARAM <- "PRMS/input/wetRECALIB_spring.param"
    modelList$BATCH <- "windows/run.bat"
    modelList$EXE <- "bin/gsflow.exe"
    modelList$DAT_LOC <- "prms/input/climate_scenarios"
    modelList$OUT_LOC <- "prms/output"
    
  } else if (model == "SRP") {
    
    modelList$CONTROL <- "SRPHM_update.control"
    modelList$PARAM <- "prms_v3_param.params"
    modelList$BATCH <- "Run_updated_Model.bat"
    modelList$EXE <- "gsflow_ag.exe"
    modelList$DAT_LOC <- ""
    modelList$OUT_LOC <- ""
    
  } else if (model == "RRIHM") {
    
    modelList$CONTROL <- "windows/gsflow_rr.control"
    modelList$PARAM <- "prms/input/prms_rr.param"
    modelList$BATCH <- "windows/run.bat"
    modelList$EXE <- "windows/bin/gsflow.exe"
    modelList$NAM <- "windows/rr_tr.nam"
    modelList$DAT_LOC <- "prms/input"
    modelList$OUT_LOC <- "prms/output"
    modelList$OUT_LOC_2 <- "modflow/output"
    
  } else if (model == "SRPHM") {
    
    modelList$CONTROL <- "SRPHM_spinup.control"
    modelList$PARAM <- "external_files/srphm.params"
    modelList$BATCH <- "run_SRPHM_spinup.bat"
    modelList$EXE <- "bin/gsflow.exe"
    modelList$NAM <- "SRPHM_spinup.nam"
    modelList$DAT_LOC <- "external_files"
    modelList$OUT_LOC <- "output"
    modelList$OUT_LOC_2 <- ""
    
  } else {
    
    stop_script(paste0("Unknown model \"", model, "\". Please revise the script!"))
    
  }
  
  
  # If there are NULL entries in 'modelList', remove them
  if (any_null(modelList)) {
    
    modelList <- modelList[!sapply(modelList, is.null)]
    
  }
  
  
  # Return 'modelList'
  return(modelList)
  
}



list_model_outputs <- function (model, modelPath, includeScriptGeneratedOutput = FALSE) {
  
  # This function returns a vector of expected output files for a model
  
  # If 'includeScriptGeneratedOutput' is TRUE, for certain models,
  # a script-generated output file is included in the output vector too
  
  
  # Based on the value of 'model', return a different set of file paths
  if (model == "PRMS") {
    
    # Several files were written to the "output" folder by PRMS
    outFiles <- c("gsflow.csv", 
                  "rr_budget.out2",
                  "RR_PRMS_Output_sub_cfs.csv",
                  "RR_PRMS_Output_sub_inq.csv") |>
      paste0(list_model_components(model)[["OUT_LOC"]], "/", ... = _)
    
    
    # If 'includeScriptGeneratedOutput' is TRUE, include the console output 
    # text file generated by a script in this workflow
    if (includeScriptGeneratedOutput) {
      
      outFiles <- c(outFiles, 
                    paste0(list_model_components(model)[["OUT_LOC"]], 
                           "/", model, "_Console_Output.txt"))
      
    }
    
  } else if (model == "SRP") {
    
    # Most key output files are in the root directory
    # Two are in the "basin" folder
    outFiles <- c("gsflow.log",
                  paste0("SRP_inflow_", 1:6, ".gag"),
                  "SRP_inflow_11465500.gag",
                  "SRP_inflow_11465660.gag",
                  "SRP_inflow_11465680.gag",
                  "SRP_inflow_11465690.gag",
                  "SRP_inflow_11465700.gag",
                  "SRP_inflow_11465750.gag",
                  "SRP_inflow_11466170.gag",
                  "SRP_inflow_11466200.gag",
                  "SRP_inflow_11466320.gag",
                  "SRP_inflow_11466800.gag",
                  "model_output_summary.txt",
                  "basin/basin_.csv",
                  "basin/basin__monthly.csv") |>
      paste0(list_model_components(model)[["OUT_LOC"]], "/", ... = _)
    
  } else if (model == "RRIHM") {
    
    # RRIHM has two different output folders
    # (under "modflow" and "prms")
    
    
    outFiles <- c("gsflow.csv",
                  "rr_budget.out2",
                  "RR_gsflow.out",
                  "RR_RRIHM_Output_sub_cfs.csv",
                  "RR_RRIHM_Output_sub_inq.csv") |>
      paste0(list_model_components(model)[["OUT_LOC"]], "/", ... = _)
    
    
    outFiles <- c(outFiles,
                  c(paste0("subbasin_", 1:22, ".go"),
                    "sonoma_lake_bdg.lak.out",
                    "mendo_lake_bdg.lak.out",
                    "lake_1_outflow_seg_446.out",
                    "lake_1_outflow_seg_447.out",
                    "lake_2_outflow_seg_448.out",
                    "lake_2_outflow_seg_449.out",
                    paste0("lake_", c(3:7, 9:10), "_inflow.out"),
                    "mendo_inflow_seg64_rch3.out",
                    "mendo_inflow_seg70_rch9.out")  |>
                    paste0(list_model_components(model)[["OUT_LOC_2"]], "/", ... = _))
    
    
    # If 'includeScriptGeneratedOutput' is TRUE, include the console output 
    # text file generated by a script in this workflow
    if (includeScriptGeneratedOutput) {
      
      outFiles <- c(outFiles, 
                    paste0(list_model_components(model)[["OUT_LOC"]], 
                           "/", model, "_Console_Output.txt"))
      
    }
    
  } else if (model == "SRPHM") {
    
    # Most important files generated by SRPHM are stored in the "output" folder
    outFiles <- c(paste0("SRP_inflow_", 1:7, ".gag"),
                  "SRP_inflow_11465500.gag", "SRP_inflow_11465660.gag",
                  "SRP_inflow_11465680.gag", "SRP_inflow_11465690.gag",
                  "SRP_inflow_11465700.gag", "SRP_inflow_11465750.gag",
                  "SRP_inflow_11465800.gag", "SRP_inflow_11466065.gag",
                  "SRP_inflow_11466170.gag", "SRP_inflow_11466200.gag",
                  "SRP_inflow_11466320.gag", "SRP_inflow_11466800.gag", 
                  "srphm_dpl_allUz.out", "srphm_dpl_gsflow.csv",
                  "srphm_dpl_gsflow.out", "srphm_dpl_ISTCB1.cb1",
                  "srphm_dpl_IUZFCB1.cb1", "srphm_dpl_IUZFCB2.cb2",
                  "srphm_dpl_model_output_summary.txt", 
                  "srphm_dpl_nsub_hru_rain.csv", 
                  "srphm_dpl_nsub_hru_rain_monthly.csv", 
                  "srphm_dpl_nsub_sub_cfs.csv", "srphm_dpl_nsub_sub_cfs_monthly.csv",
                  "srphm_dpl_nsub_sub_inq.csv", "srphm_dpl_nsub_sub_inq_monthly.csv", 
                  "srphm_dpl_statvar_prms.dat", "srphm_spinup.lst",
                  "SRPHM_strm_dpl.bud", "SRPHM_strm_dpl.hds",
                  "stream_budget.dat",
                  "well_dpl.dat", "wellall_dpl.dat", "wellet_dpl.dat",
                  "welletall_dpl.dat", "wellirlist_dpl.dat") |>
      paste0(list_model_components(model)[["OUT_LOC"]], "/", ... = _)
    
    
    # "gsflow.log" is an important file too, but it is in the root directory
    outFiles <- c(outFiles, 
                  c("gsflow.log") |>
                    paste0(list_model_components(model)[["OUT_LOC_2"]], "/", ... = _))
    
  } else {
    
    stop_script(paste0("Unknown model \"", model, "\". Please revise the script!"))
    
  }
  
  
  # Adjust the relative file paths in 'pathVec' to incorporate 'modelPath'
  outFiles <- paste0(modelPath, "/", outFiles) |>
    normalizePath(mustWork = FALSE)
  
  
  # Return 'outFiles'
  return(outFiles)
  
}



validate_model_copy <- function (model) {
  
  # In a prior script, model files were copied to the "Output" folder
  # Verify that it exists
  
  # This function also returns the path to the model folder
  
  
  # Get the expected path to the model folder
  modelPath <- paste0("W2_Russian_River/Output/", get_model_dir_name(model)) |>
    normalizePath(mustWork = FALSE)
  
  
  # Make sure that that folder exists 
  if (!dir.exists(modelPath)) {
    
    paste0(model, " Folder Not Found\n\n",
           "A copy of the ", model, " model files should have been added ",
           "to the \"Output\" folder in an earlier script. ",
           "However, it was not found. ",
           "Please run the previous scripts before running this one.\n\n",
           "The expected directory was \"", modelPath, "\"") |>
      errWrap() |>
      stop()
    
  }
  
  
  # Also, confirm that the key model files still exist
  
  
  # First, get a list of these files
  fileList <- list_model_components(model)
  
  
  # Iterate through 'fileList'
  for (i in 1:length(fileList)) {
    
    # Construct a temporary path to this iteration's file
    filePath <- paste0(modelPath, "/", fileList[[i]]) |>
      normalizePath(mustWork = FALSE)
    
    
    # Confirm that the file exists
    if (!file.exists(filePath)) {
      
      # Output an error message otherwise
      paste0("Missing ", model, " ", names(fileList)[i], " File\n\n",
             "When the ", model, " folder was copied into the \"Output\" ", 
             "folder, a key file was present in the folder. ",
             "However, it cannot be found now. Please investigate.\n\n",
             "(This error occurred for \"", filePath, "\")") |>
        errWrap() |>
        stop()
      
    }

  }
 
  
  # If there are no issues, return 'modelPath'
  return(modelPath)
  
}



check_for_model_outputs <- function (model, modelPath, modelOutput = NULL,
                                     includeScriptGeneratedOutput = FALSE) {
  
  # Confirm that a model ran successfully
  # If it did, there should be several key output files
  
  # In addition, if present, 'modelOutput' should not contain any error messages
  
  
  # First assume that no issues occurred
  runFailed <- FALSE
  errMessage <- ""
  
  
  # Start by checking for the output files
  
  
  # Get all generated by the model
  outFiles <- list_model_outputs(model, modelPath, includeScriptGeneratedOutput)
  
  
  # Check if any files are missing
  missingFiles <- which(!file.exists(outFiles |>
                                       normalizePath(mustWork = FALSE)))
  
  
  if (length(missingFiles) > 0) {
    
    runFailed <- TRUE
    
    errMessage <- paste0("Missing ", model, " Output File", 
                         if_else(length(missingFiles) > 1, "s", ""), "\n\n",
                         "The ", model, " model run did not generate all of the expected ",
                         "files (missing ", vec2QuotedStr(outFiles[missingFiles]),
                         "). Please investigate ",
                         if_else(!is.null(modelOutput),
                                 "the model's output messages (included above and in a file)",
                                 "this issue"),
                         ".\n\n", 
                         "(This error occurred for \"", modelPath, "\")")
    
  }
  
  
  # Check for error messages in 'modelOutput' (if that parameter has been specified)
  if (!runFailed && !is.null(modelOutput) && 
      any(grepl("Due to error.+simulation halted", modelOutput))) {
    
    runFailed <- TRUE
    
    errMessage <- paste0("Model Run Failed\n\n", 
                         "The model encountered an issue while running. Please ",
                         "investigate the messages shown above. These messages ",
                         "have also been output into a file for review.\n\n", 
                         "(This error occurred for \"", modelPath, "\")")
    
  }
  
  
  # If the model run failed, output an error message
  if (runFailed) {
    
    # Include the model run outputs in the console if 'modelOutput' is not NULL
    if (!is.null(modelOutput)) {
      
      cat("\n\nModel Output Message(s):\n\n")
      print(modelOutput)
      
      
      # Save 'modelOutput' to a file too
      writeOutput(modelOutput, 
                  paste0("W2_Russian_River/Output/", model, "_Output_Messages.txt"))
      
    }
    
    
    # Output the error message
    errMessage |>
      stop_script()
    
  }
  
  
  # Return nothing if there are no issues
  return(invisible(NULL))
  
}



get_model_prism_grid_cells <- function (model) {
  
  # Each model should have a list of PRISM grid cells 
  # that correspond to its model domain
  
  # Because some models share the same domain, they can be shared
  
  # This function will return the field name in the workflow control file
  # that points to these PRISM grid cell files
  
  
  if (model %in% c("RRIHM")) {
    
    # Avoid maintaining extra files and simply use the "PRMS" PRISM grid cells
    model <- "PRMS"
    
  } else if (model %in% c("SRPHM")) {
    
    # Use the "SRP" grid cell file
    model <- "SRP"
    
  }
  
  
  # Extract the required column fragment and return the full model column name
  return(paste0("PRISM_", model, "_GRID_CELLS_CSV"))
  
}



get_model_column_name <- function (model, type) {
  
  # The weather station input files should contain columns that link 
  # certain stations to required columns in a model
  
  # This function constructs those names in one place so that other functions
  # can apply these names generically
  
  # Model-specific adjustments are possible here as well
  # For example, if a model uses another model's columns, that is expressed here
  
  
  # Define the main components of these column names
  # 'type' should match one of the names in this vector
  colFragments <- c("PRECIP" = "_PRECIP_NAME",
                    "TMIN" = "_TMIN_NAME",
                    "TMAX" = "_TMAX_NAME")
  
  
  error_if(any(type %notin% names(colFragments)),
           paste0("Unrecognized Column Type\n\n",
                  "While gathering information on model-specific column names ",
                  "in weather station input files, the script encountered an ",
                  "issue. A column type of \"", type, "\" was input for ", 
                  model, " when the only recognized types are ", 
                  names(colFragments) |> vec2QuotedStr(), ". Please investigate ",
                  "and revise the script."))
  
  
  # After that, consider model-specific adjustments as needed
  if (model %in% c("RRIHM")) {
    
    # Avoid unnecessary duplication and just use the "PRMS" columns
    model <- "PRMS"
    
  } else if (model %in% c("SRPHM")) {
    
    # Use the "SRP" columns
    model <- "SRP"
    
  }
  
  
  # Extract the required column fragment and return the full model column name
  return(paste0(model, colFragments[type]))
  
}



get_model_historic_DAT_filepath <- function (model) {
  
  # Models should have input DAT files that contain historic data
  # (the workflow relies on these files to avoid downloading weather data for 
  #  the entire model run dates each time)
  
  # Some models may rely on other models' DAT files (if they're equivalent)
  
  # Rather than duplicate the file for each model, if the same input can be used,
  # this function will help map a model to that file
  
  
  # Start by considering model-specific adjustments 
  if (model %in% c("RRIHM")) {
    
    # Use the same PRMS DAT file since the data and formatting is equivalent
    model <- "PRMS"
    
  } else if (model %in% c("SRPHM")) {
    
    # Use the same SRP DAT file since the data and formatting is equivalent
    model <- "SRP"
    
  }
  
  
  # An important part of locating the DAT file is a regular expression
  # The folder may contain multiple DAT files, and this pattern helps 
  # select the most relevant and recent file
  
  # This regex depends on the value of 'model'
  if (model %in% c("PRMS")) {
    
    datRegex <- "^DAT_PRMS_CY1990_to_WY[0-9]{4}\\.csv$"
    
  } else if (model %in% c("SRP")) {
    
    datRegex <- "^DAT_SRP_WY1948_to_WY[0-9]{4}\\.csv$"
    
  } else {
    
    paste0("No Regex Specified for \"", model, "\"\n\n",
           "When locating the DAT file for a model, a regular expression is ",
           "used to identify files relevant to \"", model, "\" (since other ",
           "models' DAT files may be present in this folder too). However, ",
           "no regular expression was specified for this model. Please ",
           "investigate and revise the script") |>
      stop_script()
    
  }
  
  
  # Finally, use 'model' and 'datRegex' to extract a DAT filepath
  # The directory containing DAT files is gathered from the workflow control file
  # Then, the latest version of the DAT file is pulled with the help of 'datRegex'
  return(paste0("MAIN_", model, "_DAT_FOLDER") |>
           getFromControl_RR() |>
           getLatestFile(filePattern = datRegex, 
                         title = paste0(model, " Main DAT File")))
  
}



get_model_domain_precip_filepath <- function (model, fileType, endDate = NA_Date_,
                                              startDate = getModeledWY(endDate)[1]) {
  
  # The workflow uses PRISM precipitation averages that cover the entire 
  # model domain for its forecasting procedure
  
  # Some models have the same domain, so to reduce duplication, 
  # this function relates models to model domain PRISM files
  
  
  # 'fileType' must be either "CURRENT" or "HISTORIC"
  error_if(fileType %notin% c("CURRENT", "HISTORIC"),
           paste0("Unknown Filetype\n\n",
                  "This function requires as input the type of model domain ",
                  "PRISM precipitation file. The expected values are ",
                  c("CURRENT", "HISTORIC") |> vec2QuotedStr(), ", but ",
                  "\"", fileType, "\" was received as input instead. Please ",
                  "investigate and revise the script as needed."))
  
  
  # If 'fileType' is "CURRENT", 'endDate' cannot be NA
  # (This date is used as part of the filename)
  error_if(fileType == "CURRENT" && anyNA(c(startDate, endDate)),
           paste0("Missing Start and/or End Dates\n\n",
                  "To find the recently downloaded model domain precipitation ",
                  "data, the function requires the data scraping start and end ",
                  "dates as input. However, at least one these values was input ",
                  "as \"NA\". Please investigate."))
  
  
  # Now that file path can be prepared
  
  
  # First, some models will rely on other model files for their processes
  # Update the value in 'model' to reflect that
  if (model %in% c("RRIHM")) {
    
    # Avoid unnecessary duplication and just use the "PRMS" file
    model <- "PRMS"
    
  } else if (model %in% c("SRPHM")) {
    
    # Use the "SRP" file
    model <- "SRP"
    
  }
  
  
  # Then, depending on whether 'fileType' is "CURRENT" or "HISTORIC", 
  # prepare the path to the required file
  if (fileType == "CURRENT") {
    
    # The current WY precipitation estimates are downloaded during each workflow run
    # As a result, the file can be found in the "Intermediate" folder
    return(paste0("W2_Russian_River/Intermediate/PRISM_", model, "_Domain_Data_",
                  startDate, "_", endDate, ".csv"))
    
  } else if (fileType == "HISTORIC") {
    
    # The historic precipitation estimates for the model domain are stored in a
    # folder that is referenced within the workflow control file
    
    # Extract that path and obtain the file with the most available data for
    # this watershed domain
    return(paste0("PRISM_", model, "_HISTORIC_PRECIP_FOLDER") |>
             getFromControl_RR() |>
             getLatestFile(paste0("^RR_Workflow_PRISM_", model, "_Avg_Historic_Precip_",
                                  "CY1981_to_WY[0-9]{4}\\.csv$"),
                           paste0(model, " Historic Precip File")))
    
  } else {
    
    "You forgot to update this! The script should never reach here... ^_^'" |>
      stop_script()
    
  }
  
}



get_model_dat_unit_type <- function (model) {
  
  # Each model expects its DAT files to use certain units
  
  # Broadly speaking, they should be either:
  #  (1) SI units (mm, deg C, m^3/s) or 
  #  (2) US Customary units (in, deg F, cfs)
  
  # This preference is hard-coded here, so that it can be easily referenced
  # by other workflow scripts
  
  
  # This function returns a single character string: either "SI" or "US"
  
  
  if (model %in% c("PRMS", "RRIHM")) {
    
    # These models use SI units for their DAT files and PRISM data
    # (millimeters for precipitation and degrees Celsius for temperature)
    # (for RRIHM, streamflow is cubic meters per second too)
    
    units <- "SI"
    
    
  } else if (model %in% c("SRP", "SRPHM")) {
    
    # These models use US Customary units for their DAT files and PRISM data
    # (inches for precipitation and degrees Fahrenheit for temperature)
    # (streamflow is output in cubic feet per second)
    
    units <- "US"
    
    
  } else {
    
    paste0("Model Not Recognized\n\n",
           "No DAT file units specification has been made for ",
           "model \"", model, "\". Please revise the script.") |>
      stop_script()
    
  }
  
  
  # If there are no issues, return 'units'
  return(units)
  
} 



model_dat_uses_si <- function (model) {
  
  # This is a logical counterpart to `get_model_dat_unit_type`
  
  # If the model DAT file uses SI units (like mm and deg C),
  # this function returns TRUE
  
  # Otherwise, it will return FALSE
  
  
  # Get the units preference for this model using `get_model_dat_unit_type`
  unitChoice <- get_model_dat_unit_type(model)
  
  # This variable should contain a single string
  
  # If 'unitChoice' is "SI", return TRUE
  # If 'unitChoice' is "US", return FALSE
  # If 'unitChoice' is anything else, return an error
  
  
  if (unitChoice == "SI") {
    return(TRUE)
  }
  
  
  if (unitChoice == "US") {
    return(FALSE)
  }
  
  
  # If the code reaches this point, 'unitChoice' contains an unexpected value
  # Output an error message then
  paste0("Unexpected Value Returned\n\n",
         "The function 'get_model_dat_unit_type' should have returned a ",
         "string that contains either \"SI\" or \"US\". However, something ",
         "different was obtained (\"", unitChoice, "\"). Please revise ",
         "the script.") |>
    stop_script()
  
}



get_model_output_streamflow_units <- function (model) {
  
  # Each model outputs streamflow data in its own way
  # As a result, the units can often differ between them 
  
  # For example, some models output streamflow in cubic feet per second (cfs), 
  # cubic feet per day (cfd), or cubic meters per day (m^3/d)
  
  
  # This difference is hard-coded here, so that it can be easily referenced
  # by other workflow scripts
  
  
  # This function returns a single character string containing the units
  
  # For some semblance of consistency, these units are formatted in a way 
  # that the 'units' package can recognize them
  
  
  if (model %in% c("PRMS")) {
    
    # The "sub_cfs" and "sub_inq" files from PRMS use cubic feet per second (cfs)
    # For each day, there is an average cfs value
    
    units <- "ft^3 / sec"
    
    
  } else if (model %in% c("SRP", "SRPHM")) {
    
    # These models output cubic feet per day (cfd) in their .gag files
    # For each day, the total volume is given in ft^3
    
    units <- "ft^3 / day"
    
    
  } else if (model %in% c("RRIHM")) {
    
    # This model outputs cubic meters per day (cmd) in its .go files
    # For each day, the total volume is given in m^3
    
    units <- "m^3 / day"
    
    
  } else {
    
    paste0("Model Not Recognized\n\n",
           "No units have been specified for the streamflow output of the ",
           "model \"", model, "\". Please revise the script.") |>
      stop_script()
    
  }
  
  
  # If there are no issues, return 'units'
  return(units)
  
} 



model_streamflow_output_is_per_second <- function (model) {
  
  # This is a logical counterpart to `get_model_output_streamflow_units`
  
  # If the model uses "per second" in the units of its streamflow output, 
  # this function will return TRUE
  
  # Otherwise, it will return FALSE
  
  
  # Get the units preference for this model using `get_model_output_streamflow_units`
  unitChoice <- get_model_output_streamflow_units(model)
  
  # This variable should contain a single string
  
  # If "/ s" is detected in 'unitChoice', return TRUE
  
  
  return(grepl("/ s", unitChoice))
  
}



make_abs_model_path <- function (subPath, modelPath, useQuotes = TRUE) {
  
  # Generate an absolute path for a location within a model path
  
  # 'subPath' is a file or folder path fragment that exists within 'modelPath'
  
  # This function will combine 'modelPath' and 'subPath' into one absolute path
  
  
  # If 'useQuotes' is TRUE, the result will be encased in quotation marks too
  
  
  # First paste 'modelPath' and 'subPath' together
  # Use `normalizePath` to convert it into an absolute path
  absPath <- paste0(modelPath, "/", subPath) |>
    normalizePath(mustWork = TRUE)
  
  
  # If 'useQuotes' is TRUE, add quotation marks around 'absPath'
  if (useQuotes == TRUE) {
    absPath <- shQuote(absPath)
  }
  
  
  # Return 'absPath'
  return(absPath)
  
}



validate_gag_or_go <- function (gagDF, gagPath, dirPath, model = "SRP") {
  
  # Check the .GAG / .GO output file of SRP or similar models
  
  # It should contain simulated hydrologic flows
  
  # This function will also use the metadata file to 
  # create a "DATE" column in 'gagDF'
  
  
  # Data Validation
  validate_parameter(gagPath, type = "character")
  validate_parameter(dirPath, type = "character")
  validate_parameter(model, type = "character")
  
  
  # Check if a .gag or .go file is being validated
  # (This will affect the error messages)
  if (grepl("\\.gag$", gagPath, ignore.case = TRUE)) {
    
    fileType <- "GAG"
    
  } else {
    
    fileType <- "GO"
    
  }
  
  
  # First, confirm that 'gagDF' contains "Time" and "Flow" columns
  # They should both be numeric 
  validate_parameter(gagDF, class = "data.frame",
                     col.names = c("Time", "Flow"), col.types = "numeric")
  
  
  requiredCols <- c("Time", "Flow")
  
  
  # Check for the exact column names too
  if (!all(requiredCols %in% names(gagDF))) {
    
    missingColumns <- which(!(requiredCols %in% names(gagDF)))
    
    paste0("Missing Columns in ", model, " ", fileType, " File\n\n",
           "The ", model, " output file (\"", gagPath, "\") should have several ",
           "specific columns (", vec2QuotedStr(requiredCols), "). However, ",
           "this is not the case (missing ", 
           vec2QuotedStr(requiredCols[missingColumns]), 
           "). Please investigate the file and `read_gag`.") |>
      stop_script()
    
  }
  
  
  # Next, confirm that 'gagDF' contains data from the start of the model run to 
  # the end of the modeled water year
  
  # "metadata.csv" contains this information
  reqCols <- c("MODEL_START" = paste0(model, "_MODEL_START_DATE"),
               "MODEL_END" = paste0(model, "_MODEL_END_DATE"))
  
  # Read in the required columns (while making sure that the fields are dates)
  metaDF <- dirPath |>
    get_column_from_metadata(reqCols) |>
    mutate(MODEL_START = as.Date(MODEL_START, format = "%m/%d/%Y"),
           MODEL_END = as.Date(MODEL_END, format = "%m/%d/%Y"))
  
  # Note: By giving names to the elements in 'reqCols', 
  #       `get_column_from_metadata` automatically renamed those fields
  #       to "MODEL_START" and "MODEL_END" before returning them
  
  
  # Confirm that every date between "MODEL_START" and "MODEL_END" 
  # is present in 'gagDF'
  dateSeq <- seq(from = metaDF$MODEL_START[1],
                 to = metaDF$MODEL_END[1],
                 by = "days")
  
  
  # The main challenge with 'gagDF' is that it does not have a date column
  # "Time" is just a count from the start date
  
  # Verify then that the length of 'dateSeq' equals the number of
  # rows in 'gagDF'
  if (length(dateSeq) != nrow(gagDF)) {
    
    paste0(model, " ", fileType, " File - Missing Data Issue\n\n",
           "The ", model, " ", fileType, " files should contain daily flow values ",
           "(in cfs). However, this file contains ", nrow(gagDF), " records when ",
           length(dateSeq), " are expected. Please investigate the file (",
           vec2QuotedStr(gagPath), ").") |>
      stop_script()
    
  }
  
  
  # If there are no missing dates, add 'dateSeq' to 'gagDF'
  # (This will be easier to work with than "Time")
  gagDF <- gagDF |>
    arrange(Time) |>
    mutate(DATE = dateSeq)
  
  
  # As a final check, ensure no values are "NA" in 'gagDF'
  if (anyNA(gagDF)) {
    
    paste0(model, " ", fileType, " File - Missing Data Issue\n\n",
           "The ", model, " ", fileType, " files should contain daily flow values ",
           "(in cfs). However, this file contains missing elements where values are ",
           "expected. Please investigate the file (",
           vec2QuotedStr(gagPath), ") and `read_gag`.") |>
      stop_script()
    
  }
  
  
  # Return 'gagDF' after that
  return(gagDF)
  
}



srp_gag_to_subbasin_num <- function () {
  
  # The six main .gag files output by SRP correspond to certain sub-basins
  # in the Russian River watershed
  
  # However, the sub-basin numbers and .gag file numbers do not match exactly
  
  # This named vector lists the sub-basin number as the element name, 
  # and the .gag file number as the element value
  
  return(c("23" = "1", 
           "24" = "6", 
           "25" = "5", 
           "26" = "4", 
           "27" = "2", 
           "28" = "3"))
  
  # (e.g., "Sub-Basin 24" corresponds to "SRP_inflow_6.gag")
  
}
