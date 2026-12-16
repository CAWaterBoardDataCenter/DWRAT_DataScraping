# Download precipitation and temperature data from RAWS at various stations  
# in the Russian River watershed


# The required input is a CSV file with one column:
#  (1) STATION_ID

# These IDs should be the four-character IDs on RAWS (e.g., "CHAW" or "CBOO") 


# The raw output will be stored in the "Intermediate" folder as 
# "RAWS_HTTP_Data_[startDate]_[endDate].csv"

# Note: SI units are used for the output (mm and Celsius)


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W2_Russian_River/Scripts/HLP_003_RR_Workflow_Validation_Functions.R")

#### Functions ####

mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'RRW_003_RAWS_HTTP_Scraper.R'!\n")
  
  
  # Import the start and end date
  source("W2_Russian_River/Scripts/HLP_002_Validate_and_Import_Data_Scraping_Bounds.R")
  
  
  # Read in the list of stations 
  stationDF <- getFromControl_RR("RAWS_STATIONS_CSV") |>
    get_file() |>
    unique()
  
  
  # Perform data validation on 'stationDF' next
  validateStationInputFile(stationDF, "RAWS_STATIONS_CSV", "RAWS")
  
  
  # Iteratively submit requests to RAWS in a for loop
  for (i in 1:nrow(stationDF)) {
    
    cat(paste0("\n[", i, "/", nrow(stationDF), "]\tGetting temperature and ",
               "precipitation data for ", stationDF$STATION_ID[i], "...\n"))
    
    
    # In another function, submit a POST request to RAWS to acquire data
    downloadDF <- requestRAWS(stationDF$STATION_ID[i], startDate, endDate)
    
    
    # If this is the first iteration, define a variable to hold all stations' data
    # For subsequent iterations, simply append new data to that data frame
    if (i == 1) {
      
      rawsDF <- downloadDF
      
    } else {
      
      rawsDF <- bind_rows(rawsDF, downloadDF)
      
    }
    
    
    cat("\tDone!\n\n")
    
  }
  
  
  # Define the output file name as well
  outFile <- paste0("W2_Russian_River/Intermediate/RAWS_HTTP_Data_", 
                    startDate, "_", endDate, ".csv")
  
  
  # Write the file to the "Intermediate" folder
  writeOutput(rawsDF, outFile)
  
  
  # Output a completion message
  cat(col_green("\n'RRW_003_RAWS_HTTP_Scraper.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



requestRAWS <- function (stationID, startDate, endDate, counter = 1, maxTries = 15,
                         useSI = TRUE) {
  
  # Prepare a POST request and submit it to RAWS
  
  # Obtain a table of climate data for the specified station 
  # within the date range delineated by 'startDate' and 'endDate'
  
  
  # However, before the request can be submitted, adjustments to 'startDate' 
  # and 'endDate' may be required
  adjDates <- adjustScrapingBounds(stationID, startDate, endDate)
  
  
  # One self-imposed restriction is request splitting
  # To avoid overwhelming RAWS's server, no more than three years of data 
  # should be requested at a time
  if (difftime(endDate, startDate, units = "days") > 365 * 3) {
    return(splitRequest(stationID, startDate, endDate, maxDays = 365 * 3, 
                        maxTries = maxTries, useSI = useSI))
  }
  
  
  # The next step is to submit a POST request to the WRCC server
  req <- catch_warnings_and_errors(
    POST(url = "https://wrcc-archive.dri.edu/wea/wea_dysimts2",
         body = list("stn" = stationID,
                     # Set the Start Date
                     "smon" = twoDigitText(month(adjDates[1])),
                     "sday" = twoDigitText(day(adjDates[1])),
                     "syea" = format(adjDates[1], "%y"), # Last two digits of the year
                     # Set the End Date
                     "emon" = twoDigitText(month(adjDates[2])),
                     "eday" = twoDigitText(day(adjDates[2])), 
                     "eyea" = format(adjDates[2], "%y"),
                     # Select "Air Temperature" and "Precipitation" data
                     "qAT" = "ON",
                     "qPR" = "ON",
                     # Metric units ("M") or English units ("E")
                     "unit" = if_else(useSI, "M", "E"),
                     # HTML output
                     "Ofor" = "H",
                     # Only Complete data
                     "Datareq" = "C",
                     # Apply physical limits QC to the data
                     "qc" = "Y",
                     # Missing values are "-999"
                     "miss" = "07",
                     # Don't include number of valid observations for each element
                     "obs" = "N",
                     # Subinterval start and end dates
                     "WsMon" = "01",
                     "WsDay" = "01",
                     "WeMon" = "12",
                     "WeDay" = "31"),
         add_headers(`User-Agent` = sessionInfo()[["R.version"]][["version.string"]],
                     `X-User-Contact` = "DWR-SDA@Waterboards.ca.gov",
                     `X-User-Name` = Sys.info()[["user"]]))
  )
  
  
  # Wait a bit after receiving the response
  Sys.sleep(runif(1, min = 1.4, max = 1.9))
  
  
  # Check for errors
  if (caught_issue(req)) {
    
    # If the error is "Failure when receiving data from the peer [wrcc.dri.edu]"
    # "schannel: server closed abruptly (missing close_notify)", 
    # consider retrying the request if 'counter' is less than 'maxTries'
    if (counter < maxTries &&
        any(grepl("server closed abruptly", req[1]), 
            grepl("Connection was reset", req[1]))) {
      
      # Determine the number of seconds to wait before retrying
      # (This value is related to the value of 'counter')
      waitTime <- counter * runif(1, min = 10, max = 25)
      
      
      # Notify the user about this
      cat("\n\n")
      paste0("The request failed! This was attempt ", counter, " of ",
             maxTries, "! Retrying in ", round(waitTime), 
             " seconds...") |>
        errWrap() |>
        message()
      cat("\n\n")
      
      
      # Wait for a bit
      Sys.sleep(waitTime)
      
      
      # Submit the request again
      return(requestRAWS(stationID, startDate, endDate, counter = counter + 1, maxTries = maxTries,
                         useSI = useSI))
      
    }
    
    # If a different error occurred, or if too many failed requests were received,
    # output the error message and stop the script
    
    cat("\n\n")
    print(req)
    cat("\n\n")
    
    stop(paste0("RAWS HTTP Request Failed\n\n",
                "A request sent to RAWS's server failed to resolve successfully. ", 
                "This could be a problem with the request and/or RAWS's server ",
                "(the error message is posted above).\n\n",
                "Please investigate this issue for station \"", stationID, "\"") |>
           errWrap())
    
  }
  
  
  # Check if the response is valid
  if (req$status_code != 200) {
    
    stop(paste0("RAWS HTTP Request Failed\n\n",
                "A request sent to RAWS's server returned an error code of ", 
                req$status_code, "\n\n",
                "This could be a problem with the request and/or RAWS's server\n\n",
                "Please investigate this issue for station \"", stationID, "\"") |>
           errWrap())
    
  }
  
  
  # After that, extract the table from the HTML content of 'req'
  htmlTable <- content(req) %>% as.character() |>
    read_html() |>
    html_node("table")
  
  
  # If 'htmlTable' is NA, a <table> element could not be extracted from the response
  if (is.na(htmlTable)) {
    
    stop(paste0("Could Not Parse RAWS Output\n\n",
                "The data returned by RAWS could not be interpreted correctly\n\n",
                "No <table> element was found in the response text\n\n", 
                "This could be a problem with the request and/or RAWS's server\n\n",
                "Please investigate this issue for station \"", stationID, "\"") |>
           errWrap())
    
  }
  
  
  # If a table was successfully found, read it in as a data frame
  htmlTable <- htmlTable |>
    html_table(header = TRUE)
  
  
  # After that, make sure the expected columns are in 'htmlTable'
  expectedCols <- c("DAY_OF_YEAR" = "Day of Year", 
                    "DAY_OF_RUN" = "Day of Run",
                    "TAVG" = paste0("Ave.  Average Air Temperature   Deg ",
                                    if_else(useSI, "C", "F")),
                    "TMAX" = paste0("Max.  Average Air Temperature   Deg ",
                                    if_else(useSI, "C", "F")),
                    "TMIN" = paste0("Min.  Average Air Temperature   Deg ",
                                    if_else(useSI, "C", "F")),
                    "PRECIPITATION" = paste0("Total  Precipitation    ",
                                             if_else(useSI, "mm", "in")),
                    "DATE" = "Date",
                    "YEAR" = "Year")
  
  # Note: The element names are the eventual column renames, while the 
  #       elements themselves are the expected names in 'htmlTable'
  
  
  # Check if any of the expected columns are missing in 'htmlTable'
  if (!all(expectedCols %in% names(htmlTable))) {
    
    stop(paste0("Could Not Parse RAWS Output\n\n",
                "The data returned by RAWS could not be interpreted correctly (",
                "not all of the expected columns were found)\n\n", 
                "This could be a problem with the request and/or RAWS's server\n\n",
                "Please investigate this issue for station \"", stationID, "\"\n\n",
                length(which(!(expectedCols %in% names(htmlTable)))), " Missing Column(s):\n\n",
                paste0("(*) ", expectedCols[which(!(expectedCols %in% names(htmlTable)))],
                       collapse = "\n\n")) |>
           errWrap())
    
  }
  
  
  # Update the column names using 'expectedCols'
  htmlTable <- htmlTable |>
    rename(all_of(expectedCols))
  
  
  # As a penultimate step, make sure the date column is formatted correctly
  htmlTable <- htmlTable |>
    mutate(DATE = as.Date(DATE, format = "%m/%d/%Y"))
  
  
  # Finally, append the station ID as a column and return the data
  return(htmlTable |>
           mutate(STATION_ID = stationID))
  
}



adjustScrapingBounds <- function (stationID, startDate, endDate) {
  
  # Requests to RAWS can fail if the dataset bounds are improper
  
  # This procedure checks the station's page on RAWS to get its start and 
  # end dates
  # 'startDate' cannot exceed these bounds; otherwise an error is returned
  # 'endDate' can exceed the limits without any issue
  # ('endDate' can even be a date later than today!)
  
  # The final returned result is a vector containing adjusted date bounds 
  # to use in the request
  
  
  # First, there is a glitch in RAWS's system
  # The "Total Precipitation" will always be returned as 
  # "missing" on the first day of the requested range
  # The workaround for this issue is to set 'startDate' to one day earlier
  adjStart <- startDate - 1
  
  
  # However, 'adjStart' cannot exceed the start of the dataset
  # To double-check this, extract the start and end dates from 
  # the station's "Daily Time Series" page
  dateBounds <- getDatasetBounds(stationID)
  
  
  # Compare 'startDate' to the station's data start date
  # It should be the more recent of the two dates
  if (adjStart < dateBounds[1]) {
    
    adjStart <- dateBounds[1]
    
    # The glitch with "Total Precipitation" still applies in this case,
    # but the request will fail if we try to set the date to one day earlier
    
  }
  
  
  # Make sure 'endDate' is more recent than 'adjStart'
  # If not, set it to one day greater than 'adjStart'
  if (endDate <= adjStart) {
    
    adjEnd <- adjStart + 1
    
  } else {
    
    adjEnd <- endDate
    
  }
  
  
  # Return 'adjStart' and 'adjEnd' in a vector
  return(c(adjStart, adjEnd))
  
}



getDatasetBounds <- function (stationID, counter = 1, maxRetries = 10,
                              try.home.page = FALSE) {
  
  # For the RAWS station denoted by 'stationID', extract its start date 
  # and end date
  
  # This is noted on the "Daily Summary" webpage
  
  # Towards the beginning of the page, 
  # there is a line that says "Earliest available data: [MONTH] [YEAR]"
  
  # Use that to determine the start date and end date
  
  # Alternatively, if 'try.home.page' is TRUE,
  # try to use the default station page to obtain this information
  
  
  # Start by scraping the contents of the RAWS page
  
  # If 'try.home.page' is FALSE, use the Daily Summary page
  if (try.home.page == FALSE) {
    
    pageURL <- paste0("https://wrcc-archive.dri.edu/wea/wea_daysum?ca", 
                      stationID)
    
  } else {
    
    # Otherwise, check the station homepage
    pageURL <- paste0("https://wrcc-archive.dri.edu/wea/rawNAME?ca", 
                      stationID)
    
  }
  
  
  # Read in the HTML text as a vector of strings
  pageContent <- catch_warnings_and_errors(
    read_lines(pageURL)
  )
  
  
  # Wait a bit before continuing
  Sys.sleep(runif(1, min = 1.0, max = 1.3))
  
  
  # If an error occurred while querying the website, consider trying again
  if (caught_issue(pageContent)) {
    
    # Output the error message to the console
    cat("\n\n")
    print(pageContent$message)
    cat("\n\n")
    
    
    # Retry the call after a bit if 'maxRetries' has not been reached yet
    if (counter < maxRetries) {
      
      # Notify the user
      cat("\n\n")
      paste0("\tCould not obtain station metadata! Retrying soon... ",
             "[Attempt ", counter + 1, "/", maxRetries, "]") |>
        cat()
      cat("\n\n")
      
      
      # Wait a bit before retrying
      Sys.sleep(runif(1, min = 5 * counter, max = 10 * counter))
      
      
      # Call this function again with 'counter' incremented by one
      return(getDatasetBounds(stationID, counter = counter + 1, 
                              try.home.page = try.home.page))
      
    } else {
      
      # Output an error message and stop the script
      paste0("Could Not Access RAWS Data\n\n",
             "Station metadata for \"", stationID, "\" could not be obtained ",
             "from RAWS. Please investigate the messages output above.") |>
        stop_script()
      
    }
    
  }
  
  
  # If the webpage was accessible, try to extract the station's 
  # start and end dates from it
  
  # Depending on whether it was the Daily Summary page or the station home page,
  # use a different function
  if (try.home.page == FALSE) {
    
    stationBounds <- catch_warnings_and_errors({
      pageContent |>
        extract_station_bounds_from_daily_summary(stationID, pageURL)
    })
    
  } else {
    
    stationBounds <- pageContent |>
      extract_station_bounds_from_homepage(stationID, pageURL)
    
  }
  
  
  # If an issue was encountered while checking the Daily Summary page,
  # retry using the main station home page
  if (caught_issue(stationBounds) && try.home.page == FALSE) {
    
    # Wait a bit
    Sys.sleep(0.6)
    
    
    # Notify the user
    cat("\n\n")
    cat("Couldn't get station metadata! Retrying with the station homepage instead!")
    cat("\n\n")
    
    
    # After that, call this function again with `try.home.page` set to TRUE
    return(getDatasetBounds(stationID, counter, try.home.page = TRUE))
    
  }
  
  
  # Otherwise, return 'stationBounds'
  return(stationBounds)
  
  # (This should be a vector containing the start and end dates for the station's
  #  available data)
  
}



extract_station_bounds_from_daily_summary <- function (pageContent, stationID, pageURL) {
  
  # Given the HTML from the "Daily Summary" page for a RAWS station,
  # extract the start and end dates for data collection at that station
  
  # Return a vector containing the start and end dates (as Date values)
  
  # Note: This metadata only contains a year and month, so the two Date values
  #       will arbitrarily have a "day" value set to 1
  
  
  # Find the text that says "Earliest available data"
  # Extract the month and year from that name
  # Then, convert it into a date variable 
  # (with the day set to the first of the month)
  startDateString <- grep("Earliest available data:", pageContent, 
                          ignore.case = TRUE, value = TRUE) |>
    str_extract(" [A-Za-z]+ [0-9]+\\.?$") |>
    trimws() |>
    str_remove("\\.$") |>
    paste0(" 01") |>
    as.Date(format = "%B %Y %d")
  
  
  # If 'startDateString" is not a single string, the extraction failed
  if (is.na(startDateString)) {
    
    stop(paste0("RAWS Station - Could Not Extract Start Date\n\n",
                "The script attempted to find the start date for station \"",
                stationID,"\"; however, this information could not be ",
                "extracted from its \"Daily Time Series\" page on RAWS\n\n",
                "This could be due to a network error or a change to the ",
                "website (you can check that by viewing this URL: \"",
                pageURL, "\"); there should be a text element that starts with ",
                "\"Earliest available data\"") |>
           errWrap() |>
           str_replace("(not)", col_red("\\1")) |>
           str_replace("(network)", col_red("\\1")) |>
           str_replace("(error)", col_red("\\1")) |>
           str_replace("(change)", col_blue("\\1")))
    
  } else if (length(startDateString) != 1) {
    
    stop(paste0("RAWS Station - Could Not Extract Start Date\n\n",
                "The script attempted to find the start date for station \"",
                stationID,"\"; however, more than one match was found in its ",
                "\"Daily Time Series\" page on RAWS\n\n",
                "There should have been only one match on the page for ",
                "\"Earliest available data\" (you can investigate that by ",
                "viewing this URL: \"", pageURL, "\")") |>
           errWrap() |>
           str_replace("(more)", col_red("\\1")) |>
           str_replace("(than)", col_red("\\1")) |>
           str_replace("(one)", col_red("\\1")) |>
           str_replace("(match)", col_red("\\1")))
    
  }
  
  
  # After that, get the end date of the dataset
  # Find the text that says "Latest available data"
  # Extract the month and year from that name
  # Then, convert it into a date variable 
  # (with the day set to the first of the month)
  endDateString <- grep("Latest available data:", pageContent, 
                        ignore.case = TRUE, value = TRUE) |>
    str_extract(" [A-Za-z]+ [0-9]+\\.?$") |>
    trimws() |>
    str_remove("\\.$") |>
    paste0(" 01") |>
    as.Date(format = "%B %Y %d")
  
  
  # If 'endDateString" is not a single string, the extraction failed
  if (is.na(endDateString)) {
    
    stop(paste0("RAWS Station - Could Not Extract End Date\n\n",
                "The script attempted to find the end date for station \"",
                stationID,"\"; however, this information could not be ",
                "extracted from its \"Daily Time Series\" page on RAWS\n\n",
                "This could be due to a network error or a change to the ",
                "website (you can check that by viewing this URL: \"",
                pageURL, "\"); there should be a text element that starts with ",
                "\"Latest available data\"") |>
           errWrap() |>
           str_replace("(not)", col_red("\\1")) |>
           str_replace("(network)", col_red("\\1")) |>
           str_replace("(error)", col_red("\\1")) |>
           str_replace("(change)", col_blue("\\1")))
    
  } else if (length(endDateString) != 1) {
    
    stop(paste0("RAWS Station - Could Not Extract End Date\n\n",
                "The script attempted to find the end date for station \"",
                stationID,"\"; however, more than one match was found in its ",
                "\"Daily Time Series\" page on RAWS\n\n",
                "There should have been only one match on the page for ",
                "\"Latest available data\" (you can investigate that by ",
                "viewing this URL: \"", pageURL, "\")") |>
           errWrap() |>
           str_replace("(more)", col_red("\\1")) |>
           str_replace("(than)", col_red("\\1")) |>
           str_replace("(one)", col_red("\\1")) |>
           str_replace("(match)", col_red("\\1")))
    
  }
  
  
  
  # Return a vector containing 'startDateString' and 'endDateString'
  return(c(startDateString, endDateString))
  
}



extract_station_bounds_from_homepage <- function (pageContent, stationID, pageURL) {
  
  # Given the HTML from the main station page for a RAWS station,
  # extract the start and end dates for data collection at that station
  
  # Return a vector containing the start and end dates (as Date values)
  
  # Note: This metadata only contains a year and month, so the two Date values
  #       will arbitrarily have a "day" value set to 1
  
  
  # The home page contains a table of years, with separate columns for each month
  
  # If the month appears in bold and red in this table, data is available 
  # at this station
  
  # This function will identify which months have custom styling applied to them
  # (making them red and bold)
  
  # That can be used to extract the minimum and maximum dates
  
  
  # Before proceeding, make sure that "red" is still used to identify available data
  pageContent |>
    find_matches("Red(</.+>)? indicates some data available")
  
  # If the line with `find_matches` runs without errors, there is still a string
  # in the HTML page that says "Red indicates some data available"
  # 
  # The portion of the regular expression string enclosed in parentheses is 
  # the closing of an HTML tag
  # 
  # Styling is applied to the word "Red" to make it look similar to 
  # month names that have available data
  
  
  # Next, split out all HTML elements in 'pageContent'
  # Split the text wherever the closing portion of an HTML tag is detected ("</")
  # Then, do another split using the starting portion of a <td> tag
  pageContent <- pageContent |>
    str_split("</") |> unlist()
  
  # Note 1: `unlist` is needed after each `str_split` call to convert the resultant
  #         list back into a character vector again
  
  
  # This code separates the HTML page text into lines of individual HTML elements 
  # (multiple elements can appear on the same line of text in an HTML document)
  
  
  # After that, focus on a subset of 'pageContent'
  
  # Consider only <td> HTML elements that meet one of two criteria:
  # The element should either (1) contain four digits (corresponding to a year)
  # or (2) contain the color code for red
  
  # First get the indices in 'pageContent' where <td> elements are located
  tdMatches <- pageContent |>
    find_matches("<td>", ignore.case = TRUE, maxMatches = Inf)
  
  # (Ignore case when searching for matches)
  
  
  # Then, get the indices of elements that contain years
  yearMatches <- pageContent |>
    find_matches(" [0-9]{4}", ignore.case = TRUE, maxMatches = Inf)
  
  # This regular expression looks for a space, and then a four-digit number
  # Otherwise, the color codes like #ff0000 contain four digits in a row too,
  # and they would appear in 'yearMatches' as well
  
  
  # After that, get the indices of elements that contain #ff0000
  redMatches <- pageContent |>
    find_matches("#ff0000", ignore.case = TRUE, maxMatches = Inf)
  
  
  # All three vectors contain the numeric indices that meet some of the criteria
  # stated above
  
  # We want only <td> elements, AND they can be either years OR colored red
  
  # However, 'yearMatches' and 'redMatches' can reference HTML elements 
  # that are not table data <td> elements
  
  # The solution for this is `intersect`
  # This function gets the overlap between two vectors (i.e., the shared values)
  
  # We can use 'tdMatches' to restrict both 'yearMatches' and 'redMatches'
  # to <td> elements only
  
  
  # Thus, update 'yearMatches' and 'redMatches' to contain indices for 
  # table elements only
  yearMatches <- base::intersect(yearMatches, tdMatches)
  
  redMatches <- base::intersect(redMatches, tdMatches)
  
  
  # Now, we have the information we need to get the start and end months
  # for this station
  
  
  # Initialize a tibble to contain month and year information for every 
  # <td> element in 'redMatches'
  redDF <- tibble(MONTH = pageContent[redMatches] |>
                    str_remove("^.+>") |> trimws()) |>
    mutate(YEAR = NA_real_, DATE = NA_Date_)
  
  # Each of the <td> elements identified by 'redMatches' was extracted from 'pageContent'
  # Then, `str_remove` was applied to remove leftover HTML tag information from
  # these strings
  # After that, `trimws` was used to remove whitespace
  # The final result was a vector of month abbreviations (like "Jan"), which 
  # were then assigned to the "MONTH" column of this new tibble
  
  # These are all months that were colored red on the station's homepage
  
  
  # The only missing component now is the years, and 'redMatches' and 'yearMatches'
  # must be utilized together to get that information
  
  
  # Iterate through each element in 'redMatches'
  # Find the corresponding year using 'yearMatches' and record that in 'redDF' too
  for (i in 1:length(redMatches)) {
    
    # Get the latest index in 'yearMatches' for years that appear BEFORE
    # this current iteration's value for 'redMatches'
    yearIndex <- yearMatches[yearMatches < redMatches[i]] |>
      max()
    
    
    # In the table on the station metadata page, a year appears before its list
    # of months
    
    # Thus, for a given red-colored month, we consider only year values that 
    # appear before it
    
    # But, the year that applies to this specific month is the one that is closest
    # to it
    
    # `max` gets the largest index among these options, and that corresponding
    # year is the one closest to this red-colored month
    
    
    # Extract the year from the <td> element that corresponds to 'yearIndex'
    # Save it in 'redDF'
    redDF$YEAR[i] <- pageContent[yearIndex] |>
      str_remove("^.+>") |>
      trimws() |>
      as.numeric()
    
    # This cleanup code is similar to what was used for "MONTH" in 'redDF'
    
    # Leftover text from HTML tags are removed and excess whitespace is trimmed
    
    # But, since these values are four-digit numbers, `as.numeric` is applied too
    # in order to convert the years from character values to numbers
    
  }
  
  
  # After the loop completes, 'redDF' contains all red-colored months and their
  # corresponding years
  
  # The penultimate step is to combine these two columns into actual Date values
  redDF <- redDF |>
    mutate(DATE = paste0(MONTH, " 01 ", YEAR) |> as.Date(format = "%b %d %Y"))
  
  # "MONTH" and "YEAR" are concatenated, with "01" added as an arbitrary day 
  # component, and the resultant string is converted into a Date value
  
  
  # Make sure 'redDF' contains no NA values
  # That would mean there was a problem with the procedure
  error_if(anyNA(redDF),
           paste0("Failed to Extract Month-Year Pairs from Station Home Page\n\n",
                  "The script attempted to obtain data availability information ",
                  "for Station \"", stationID, "\" from its main page. The webpage ",
                  "\"", pageURL, "\" was expected to contain a table of months ",
                  "and years, with bold, red-colored months indicating available ",
                  "data. However, that procedure failed. Please investigate."))
  
  
  # Return the minimum and maximum dates that appear in the "DATE" column
  # These are the earliest and latest months with data available from this station
  return(range(redDF$DATE))
  
  # (`range` will output a vector containing the smallest and largest date values
  #  among the options in the "DATE" column of 'redDF')
  
}



splitRequest <- function (stationID, startDate, endDate, maxDays, maxTries, useSI) {
  
  # For data requests that cover a large date range, 
  # split the range into chunks and perform several requests to RAWS
  
  # Combine the response tibbles into one and return that
  
  
  # First, get intermediate dates between 'startDate' and 'endDate' 
  # that satisfy the limitation set by 'maxDays'
  
  # Borrow a function from CIMIS API to do that task
  functionStealer("W2_Russian_River/Scripts/RRW_004_CIMIS_API_Scraper.R", "splitDays")
  
  
  dateVec <- splitDays(startDate, endDate, dayGap = maxDays)
  
  
  # Output a message to the user to inform them of the split
  cat(paste0("\n\tSplitting into ", length(dateVec) - 1, " API calls...\n"))
  
  
  # Iterate through 'dateVec' and submit requests to RAWS
  for (i in 2:length(dateVec)) {
    
    # Start with a status message
    cat(paste0("\n\t[", i - 1, "/", length(dateVec) - 1, "]\tRequesting...\n"))
    
    
    # Take two consecutive dates from 'dateVec' 
    # and request the data between them
    
    
    # However, RAWS's glitches must be considered too
    # The server returns an error if the requested day is before the station's
    # actual start date
    
    # In the very first iteration (i = 2), 'combinedDF' will be defined with 
    # the earliest available data
    
    # If the end date in this iteration's split request is EARLIER than the 
    # first date in 'combinedDF', skip it
    if (i > 2 && dateVec[i] < min(combinedDF$DATE)) {
      
      cat("\n\t\tSkipping...\n")
      next
      
    }
    
    
    # If there are no issues (or if this is the first run), get data
    # for a subset of the full date range
    iterRes <- requestRAWS(stationID, dateVec[i - 1], dateVec[i], maxTries = maxTries,
                           useSI = useSI)
    
    
    # Combine 'iterRes' after each request
    if (i == 2) {
      
      combinedDF <- iterRes
      
    } else {
      
      combinedDF <- bind_rows(combinedDF, 
                              iterRes |> filter(!(DATE %in% combinedDF$DATE))) |>
        unique()
      
      
      # Because of the issues with RAWS, data from the day prior to 'dateVec[i - 1]'
      # is present in 'iterRes' too 
      # (That day's values are all -999 because of the bug)
      # Exclude that data from 'combinedDF'
      
    }
    
    
    # Output another message to the user at the end of the loop
    cat("\n\t\tDone!\n")
    
    
    # Wait a bit before proceeding to the next request
    Sys.sleep(runif(1, min = 2.2, max = 3.8))
    
  }
  
  
  # Finally, return 'combinedDF'
  return(combinedDF)
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
