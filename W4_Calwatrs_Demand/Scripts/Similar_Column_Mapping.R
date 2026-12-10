# Compare shared columns between the main CalWATRS flat file tables

# Output a table that lists some basic information about the columns as they appear in both tables


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Run Project_Setup.R if you haven't already! 
source("Additional_Scripts/Project_Setup.R")


# Import packages
source("Additional_Scripts/Load_Packages.R")


#### Functions ####


mainProcedure <- function () {
  
  cat("\n\n")
  cat("Starting 'Similar_Column_Mapping.R'!\n")
  
  
  # Connect to Database
  source("W4_Calwatrs_Demand/Scripts/HLP_001_DB_Connect.R")
  
  
  # Target database tables
  databaseNames <- c(getFromMasterControl("CALWATRS_REPORTING_TABLE_NAME"),
                     getFromMasterControl("CALWATRS_GIS_TABLE_NAME"),
                     getFromMasterControl("CALWATRS_PARTY_TABLE_NAME"))
  
  
  # Data Dictionary 
  data_dictionary <- dbGetQuery(conn, 
                                paste0("SELECT * FROM ", getFromMasterControl("CALWATRS_DICTIONARY_TABLE_NAME")))
  
  
  # Get all unique combinations of tables in 'databaseNames'
  uniqueCombos <- combn(databaseNames, 2, simplify = TRUE)
  
  
  # Iterate through each column in 'uniqueCombos'
  for (j in 1:ncol(uniqueCombos)) {
    
    # Compare the columns stored in two tables
    iterRes <- compare_tables(conn, uniqueCombos[1, j], uniqueCombos[2, j], data_dictionary)
    
    
    # Compile the comparison results into a single variable
    if (j == 1) {
      compiledDF <- iterRes
    } else {
      compiledDF <- bind_rows(compiledDF, iterRes)
    }
    
  }
  
  
  # Write 'compiledDF' to a file
  compiledDF |>
    arrange(COLUMN_NAME) |>
    write_csv("W4_Calwatrs_Demand/Output/CalWATRS_Shared_Columns.csv")
  
  
  # Disconnect from the database
  source("W4_Calwatrs_Demand/Scripts/HLP_002_DB_Disconnect.R")
  
  
  # Output a completion message
  cat(col_green("\n'Similar_Column_Mapping.R' is complete!\n\n"))
  
  
  # Return nothing
  return(invisible(NULL))
  
}



compare_tables <- function (conn, table1, table2, data_dictionary) {
  
  # Given the names of two tables, find all overlapping columns
  # Compare their values too
  
  
  # Get the shared column names
  names1 <- dbGetQuery(conn,
                       paste0("SELECT * FROM ", table1, " LIMIT 1")) |>
    names()
  
  names2 <- dbGetQuery(conn,
                       paste0("SELECT * FROM ", table2, " LIMIT 1")) |>
    names()
  
  
  # Get all overlapping names
  sharedNames <- base::intersect(names1, names2)
  
  
  # Prepare a comparison table
  compareDF <- tibble(TABLE_1 = table1 |> str_remove("^.+\\."),
                      TABLE_2 = table2 |> str_remove("^.+\\."),
                      COLUMN_NAME = sharedNames,
                      DICTIONARY_ENTRY_1 = NA_character_,
                      DICTIONARY_ENTRY_2 = NA_character_,
                      MATCHING_TYPES = NA,
                      NUM_UNIQUE_VALUES_1 = NA_real_,
                      NUM_UNIQUE_VALUES_2 = NA_real_,
                      NUM_OVERLAPPING_UNIQUE_VALUES = NA_real_,
                      FULLY_EQUIVALENT = NA,
                      MOSTLY_EQUIVALENT = NA)
  
  
  # Iterate through each column
  for (i in 1:length(sharedNames)) {
    
    # Extract data dictionary entries for both tables' versions of the column
    compareDF$DICTIONARY_ENTRY_1[i] <- data_dictionary |>
      filter(COLUMN_NAME == sharedNames[i]) |>
      filter(TABLE_NAME == str_remove(table1, "^.+\\.")) |>
      pull(DESCRIPTION)
    
    compareDF$DICTIONARY_ENTRY_2[i] <- data_dictionary |>
      filter(COLUMN_NAME == sharedNames[i]) |>
      filter(TABLE_NAME == str_remove(table2, "^.+\\.")) |>
      pull(DESCRIPTION)
    
    
    # Get the column values from both tables
    column1 <- dbGetQuery(conn,
                          paste0("SELECT ", sharedNames[i], " FROM ", table1))
    
    column2 <- dbGetQuery(conn,
                          paste0("SELECT ", sharedNames[i], " FROM ", table2))
    
    
    # Convert both data frame columns into vectors
    column1 <- column1[[1]]
    column2 <- column2[[1]]
    
    
    # Confirm that they have the same type
    compareDF$MATCHING_TYPES[i] <- typeof(column1) == typeof(column2)
    
    
    # Get the unique entries in both columns
    unique1 <- unique(column1)
    unique2 <- unique(column2)
    
    
    # Get the number of unique entries in each column
    compareDF$NUM_UNIQUE_VALUES_1[i] <- unique1 |> length()
    compareDF$NUM_UNIQUE_VALUES_2[i] <- unique2 |> length()
    
    
    # Check how many values are overlapping between the two
    if (length(unique1) > length(unique2)) {
      
      # If 'unique1' is longer, it has more unique values than 'unique2'
      # Therefore, set the comparison based on how many values in 'unique2' appear in 'unique1'
      compareDF$NUM_OVERLAPPING_UNIQUE_VALUES[i] <- sum(unique2 %in% unique1)
      
      
      # The two columns are mostly equivalent if every value in 'unique2' appears in 'unique1'
      compareDF$MOSTLY_EQUIVALENT[i] <- compareDF$NUM_OVERLAPPING_UNIQUE_VALUES[i] == length(unique2)
      
      
    } else {
      
      # Do the reverse if 'unique2' is longer than 'unique1'
      # (If they're the same length, either code block would be equivalent, for the most part)
      compareDF$NUM_OVERLAPPING_UNIQUE_VALUES[i] <- sum(unique1 %in% unique2)
      
      compareDF$MOSTLY_EQUIVALENT[i] <- compareDF$NUM_OVERLAPPING_UNIQUE_VALUES[i] == length(unique1)
      
    }
    
    
    # The two tables have equivalent versions of the same column if the columns
    # have the same length and type in both tables
    compareDF$FULLY_EQUIVALENT[i] <- compareDF$MATCHING_TYPES[i] == TRUE &&
      length(unique1) == length(unique2)
    
  }
  
  
  # Return 'compareDF' after the loop
  return(compareDF)
  
}



#### Script Execution ####

mainProcedure()


# Clean up
base::remove(list = ls())
