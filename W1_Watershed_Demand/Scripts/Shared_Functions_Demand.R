# CATEGORY 1 Script: Flagging Script

# Functions that are used across multiple scripts

getXLSX <- function (ws, SHAREPOINT_BOOL, FILEPATH, WORKSHEET_NAME) {
  
  # For a given spreadsheet, 'ws' contains three relevant columns:
  #  The filepath ('FILEPATH')
  #  The spreadsheet's worksheet name ('WORKSHEET_NAME')
  #  A TRUE/FALSE variable for whether the file path is a SharePoint path ('SHAREPOINT_BOOL')
  # Based on these variables, attempt to read in the spreadsheet
  
  
  if (ws[[SHAREPOINT_BOOL]] == TRUE) {
    
    sheetDF <- ws[[FILEPATH]] %>%
      makeSharePointPath() %>%
      readxl::read_xlsx(sheet = ws[[WORKSHEET_NAME]])
    
  } else if (ws[[SHAREPOINT_BOOL]] == FALSE) {
    
    sheetDF <- ws[[FILEPATH]] %>%
      readxl::read_xlsx(sheet = ws[[WORKSHEET_NAME]])
    
  } else {
    
    stop(paste0("Invalid value for '", SHAREPOINT_BOOL, "'. Expected 'TRUE' or 'FALSE'."))
    
  }
  
  
  
  return(sheetDF)
  
}



getGIS <- function (ws, GIS_SHAREPOINT_BOOL, GIS_FILE_PATH, GIS_FILE_LAYER_NAME) {
  
  # 'ws' contains filepaths or URLs that link to GIS layers
  # This function can help extract that data
  
  
  
  # First ensure that a path to a layer was specified for this watershed
  if (is.na(ws[[GIS_FILE_PATH]])) {
    
    stop(paste0(ws[["NAME"]], " not recognized. ", GIS_FILE_PATH, " has not been specified for this watershed in the spreadsheet."))
    
  }
  
  
  # Use the custom function `read_gis` for these operations
  
  # If 'GIS_FILE_LAYER_NAME' is NA, ignore it
  # Otherwise, include it as the 'layer' argument to `read_gis`
  if (is.na(ws[[GIS_FILE_LAYER_NAME]])) {
    
    
    return(read_gis(ws[[GIS_FILE_PATH]]))
    
    
    # If "GIS_FILE_LAYER_NAME" DOES contain a layer name, 
    # then both columns are needed to obtain the geospatial layer
  } else {
    
    # Perform a similar operation as above, but with both columns involved
    return(read_gis(ws[[GIS_FILE_PATH]], layer = ws[[GIS_FILE_LAYER_NAME]]))
    
  }
  
}
