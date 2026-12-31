# Create a quick mapview map for a watershed

# Include layers for the following:
#  (*) Watershed Boundary
#  (*) Watershed Sub-Basins (e.g., LSPC Catchments)
#  (*) PODs
#  (*) NHD Flowlines (e.g., LSPC Flowlines)
#  (*) HUC-12 boundaries


# This script gathers and validates the inputs for Paradigm DWRAT

# The "stream.csv" input from each LSPC model run is adjusted and reformatted

# A demand dataset is obtained for each watershed as well using the control file
# from the demand workflow ("Watershed_Demand_Dataset_Paths.xlsx")

# The watersheds' connectivity matrices and catchment geospatial layers
# are referenced from this spreadsheet as well

# These files are gathered and prepared for modeling via DWRAT
# They are then archived by this script, leaving modeling to the next script


#### Setup ####

# Clear the environment
base::remove(list = ls())


# Import packages
source("Additional_Scripts/Load_Packages.R")


# Import shared functions
source("W1_Watershed_Demand/Scripts/Shared_Functions_Demand.R")


#### Script Execution ####


# Get the active watershed selection
source("W1_Watershed_Demand/Scripts/Watershed_Selection.R")


##### Watershed Boundary #####

# Get the watershed boundaries
wsBound <- getGIS(ws = ws, 
                  GIS_SHAREPOINT_BOOL = "IS_SHAREPOINT_PATH_WATERSHED_BOUNDARY",
                  GIS_FILE_PATH = "WATERSHED_BOUNDARY_DATABASE_PATH",
                  GIS_FILE_LAYER_NAME = "WATERSHED_BOUNDARY_LAYER_NAME")


##### Watershed Sub-Basins #####

# (e.g., LSPC catchments)


# If sub-basins have been specified for a watershed, read in that layer too
# Otherwise, set the variable as NULL


if (!is.na(ws$SUBBASIN_POLYGONS_DATABASE_PATH)) {
  
  subWS <- getGIS(ws = ws, 
                  GIS_SHAREPOINT_BOOL = "IS_SHAREPOINT_PATH_SUBBASIN_POLYGONS",
                  GIS_FILE_PATH = "SUBBASIN_POLYGONS_DATABASE_PATH",
                  GIS_FILE_LAYER_NAME ="SUBBASIN_POLYGONS_LAYER_NAME")
  
} else {
  
  subWS <- NULL
  
}


##### Demand Dataset PODs #####

# If the water rights in a watershed's demand dataset have been specified, 
# construct a geospatial layer for it using its spreadsheet of POD coordinates

# If no data is available yet, set this variable to NULL

if (!is.na(ws$POD_COORDINATES_SPREADSHEET_PATH) && !is.na(ws$POD_COORDINATES_REFERENCE_SYSTEM)) {
  
  pod <- getXLSX(ws = ws, 
                 SHAREPOINT_BOOL = "IS_SHAREPOINT_PATH_POD_COORDINATES_SPREADSHEET",
                 FILEPATH = "POD_COORDINATES_SPREADSHEET_PATH",
                 WORKSHEET_NAME = "POD_COORDINATES_WORKSHEET_NAME") %>%
    select(APPLICATION_NUMBER, POD_ID, LONGITUDE, LATITUDE) %>% unique() %>%
    mutate(LONGITUDE2 = LONGITUDE, LATITUDE2 = LATITUDE) %>%
    st_as_sf(coords = c("LONGITUDE2", "LATITUDE2"), crs = ws$POD_COORDINATES_REFERENCE_SYSTEM[1])
  
} else {
  
  pod <- NULL
  
}


##### NHD Flowlines #####

# If the watershed has associated NHD Flowlines 
# (or modified NHD flowlines, like in the case of LSPC watersheds),
# include them in the map

if (!is.na(ws$NHD_FLOWLINES_DATABASE_PATH)) {
  
  flowLines <- getGIS(ws,
                      "IS_SHAREPOINT_PATH_NHD_FLOWLINES",
                      "NHD_FLOWLINES_DATABASE_PATH",
                      "NHD_FLOWLINES_LAYER_NAME") |>
    st_zm()
  
} else {
  
  flowLines <- NULL
  
}


##### HUC-12 Boundaries #####

# Read in the HUC-12 boundaries from the "GIS_General" folder
load("W1_Watershed_Demand/Input/GIS_General/NHD_H_California_State_WBDHU12.RData") 

# This loads in the data as a variable called 'huc12'


# Set 'huc12' to match the coordinate system used by 'wsBound'
huc12 <- huc12 |>
  st_transform(st_crs(wsBound))


# Reduce the size of 'huc12' to only ones relevant to the watershed
huc12 <- huc12[st_intersects(st_buffer(wsBound, -5), huc12) %>%
                 unlist(), ]


##### Final Map #####

# Output a map using these components

print(mapview(huc12, alpha.regions = 0, col.regions = "black", color = "black", lwd = 3, layer = "HUC-12") +
        mapview(wsBound, col.regions = "lightgray", layer = "Boundary") +
        mapview(subWS, col.regions = "orange", lwd = 1, color = "black", layer = "Sub-Basins") +
        mapview(flowLines, color = "blue", layer = "Flow Lines") +
        mapview(pod, col.regions = "green", layer = "PODs"))

# By default, the watershed HUC-12 boundaries use thick black lines 
# (the fill color is made completely transparent, but it is still set to black so that the legend
#  shows the HUC-12 layer as black)

# The watershed boundaries colored light gray

# The watershed sub-basins or catchments are colored orange, with slightly thickened black outlines 

# The flowlines for the watershed are colored blue

# The watershed demand dataset PODs are colored green
