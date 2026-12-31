# This script loads in all packages used by every script in the repository
# (constructed by checking the output of the `dependencies` function from `renv`)

# The order in which scripts are loaded matters
# (some packages' functions mask other packages' functions)

# All scripts can rely on this script to call packages in order to remove
# the risk of inconsistent script behavior due to function masking


# In addition, this script will load in the custom "SDA" package
# (stored under the "Package" folder)


#### Environment Management ####
library(renv)

#### Data Plotting ####
library(scales)
library(ggrepel)

#### Data Wrangling ####
library(data.table)
library(tidyverse)
library(janitor)

#### XLSX Operations ####
library(openxlsx)
library(readxl)
library(writexl)
library(openxlsx2)
library(encharter)

#### Web Requests ####
library(httr)
library(rvest)
library(RSelenium)
library(wdman)
library(netstat)
library(binman)
library(jsonlite)

#### GIS ####
library(sf)
library(stars)
library(lwgeom)
library(mapview)
library(webshot)
library(polylabelr)
library(colorspace)
library(leaflet)
library(leafem)
library(arcgis)
library(units)

#### Databases ####
library(odbc)
library(DBI)

#### Miscellaneous ####
library(cli)            # Command line colors
library(fs)             # File and directory management
library(SPEI)           # Standard Precipitation Index (SPI)

#### Custom Package ####
library(devtools)
library(roxygen2)

# Use another script to load the "SDA" package
source("Additional_Scripts/Custom_Package_Setup.R")

#### Package-Related Configuration ####

# Set the default mapview basemaps to avoid using CartoDB (Positron and DarkMatter)
options("mapviewBasemaps" = 
          c("Stadia.AlidadeSmooth","Stadia.AlidadeSmoothDark",
            "OpenStreetMap", "Esri.WorldImagery", "OpenTopoMap"))
