# This script contains the fully automated procedure for the supply and demand
# components of the Russian River watershed's modeling workflow

# This is the "v2" process that relies on the updated RRIHM and SRPHM models
# SDA transitioned to using these models for the Russian River in 2026


#### Setup ####

# Clear the environment first
base::remove(list = ls())


# Check the working directory
if ("DWRAT_DataScraping.Rproj" %notin% list.files()) {
  stop("Please use \"DWRAT_DataScraping.Rproj\"")
}


# Import packages next

# Install 'renv' if it's not already present
source("Additional_Scripts/Project_Setup.R")


source("Additional_Scripts/Load_Packages.R")

#### Scripts ####


##### User Inputs #####

# Please open the following script and update it:
"CTR_001_Set_Start_and_End_Dates.R"


##### Process Pre-Check #####

# Check if updates are required for the models' core DAT and Precipitation files
source("W2_Russian_River/Scripts/HLP_008_Update_Main_DAT_and_Historic_Precip_Files.R")


##### Web Scraping #####

# Specify the start and end dates of the data scraping procedure in this script:
# "CTR_001_Set_Start_and_End_Dates.R"


# Once that script has been set, data from the following sources will be scraped:
#   (*) PRISM
#   (*) NOAA
#   (*) RAWS
#   (*) CIMIS
#   (*) CDEC (precipitation)


source("W2_Russian_River/Scripts/RRW_001_PRISM_HTTP_Scraper.R")

source("W2_Russian_River/Scripts/RRW_002_NOAA_API_Scraper.R")

source("W2_Russian_River/Scripts/RRW_003_RAWS_HTTP_Scraper.R")

source("W2_Russian_River/Scripts/RRW_004_CIMIS_API_Scraper.R")

source("W2_Russian_River/Scripts/RRW_005_CDEC_API_Scraper.R")


##### Archive Directory Setup #####

# Prepare the output directory for the workflow model runs
source("W2_Russian_River/Scripts/RRW_v2_006_Setup_Output_Directory.R")


##### SRPHM #####

# Process PRISM data for SRPHM
source("W2_Russian_River/Scripts/RRW_v2_007_Process_SRP_Weather_Data.R")


# Setup the temporary SRPHM model location
source("W2_Russian_River/Scripts/RRW_v2_008_Setup_SRP_Model.R")


# Generate the input DAT file for SRPHM
source("W2_Russian_River/Scripts/RRW_v2_009_Finalize_SRP_Input.R")


# Run SRPHM
source("W2_Russian_River/Scripts/RRW_v2_010_Run_SRP.R")


# Store key outputs and clear out the copied model files
source("W2_Russian_River/Scripts/RRW_v2_011_SRP_Cleanup.R")


# Compare model streamflow values to actual data
source("W2_Russian_River/Scripts/RRW_v2_012_Compare_SRPHM_Output_to_USGS_Gage.R")


#### RRIHM ####

# Setup the temporary RRIHM model location
source("W2_Russian_River/Scripts/RRW_v2_013_Setup_RRIHM_Model.R")


# Update the Mark West Creek DAT file that is input into modflow
source("W2_Russian_River/Scripts/RRW_v2_014_Update_Mark_West.R")


# Process the downloaded weather data for use in RRIHM
source("W2_Russian_River/Scripts/RRW_v2_015_Process_RRIHM_Weather_Data.R")


# Generate the main DAT file for RRIHM
# (But this is not the final adjustment made to the RRIHM inputs)
source("W2_Russian_River/Scripts/RRW_v2_016_Finalize_RRIHM_Weather_Input.R")


# The final DAT files that must be adjusted are related to lake releases
# (CDEC streamflow data will be integrated into these files)
source("W2_Russian_River/Scripts/RRW_v2_017_Update_Lake_Releases.R")


# Run RRIHM
source("W2_Russian_River/Scripts/RRW_v2_018_Run_RRIHM.R")


# Archive important files and clean up 
source("W2_Russian_River/Scripts/RRW_v2_019_RRIHM_Cleanup.R")


# Create plots of the model streamflow
source("W2_Russian_River/Scripts/RRW_v2_020_Plot_RRIHM_Streamflow.R")


# Compare model outputs to actual streamflow data
source("W2_Russian_River/Scripts/RRW_v2_021_Compare_RRIHM_Output_to_USGS_Gage.R")


##### Raw Flows #####


# Generate the raw supply input for DWRAT
source("W2_Russian_River/Scripts/RRW_v2_022_Generate_Raw_Flows.R")


##### DWRAT #####


# Ensure that Anaconda and a "paradigm-dwrat" environment are present
source("W2_Russian_River/Scripts/RRW_018_DWRAT_Precheck.R")


# Prepare the input files for DWRAT and setup the Paradigm DWRAT script
source("W2_Russian_River/Scripts/RRW_019_Finalize_DWRAT_Inputs.R")


# Run DWRAT
source("W2_Russian_River/Scripts/RRW_020_Run_DWRAT.R")


# Perform final post-processing steps
source("W2_Russian_River/Scripts/RRW_021_DWRAT_Cleanup.R")


#### Extra Scripts ####

# Generate a batch file for ease of future use
generate_workflow_bat("W2_Russian_River/Scripts/MSTR_v2_RRW_AUTO.R",
                      "RR_v2",
                      "W2_Russian_River/Scripts/HLP_007_Archive_Log_File.R")
