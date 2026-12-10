
# Connect to the CalWATRS database


base::remove(list = ls())


source("Additional_Scripts/Load_Packages.R")

source("Shared_Scripts/!Shared_Functions_Importer.R")



conn <- DBI::dbConnect(drv = odbc::odbc(), 
                       dsn = "snowflake", 
                       server = getFromMasterControl("CALWATRS_DATABASE_SERVER"), 
                       Trusted_Connection = "True", 
                       authenticator = "externalbrowser",
                       database = getFromMasterControl("CALWATRS_DATABASE_NAME"),
                       schema = getFromMasterControl("CALWATRS_DATABASE_SCHEMA"),
                       warehouse = getFromMasterControl("CALWATRS_DATABASE_WAREHOUSE"))
