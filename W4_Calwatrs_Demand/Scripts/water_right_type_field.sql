/* PURPOSE: This script compare the water right type field in the ewerims ewrims_flat_file_pod table
to the wr_app_claim_type field in the calwatrs annual reports table
-- Last Updated by Payman Alemi on 12/29/2026 */

USE role WB_STAFF_ACROLE;
USE DATABASE SWRCB_INTERNAL_TEST;
USE SCHEMA WR_CALWATRS_FLATFILES;
CREATE OR REPLACE TEMP TABLE active_pods AS
Select distinct
application_number,
ewrims.water_right_type,
calwatrs.wr_app_claim_type

from swrcb_internal_test.wr_calwatrs_flatfiles.annual_reports as calwatrs
inner join swrcb_internal_prod.wr_ewrims.ewrims_flat_file_pod as ewrims
    on ewrims.application_number = calwatrs.wr_app_claim_name;

select distinct water_right_type from active_pods order by water_right_type asc;

--Adjudicated rights in ewrims vs calwatrs
Select top 10
application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like 'Adjudicated%';
 --Was adjudicated called a "null" in Calwatrs?

--State Filings
 Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like '%State Filing%';
 --Was appropriative (state filing) intentionally changed to appropriative

 --Federal Claims
 Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like 'Federal Claims%';
 --changed to Other?

 --Federal stockponds
 Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like 'Federal Stockponds%';
 --Grouped with Registration?

 -- Groundwater Recordation
  Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like '%Recordation%';
 --Appears as null values 

 -- Registration Cannabis, Irrigation, Livestock, Domestic
   Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like '%Registration%';
 --All appear as registrations

 -- Statement
   Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like '%Statement%';
--Broken down into riparians Pre- 1914 appropriatives

 -- Stockpond
   Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like 'Stockpond%';
--Re-assigned as Registrations


 -- Temporary Permit
   Select application_number, water_right_type, wr_app_claim_type
 from active_pods where water_right_type like 'Temporary Permit%';
 --Re-assigned as appropriative