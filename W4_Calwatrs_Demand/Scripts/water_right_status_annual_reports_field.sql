/* PURPOSE: This script compare the WATER_RIGHT_STATUS field in the ewerims ewrims_flat_file_pod table
to the wr_app_claim_status field in the calwatrs annual reports table
-- Last Updated by Payman Alemi on 12/30/2026 */

USE role WB_STAFF_ACROLE;
USE DATABASE SWRCB_INTERNAL_PROD;
USE SCHEMA WR_CALWATRS_FLATFILES;

-- QUERY 1--Are water right statuses unique in Calwatrs?
Select distinct wr_app_claim_status from water_rights_and_claims; --22 unique water rights statuses
USE SCHEMA WR_EWRIMS; 
Select distinct water_right_status from swrcb_internal_prod.wr_ewrims.ewrims_flat_file; --17 unique water rights statuses

--QUERY 2: Compare Water Rights Statuses in eWRIMS vs Calwatrs
CREATE or REPLACE TEMP TABLE calwatrs_rights AS
Select distinct
wr_app_claim_name as water_right_id,
wr_app_claim_type as calwatrs_type,
wr_app_subtype as calwatrs_subtype,
wr_app_claim_status as calwatrs_status,
ewrims.water_right_type as ewrims_type,
ewrims.water_right_status as ewrims_status,
calwatrs_status is not distinct from ewrims.water_right_status as status_match

from swrcb_internal_prod.wr_calwatrs_flatfiles.water_rights_and_claims as calwatrs
inner join swrcb_internal_prod.wr_ewrims.ewrims_flat_file  as ewrims
    on ewrims.application_number = calwatrs.wr_app_claim_name;

Select * from calwatrs_rights order by water_right_id asc; --Returns 64,596 water rights
Select * from calwatrs_rights where status_match = FALSE order by water_right_id asc; --Returns 29,783 rows on 12/30/2026

--ADJUDICATED RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Adjudicated' order by water_right_id asc;
--Returns 26 rights on 12/30/2026, perfect match between ewrims and calwatrs

--CANCELLED RIGHTS
Select * from calwatrs_rights where 
ewrims_status like 'Cancelled' AND status_match = FALSE 
order by water_right_id asc;
--Returns 0 rights on 12/30/2026, perfect match between ewrims and calwatrs

--CLAIMED RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Claimed' order by water_right_id asc;
--CLAIMED - LOCAL OVERSIGHT RIGHTS
Select * from calwatrs_rights where ewrims_status like '%Oversight' order by water_right_id asc;
--CLOSED RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Closed' order by water_right_id asc;
--COMPLETED RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Completed' order by water_right_id asc;
--INACTIVE RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Inactive' order by water_right_id asc;
--LICENSED RIGHTS

--PENDING RIGHTS
--PERMITTED RIGHTS
--REGISTERED RIGHTS
--REJECTED RIGHTS
--REVOKED RIGHTS
--WITHDRAWN RIGHTS
