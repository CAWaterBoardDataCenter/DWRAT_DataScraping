/* PURPOSE: This script compare the WATER_RIGHT_STATUS field in the ewerims ewrims_flat_file_pod table
to the wr_app_claim_status field in the calwatrs annual reports table
-- Last Updated by Payman Alemi on 12/30/2026 */

USE role WB_STAFF_ACROLE;
USE DATABASE SWRCB_INTERNAL_PROD;
USE SCHEMA WR_CALWATRS_FLATFILES;

-- QUERY 1--Are water right statuses unique in Calwatrs?
Select distinct wr_app_claim_status from water_rights_and_claims order by wr_app_claim_status asc; --22 unique water rights statuses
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
Select * from calwatrs_rights where 
ewrims_status like 'Claimed' AND status_match = FALSE 
order by water_right_id asc;
--Returns 21,479 rows on 12/30/2026, handled differently in calwatrs; called Active or Inactive

Select distinct calwatrs_status from calwatrs_rights
where ewrims_status like 'Claimed' AND status_match = FALSE
order by calwatrs_status asc;


--CLAIMED - LOCAL OVERSIGHT RIGHTS
Select * from calwatrs_rights 
where ewrims_status like '%Oversight' and status_match = FALSE
order by water_right_id asc;
--Returns 1,852 rows on 12/30/2026; handled differently in calwatrs; called Active

Select distinct calwatrs_status from calwatrs_rights
where ewrims_status like '%Oversight' AND status_match = FALSE
order by calwatrs_status asc;


--CLOSED RIGHTS
Select * from calwatrs_rights where
ewrims_status like 'Closed';
--Returns 11 rows on 12/30/2026; 10 of the 11 records have a null calwatrs_status; 1 record has a calwatrs_status of "Inactive; 

--COMPLETED RIGHTS
Select * from calwatrs_rights where ewrims_status like 'Completed' order by water_right_id asc;

--How many water rights had a Completed status in eWRIMS?
Select * from swrcb_internal_prod.wr_ewrims.ewrims_flat_file 
where water_right_status like 'Completed' 
order by application_number asc; 
--87 records, all waste water change petitions
--
--INACTIVE RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Inactive' and status_match = FALSE
order by water_right_id asc;
--4 riparian claims and 1 court decree inactive in ewrims but active in calwatrs; confirm by directly checking the claims in the calwatrs GUI
    --S015960: re-activated in 2026
    --S017754: submitted an annual report in 2026
    --S020286: re-activated in 2025
    --S022306: submitted an annual report in 2026
    --S023368: submitted an annual report in 2026
--LICENSED RIGHTS
Select * from calwatrs_rights
where ewrims_status like 'Licensed' and status_match = FALSE
order by water_right_id asc;
/*47 differences between ewrims and calwatrs; all 47 records are revoked in calwatrs; 
Spot check 5 rights in the GUI to be sure:
    --A023591: revoked on 8/28/2025 per Calwatrs GUI
    --A024647: revoked voluntarily on 4/17/2026 per Calwatrs GUI 
    --A025238: revoked on 8/6/2026 per calwatrs GUI
    --A026097: revoked on 5/8/2026 
    --A027897: revoked on 12/31/2025 per
*/
--PENDING RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Pending' and status_match = FALSE
order by water_right_id asc;
/*Returns 999 rows on 12/30/2026; the status "Pending" does not exist in Calwatrs. Instead the rights are
split among Active, Cancelled, Draft, Permitted, Registered, Rejected, Submitted - Pending Acceptance statuses
 */

Select distinct calwatrs_status from calwatrs_rights
where ewrims_status like 'Pending' AND status_match = FALSE
order by calwatrs_status asc;

--PERMITTED RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Permitted' and status_match = FALSE
order by water_right_id asc;
--Returns 18 records on 12/30/2026--2 rights were licensed and 16 revoked
/* Spot check the 2 licensed rights and 3 revoked rights in Calwatrs GUI to ensure accuracy 
    A017149: Licensed on 3/20/2026 per GUI
    A019510: Licensed on 10/13/2025 per GUI
    A018030: Revoked on 5/1/2026 per GUI
    A018031: Revoked on 5/1/2026 per GUI
    A018038: Revoked on 5/1/2026 per GUI
*/

--REGISTERED RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Registered' and status_match = FALSE
order by water_right_id asc; --returns 54 records on 12/30/2026; all 54 records are revoked in calwatrs
/*Spot checked 5 revoked rights in Calwatrs GUI to ensure accuracy--all were accurate
    H500786-- revoked on 10/31/2025 per GUI
    H500790--revoked on 5/7/2026 per GUI
    H500844--revoked on 4/14/2026 per GUI
    H501038--revoked on 8/14/2026 per GUI
    H501146--revoked on 12/8/2025 per GUI
*/
--REJECTED RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Rejected' and status_match = FALSE
order by water_right_id asc;
--Returns 1 record: A031256 alone on 12/30/2026; rejected in ewrims but active in calwatrs

--REVOKED RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Revoked' and status_match = FALSE
order by water_right_id asc;
/*Returns 14 records on 12/30/2026 that are approved or licensed in calwatrs, but revoked in ewrims; spot checked 5,
    which confirmed database accuracy:
A001906--Licensed per calwatrs gui in 2026
A014390- Active in calwatrs gui in 2026
A014916--Activated in calwatrs gui in 2025
A015728--Active in calwatrs gui in 2026
A017506--Active
 */
--WITHDRAWN RIGHTS
Select * from calwatrs_rights 
where ewrims_status like 'Withdrawn'
order by water_right_id asc;
--0 rights with a status of withdrawn were transferred to Calwatrs as of 12/30/2026
Select * from swrcb_internal_prod.wr_ewrims.ewrims_flat_file 
where water_right_status like 'Withdrawn'
--6 withdrawn "rights" in ewrims; all of which were wastewater change petitions
