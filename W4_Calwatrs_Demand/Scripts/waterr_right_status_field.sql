/* PURPOSE: This script compare the WATER_RIGHT_STATUS field in the ewerims ewrims_flat_file_pod table
to the wr_app_claim_status field in the calwatrs annual reports table
-- Last Updated by Payman Alemi on 12/29/2026 */

USE role WB_STAFF_ACROLE;
USE DATABASE SWRCB_INTERNAL_PROD;
USE SCHEMA WR_CALWATRS_FLATFILES;

-- QUERY 1--Are water right statuses unique in Calwatrs?
CREATE OR REPLACE TEMP TABLE calwatrs_unique_rights AS
Select distinct
wr_app_claim_name as right_ID,
count(distinct wr_app_claim_status) as status_count,
from swrcb_internal_prod.wr_calwatrs_flatfiles.annual_reports
group by wr_app_claim_name
having count(distinct wr_app_claim_status) >  1; --there is just 1 unique status per water right

select * from calwatrs_unique_rights
order by status_count;

--There is only 1 non-null status per right

--QUERY 2: Compare water right statuses in ewrims vs calwatrs
CREATE OR REPLACE TEMP TABLE calwatrs_unique_rights AS
Select distinct
 swrcb_internal_prod as right_ID,
wr_app_claim_type,
wr_app_subtype,
wr_app_claim_status as calwatrs_right_status
from swrcb_internal_prod.wr_calwatrs_flatfiles.annual_reports
where wr_app_claim_status is not null; 

CREATE OR REPLACE TEMP TABLE status_counts AS
Select 
calwatrs.right_id,
calwatrs.calwatrs_right_status,
calwatrs.wr_app_claim_type,
calwatrs.wr_app_subtype,
ewrims.WATER_RIGHT_STATUS,
calwatrs_right_status is not distinct from ewrims.WATER_RIGHT_STATUS as status_match
from calwatrs_unique_rights as calwatrs
inner join swrcb_internal_prod.wr_ewrims.ewrims_flat_file as ewrims
    on ewrims.application_number = calwatrs.right_id;


--Unique Statuses in ewrims vs calwatrs
select distinct water_right_status from swrcb_internal_prod.wr_ewrims.ewrims_flat_file order by water_right_status asc; --17 statuses
Select distinct calwatrs_right_status from calwatrs_unique_rights order by calwatrs_right_status asc;  7 statuses

--How many false hits do we get for STATUS_MATCH?
Select count(*) from status_counts where status_match = FALSE; --Returns 28,570 records
--handled differently in calwatrs; called Active 

Select * from status_counts where status_match = FALSE;

Select distinct
wr_app_claim_name,
wr_app_claim_status
from  swrcb_internal_prod.WR_CALWATRS_FLATFILES.annual_reports
where wr_app_claim_name IN ('A001389', 'A005178', 'A013105')