/* PURPOSE: This script compare the MERIDIAN field in eWRIMS to the POLY_MERIDIAN field in Calwatrs
-- Last Updated by Payman Alemi on 12/23/2026 */


USE role WB_STAFF_ACROLE;

USE DATABASE SWRCB_INTERNAL_TEST;

--SCRIPT 1: Compare just the Mattole dataset in ewrims vs calwatrs
Select 
sda.application_number,
sda.pod_id,
ewrims.meridian,
ewrims.township_number,
ewrims.township_direction,
ewrims.range_direction,
ewrims.meridian,
calwatrs.gr_id,
calwatrs.poly_township_number,
calwatrs.poly_township_direction,
calwatrs.poly_range_number,
calwatrs.poly_range_direction,
calwatrs.poly_meridian

from swrcb_internal_test.wr_calwatrs_flatfiles.geospatial_relationships as calwatrs
inner join swrcb_internal_test.wr_supply_and_demand.sda_demand_pod_subbasin as sda 
    on sda.pod_id = calwatrs.poly_legacyname
inner join swrcb_internal_prod.wr_ewrims.ewrims_flat_file_pod as ewrims
    on ewrims.POD_ID = sda.pod_id
where 
calwatrs.gr_status = 'Active'
AND calwatrs.gr_feature_type = 'Point of Diversion';

--All 308 meridians in the Mattole dataset match

/* SCRIPT 2: Compare the poly_meridian to the meridian for all active calwatrs PODs  */

USE SCHEMA WR_CALWATRS_FLATFILES;
CREATE OR REPLACE TEMP TABLE active_pods AS
Select 
ewrims.application_number,
ewrims.pod_id,

ewrims.township_number,
ewrims.township_direction,
ewrims.range_direction,
trim(ewrims.meridian) as ewrims_meridian,
calwatrs.gr_id,
calwatrs.poly_township_number,
calwatrs.poly_township_direction,
calwatrs.poly_range_number,
calwatrs.poly_range_direction,
trim(calwatrs.poly_meridian) as calwatrs_poly_meridian,

replace(trim(ewrims.meridian), 'Mount Diablo', 'Mt Diablo')
    is not distinct from
    replace(trim(calwatrs.poly_meridian), 'Mount Diablo', 'Mt Diablo') as meridian_match

from swrcb_internal_test.wr_calwatrs_flatfiles.geospatial_relationships as calwatrs
inner join swrcb_internal_prod.wr_ewrims.ewrims_flat_file_pod as ewrims
    on ewrims.POD_ID = calwatrs.poly_legacyname
where 
calwatrs.gr_status = 'Active'
AND calwatrs.gr_feature_type = 'Point of Diversion';


--Grab only the records where Meridian_Match is false
Select count(*) as false_count from active_pods
where meridian_match = false;
--Returns 2,263 false records

--How many of the false records are null in ewrims? How many are null in calwatrs?
Select count(*) from active_pods
where meridian_match = false 
AND (ewrims_meridian is null or calwatrs_poly_meridian is null); --2187 false records due to nulls in ewrims OR calwatrs

--Evaluate the false records NOT due to nulls--export to Excel to evaluate against the original water rights records as the source of truth
Select * from active_pods
where meridian_match = false   
and ewrims_meridian is NOT null 
and calwatrs_poly_meridian is not null;

