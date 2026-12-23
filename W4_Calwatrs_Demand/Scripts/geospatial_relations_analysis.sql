/*PURPOSE:-------------------------------------------------------------------
# This script analyzes the geospatial_relationships table in the WR_CALWATRS_FLATFILES schema
# Last Updated By: Payman Alemi on 11/16/2026 */

USE role swrcb_internal_test_wr_supply_and_demand_r_acrole;
DESC swrcb_internal_prod.wr_calwatrs_flatfiles.geospatial_relationships;


Select 
GR.GR_NAME,
GR.GR_FEATURE_TYPE
from swrcb_internal_prod.wr_calwatrs_flatfiles.Geospatial_Relationships as GR
PIVOT
(SUM(GR_NAME)
	FOR GR_FEATURE_TYPE IN
	('Point of Diversion', 'Point of Rediversion',
	'Point of Storage', 'Place of Storage')
) 