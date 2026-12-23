-- =====================================================================================
-- CalWATRS vs eWRIMS flat-file coordinates for the PODs in Calwatrs_pod_corrections.xlsx
-- (sheet Corrected_PODs, 47 PODs). One row per POD: WATERSHED, APPLICATION_NUMBER, POD_ID,
-- CalWATRS lat/long (GEOSPATIAL_RELATIONSHIPS) and eWRIMS lat/long (EWRIMS_FLAT_FILE_POD).
--
-- LAT_LON_MATCH compares the two flat files using a 30 meter threshold:
--   SAME                        the two points are within 30 m of each other
--   DIFFERENT: LAT              more than 30 m apart, from the latitude difference
--   DIFFERENT: LONG             more than 30 m apart, from the longitude difference
--   DIFFERENT: LAT + LONG       more than 30 m apart, latitude and longitude both differ
--   POD NOT FOUND: CalWATRS / eWRIMS / BOTH
--                               the APPLICATION_NUMBER + POD_ID pair is not in that flat file
--                               (check the POD_ID in the workbook)
-- LAT_DIFF_M / LONG_DIFF_M: how many meters of the difference come from latitude / longitude.
--
-- Distance: Snowflake's HAVERSINE(lat1, lon1, lat2, lon2) returns the great-circle distance
-- along the Earth's surface in KILOMETERS; it is multiplied by 1000 to get meters. It handles
-- the fact that a degree of longitude is shorter than a degree of latitude (1 deg latitude
-- ~111 km; 1 deg longitude ~111 km x cos(latitude), ~85 km at 40 N).
--
-- Why 30 m:
--   * Same rule as the LOCATION check in ewrims_vs_calwatrs_differences.sql, so the two agree.
--   * Precision: eWRIMS often stores 4 decimal places (0.0001 deg = ~11 m of latitude,
--     ~8.5 m of longitude), CalWATRS 6-8. The same point can therefore differ by up to
--     ~7 m from rounding alone; for these PODs same-location pairs are 0-7 m apart.
--     30 m is well above that noise, so SAME / DIFFERENT is not driven by rounding.
--   * Most real corrections in the workbook move a POD 50 m to 61 km, well above 30 m.
--   Limitation: corrections smaller than 30 m cannot be detected (in the workbook:
--   S027520 0 m, H503707 3 m, S019254 4 m, S021756 15 m, A031468 27 m).
--
-- If the workbook gets new PODs, add them to the pods list below.
-- =====================================================================================
USE ROLE WB_STAFF_ACROLE;
USE SECONDARY ROLES ALL;
USE WAREHOUSE DWR_WH;

WITH pods (WATERSHED, APPLICATION_NUMBER, POD_ID) AS (
    SELECT * FROM VALUES
        -- Russian
        ('Russian', 'C005834', '39729'),
        ('Russian', 'S022342', '58918'),
        -- Mattole
        ('Mattole', 'H503707', '74021'),
        ('Mattole', 'S019430', '59113'),
        ('Mattole', 'S019521', '56985'),
        ('Mattole', 'S027496', '70709'),
        ('Mattole', 'A020155', '8927'),
        ('Mattole', 'D032319', '63664'),
        ('Mattole', 'D033004', '75488'),
        ('Mattole', 'S019254', '59311'),
        ('Mattole', 'S021756', '58153'),
        ('Mattole', 'S023551', '61056'),
        ('Mattole', 'S023552', '61057'),
        ('Mattole', 'S023553', '61058'),
        ('Mattole', 'S023554', '61059'),
        ('Mattole', 'S024446', '62905'),
        ('Mattole', 'S025333', '65546'),
        ('Mattole', 'S026882', '69480'),
        ('Mattole', 'S027520', '70756'),
        -- San Lorenzo
        ('San Lorenzo', 'A004667', '43453'),
        ('San Lorenzo', 'A031468', '16506'),
        ('San Lorenzo', 'S017466', '56112'),
        ('San Lorenzo', 'S019441', '59144'),
        ('San Lorenzo', 'S009732', '19338'),
        ('San Lorenzo', 'S013096', '43548'),
        ('San Lorenzo', 'S019973', '57164'),
        ('San Lorenzo', 'S019976', '57166'),
        -- Big Creek
        ('Big Creek', 'A020817', '36045'),
        ('Big Creek', 'A028078', '27053'),
        ('Big Creek', 'A028078', '6904'),
        -- San Gregorio Creek
        ('San Gregorio Creek', 'A006498', '6077'),
        ('San Gregorio Creek', 'A013876', '29164'),
        ('San Gregorio Creek', 'A016498', '6158'),
        ('San Gregorio Creek', 'A016498', '6159'),
        ('San Gregorio Creek', 'A020266', '1417'),
        ('San Gregorio Creek', 'A025748', '10406'),
        ('San Gregorio Creek', 'A028808', '7084'),
        ('San Gregorio Creek', 'S000639', '37031'),
        -- Pescadero Creek
        ('Pescadero Creek', 'S009553', '37273'),
        ('Pescadero Creek', 'S015188', '34162'),
        ('Pescadero Creek', 'S009555', '8602'),
        ('Pescadero Creek', 'S009584', '38856'),
        ('Pescadero Creek', 'S009654', '42484'),
        ('Pescadero Creek', 'S011145', '33238'),
        ('Pescadero Creek', 'S013407', '14819'),
        ('Pescadero Creek', 'S013825', '14950'),
        ('Pescadero Creek', 'S015187', '40069')
),
cw AS (   -- CalWATRS flat file (a POD linked as both diversion and storage has 2 rows: averaged)
    SELECT UPPER(TRIM(WR_APP_CLAIM_NAME)) AS APPLICATION_NUMBER,
           REGEXP_REPLACE(TRIM(TO_VARCHAR(POLY_LEGACYNAME)), '\\.0$', '') AS POD_ID,
           AVG(TRY_TO_DOUBLE(TO_VARCHAR(POLY_LATITUDE)))  AS CW_LAT,
           AVG(TRY_TO_DOUBLE(TO_VARCHAR(POLY_LONGITUDE))) AS CW_LON
    FROM SWRCB_INTERNAL_PROD.WR_CALWATRS_FLATFILES.GEOSPATIAL_RELATIONSHIPS
    WHERE COALESCE(GR_ISDELETED, FALSE) = FALSE
    GROUP BY 1, 2
),
ew AS (   -- eWRIMS flat file (one row per POD; averaged in case of repeats)
    SELECT UPPER(TRIM(APPLICATION_NUMBER)) AS APPLICATION_NUMBER,
           TO_VARCHAR(TRY_TO_NUMBER(TO_VARCHAR(POD_ID))) AS POD_ID,
           AVG(TRY_TO_DOUBLE(TO_VARCHAR(LATITUDE)))  AS EW_LAT,
           AVG(TRY_TO_DOUBLE(TO_VARCHAR(LONGITUDE))) AS EW_LON
    FROM SWRCB_INTERNAL_PROD.WR_EWRIMS.EWRIMS_FLAT_FILE_POD
    GROUP BY 1, 2
),
cmp AS (
    SELECT p.WATERSHED, p.APPLICATION_NUMBER, p.POD_ID,
           cw.CW_LAT, cw.CW_LON,
           ew.EW_LAT, ew.EW_LON,
           HAVERSINE(cw.CW_LAT, cw.CW_LON, ew.EW_LAT, ew.EW_LON) * 1000 AS DIST_M,
           HAVERSINE(cw.CW_LAT, cw.CW_LON, ew.EW_LAT, cw.CW_LON) * 1000 AS LAT_DIFF_M,    -- latitude only
           HAVERSINE(cw.CW_LAT, cw.CW_LON, cw.CW_LAT, ew.EW_LON) * 1000 AS LONG_DIFF_M    -- longitude only
    FROM pods p
    LEFT JOIN cw ON cw.APPLICATION_NUMBER = p.APPLICATION_NUMBER AND cw.POD_ID = p.POD_ID
    LEFT JOIN ew ON ew.APPLICATION_NUMBER = p.APPLICATION_NUMBER AND ew.POD_ID = p.POD_ID
)
SELECT WATERSHED, APPLICATION_NUMBER, POD_ID,
       CW_LAT, CW_LON,
       EW_LAT, EW_LON,
       ROUND(LAT_DIFF_M, 1)  AS LAT_DIFF_M,
       ROUND(LONG_DIFF_M, 1) AS LONG_DIFF_M,
       CASE
           WHEN CW_LAT IS NULL AND EW_LAT IS NULL THEN 'POD NOT FOUND: BOTH'
           WHEN CW_LAT IS NULL                    THEN 'POD NOT FOUND: CalWATRS'
           WHEN EW_LAT IS NULL                    THEN 'POD NOT FOUND: eWRIMS'
           WHEN DIST_M <= 30                      THEN 'SAME'
           WHEN LAT_DIFF_M  > 30 AND LONG_DIFF_M <= 30 THEN 'DIFFERENT: LAT'
           WHEN LONG_DIFF_M > 30 AND LAT_DIFF_M  <= 30 THEN 'DIFFERENT: LONG'
           ELSE 'DIFFERENT: LAT + LONG'
       END AS LAT_LON_MATCH
FROM cmp
ORDER BY WATERSHED, APPLICATION_NUMBER, POD_ID;
