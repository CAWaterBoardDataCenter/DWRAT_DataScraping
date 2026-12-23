-- =====================================================================================
-- CalWATRS vs eWRIMS POD location check (Active CalWATRS PODs, differences only)
--
-- What it does
--   For every CalWATRS POD that came from eWRIMS (GEOSPATIAL_RELATIONSHIPS rows with an
--   application number and a POLY_LEGACYNAME = eWRIMS POD_ID), it:
--     1. checks whether the CalWATRS lat/long itself is wrong      -> CW_LOCATION_CHECK
--     2. runs the same checks on the eWRIMS lat/long               -> EW_LOCATION_CHECK
--     3. compares the CalWATRS and eWRIMS points (30 m threshold)   -> LOCATION_MATCH
--   One row per APPLICATION_NUMBER + POD_ID. PODs with a CalWATRS problem are listed first.
--   DIFFERENCES ONLY: PODs whose location is OK in both systems and within 30 m (SAME) are
--   left out (WHERE line in the detail CTE; comment it out to see all PODs).
--
-- OUTPUT (two result tables; use Run All, then pick each result in the Snowsight
-- results panel / query history)
--   The first column, OUTPUT, says which table you are looking at ('DETAILED' / 'SUMMARY').
--   1. DETAILED (STATEMENT 1): one row per POD with the lat/longs and the three checks.
--   2. SUMMARY (STATEMENT 2): one row per combination of CW_LOCATION_CHECK, CW_ROWS_AFFECTED
--      (ALL ROWS / SOME ROWS of the POD's CalWATRS rows are wrong), EW_LOCATION_CHECK and
--      LOCATION_MATCH, with N_PODS and N_APPLICATIONS, plus a TOTAL row. It is built from
--      result 1, so it must run right after it.
--
-- CW_LOCATION_CHECK / EW_LOCATION_CHECK (checked in this order; the first that applies wins)
--   WRONG: NO LAT/LONG           latitude or longitude is empty (NULL)
--   WRONG: 0,0                   latitude = 0 and longitude = 0 (placeholder, "Null Island"
--                                off the coast of Africa)
--   WRONG: LAT OR LONG IS 0      only one of the two is 0
--   WRONG: LAT/LONG SWAPPED      latitude looks like a California longitude (-125 to -114)
--                                and longitude looks like a California latitude (32 to 43)
--   WRONG: LONG IS POSITIVE      longitude between 114 and 125 (the minus sign is missing;
--                                California longitudes are all negative)
--   WRONG: SACRAMENTO PLACEHOLDER  the point is within 50 m of 38.581905, -121.491987
--                                (downtown Sacramento, ~CalEPA building). This is a default
--                                location, not a real POD: in Dec 2026 ~2,150 applications
--                                shared it, and eWRIMS had no lat/long for any of them.
--   WRONG: OUTSIDE CALIFORNIA    the point is outside California's lat/long box:
--                                latitude 32.5 to 42.1, longitude -124.5 to -114.1
--                                (California spans ~32.53 to 42.00 N, ~124.41 to 114.13 W).
--                                A box is fast and catches gross errors (Mexico, Oregon
--                                north of 42.1, far offshore, other states/continents), but
--                                it is a rectangle, not the state outline: points in the
--                                corners of the box (e.g. western Nevada near Reno / Carson
--                                City, ocean west of the coast) still pass as OK.
--   CHECK: CalWATRS ROWS DISAGREE  (CW only) the POD has more than one good CalWATRS row
--                                (e.g. diversion + storage + rediversion) and those rows are
--                                more than 30 m apart (e.g. a reservoir mapped away from
--                                the diversion). CW_LAT / CW_LON and DIST_M then use the
--                                AVERAGE of the rows, a midpoint that is not a real location;
--                                CW_ROWS_DETAIL lists each row as
--                                  feature type (POD name): lat, long = X m from eWRIMS
--                                (filled in when the rows disagree, and for every POD whose
--                                LOCATION_MATCH is DIFFERENT, so each row's distance from
--                                eWRIMS is visible)
--   OK                           none of the above
--
--   A POD can have several CalWATRS rows (one per feature type). Each row is checked on its
--   own. If rows are wrong in different ways, all problems are listed, e.g.
--   "WRONG: 0,0 + SACRAMENTO PLACEHOLDER". If only some rows are wrong, the label says how
--   many, e.g. "WRONG: 0,0 (1 of 3 rows)", and CW_LAT / CW_LON is the average of the good rows only
--   (so a 0,0 row never drags the average somewhere else). If all rows are wrong, the
--   label has no "(x of y rows)" and CW_LAT / CW_LON shows the wrong value as stored.
--   So a POD can be "WRONG: 0,0 (1 of 3 rows)" and still SAME: its good rows match eWRIMS,
--   but it has an extra bad CalWATRS row that should be fixed or removed.
--   CW_WRONG_ROWS lists each bad row as  feature type (POD name): lat, long.
--
-- LOCATION_MATCH (CalWATRS vs eWRIMS, 30 m threshold, using the good CalWATRS rows)
--   SAME                         the two points are within 30 m of each other
--   DIFFERENT                    more than 30 m apart (DIST_M shows how far). This does not
--                                by itself say which system is wrong: a CalWATRS correction
--                                (see check_sda_corrected_pods_in_flat_file.sql) also shows
--                                up as DIFFERENT
--   CANNOT COMPARE               no good CalWATRS row, or the eWRIMS location is WRONG
--   NOT IN eWRIMS                the APPLICATION_NUMBER + POD_ID is not in the eWRIMS flat file
--
-- Distance: Snowflake's HAVERSINE(lat1, lon1, lat2, lon2) returns the great-circle distance
-- in KILOMETERS; it is multiplied by 1000 to get meters (DIST_M).
-- Why 30 m: same rule as the LOCATION check in ewrims_vs_calwatrs_differences.sql.
-- eWRIMS often stores 4 decimals (0.0001 deg = ~11 m latitude, ~8.5 m longitude) and CalWATRS
-- 6-8, so the same point can differ by up to ~7 m from rounding alone; 30 m is well above
-- that noise.
--
-- Scope / notes
--   * ACTIVE CalWATRS rows only (GR_STATUS = 'Active'), same as the main differences SQL;
--     Inactive and Draft rows and deleted rows (GR_ISDELETED) are excluded. To include all
--     statuses, comment out the GR_STATUS line in the cw_raw CTE.
--   * CalWATRS PODs without a POLY_LEGACYNAME (created in CalWATRS, not migrated from eWRIMS)
--     cannot be matched to eWRIMS and are not included.
--   * eWRIMS PODs that are missing from CalWATRS are not included.
--   * The CalWATRS flat file may lag behind edits made in the CalWATRS app (seen for the
--     corrected PODs in Calwatrs_pod_corrections.xlsx); confirm in the app before correcting.
-- =====================================================================================
USE ROLE WB_STAFF_ACROLE;
USE SECONDARY ROLES ALL;
USE WAREHOUSE DWR_WH;

-- #####################################################################################
-- STATEMENT 1 of 2 : DETAILED TABLE (one row per POD)
--   starts here (WITH cw_raw ...) and ends at "SELECT * FROM detail ... ;" further down.
--   In the results, this is the table whose first column is OUTPUT = 'DETAILED'.
-- #####################################################################################
WITH cw_raw AS (   -- CalWATRS flat file, one row per GEOSPATIAL_RELATIONSHIPS record
    SELECT UPPER(TRIM(WR_APP_CLAIM_NAME)) AS APPLICATION_NUMBER,
           REGEXP_REPLACE(TRIM(TO_VARCHAR(POLY_LEGACYNAME)), '\\.0$', '') AS POD_ID,
           POLY_NAME, GR_FEATURE_TYPE, GR_STATUS,
           TRY_TO_DOUBLE(TO_VARCHAR(POLY_LATITUDE))  AS LAT,
           TRY_TO_DOUBLE(TO_VARCHAR(POLY_LONGITUDE)) AS LON
    FROM SWRCB_INTERNAL_PROD.WR_CALWATRS_FLATFILES.GEOSPATIAL_RELATIONSHIPS
    WHERE COALESCE(GR_ISDELETED, FALSE) = FALSE
      AND WR_APP_CLAIM_NAME IS NOT NULL
      AND POLY_LEGACYNAME IS NOT NULL
      AND UPPER(GR_STATUS) = 'ACTIVE'      -- Active CalWATRS rows only (comment out for all)
),
cw_rows AS (   -- check each CalWATRS row (ROW_ISSUE NULL = good row)
    SELECT *,
           CASE
               WHEN LAT IS NULL OR LON IS NULL                         THEN 'NO LAT/LONG'
               WHEN LAT = 0 AND LON = 0                                THEN '0,0'
               WHEN LAT = 0 OR  LON = 0                                THEN 'LAT OR LONG IS 0'
               WHEN LAT BETWEEN -125 AND -114 AND LON BETWEEN 32 AND 43 THEN 'LAT/LONG SWAPPED'
               WHEN LON BETWEEN 114 AND 125                            THEN 'LONG IS POSITIVE'
               WHEN HAVERSINE(LAT, LON, 38.581905, -121.491987) * 1000 <= 50
                                                                       THEN 'SACRAMENTO PLACEHOLDER'
               WHEN LAT NOT BETWEEN 32.5 AND 42.1
                 OR LON NOT BETWEEN -124.5 AND -114.1                  THEN 'OUTSIDE CALIFORNIA'
           END AS ROW_ISSUE,
           IFF(ROW_ISSUE IS NULL, 9, 1) AS ROW_RANK
    FROM cw_raw
),
cw AS (   -- one row per POD
    SELECT APPLICATION_NUMBER, POD_ID,
           LISTAGG(DISTINCT POLY_NAME, '; ')       AS CW_POD_NAME,
           LISTAGG(DISTINCT GR_FEATURE_TYPE, '; ') AS CW_FEATURE_TYPE,
           LISTAGG(DISTINCT GR_STATUS, '; ')       AS CW_STATUS,
           COUNT(*)                                AS N_ROWS,
           COUNT_IF(ROW_RANK < 9)                  AS N_WRONG,
           LISTAGG(DISTINCT ROW_ISSUE, ' + ') WITHIN GROUP (ORDER BY ROW_ISSUE) AS CW_ISSUES,
           LISTAGG(IFF(ROW_ISSUE IS NULL, NULL,
                       GR_FEATURE_TYPE || ' (' || COALESCE(POLY_NAME, '') || '): '
                       || COALESCE(TO_VARCHAR(LAT), 'null') || ', ' || COALESCE(TO_VARCHAR(LON), 'null')),
                   '; ')                    AS CW_WRONG_ROWS,
           -- good rows only (all rows if none is good, to show the wrong value as stored)
           IFF(COUNT_IF(ROW_RANK = 9) > 0, AVG(IFF(ROW_RANK = 9, LAT, NULL)), AVG(LAT)) AS CW_LAT,
           IFF(COUNT_IF(ROW_RANK = 9) > 0, AVG(IFF(ROW_RANK = 9, LON, NULL)), AVG(LON)) AS CW_LON,
           HAVERSINE(MIN(IFF(ROW_RANK = 9, LAT, NULL)), MIN(IFF(ROW_RANK = 9, LON, NULL)),
                     MAX(IFF(ROW_RANK = 9, LAT, NULL)), MAX(IFF(ROW_RANK = 9, LON, NULL))) * 1000
                                                   AS CW_ROW_SPREAD_M
    FROM cw_rows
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
cw_row_list AS (   -- each good CalWATRS row of a POD with its own distance to the eWRIMS point
    SELECT r.APPLICATION_NUMBER, r.POD_ID,
           LISTAGG(DISTINCT r.GR_FEATURE_TYPE || ' (' || COALESCE(r.POLY_NAME, '') || '): '
                   || ROUND(r.LAT, 6) || ', ' || ROUND(r.LON, 6) || ' = '
                   || COALESCE(TO_VARCHAR(ROUND(HAVERSINE(r.LAT, r.LON, ew.EW_LAT, ew.EW_LON) * 1000, 1)), '?')
                   || ' m from eWRIMS', '; ') AS CW_ROWS_DETAIL
    FROM cw_rows r
    LEFT JOIN ew ON ew.APPLICATION_NUMBER = r.APPLICATION_NUMBER AND ew.POD_ID = r.POD_ID
    WHERE r.ROW_ISSUE IS NULL
    GROUP BY 1, 2
),
chk AS (
    SELECT cw.*, ew.EW_LAT, ew.EW_LON,
           rl.CW_ROWS_DETAIL AS CW_ROWS_ALL,
           (ew.APPLICATION_NUMBER IS NOT NULL) AS IN_EWRIMS,
           CASE
               WHEN N_WRONG = N_ROWS THEN 'WRONG: ' || CW_ISSUES
               WHEN N_WRONG > 0      THEN 'WRONG: ' || CW_ISSUES || ' (' || N_WRONG || ' of ' || N_ROWS || ' rows)'
               WHEN CW_ROW_SPREAD_M > 30 THEN 'CHECK: CalWATRS ROWS DISAGREE'
               ELSE 'OK'
           END AS CW_LOCATION_CHECK,
           CASE
               WHEN ew.APPLICATION_NUMBER IS NULL                     THEN 'NOT IN eWRIMS'
               WHEN ew.EW_LAT IS NULL OR ew.EW_LON IS NULL            THEN 'WRONG: NO LAT/LONG'
               WHEN ew.EW_LAT = 0 AND ew.EW_LON = 0                   THEN 'WRONG: 0,0'
               WHEN ew.EW_LAT = 0 OR  ew.EW_LON = 0                   THEN 'WRONG: LAT OR LONG IS 0'
               WHEN ew.EW_LAT BETWEEN -125 AND -114
                AND ew.EW_LON BETWEEN 32 AND 43                       THEN 'WRONG: LAT/LONG SWAPPED'
               WHEN ew.EW_LON BETWEEN 114 AND 125                     THEN 'WRONG: LONG IS POSITIVE'
               WHEN HAVERSINE(ew.EW_LAT, ew.EW_LON, 38.581905, -121.491987) * 1000 <= 50
                                                                      THEN 'WRONG: SACRAMENTO PLACEHOLDER'
               WHEN ew.EW_LAT NOT BETWEEN 32.5 AND 42.1
                 OR ew.EW_LON NOT BETWEEN -124.5 AND -114.1           THEN 'WRONG: OUTSIDE CALIFORNIA'
               ELSE 'OK'
           END AS EW_LOCATION_CHECK
    FROM cw
    LEFT JOIN ew ON ew.APPLICATION_NUMBER = cw.APPLICATION_NUMBER AND ew.POD_ID = cw.POD_ID
    LEFT JOIN cw_row_list rl ON rl.APPLICATION_NUMBER = cw.APPLICATION_NUMBER AND rl.POD_ID = cw.POD_ID
),
res AS (
    SELECT *,
           IFF(N_WRONG < N_ROWS AND EW_LOCATION_CHECK = 'OK',
               HAVERSINE(CW_LAT, CW_LON, EW_LAT, EW_LON) * 1000, NULL) AS DIST_M
    FROM chk
),
detail AS (   -- one row per POD
    SELECT APPLICATION_NUMBER,
           POD_ID,
           CW_POD_NAME,
           CW_FEATURE_TYPE,
           CW_STATUS,
           CW_LAT, CW_LON,
           EW_LAT, EW_LON,
           ROUND(DIST_M, 1) AS DIST_M,
           CASE
               WHEN NOT IN_EWRIMS  THEN 'NOT IN eWRIMS'
               WHEN DIST_M IS NULL THEN 'CANNOT COMPARE'
               WHEN DIST_M <= 30   THEN 'SAME'
               ELSE 'DIFFERENT'
           END AS LOCATION_MATCH,
           CW_LOCATION_CHECK,
           CW_WRONG_ROWS,
           -- each CalWATRS row and its distance to eWRIMS: filled when LOCATION_MATCH is
           -- DIFFERENT (DIST_M > 30) or when the CalWATRS rows disagree
           IFF(DIST_M > 30 OR CW_ROW_SPREAD_M > 30, CW_ROWS_ALL, NULL) AS CW_ROWS_DETAIL,
           EW_LOCATION_CHECK
    FROM res
    -- differences only: drop PODs that are OK in both systems and SAME (within 30 m).
    -- Comment out the WHERE line to see every POD.
    WHERE NOT (CW_LOCATION_CHECK = 'OK' AND EW_LOCATION_CHECK = 'OK' AND DIST_M <= 30)
)
-- ---- end of STATEMENT 1 (DETAILED): final SELECT -------------------------------------
SELECT 'DETAILED' AS OUTPUT, *
FROM detail
ORDER BY CASE WHEN CW_LOCATION_CHECK LIKE 'WRONG%' THEN 0
              WHEN CW_LOCATION_CHECK LIKE 'CHECK%' THEN 1
              ELSE 2 END,
         CW_LOCATION_CHECK, APPLICATION_NUMBER, TRY_TO_NUMBER(POD_ID);

-- #####################################################################################
-- STATEMENT 2 of 2 : SUMMARY (counts per type of problem, plus a TOTAL row)
--   In the results, this is the table whose first column is OUTPUT = 'SUMMARY'.
--   It reads the result of STATEMENT 1 (RESULT_SCAN(LAST_QUERY_ID())), so run it right
--   after STATEMENT 1 (Run All does this). If you run anything in between, re-run
--   STATEMENT 1 first.
-- #####################################################################################
-- WITH summary AS (   -- counts per combination of the three check columns, plus a TOTAL row
--     SELECT IFF(GROUPING(CW_ISSUE) = 1, 'TOTAL', CW_ISSUE) AS CW_LOCATION_CHECK,
--            CW_ROWS_AFFECTED,
--            EW_LOCATION_CHECK,
--            LOCATION_MATCH,
--            COUNT(*)                           AS N_PODS,
--            COUNT(DISTINCT APPLICATION_NUMBER) AS N_APPLICATIONS
--     FROM (SELECT *,
--                  REGEXP_REPLACE(CW_LOCATION_CHECK, ' \\(.*\\)$', '') AS CW_ISSUE,
--                  CASE WHEN CW_LOCATION_CHECK LIKE '% of %rows)' THEN 'SOME ROWS'
--                       WHEN CW_LOCATION_CHECK LIKE 'WRONG%'      THEN 'ALL ROWS'
--                  END AS CW_ROWS_AFFECTED
--           FROM TABLE(RESULT_SCAN(LAST_QUERY_ID())))
--     GROUP BY GROUPING SETS ((CW_ISSUE, CW_ROWS_AFFECTED, EW_LOCATION_CHECK, LOCATION_MATCH), ())
-- )
-- SELECT 'SUMMARY' AS OUTPUT, *
-- FROM summary
-- ORDER BY CASE WHEN CW_LOCATION_CHECK = 'TOTAL'      THEN 3
--               WHEN CW_LOCATION_CHECK LIKE 'WRONG%' THEN 0
--               WHEN CW_LOCATION_CHECK LIKE 'CHECK%' THEN 1
--               ELSE 2 END,
--          N_PODS DESC;
