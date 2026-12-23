/* 
SUPPLY AND DEMAND ASSESSMENT
UNIT CONVERSION
TASK: Create queries that check and, if necessary, convert units of users' annual report volumes
*/

USE role WB_STAFF_ACROLE;
-- USE role swrcb_internal_test_wr_supply_and_demand_r_acrole;

USE DATABASE SWRCB_INTERNAL_PROD;
USE SCHEMA WR_CALWATRS_FLATFILES;

SELECT COLUMN_NAME
FROM INFORMATION_SCHEMA.COLUMNS
WHERE TABLE_SCHEMA = 'WR_CALWATRS_FLATFILES'
AND TABLE_NAME = 'ANNUAL_REPORTS';
-- above lists all columns in the ANNUAL_REPORTS table of the WR_CALWATRS_FLATFILES schema

SELECT COLUMN_NAME
FROM INFORMATION_SCHEMA.COLUMNS
WHERE TABLE_SCHEMA = 'WR_CALWATRS_FLATFILES'
AND TABLE_NAME = 'ANNUAL_REPORTS'
AND COLUMN_NAME ILIKE '%UNI%'
ORDER BY COLUMN_NAME asc;
-- above looks for columns that contain "Units" in the header name

SELECT AR_MONTHLYDIVERSIONUNIT,
    COUNT(*) AS frequency
FROM WR_CALWATRS_FLATFILES.ANNUAL_REPORTS
GROUP BY AR_MONTHLYDIVERSIONUNIT
ORDER BY frequency DESC;
-- above looks through the AR_MONTHLYDIVERSIONUNIT column to see what the entries are
-- then, we know what conversions to make to put any unit into Acre-Feet
-- 2026/11/19: only units are Acre-feet, null, and Gallons

/* 
The following tests the conversion method for January values; if it works, apply the method to all months.
SELECT 
    AR_JANDIVERSIONVOLUME AS jan_div_volume,
    AR_MONTHLYDIVERSIONUNIT AS div_unit,
    CASE 
        -- put all column text in UPPER case to avoid things falling through cracks due to differences in how data entered into field
        -- IN creates a list that the query checks
        -- if already acre-feet, no change
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
        THEN AR_JANDIVERSIONVOLUME

        -- if it's in gallons
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
        THEN AR_JANDIVERSIONVOLUME / 325851.0 -- add .0 so it does not round to whole number

        -- if it's in cubic feet
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
        THEN AR_JANDIVERSIONVOLUME / 43560.0 -- add .0 so it does not round to whole number

        -- if it's something else, blank, or null
        ELSE NULL
    END AS volume_in_acre_feet
FROM WR_CALWATRS_FLATFILES.ANNUAL_REPORTS;
*/

/*
This adapts the above chunk and applies it to all months.
WITH months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.*,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM ANNUAL_REPORTS r
    CROSS JOIN months m
)
SELECT
    month_num,
    month_abbr,
    AR_MONTHLYDIVERSIONUNIT AS original_unit,
    raw_diversion_vol AS original_volume,
    CASE
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
            THEN raw_diversion_vol
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
            THEN raw_diversion_vol / 325851.0
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
            THEN raw_diversion_vol / 43560.0
    END AS diversion_volume_af
FROM unpivoted;
*/

/*
repeat above, but include the report year and water right id
WITH months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.ar_waterrightid,
        r.ar_annualreportyear,
        r.ar_monthlydiversionunit,
        --r.*,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM ANNUAL_REPORTS r
    CROSS JOIN months m
)
SELECT
    ar_waterrightid,
    ar_annualreportyear,
    month_num,
    month_abbr,
    AR_MONTHLYDIVERSIONUNIT AS original_unit,
    raw_diversion_vol AS original_volume,
    CASE
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
            THEN raw_diversion_vol
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
            THEN raw_diversion_vol / 325851.0
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
            THEN raw_diversion_vol / 43560.0
    END AS diversion_volume_af
FROM unpivoted
ORDER BY ar_waterrightid asc, ar_annualreportyear asc, month_num asc;
*/

/*
-- Below: conversion for all months, report year, and water right ID
-- With the following, save the results in a TEMP table
-- The results can be used in subsequent queries in the same Snowflake session
CREATE OR REPLACE TEMP TABLE converted_diversions AS
WITH months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.ar_waterrightid,
        r.ar_id,
        r.ar_versionnumber,
        r.ar_annualreportyear,
        r.ar_monthlydiversionunit,
        r.wr_app_facevalue,
        r.wr_app_facevalueunit,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM ANNUAL_REPORTS r
    CROSS JOIN months m
)
SELECT
    ar_waterrightid,
    AR_ID,
    AR_VERSIONNUMBER,
    ar_annualreportyear,
    wr_app_facevalue,
    wr_app_facevalueunit,
    month_num,
    month_abbr,
    AR_MONTHLYDIVERSIONUNIT AS original_unit,
    raw_diversion_vol AS original_volume,
    CASE
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
            THEN raw_diversion_vol
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
            THEN raw_diversion_vol / 325851.0
        WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
            THEN raw_diversion_vol / 43560.0
    END AS diversion_volume_af
FROM unpivoted
ORDER BY ar_waterrightid asc, ar_annualreportyear asc, month_num asc;
*/

-- building on the above, sum DIVERSION_VOLUME_AF by AR_ANNUALREPORTYEAR for each AR_WATERRIGHTID
-- then check if the sum is greater than the face value
/* CREATE OR REPLACE TEMP TABLE converted_diversions AS
WITH months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.ar_waterrightid,
        r.ar_id,
        r.ar_versionnumber,
        r.ar_annualreportyear,
        r.ar_monthlydiversionunit,
        r.wr_app_facevalue,
        r.wr_app_facevalueunit,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM ANNUAL_REPORTS r
    CROSS JOIN months m
),
converted AS (
    SELECT
        ar_waterrightid,
        AR_ID,
        AR_VERSIONNUMBER,
        ar_annualreportyear,
        wr_app_facevalue,
        wr_app_facevalueunit,
        month_num,
        month_abbr,
        AR_MONTHLYDIVERSIONUNIT AS original_unit,
        raw_diversion_vol AS original_volume,
        CASE
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
                THEN raw_diversion_vol
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
                THEN raw_diversion_vol / 325851.0
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
                THEN raw_diversion_vol / 43560.0
        END AS diversion_volume_af
    FROM unpivoted
),
annual_totals AS (
    SELECT
        ar_waterrightid,
        ar_annualreportyear,
        MAX(wr_app_facevalue) AS wr_app_facevalue,
        MAX(wr_app_facevalueunit) AS wr_app_facevalueunit,
        SUM(diversion_volume_af) AS annual_diversion_af,
        COUNT(diversion_volume_af) AS non_null_months
    FROM converted
    GROUP BY
        ar_waterrightid,
        ar_annualreportyear
)
SELECT
    ar_waterrightid,
    ar_annualreportyear,
    annual_diversion_af,
    wr_app_facevalue,
    wr_app_facevalueunit,
    non_null_months,
    CASE
        WHEN annual_diversion_af IS NULL OR wr_app_facevalue IS NULL THEN NULL
        WHEN annual_diversion_af > wr_app_facevalue THEN TRUE
        ELSE FALSE
    END AS exceeds_facevalue,
    annual_diversion_af - wr_app_facevalue AS diff_vs_facevalue_af
FROM annual_totals
ORDER BY ar_waterrightid ASC, ar_annualreportyear ASC; */

-- select * from converted_diversions where EXCEEDS_FACEVALUE = TRUE
-- ORDER BY AR_WATERRIGHTID asc;

/*
-- this removes the non_null_months and diff_vs_facevalue_af fields
CREATE OR REPLACE TEMP TABLE converted_diversions AS
WITH months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.ar_waterrightid,
        r.ar_id,
        r.ar_versionnumber,
        r.ar_annualreportyear,
        r.ar_monthlydiversionunit,
        r.wr_app_facevalue,
        r.wr_app_facevalueunit,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM ANNUAL_REPORTS r
    CROSS JOIN months m
),
converted AS (
    SELECT
        ar_waterrightid,
        AR_ID,
        AR_VERSIONNUMBER,
        ar_annualreportyear,
        wr_app_facevalue,
        wr_app_facevalueunit,
        month_num,
        month_abbr,
        AR_MONTHLYDIVERSIONUNIT AS original_unit,
        raw_diversion_vol AS original_volume,
        CASE
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
                THEN raw_diversion_vol
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
                THEN raw_diversion_vol / 325851.0
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
                THEN raw_diversion_vol / 43560.0
        END AS diversion_volume_af
    FROM unpivoted
),
annual_totals AS (
    SELECT
        ar_waterrightid,
        ar_annualreportyear,
        MAX(wr_app_facevalue) AS wr_app_facevalue,
        MAX(wr_app_facevalueunit) AS wr_app_facevalueunit,
        SUM(diversion_volume_af) AS annual_diversion_af
    FROM converted
    GROUP BY
        ar_waterrightid,
        ar_annualreportyear
)
SELECT
    ar_waterrightid,
    ar_annualreportyear,
    annual_diversion_af,
    wr_app_facevalue,
    wr_app_facevalueunit,
    CASE
        WHEN annual_diversion_af IS NULL OR wr_app_facevalue IS NULL THEN NULL
        WHEN annual_diversion_af > wr_app_facevalue THEN TRUE
        ELSE FALSE
    END AS exceeds_facevalue
FROM annual_totals
ORDER BY ar_waterrightid ASC, ar_annualreportyear ASC;
*/



-- use the following to select the report IDs, months, and years when units were NULL
-- selection is made from the temporary table created in above query
/* SELECT
    ar_waterrightid,
    ar_annualreportyear,
    month_num,
    month_abbr,
    original_unit
FROM converted_diversions
WHERE original_unit IS NULL
ORDER BY ar_waterrightid ASC, ar_annualreportyear ASC, month_num ASC; */



/* create the query and account for users who submitted multiple reports. to avoid counting multiple reports for one year, this query
takes the most recent report. */

CREATE OR REPLACE TEMP TABLE converted_diversions AS
WITH latest_reports AS (
    SELECT
        *,
        ROW_NUMBER() OVER (
            PARTITION BY ar_waterrightid, ar_annualreportyear
            ORDER BY ar_versionnumber DESC
        ) AS rn
    FROM ANNUAL_REPORTS
),
months AS (
    SELECT * FROM (
        VALUES
            (1,  'JAN'), (2,  'FEB'), (3,  'MAR'), (4,  'APR'),
            (5,  'MAY'), (6,  'JUN'), (7,  'JUL'), (8,  'AUG'),
            (9,  'SEP'), (10, 'OCT'), (11, 'NOV'), (12, 'DEC')
    ) AS m(month_num, month_abbr)
),
unpivoted AS (
    SELECT
        r.ar_waterrightid,
        r.ar_id,
        r.ar_versionnumber,
        r.ar_annualreportyear,
        r.ar_monthlydiversionunit,
        r.wr_app_facevalue,
        r.wr_app_facevalueunit,
        m.month_num,
        m.month_abbr,
        CASE m.month_abbr
            WHEN 'JAN' THEN r.AR_JANDIVERSIONVOLUME
            WHEN 'FEB' THEN r.AR_FEBDIVERSIONVOLUME
            WHEN 'MAR' THEN r.AR_MARDIVERSIONVOLUME
            WHEN 'APR' THEN r.AR_APRDIVERSIONVOLUME
            WHEN 'MAY' THEN r.AR_MAYDIVERSIONVOLUME
            WHEN 'JUN' THEN r.AR_JUNDIVERSIONVOLUME
            WHEN 'JUL' THEN r.AR_JULDIVERSIONVOLUME
            WHEN 'AUG' THEN r.AR_AUGDIVERSIONVOLUME
            WHEN 'SEP' THEN r.AR_SEPDIVERSIONVOLUME
            WHEN 'OCT' THEN r.AR_OCTDIVERSIONVOLUME
            WHEN 'NOV' THEN r.AR_NOVDIVERSIONVOLUME
            WHEN 'DEC' THEN r.AR_DECDIVERSIONVOLUME
        END AS raw_diversion_vol
    FROM latest_reports r
    CROSS JOIN months m
    WHERE r.rn = 1
),
converted AS (
    SELECT
        ar_waterrightid,
        AR_ID,
        AR_VERSIONNUMBER,
        ar_annualreportyear,
        wr_app_facevalue,
        wr_app_facevalueunit,
        month_num,
        month_abbr,
        AR_MONTHLYDIVERSIONUNIT AS original_unit,
        raw_diversion_vol AS original_volume,
        CASE
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('ACRE-FEET', 'AF', 'ACRE FEET')
                THEN raw_diversion_vol
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('GALLONS', 'GAL')
                THEN raw_diversion_vol / 325851.0
            WHEN UPPER(AR_MONTHLYDIVERSIONUNIT) IN ('CUBIC FEET', 'CU FT')
                THEN raw_diversion_vol / 43560.0
        END AS diversion_volume_af
    FROM unpivoted
),
annual_totals AS (
    SELECT
        ar_waterrightid,
        ar_annualreportyear,
        MAX(wr_app_facevalue) AS wr_app_facevalue,
        MAX(wr_app_facevalueunit) AS wr_app_facevalueunit,
        SUM(diversion_volume_af) AS annual_diversion_af,
        COUNT(diversion_volume_af) AS non_null_months
    FROM converted
    GROUP BY
        ar_waterrightid,
        ar_annualreportyear
)
SELECT
    ar_waterrightid,
    ar_annualreportyear,
    annual_diversion_af,
    wr_app_facevalue,
    wr_app_facevalueunit,
    non_null_months,
    CASE
        WHEN annual_diversion_af IS NULL OR wr_app_facevalue IS NULL THEN NULL
        WHEN annual_diversion_af > wr_app_facevalue THEN TRUE
        ELSE FALSE
    END AS exceeds_facevalue,
    annual_diversion_af - wr_app_facevalue AS diff_vs_facevalue_af
FROM annual_totals
ORDER BY ar_waterrightid ASC, ar_annualreportyear ASC;


select * from converted_diversions where EXCEEDS_FACEVALUE = TRUE
ORDER BY AR_WATERRIGHTID asc, ar_annualreportyear asc;

/* Now query converted_diversions for those reports where the ANNUAL_DIVERSION_AF is x-times greater than WR_APP_FACEVALUE */
CREATE OR REPLACE TEMP TABLE diversion_over_100x_facevalue AS 
SELECT * FROM converted_diversions
WHERE ANNUAL_DIVERSION_AF > 100 * WR_APP_FACEVALUE
ORDER BY AR_WATERRIGHTID asc, ar_annualreportyear asc;
select * from diversion_over_100x_facevalue
ORDER BY AR_WATERRIGHTID asc, ar_annualreportyear asc;

CREATE OR REPLACE TEMP TABLE diversion_over_1000x_facevalue AS 
SELECT * FROM converted_diversions
WHERE ANNUAL_DIVERSION_AF > 1000 * WR_APP_FACEVALUE
ORDER BY AR_WATERRIGHTID asc, ar_annualreportyear asc;
select * from diversion_over_1000x_facevalue
ORDER BY AR_WATERRIGHTID asc, ar_annualreportyear asc;

/* Explanation

"months" is the name of a common table expression (CTE) defined by WITH months AS... Inside of CTE, VALUES AS m(month_num, month_abbr)
gives the inline table a temporary alias, "m" and names the columns. m refers to a table of two columns with 12 rows that hold the pairing
of numerical and abbreviated representation of the months.

"unpivoted" is a CTE inside the larger WITH clause; as a result, other CTEs can be created from unpivoted. 
CASE m.month_abbr looks at the month_abbr value of the joined rows ('JAN', 'FEB', ...) and selects that month's volume column (e.g.,
r.AR_JANDIVERSIONVOLUME).
In ANNUAL_REPORTS, each month is its own column, so on report has 12 columns. CROSS JOIN months m multiplies each report row into 12 rows,
one per month, and the CASE statement puts the matching month value into one shared raw_diversion_vol columns.
END as raw_diversion_vol: END closes the CASE; AS raw_diversion_vol names the resulting output column within unpivoted. Subsequent queries
and CTEs can refer to raw_diversion_vol.

converted is another CTE. It pulls fields from unpivoted and has unit conversion logic. The columns in coverted come from unpivoted.
unpivoted carried over specific columns from ANNUAL_REPORTS, as well as month_num, month_abbr, and raw_diversion_vol. 

annual_totals is another CTE that starts to group results into annual summaries. Grouping by ar_waterrightid and ar_annualreportyear pairs
combinations of water right and year, creating a summary of each year on record for each water right.
COUNT(diversion_volume_af) AS non_null_months: this ignores nulls. COUNT(column_name) counts rows where column_name has non-null values.
Each group starts with 12 month rows (from the unpivot). If three months have NULL volume, COUNT(diversion_volume_af) returns 9 in the
non_null_months column. This allows us to see how many months contribute to annual_diversion_af.

The final SELECT pulls from annual_totals.
exceeds_facevalue is an alias with the SELECT that contains a Boolean T/F output in converted_diversions.
CASE works by
1. if either annual_diversion_af or wr_app_facevalue is null, the first WHEN returns null
2. if neither is null, and annual_diversion_af is greater than wr_app_facevalue, it returns true
3. if both exist and annual_diversion_af is less than wr_app_facevalue, the ELSE returns false

As a whole, the query uses series of CTEs (the WITH statements) to unpivot, convert, summarize, and compare reported diversions.*/