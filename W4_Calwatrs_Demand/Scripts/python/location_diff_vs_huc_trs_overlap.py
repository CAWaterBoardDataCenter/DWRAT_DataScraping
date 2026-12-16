"""
Overlap between CalWATRS-vs-eWRIMS LOCATION differences and HUC / Township-Range-Section
(TRS) differences.

Question it answers
    Of the PODs whose CalWATRS and eWRIMS locations are more than 30 m apart
    (LOCATION_MATCH = 'DIFFERENT'), how many also have a different HUC12, HUC8,
    township, range or section - i.e. could the moved location explain those
    field differences?

How it works
    1. Runs ../SQL/check_calwatrs_vs_ewrims_pod_locations.sql (statement 1, DETAILED)
       and keeps the PODs with LOCATION_MATCH = 'DIFFERENT'.
    2. Runs the CTEs of ../SQL/ewrims_vs_calwatrs_differences.sql up to field_diffs
       (same rules as the main differences SQL: Active CalWATRS PODs, a field is
       different when neither system's values are contained in the other's) and keeps
       the HUC / TRS fields.
    3. Joins the two on APPLICATION_NUMBER + POD_ID.

Output (Excel, saved in the Calwatrs_Flat_File_Demand_Scripting folder)
    location_diff_vs_HUC_TRS_overlap_<date>.xlsx
      Summary       per field: PODs different statewide, how many of those are among the
                    location-DIFFERENT PODs, and which Application / POD they are
      Overlap       one row per location-DIFFERENT POD and field that also differs,
                    with the eWRIMS and CalWATRS values and the distance
      Location_PODs every location-DIFFERENT POD, with Y for each field that also differs

    HUC12_NAME is included but should be ignored: the main SQL compares eWRIMS
    HUC_12_NAME with CalWATRS GR_WATERCOURSE_NAME (not a HUC12 name), so almost every
    POD is flagged. Use the HUC12 (number) row instead.

Run
    python location_diff_vs_huc_trs_overlap.py
    Needs: pandas, openpyxl, snowflake-connector-python[pandas]; VPN (Snowflake IP allowlist).
    Login is your Snowflake user via the browser (externalbrowser). Set the environment
    variable SNOWFLAKE_USER to your login to skip the prompt.
"""
import os
import re
from datetime import date

import pandas as pd
import snowflake.connector

HERE = os.path.dirname(os.path.abspath(__file__))
SQL_DIR = os.path.normpath(os.path.join(HERE, "..", "SQL"))
OUT_DIR = os.path.normpath(os.path.join(HERE, "..", ".."))   # Calwatrs_Flat_File_Demand_Scripting
LOCATION_SQL = os.path.join(SQL_DIR, "check_calwatrs_vs_ewrims_pod_locations.sql")
DIFF_SQL = os.path.join(SQL_DIR, "ewrims_vs_calwatrs_differences.sql")
OUT_XLSX = os.path.join(OUT_DIR, f"location_diff_vs_HUC_TRS_overlap_{date.today():%Y-%m-%d}.xlsx")

# fields to check, in the order they appear in the Summary sheet
FIELDS = ["HUC12", "HUC8", "HUC8_NAME", "TOWNSHIP", "TOWNSHIP_DIR",
          "RANGE", "RANGE_DIR", "SECTION", "HUC12_NAME"]
FIELD_NOTE = {"HUC12_NAME": "ignore: compares eWRIMS HUC_12_NAME with CalWATRS GR_WATERCOURSE_NAME"}


def connect():
    user = os.environ.get("SNOWFLAKE_USER") or input("Snowflake user (work email): ").strip()
    con = snowflake.connector.connect(
        account="gb51005.west-us-2.azure", user=user, authenticator="externalbrowser",
        role="WB_STAFF_ACROLE", warehouse="DWR_WH", database="SWRCB_INTERNAL_PROD",
        client_store_temporary_credential=True)
    con.cursor().execute("USE SECONDARY ROLES ALL")
    return con


def location_different_pods(con):
    """Statement 1 (DETAILED) of the location SQL, LOCATION_MATCH = DIFFERENT only."""
    sql = open(LOCATION_SQL, encoding="utf-8").read()
    for cur in con.execute_string(sql, return_cursors=True):
        cols = [c[0] for c in (cur.description or [])]
        if "LOCATION_MATCH" in cols and "CW_LAT" in cols:      # the DETAILED result
            det = cur.fetch_pandas_all()
            break
    else:
        raise RuntimeError("DETAILED result not found in " + LOCATION_SQL)
    print(f"location SQL: {len(det):,} PODs in the differences table")
    d = det[det["LOCATION_MATCH"] == "DIFFERENT"].copy()
    print(f"  LOCATION_MATCH = DIFFERENT: {len(d)} PODs")
    return d[["APPLICATION_NUMBER", "POD_ID", "DIST_M", "CW_LAT", "CW_LON",
              "EW_LAT", "EW_LON", "CW_LOCATION_CHECK", "CW_ROWS_DETAIL"]]


def field_differences(con):
    """HUC / TRS rows of field_diffs from the main differences SQL (its statement 1 CTEs)."""
    sql = open(DIFF_SQL, encoding="utf-8").read()
    m_start = re.search(r"^WITH\s*$", sql, flags=re.M)
    m_end = re.search(r"^field_diffs AS \(.*?^\),?\s*$", sql, flags=re.M | re.S)
    if not (m_start and m_end):
        raise RuntimeError("Could not find 'WITH' / 'field_diffs AS (' in " + DIFF_SQL)
    ctes = sql[m_start.start():m_end.end()].rstrip().rstrip(",")
    in_list = ", ".join(f"'{f}'" for f in FIELDS)
    q = ctes + f"\nSELECT APP, POD, FIELD, EWRIMS, CALWATRS FROM field_diffs WHERE FIELD IN ({in_list})"
    f = con.cursor().execute(q).fetch_pandas_all()
    f = f.rename(columns={"APP": "APPLICATION_NUMBER", "POD": "POD_ID"})
    f["POD_ID"] = f["POD_ID"].astype(str)
    print(f"main differences SQL: {len(f):,} HUC / TRS field differences statewide")
    return f


def main():
    con = connect()
    loc = location_different_pods(con)
    fld = field_differences(con)
    con.close()

    loc["POD_ID"] = loc["POD_ID"].astype(str)
    ov = loc.merge(fld, on=["APPLICATION_NUMBER", "POD_ID"], how="inner")
    ov["APP_POD"] = ov["APPLICATION_NUMBER"] + "/" + ov["POD_ID"]
    n_loc = len(loc)

    rows = []
    for f in FIELDS:
        hit = ov[ov["FIELD"] == f].sort_values("APP_POD")
        if f == "HUC12_NAME" and len(hit) > n_loc / 2:   # list the few that are NOT flagged
            missing = sorted(set(loc["APPLICATION_NUMBER"] + "/" + loc["POD_ID"]) - set(hit["APP_POD"]))
            pods = f"All of the {n_loc} except " + (", ".join(missing) or "none")
        else:
            pods = ", ".join(hit["APP_POD"]) or "none"
        rows.append({"Field": f,
                     "All PODs (statewide)": int((fld["FIELD"] == f).sum()),
                     f"Among the {n_loc} location-DIFFERENT PODs": len(hit),
                     "Overlapping Application / POD": pods,
                     "Note": FIELD_NOTE.get(f, "")})
    summary = pd.DataFrame(rows)

    overlap = ov[["APPLICATION_NUMBER", "POD_ID", "DIST_M", "FIELD", "EWRIMS", "CALWATRS",
                  "CW_LOCATION_CHECK", "CW_ROWS_DETAIL"]].sort_values(
        ["DIST_M", "APPLICATION_NUMBER", "POD_ID", "FIELD"], ascending=[False, True, True, True])

    flags = (ov.assign(Y="Y").pivot_table(index=["APPLICATION_NUMBER", "POD_ID"], columns="FIELD",
                                         values="Y", aggfunc="first"))
    pods = loc.merge(flags.reset_index(), on=["APPLICATION_NUMBER", "POD_ID"], how="left")
    pods = pods[[c for c in pods.columns if c not in FIELDS] + [f for f in FIELDS if f in pods.columns]]
    pods = pods.sort_values("DIST_M", ascending=False)

    with pd.ExcelWriter(OUT_XLSX, engine="openpyxl") as xw:
        summary.to_excel(xw, sheet_name="Summary", index=False)
        overlap.to_excel(xw, sheet_name="Overlap", index=False)
        pods.to_excel(xw, sheet_name="Location_PODs", index=False)
        widths = {"Summary": [16, 20, 22, 110, 60]}
        for name, ws in xw.sheets.items():
            ws.freeze_panes = "A2"
            for i, col in enumerate(ws.iter_cols(min_row=1, max_row=1), 0):
                w = widths.get(name, [])
                ws.column_dimensions[col[0].column_letter].width = w[i] if i < len(w) else 18

    print()
    print(summary.drop(columns="Overlapping Application / POD").to_string(index=False))
    print(f"\nsaved {OUT_XLSX}")


if __name__ == "__main__":
    main()
