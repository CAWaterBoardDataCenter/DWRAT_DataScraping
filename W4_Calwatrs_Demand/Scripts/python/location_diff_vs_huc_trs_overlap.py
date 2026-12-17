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

Output (Excel, saved in W4_Calwatrs_Demand/Output of the DWRAT_DataScraping repo)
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
    Connection values (server, database, schema, warehouse) are read from
    Master_Control_File.xlsx (sheet Main, columns FIELD / VALUE) at the repo root -
    the same fields the R helper HLP_001_DB_Connect.R uses:
        CALWATRS_DATABASE_SERVER, CALWATRS_DATABASE_NAME,
        CALWATRS_DATABASE_SCHEMA, CALWATRS_DATABASE_WAREHOUSE,
        CALWATRS_DATABASE_ROLE (Snowflake role; WB_STAFF_ACROLE if missing)
    Login is your Snowflake user via the browser (externalbrowser). Set the environment
    variable SNOWFLAKE_USER to your login to skip the prompt.
"""
import io
import os
import re
from datetime import date

import pandas as pd
import snowflake.connector
from snowflake.connector.util_text import split_statements

# Repo layout: 
HERE = os.path.dirname(os.path.abspath(__file__))
SQL_DIR = os.path.normpath(os.path.join(HERE, "..", "SQL"))                  # W4_Calwatrs_Demand/Scripts/SQL
OUT_DIR = os.path.normpath(os.path.join(HERE, "..", "..", "Output"))         # W4_Calwatrs_Demand/Output
REPO_DIR = os.path.normpath(os.path.join(HERE, "..", "..", ".."))            # DWRAT_DataScraping
MASTER_CONTROL = os.path.join(REPO_DIR, "Master_Control_File.xlsx")
DEFAULT_ROLE = "WB_STAFF_ACROLE"   # used if CALWATRS_DATABASE_ROLE is not in the master control file
LOCATION_SQL = os.path.join(SQL_DIR, "check_calwatrs_vs_ewrims_pod_locations.sql")
DIFF_SQL = os.path.join(SQL_DIR, "ewrims_vs_calwatrs_differences.sql")
OUT_XLSX = os.path.join(OUT_DIR, f"location_diff_vs_HUC_TRS_overlap_{date.today():%Y-%m-%d}.xlsx")

# fields to check, in the order they appear in the Summary sheet
FIELDS = ["HUC12", "HUC8", "HUC8_NAME", "TOWNSHIP", "TOWNSHIP_DIR",
          "RANGE", "RANGE_DIR", "SECTION", "HUC12_NAME"]
FIELD_NOTE = {"HUC12_NAME": "ignore: compares eWRIMS HUC_12_NAME with CalWATRS GR_WATERCOURSE_NAME"}


def get_from_master_control(field, sheet="Main"):
    """Python version of the R helper getFromMasterControl(): VALUE for a FIELD."""
    mc = pd.read_excel(MASTER_CONTROL, sheet_name=sheet, dtype=str)
    hit = mc.loc[mc["FIELD"].str.strip() == field, "VALUE"]
    if hit.empty or pd.isna(hit.iloc[0]):
        raise KeyError(f"{field} not found in {MASTER_CONTROL} (sheet {sheet})")
    return hit.iloc[0].strip()


def connect():
    server = get_from_master_control("CALWATRS_DATABASE_SERVER")
    account = server.replace(".snowflakecomputing.com", "")   # connector wants the account only
    try:
        role = get_from_master_control("CALWATRS_DATABASE_ROLE")
    except KeyError:
        role = DEFAULT_ROLE
        print(f"CALWATRS_DATABASE_ROLE not in the master control file - using {role}")
    user = os.environ.get("SNOWFLAKE_USER") or input("Snowflake user (work email): ").strip()
    con = snowflake.connector.connect(
        account=account, user=user, authenticator="externalbrowser",
        role=role,
        database=get_from_master_control("CALWATRS_DATABASE_NAME"),
        schema=get_from_master_control("CALWATRS_DATABASE_SCHEMA"),
        warehouse=get_from_master_control("CALWATRS_DATABASE_WAREHOUSE"),
        client_store_temporary_credential=True)
    con.cursor().execute("USE SECONDARY ROLES ALL")
    return con


def location_different_pods(con):
    """Statement 1 (DETAILED) of the location SQL, LOCATION_MATCH = DIFFERENT only."""
    sql = open(LOCATION_SQL, encoding="utf-8").read()
    # run the statements one by one, skipping comment-only ones (e.g. a commented-out
    # SUMMARY statement), which Snowflake would reject as "Empty SQL statement"
    for stmt, _ in split_statements(io.StringIO(sql), remove_comments=True):
        if not stmt.strip().rstrip(";").strip():
            continue
        cur = con.cursor().execute(stmt)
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
    os.makedirs(OUT_DIR, exist_ok=True)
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
