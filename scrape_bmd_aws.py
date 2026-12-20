"""
BMD weather scraper (Dhaka station 41923)

The BMD page loads its data from public.php?public=lastdata&...&rows=true,
which returns ~72 hours of 3-hourly SYNOP reports. Humidity is a plain field;
temperature and rainfall are encoded inside the SYNOP text ("rbody") and are
decoded here. Only new observation times are appended to the Google Sheet,
so every run also back-fills anything that was published late.

Env vars:
  GSHEET_JSON            : service-account JSON (GitHub secret)
                           (GOOGLE_SERVICE_ACCOUNT also accepted)
  SHEET_ID               : Google spreadsheet id (defaults to the BAMIS/BMD sheet)
  SHEET_TAB              : tab name (default BMD_AWS_Dhaka)
  DEBUG_DUMP             : "1" to save debug_dump.json
"""

import json
import os
import re
import sys
from datetime import datetime, timedelta, timezone
from zoneinfo import ZoneInfo

import gspread
from google.oauth2.service_account import Credentials
from playwright.sync_api import sync_playwright

URL = "https://server6.bmd.gov.bd/weather-condition/?stCode=41923"
ST_CODE = "41923"
SHEET_ID = os.environ.get(
    "SHEET_ID", "1YKiQPMtUzd-AwU2cBYVozwfgKVRsHhrTBbc4KFFBQOM").strip()
SHEET_TAB = os.environ.get("SHEET_TAB", "BMD_AWS_Dhaka")
DEBUG_DUMP = os.environ.get("DEBUG_DUMP") == "1"
UTC = timezone.utc
DHAKA = ZoneInfo("Asia/Dhaka")

HEADER = [
    "observation_time_utc", "observation_time_bdt",
    "temperature_c", "humidity_pct", "rainfall_mm", "rain_period_h",
    "r_day_raw", "scraped_at_bdt", "station", "synop_report",
]

# SYNOP code table 4019 (tR): duration the rainfall amount covers, in hours
RAIN_PERIOD_H = {"1": 6, "2": 12, "3": 18, "4": 24, "5": 1,
                 "6": 2, "7": 3, "8": 9, "9": 15}


def to_float(v):
    try:
        f = float(str(v).replace(",", "").strip())
        return None if f != f else f
    except (TypeError, ValueError):
        return None


def _parse_rain_group(groups):
    """6RRRtR -> (mm, period_hours) or None."""
    for tok in groups:
        m = re.fullmatch(r"6(\d{3})([\d/])", tok)
        if not m:
            continue
        rrr = int(m.group(1))
        if rrr <= 989:
            mm = float(rrr)
        elif rrr == 990:
            mm = 0.0                      # trace
        else:
            mm = (rrr - 990) / 10         # 991-999 = 0.1-0.9 mm
        return mm, RAIN_PERIOD_H.get(m.group(2))
    return None


def decode_synop(rbody):
    """Return (temperature_c, rainfall_mm, rain_period_h) from a SYNOP report."""
    body = str(rbody).split("=")[0]
    tokens = body.split()
    if "AAXX" not in tokens:
        return None, None, None
    g = tokens[tokens.index("AAXX") + 1:]   # YYGGiw, IIiii, iihVV, Nddff, groups...
    if len(g) < 5:
        return None, None, None

    # temperature: 1 sn TTT  (sn 0 = +, 1 = -), tenths of a degree
    temp = None
    for tok in g[4:]:
        m = re.fullmatch(r"1([01])(\d{3})", tok)
        if m:
            temp = int(m.group(2)) / 10 * (-1 if m.group(1) == "1" else 1)
            break

    # rainfall: indicator ir = first digit of the iihVV group
    ir = g[2][0] if g[2] else "/"
    if "333" in g:
        k = g.index("333")
        sec1, sec3 = g[4:k], g[k + 1:]
    else:
        sec1, sec3 = g[4:], []

    rain = period = None
    if ir == "3":                  # precipitation omitted: amount is zero
        rain = 0.0
    elif ir in ("0", "1"):
        res = _parse_rain_group(sec1) or _parse_rain_group(sec3)
        if res:
            rain, period = res
    elif ir == "2":
        res = _parse_rain_group(sec3)
        if res:
            rain, period = res
    # ir == "4": rainfall not available -> None
    return temp, rain, period


def fetch_rows():
    """Open the page and capture the JSON the site itself requests."""
    holder, seen = {}, []
    with sync_playwright() as p:
        browser = p.chromium.launch()
        ctx = browser.new_context(
            user_agent=("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 "
                        "(KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"),
            ignore_https_errors=True,
        )
        page = ctx.new_page()

        def on_response(resp):
            u = resp.url
            if "public.php" not in u:
                return
            seen.append(u)
            if "public=lastdata" in u and f"stCode={ST_CODE}" in u and "rows=true" in u:
                try:
                    holder["json"] = resp.json()
                except Exception:
                    pass

        page.on("response", on_response)
        page.goto(URL, wait_until="networkidle", timeout=90_000)
        for _ in range(20):
            if "json" in holder:
                break
            page.wait_for_timeout(2_000)
        browser.close()

    print("public.php calls seen:", *seen, sep="\n  ")
    if DEBUG_DUMP:
        with open("debug_dump.json", "w", encoding="utf-8") as f:
            json.dump({"calls": seen, "lastdata": holder.get("json")},
                      f, ensure_ascii=False, indent=2)
    if "json" not in holder:
        return []
    rows = (holder["json"].get("data") or {}).get("row") or []
    return [r for r in rows if str(r.get("stCode")) == ST_CODE]


def build_table(rows, scraped_at):
    out = []
    for r in rows:
        try:
            t_utc = datetime.strptime(r["date_time"], "%Y-%m-%d %H:%M:%S").replace(tzinfo=UTC)
        except (KeyError, ValueError):
            continue
        temp, rain, period = decode_synop(r.get("rbody", ""))
        out.append([
            t_utc.strftime("%Y-%m-%d %H:%M"),
            t_utc.astimezone(DHAKA).strftime("%Y-%m-%d %H:%M"),
            "" if temp is None else temp,
            "" if to_float(r.get("humidity")) is None else to_float(r.get("humidity")),
            "" if rain is None else rain,
            "" if period is None else period,
            r.get("r_day", ""),
            scraped_at,
            "Dhaka (41923)",
            r.get("rbody", ""),
        ])
    return sorted(out, key=lambda x: x[0])


def norm_time(v):
    """Normalise a cell value to 'YYYY-MM-DD HH:MM'.
    Handles text and Google Sheets date serial numbers."""
    if isinstance(v, (int, float)):
        dt = datetime(1899, 12, 30) + timedelta(days=float(v), seconds=30)
        return dt.strftime("%Y-%m-%d %H:%M")
    t = str(v).strip()
    for fmt in ("%Y-%m-%d %H:%M", "%Y-%m-%d %H:%M:%S"):
        try:
            return datetime.strptime(t, fmt).strftime("%Y-%m-%d %H:%M")
        except ValueError:
            pass
    return t


def clean_sheet(ws):
    """Remove duplicate observations and turn date cells back into plain text."""
    values = ws.get_all_values(value_render_option="UNFORMATTED_VALUE")
    if len(values) < 2:
        return
    header, body = values[0], values[1:]
    seen, cleaned, changed = set(), [], False
    for row in body:
        row = list(row) + [""] * (len(HEADER) - len(row))
        if row[0] == "":
            changed = True
            continue
        key = norm_time(row[0])
        if key in seen:
            changed = True
            continue
        seen.add(key)
        for i in (0, 1):
            if row[i] != "":
                n = norm_time(row[i])
                if n != row[i]:
                    changed = True
                row[i] = n
        cleaned.append(row)
    if changed:
        ws.clear()
        ws.update(range_name="A1", values=[header] + cleaned, raw=True)
        print(f"Cleaned sheet: {len(body)} -> {len(cleaned)} rows (duplicates removed).")


def load_credentials_json():
    """Accept the secret under either name and fail with a clear message."""
    raw = (os.environ.get("GSHEET_JSON")
           or os.environ.get("GOOGLE_SERVICE_ACCOUNT") or "").strip()
    if not raw:
        sys.exit("ERROR: no Google credentials. Create a repository secret "
                 "GSHEET_JSON containing the full service-account JSON file, "
                 "and pass it in the workflow env.")
    try:
        return json.loads(raw)
    except json.JSONDecodeError:
        sys.exit("ERROR: the Google credentials secret is not valid JSON. Paste "
                 "the entire contents of the service-account .json file "
                 "(starting with '{' and ending with '}').")


def get_sheet():
    if not SHEET_ID:
        sys.exit("ERROR: SHEET_ID is empty. Set it in the workflow env "
                 "(the ID from the Google Sheet URL).")
    info = load_credentials_json()
    creds = Credentials.from_service_account_info(
        info, scopes=["https://www.googleapis.com/auth/spreadsheets",
                      "https://www.googleapis.com/auth/drive"])
    sh = gspread.authorize(creds).open_by_key(SHEET_ID)
    try:
        ws = sh.worksheet(SHEET_TAB)
    except gspread.WorksheetNotFound:
        ws = sh.add_worksheet(SHEET_TAB, rows=5000, cols=len(HEADER))
    values = ws.get_all_values()
    if not values:
        ws.append_row(HEADER)
    elif values[0][:len(HEADER)] != HEADER:
        if len(values) <= 1:
            # tab holds only an old/foreign header and no data: safe to replace it
            print("Tab has only an old header row; replacing it with the new columns.")
            ws.update(range_name="A1", values=[HEADER])
        else:
            sys.exit(f"ERROR: tab '{SHEET_TAB}' already has data with different "
                     "columns. Rename that tab (or set a new SHEET_TAB) and re-run.")
    clean_sheet(ws)
    return ws


def main():
    rows = fetch_rows()
    if not rows:
        print("ERROR: lastdata response not captured. Re-run with debug=1.")
        sys.exit(1)

    now = datetime.now(DHAKA).strftime("%Y-%m-%d %H:%M")
    table = build_table(rows, now)
    print(f"Observations received: {len(table)} "
          f"({table[0][0]} -> {table[-1][0]} UTC)")
    print("Latest:", table[-1][:6])

    ws = get_sheet()
    existing = {norm_time(v) for v in
                ws.col_values(1, value_render_option="UNFORMATTED_VALUE")[1:] if v != ""}
    new_rows = [r for r in table if r[0] not in existing]
    if new_rows:
        ws.append_rows(new_rows, value_input_option="RAW")
        print(f"Appended {len(new_rows)} new rows.")
    else:
        print("No new observations; nothing appended.")


if __name__ == "__main__":
    main()
