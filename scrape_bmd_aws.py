"""
BMD weather-condition scraper (Dhaka AWS, stCode=41923)

The page draws three time-series charts (temperature, humidity, rainfall)
with JavaScript. This script opens it in headless Chromium, reads the data
points straight out of the chart objects, merges the three series by
timestamp, and appends only NEW timestamps to a Google Sheet. The first run
therefore back-fills the whole "last 72 hours" window.

Env vars:
  GOOGLE_SERVICE_ACCOUNT : service-account JSON (GitHub secret)
  SHEET_ID               : Google spreadsheet id
  SHEET_TAB              : tab name (default BMD_AWS_Dhaka)
  DEBUG_DUMP             : "1" to save debug_dump.json (charts, JSON calls, page text)
"""

import json
import os
import sys
from datetime import datetime
from zoneinfo import ZoneInfo

import gspread
from google.oauth2.service_account import Credentials
from playwright.sync_api import sync_playwright

URL = "https://server6.bmd.gov.bd/weather-condition/?stCode=41923"
SHEET_ID = os.environ["SHEET_ID"]
SHEET_TAB = os.environ.get("SHEET_TAB", "BMD_AWS_Dhaka")
DEBUG_DUMP = os.environ.get("DEBUG_DUMP") == "1"
DHAKA = ZoneInfo("Asia/Dhaka")

HEADER = [
    "observation_time", "temperature_c", "humidity_pct", "rainfall_mm",
    "scraped_at_bdt", "station",
]
FIELDS = ["temperature_c", "humidity_pct", "rainfall_mm"]
# If chart titles can't be read, fall back to the page order of the charts
PAGE_ORDER = ["temperature_c", "humidity_pct", "rainfall_mm"]

# Reads every chart on the page, whichever common library draws it.
JS_EXTRACT = r"""
() => {
  const charts = [];
  const libs = {
    highcharts: !!window.Highcharts, chartjs: !!window.Chart,
    echarts: !!window.echarts, apexcharts: !!window.ApexCharts,
    plotly: !!window.Plotly, amcharts: !!(window.am4charts || window.am5),
    google: !!(window.google && google.visualization),
  };

  // ---- Highcharts
  if (window.Highcharts && Highcharts.charts) {
    Highcharts.charts.filter(Boolean).forEach(c => {
      const title = (c.title && c.title.textStr) || '';
      const yt = (c.yAxis && c.yAxis[0] && c.yAxis[0].axisTitle &&
                  c.yAxis[0].axisTitle.textStr) || '';
      const series = c.series.map(s => {
        const ax = s.xAxis || {};
        const cats = ax.categories;
        const dt = ax.isDatetimeAxis || (ax.options && ax.options.type === 'datetime');
        const xs = s.xData || [], ys = s.yData || [];
        return {
          name: s.name || '',
          points: xs.map((x, i) => [
            (cats && cats[x] !== undefined) ? String(cats[x])
              : (dt ? Highcharts.dateFormat('%Y-%m-%d %H:%M', x) : x),
            ys[i]
          ])
        };
      });
      charts.push({lib: 'highcharts', title: title + ' ' + yt, series});
    });
  }

  // ---- Chart.js
  if (window.Chart && Chart.instances) {
    Object.values(Chart.instances).forEach(c => {
      const o = c.options || {};
      const title = (o.plugins && o.plugins.title && o.plugins.title.text) ||
                    (o.title && o.title.text) || '';
      const labels = (c.data && c.data.labels) || [];
      const series = (c.data.datasets || []).map(d => ({
        name: d.label || '',
        points: (d.data || []).map((v, i) =>
          (v && typeof v === 'object' && 'y' in v) ? [v.x, v.y] : [labels[i], v])
      }));
      charts.push({lib: 'chartjs', title: String(title), series});
    });
  }

  // ---- ECharts
  if (window.echarts) {
    document.querySelectorAll('[_echarts_instance_]').forEach(el => {
      const inst = echarts.getInstanceByDom(el);
      if (!inst) return;
      const opt = inst.getOption();
      const title = (opt.title && opt.title[0] && opt.title[0].text) || '';
      const xs = (opt.xAxis && opt.xAxis[0] && opt.xAxis[0].data) || [];
      const series = (opt.series || []).map(s => ({
        name: s.name || '',
        points: (s.data || []).map((v, i) => {
          if (Array.isArray(v)) return [v[0], v[1]];
          if (v && typeof v === 'object' && 'value' in v)
            return Array.isArray(v.value) ? [v.value[0], v.value[1]] : [xs[i], v.value];
          return [xs[i], v];
        })
      }));
      charts.push({lib: 'echarts', title: String(title), series});
    });
  }

  // ---- ApexCharts
  if (window.Apex && Apex._chartInstances) {
    Apex._chartInstances.forEach(i => {
      const w = i.chart.w, cfg = w.config;
      const cats = (cfg.xaxis && cfg.xaxis.categories) || w.globals.labels || [];
      const series = (cfg.series || []).map(s => ({
        name: s.name || '',
        points: (s.data || []).map((v, k) =>
          (v && typeof v === 'object' && 'y' in v) ? [v.x, v.y] : [cats[k], v])
      }));
      charts.push({lib: 'apexcharts',
                   title: String((cfg.title && cfg.title.text) || ''), series});
    });
  }

  // ---- Plotly
  document.querySelectorAll('.js-plotly-plot').forEach(el => {
    const t = (el.layout && el.layout.title &&
               (el.layout.title.text || el.layout.title)) || '';
    charts.push({lib: 'plotly', title: String(t),
      series: (el.data || []).map(tr => ({
        name: tr.name || '',
        points: (tr.x || []).map((x, i) => [x, (tr.y || [])[i]])
      }))});
  });

  return {libs, charts};
}
"""


def to_float(v):
    if isinstance(v, (list, tuple)) and v:
        v = v[-1]
    try:
        f = float(str(v).replace(",", "").strip())
        return None if f != f else f
    except (TypeError, ValueError):
        return None


def norm_time(x):
    """Normalise an x value to 'YYYY-MM-DD HH:MM' when possible."""
    if isinstance(x, (int, float)) and x > 1e11:  # epoch ms
        return datetime.fromtimestamp(x / 1000, DHAKA).strftime("%Y-%m-%d %H:%M")
    s = str(x).strip()
    try:
        return datetime.fromisoformat(s.replace("Z", "")).strftime("%Y-%m-%d %H:%M")
    except ValueError:
        return s


def classify(chart):
    text = (chart["title"] + " " + " ".join(s["name"] for s in chart["series"])).lower()
    if "humid" in text:
        return "humidity_pct"
    if "rain" in text:
        return "rainfall_mm"
    if "temp" in text:
        return "temperature_c"
    return None


def build_table(charts):
    """Map charts -> fields, then merge all series by timestamp."""
    charts = [c for c in charts if any(s["points"] for s in c["series"])]
    mapping = {}
    for i, c in enumerate(charts):
        field = classify(c)
        if field and field not in mapping:
            mapping[field] = c
    # fallback by page order if titles didn't identify everything
    if len(mapping) < 3 and len(charts) >= 3:
        mapping = {f: charts[i] for i, f in enumerate(PAGE_ORDER)}
        print("WARNING: chart titles not recognised; using page order "
              "(temperature, humidity, rainfall).")

    merged = {}
    for field, chart in mapping.items():
        series = next(s for s in chart["series"] if s["points"])
        for x, y in series["points"]:
            merged.setdefault(norm_time(x), {})[field] = to_float(y)
        print(f"{field}: chart='{chart['title'].strip()}' ({chart['lib']}), "
              f"{len(series['points'])} points, "
              f"first={series['points'][0]}, last={series['points'][-1]}")
    return dict(sorted(merged.items()))


def scrape():
    json_calls = []
    with sync_playwright() as p:
        browser = p.chromium.launch()
        ctx = browser.new_context(
            user_agent=("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 "
                        "(KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"),
            ignore_https_errors=True,
        )
        page = ctx.new_page()

        def on_response(resp):
            try:
                if "json" in resp.headers.get("content-type", "") or resp.url.endswith(".json"):
                    json_calls.append({"url": resp.url, "body": resp.json()})
            except Exception:
                pass

        page.on("response", on_response)
        page.goto(URL, wait_until="networkidle", timeout=90_000)

        # wait until at least 3 charts have data (up to 45 s)
        result = {"libs": {}, "charts": []}
        for _ in range(15):
            page.wait_for_timeout(3_000)
            result = page.evaluate(JS_EXTRACT)
            filled = [c for c in result["charts"] if any(s["points"] for s in c["series"])]
            if len(filled) >= 3:
                break

        print("Chart libraries detected:", result["libs"])
        print("Charts found:", len(result["charts"]))

        if DEBUG_DUMP:
            with open("debug_dump.json", "w", encoding="utf-8") as f:
                json.dump({"libs": result["libs"], "charts": result["charts"],
                           "json_calls": json_calls,
                           "visible_text": page.inner_text("body")},
                          f, ensure_ascii=False, indent=2, default=str)
            print("JSON endpoints seen:")
            for c in json_calls:
                print("  ", c["url"])

        browser.close()
    return result["charts"]


def get_sheet():
    info = json.loads(os.environ["GOOGLE_SERVICE_ACCOUNT"])
    creds = Credentials.from_service_account_info(
        info, scopes=["https://www.googleapis.com/auth/spreadsheets",
                      "https://www.googleapis.com/auth/drive"])
    sh = gspread.authorize(creds).open_by_key(SHEET_ID)
    try:
        ws = sh.worksheet(SHEET_TAB)
    except gspread.WorksheetNotFound:
        ws = sh.add_worksheet(SHEET_TAB, rows=5000, cols=len(HEADER))
    if not ws.get_all_values():
        ws.append_row(HEADER)
    return ws


def main():
    charts = scrape()
    table = build_table(charts)
    if not table:
        print("ERROR: no chart data found. Re-run with debug=1 and inspect debug_dump.json.")
        sys.exit(1)

    ws = get_sheet()
    existing = set(ws.col_values(1)[1:])
    now = datetime.now(DHAKA).strftime("%Y-%m-%d %H:%M")

    rows = []
    for t, vals in table.items():
        if t in existing:
            continue
        rows.append([t] + ["" if vals.get(f) is None else vals[f] for f in FIELDS]
                    + [now, "Dhaka (41923)"])

    if rows:
        ws.append_rows(rows, value_input_option="USER_ENTERED")
        print(f"Appended {len(rows)} new rows ({rows[0][0]} -> {rows[-1][0]}).")
    else:
        print("No new timestamps; nothing appended.")


if __name__ == "__main__":
    main()
