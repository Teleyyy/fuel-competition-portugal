"""Part B amendment 2 (D-081): equal-size agreement with and without tax-change weeks, 2023-2026.
Spec: research_v2/specification/part_B_frozen.json + part_B_amendment_1.json. Run from repo root:
  .venv/Scripts/python.exe research_v2/code/part_B_sync_size.py
"""
import duckdb, hashlib, json, datetime
from pathlib import Path

V = Path("<D088_BUILD_WORKSPACE>"); OUT = V / "results/part_B_v1"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
for s in ["part_B_frozen", "part_B_amendment_1", "part_B_amendment_2_taxweeks"]:
    assert sha(V / f"specification/{s}.json") == (V / f"specification/{s}.sha256").read_text().split()[0]
panel = V / "data/part_B/weekly_panel.parquet"
c = duckdb.connect(); c.execute("SET threads=2"); c.execute("SET memory_limit='1400MB'")
c.execute(f"CREATE VIEW p AS SELECT * FROM read_parquet('{panel.as_posix()}')")
c.execute("""
CREATE TABLE site_year AS
SELECT fuel_id, research_site_id, year, any_value(brand_identity) brand_identity,
  count(*) FILTER (WHERE fresh_pair) fresh_pairs, CASE WHEN year=2026 THEN 13 ELSE 26 END min_n
FROM p GROUP BY fuel_id, research_site_id, year""")
c.execute("""CREATE TABLE constant_sites AS SELECT fuel_id, research_site_id FROM site_year
  WHERE year BETWEEN 2019 AND 2025 GROUP BY 1,2
  HAVING count(*) FILTER (WHERE fresh_pairs>=min_n AND brand_identity IS NOT NULL)=7 AND count(DISTINCT brand_identity)=1""")
c.execute("""CREATE TABLE bsup AS SELECT fuel_id, year, brand_identity FROM site_year
  WHERE fresh_pairs>=min_n AND brand_identity LIKE 'BRAND:%' GROUP BY ALL HAVING count(*)>=20""")


TAX = "outputs/erse_fiscal_preflight_v1/daily_tax_calendar.csv"
c.execute(f"""CREATE TABLE taxchg AS
  WITH t AS (SELECT fuel_id::VARCHAR fuel_id, date, isp_mcent, carbon_mcent, vat_rate,
     lag(isp_mcent) OVER w pi, lag(carbon_mcent) OVER w pc, lag(vat_rate) OVER w pv, lag(date) OVER w pd
     FROM read_csv_auto('{TAX}') WINDOW w AS (PARTITION BY fuel_id ORDER BY date))
  SELECT fuel_id, date FROM t WHERE date >= DATE '2023-01-03' AND pd = date - 1
   AND (isp_mcent <> pi OR carbon_mcent <> pc OR vat_rate <> pv)""")
c.execute("""CREATE TABLE weeks AS
  SELECT DISTINCT fuel_id, date AS tue FROM p WHERE date - 7 >= DATE '2023-01-02' AND date <= DATE '2026-07-21'""")
c.execute("""CREATE TABLE taxweek AS SELECT w.fuel_id, w.tue, count(x.date) n_changes,
  string_agg(x.date::VARCHAR, ';') change_dates FROM weeks w LEFT JOIN taxchg x
  ON x.fuel_id=w.fuel_id AND x.date > w.tue - 7 AND x.date <= w.tue GROUP BY 1,2""")
c.execute(f"COPY (SELECT * FROM taxweek ORDER BY 1,2) TO '{(OUT/'tax_weeks.csv').as_posix()}' (HEADER)")

def cells(keys):
    k = ", ".join(keys)
    return f"""SELECT {k}, sum(m*(m-1)) eq, sum(m) M FROM
               (SELECT {k}, v, count(*) m FROM mv GROUP BY {k}, v) GROUP BY {k}"""
def run(panel_tag, version, flt):
    c.execute(f"""CREATE OR REPLACE TABLE mv AS
      SELECT x.fuel_id, x.year, x.week, x.district, x.brand_identity, round(x.delta_cents, 1) AS v
      FROM p x JOIN site_year s USING (fuel_id, research_site_id, year)
      WHERE x.fresh_pair AND x.direction<>0 AND s.fresh_pairs>=s.min_n AND s.brand_identity IS NOT NULL {flt}""")
    q = f"""
    WITH bn AS ({cells(['fuel_id','year','week','brand_identity'])}),
         bd AS ({cells(['fuel_id','year','week','brand_identity','district'])}),
         d AS ({cells(['fuel_id','year','week','district'])}),
         n AS ({cells(['fuel_id','year','week'])}),
    wn AS (SELECT 'within_brand_national' AS scope, fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp
           FROM bn JOIN bsup USING (fuel_id, year, brand_identity) WHERE M>=2 GROUP BY ALL),
    wd AS (SELECT 'within_brand_district' AS scope, fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp
           FROM bd JOIN bsup USING (fuel_id, year, brand_identity) WHERE M>=3 GROUP BY ALL),
    idd AS (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM bd GROUP BY 1,2),
    cd AS (SELECT 'cross_brand_district' AS scope, a.fuel_id, a.year, a.eq-b.eq eq, a.mp-b.mp mp FROM
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM d GROUP BY 1,2) a JOIN idd b USING (fuel_id, year)),
    idn AS (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM bn GROUP BY 1,2),
    cn AS (SELECT 'cross_brand_national' AS scope, a.fuel_id, a.year, a.eq-b.eq eq, a.mp-b.mp mp FROM
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM n GROUP BY 1,2) a JOIN idn b USING (fuel_id, year)),
    wk AS (SELECT fuel_id, year, count(DISTINCT week) AS weeks FROM mv GROUP BY 1,2)
    SELECT '{panel_tag}' AS panel, '{version}' AS version, scope, fuel_id, year, weeks, mp mover_pairs, eq equal_size_pairs, eq/mp E_equal_size
    FROM (SELECT * FROM wn UNION ALL SELECT * FROM wd UNION ALL SELECT * FROM cd UNION ALL SELECT * FROM cn) JOIN wk USING (fuel_id, year)"""
    return c.execute(q).fetchall()

per = "AND x.date - 7 >= DATE '2023-01-02' AND x.date <= DATE '2026-07-21'"
notax = per + " AND (x.fuel_id, x.date) IN (SELECT (fuel_id, tue) FROM taxweek WHERE n_changes=0)"
const = "AND (x.fuel_id, x.research_site_id) IN (SELECT (fuel_id, research_site_id) FROM constant_sites)"
rows = []
for ptag, pf in [("main", ""), ("constant_2019_2025", const)]:
    rows += run(ptag, "CALENDAR_INCOMPLETE_UNFILTERED", pf + " AND x.date - 7 < DATE '2023-01-02'")
    rows += run(ptag, "ALL_WEEKS_2023_2026", pf + " " + per)
    rows += run(ptag, "EXCLUDING_TAX_WEEKS_2023_2026", pf + " " + notax)
cols = ["panel","version","scope","fuel_id","year","weeks","mover_pairs","equal_size_pairs","E_equal_size"]
with open(OUT/"sync_size_taxweeks.csv","w",encoding="utf-8") as f:
    f.write(",".join(cols) + chr(10))
    for r in sorted(rows, key=lambda r:(r[0],r[2],r[3],r[4],r[1])): f.write(",".join(str(x) for x in r) + chr(10))
m = json.loads((OUT / "manifest_analysis.json").read_text())
m["amendment_2_taxweeks"] = {"created_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(),
    "spec_sha256": sha(V / "specification/part_B_amendment_2_taxweeks.json"), "code_sha256": sha(V / "code/part_B_sync_size_taxweeks.py"),
    "tax_calendar_sha256": sha(TAX), "outputs": {n: sha(OUT / n) for n in ["sync_size_taxweeks.csv", "tax_weeks.csv"]}}
(OUT / "manifest_analysis.json").write_text(json.dumps(m, indent=2))
print("done")
