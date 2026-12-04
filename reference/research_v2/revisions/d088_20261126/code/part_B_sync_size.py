"""Part B amendment 1 (post-result, labelled): equal-size weekly change agreement.
Spec: research_v2/specification/part_B_frozen.json + part_B_amendment_1.json. Run from repo root:
  .venv/Scripts/python.exe research_v2/code/part_B_sync_size.py
"""
import duckdb, hashlib, json, datetime
from pathlib import Path

V = Path("<D088_BUILD_WORKSPACE>"); OUT = V / "results/part_B_v1"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
for s in ["part_B_frozen", "part_B_amendment_1"]:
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

def run(tag, flt):
    c.execute(f"""CREATE OR REPLACE TABLE mv AS
      SELECT x.fuel_id, x.year, x.week, x.district, x.brand_identity, round(x.delta_cents, 1) AS v
      FROM p x JOIN site_year s USING (fuel_id, research_site_id, year)
      WHERE x.fresh_pair AND x.direction<>0 AND s.fresh_pairs>=s.min_n AND s.brand_identity IS NOT NULL {flt}""")
    # all-movers cells (for brand-district support we need N incl. non-movers: reuse >=3 movers as conservative rule)
    def cells(keys):
        k = ", ".join(keys)
        return f"""SELECT {k}, sum(m*(m-1)) eq, sum(m)*sum(m)-sum(m*m) AS dummy, sum(m) M FROM
                   (SELECT {k}, v, count(*) m FROM mv GROUP BY {k}, v) GROUP BY {k}"""
    q = f"""
    WITH bn AS ({cells(['fuel_id','year','week','brand_identity'])}),
         bd AS ({cells(['fuel_id','year','week','brand_identity','district'])}),
         idd AS ({cells(['fuel_id','year','week','brand_identity','district'])}),
         idn AS ({cells(['fuel_id','year','week','brand_identity'])}),
         d AS ({cells(['fuel_id','year','week','district'])}),
         n AS ({cells(['fuel_id','year','week'])}),
    wn AS (SELECT 'within_brand_national' AS scope, fuel_id, year, replace(brand_identity,'BRAND:','') AS brand,
           sum(eq) eq, sum(M*(M-1)) mp FROM bn JOIN bsup USING (fuel_id, year, brand_identity) WHERE M>=2 GROUP BY ALL),
    wd AS (SELECT 'within_brand_district' AS scope, fuel_id, year, replace(brand_identity,'BRAND:','') AS brand,
           sum(eq) eq, sum(M*(M-1)) mp FROM bd JOIN bsup USING (fuel_id, year, brand_identity) WHERE M>=3 GROUP BY ALL),
    pooled AS (SELECT scope, fuel_id, year, 'ALL_SUPPORTED_BRANDS' AS brand, sum(eq) eq, sum(mp) mp
               FROM (SELECT * FROM wn UNION ALL SELECT * FROM wd) GROUP BY ALL),
    cd AS (SELECT 'cross_brand_district' AS scope, a.fuel_id, a.year, 'ALL' AS brand, a.eq-b.eq eq, a.mp-b.mp mp FROM
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM d GROUP BY 1,2) a JOIN
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM idd GROUP BY 1,2) b USING (fuel_id, year)),
    cn AS (SELECT 'cross_brand_national' AS scope, a.fuel_id, a.year, 'ALL' AS brand, a.eq-b.eq eq, a.mp-b.mp mp FROM
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM n GROUP BY 1,2) a JOIN
           (SELECT fuel_id, year, sum(eq) eq, sum(M*(M-1)) mp FROM idn GROUP BY 1,2) b USING (fuel_id, year))
    SELECT '{tag}' AS panel, 'POST_RESULT_AMENDMENT_1' AS status, scope, fuel_id, year, brand, mp mover_pairs,
           eq equal_size_pairs, eq/mp E_equal_size
    FROM (SELECT * FROM wn UNION ALL SELECT * FROM wd UNION ALL SELECT * FROM pooled UNION ALL SELECT * FROM cd UNION ALL SELECT * FROM cn)
    ORDER BY scope, fuel_id, brand, year"""
    name = f"sync_size_yearly_{'main' if tag=='main' else 'constant_panel'}.csv"
    c.execute(f"COPY ({q}) TO '{(OUT/name).as_posix()}' (HEADER)"); print("saved", name)

run("main", "")
run("constant_2019_2025", "AND (x.fuel_id, x.research_site_id) IN (SELECT (fuel_id, research_site_id) FROM constant_sites)")
m = json.loads((OUT / "manifest_analysis.json").read_text())
m["amendment_1"] = {"created_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(),
    "spec_sha256": sha(V / "specification/part_B_amendment_1.json"), "code_sha256": sha(V / "code/part_B_sync_size.py"),
    "outputs": {n: sha(OUT / n) for n in ["sync_size_yearly_main.csv", "sync_size_yearly_constant_panel.csv"]}}
(OUT / "manifest_analysis.json").write_text(json.dumps(m, indent=2))
