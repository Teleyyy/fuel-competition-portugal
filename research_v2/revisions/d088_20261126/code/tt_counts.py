"""D-085: rival counts in drive minutes (fine/coarse grids; P1, P2, P3, P1 symmetric) and in matched road km.
Counting rules copied from research_v2/code/prepare_unified_data.py: same year and fuel, destinations with
service_area = 0, groups same/other/unknown and other-brand supermarket/non-supermarket.
Run from repo root: .venv/Scripts/python.exe research_v2/code/tt_counts.py"""
import duckdb, hashlib, json, datetime
from pathlib import Path
V = Path("research_v2"); T = V / "results/travel_time_v1"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
spec = V / "specification/TT_travel_time_frozen.json"
assert sha(spec) == (V / "specification/TT_travel_time_frozen.sha256").read_text().split()[0]
FINE = [1, 2, 3, 4, 5, 6, 7.5, 10, 12.5, 15, 20]
COARSE = [1, 5, 10, 15, 20, 25, 30]
c = duckdb.connect(); c.execute("SET threads=8"); c.execute("SET memory_limit='6GB'")
c.execute(f"CREATE VIEW roster AS SELECT * FROM read_parquet('{(V/'data/annual_reporting_roster.parquet').as_posix()}')")
c.execute(f"CREATE VIEW sample AS SELECT research_site_id, year, fuel_id FROM read_parquet('{(V/'data/annual_common_sample.parquet').as_posix()}') WHERE fuel_id IN ('2101','3201')")
for P in ["P1", "P2", "P3"]:
    c.execute(f"""CREATE TABLE m_{P} AS SELECT origin, destination, straight_m, duration_s/60.0 AS minutes, distance_m
                  FROM read_csv('{(T/f'matrix_{P}.csv').as_posix()}', header=true, columns={{'origin':'VARCHAR','destination':'VARCHAR','straight_m':'DOUBLE','duration_s':'DOUBLE','distance_m':'DOUBLE'}})""")
c.execute("""CREATE TABLE m_P1sym AS SELECT a.origin, a.destination, a.straight_m, (a.minutes + b.minutes)/2 AS minutes, (a.distance_m+b.distance_m)/2 AS distance_m
             FROM m_P1 a JOIN m_P1 b ON a.origin=b.destination AND a.destination=b.origin""")
c.execute(f"CREATE VIEW ledger AS SELECT origin, destination, distance_meters FROM read_parquet('{Path('outputs/road_distance_40km_v1/pair_ledger.parquet').as_posix()}') WHERE status='routed'")

# ---- D-086: matched km thresholds km(t) = median OSRM P1 km for focal->roster pairs with P1 time in [0.95t, 1.05t]
c.execute("CREATE TABLE focal_sites AS SELECT DISTINCT research_site_id FROM sample")
rows = []
for grid, cuts in [("fine", FINE), ("coarse", COARSE)]:
    for t in cuts:
        r = c.execute(f"""SELECT median(m.distance_m)/1000, count(*) FROM m_P1 m
                          WHERE m.origin IN (SELECT research_site_id FROM focal_sites) AND m.minutes BETWEEN {0.95*t} AND {1.05*t}""").fetchone()
        rows.append((grid, t, r[0], r[1]))
c.execute("CREATE TABLE kmt (grid VARCHAR, t DOUBLE, km DOUBLE, pairs BIGINT)")
c.executemany("INSERT INTO kmt VALUES (?,?,?,?)", rows)
c.execute(f"COPY kmt TO '{(T/'matched_km_thresholds.csv').as_posix()}' (HEADER)")
print(c.execute("SELECT * FROM kmt").fetchall())

def counts(name, pairs_sql, value_col, cuts):
    arr = "[" + ",".join(str(x) for x in cuts) + "]"
    c.execute(f"""CREATE OR REPLACE TABLE pb AS SELECT origin, destination,
                  list_count(list_filter({arr}, x -> x < {value_col})) + 1 AS band
                  FROM ({pairs_sql}) WHERE {value_col} <= {cuts[-1]}""")
    c.execute(f"""CREATE OR REPLACE TABLE contrib AS
      SELECT a.research_site_id, a.year, a.fuel_id, p.band,
       count(*)::INT n_total,
       count(*) FILTER (WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL AND a.brand_identity=b.brand_identity)::INT n_same,
       count(*) FILTER (WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL AND a.brand_identity<>b.brand_identity)::INT n_other,
       count(*) FILTER (WHERE a.brand_identity IS NULL OR b.brand_identity IS NULL)::INT n_unknown,
       count(*) FILTER (WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL AND a.brand_identity<>b.brand_identity AND b.type_l1_record_year='hypermarket')::INT n_other_supermarket,
       count(*) FILTER (WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL AND a.brand_identity<>b.brand_identity AND b.type_l1_record_year IN ('oil_major','independent','generic'))::INT n_other_non_supermarket
      FROM pb p JOIN roster a ON p.origin=a.research_site_id JOIN roster b ON p.destination=b.research_site_id AND a.year=b.year AND a.fuel_id=b.fuel_id
      WHERE b.service_area=0 AND a.fuel_id IN ('2101','3201') GROUP BY ALL""")
    base = ["n_total", "n_same", "n_other", "n_unknown", "n_other_supermarket", "n_other_non_supermarket"]
    co = ",".join(f"coalesce(c.{x},0)::INT {x}" for x in base)
    win = ",".join(f"(sum({x}) OVER w)::INT {x.replace('n_','cum_',1)}" for x in base)
    c.execute(f"""CREATE OR REPLACE TABLE out_{name} AS
      WITH g AS (SELECT s.research_site_id, s.year, s.fuel_id, b AS band FROM sample s CROSS JOIN range(1, {len(cuts)+1}) r(b)),
      bc AS (SELECT g.*, {co} FROM g LEFT JOIN contrib c USING (research_site_id, year, fuel_id, band))
      SELECT '{name}' AS metric, *, n_total-n_same-n_other_supermarket-n_other_non_supermarket AS n_unknown_extended, {win}
      FROM bc WINDOW w AS (PARTITION BY research_site_id, year, fuel_id ORDER BY band ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)""")
    c.execute(f"ALTER TABLE out_{name} ADD COLUMN cum_unknown_extended INT")
    c.execute(f"UPDATE out_{name} SET cum_unknown_extended = cum_total-cum_same-cum_other_supermarket-cum_other_non_supermarket")
    bad = c.execute(f"SELECT count(*) FROM out_{name} WHERE n_total<>n_same+n_other+n_unknown").fetchone()[0]
    assert bad == 0, name
    return name

names = []
for P in ["P1", "P2", "P3", "P1sym"]:
    for grid, cuts in [("fine", FINE), ("coarse", COARSE)]:
        names.append(counts(f"min_{grid}_{P}", f"SELECT origin, destination, minutes FROM m_{P}", "minutes", cuts))
for grid in ["fine", "coarse"]:
    km = [r[0] for r in c.execute(f"SELECT km FROM kmt WHERE grid='{grid}' ORDER BY t").fetchall()]
    names.append(counts(f"kmmatched_{grid}", "SELECT origin, destination, distance_m/1000.0 AS km FROM m_P1", "km", km))
RADII = json.load(open(V/"specification/design_D076_frozen.json"))["radii_km"]
assert len(RADII) == 20
names.append(counts("osrmkm_d076", "SELECT origin, destination, distance_m/1000.0 AS km FROM m_P1", "km", RADII))
c.execute("CREATE TABLE allc AS " + " UNION ALL ".join(f"SELECT * FROM out_{n}" for n in names))
c.execute(f"COPY allc TO '{(T/'rival_counts_tt.parquet').as_posix()}' (FORMAT PARQUET, COMPRESSION ZSTD)")
# authority screen: distinct rival fascias within 10 and 20 minutes (all profiles)
for P in ["P1", "P2", "P3"]:
    c.execute(f"""CREATE OR REPLACE TABLE fas_{P} AS
      SELECT a.research_site_id, a.year, a.fuel_id, '{P}' AS profile,
        count(DISTINCT b.brand_identity) FILTER (WHERE m.minutes<=10 AND b.brand_identity IS NOT NULL AND b.brand_identity<>coalesce(a.brand_identity,'~'))::INT AS fascias_10,
        count(DISTINCT b.brand_identity) FILTER (WHERE m.minutes<=20 AND b.brand_identity IS NOT NULL AND b.brand_identity<>coalesce(a.brand_identity,'~'))::INT AS fascias_20
      FROM sample s JOIN roster a USING (research_site_id, year, fuel_id)
      LEFT JOIN m_{P} m ON m.origin=a.research_site_id
      LEFT JOIN roster b ON b.research_site_id=m.destination AND b.year=a.year AND b.fuel_id=a.fuel_id AND b.service_area=0
      GROUP BY ALL""")
c.execute("CREATE TABLE fas AS SELECT * FROM fas_P1 UNION ALL SELECT * FROM fas_P2 UNION ALL SELECT * FROM fas_P3")
c.execute(f"COPY fas TO '{(T/'fascia_counts.csv').as_posix()}' (HEADER)")
json.dump({"created_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(), "spec_sha256": sha(spec),
           "code_sha256": sha(V/"code/tt_counts.py"),
           "inputs": {p: sha(p) for p in [str(T/f"matrix_{P}.csv") for P in ["P1","P2","P3"]] + ["outputs/road_distance_40km_v1/pair_ledger.parquet", str(V/"data/annual_reporting_roster.parquet"), str(V/"data/annual_common_sample.parquet")]},
           "outputs": {f: sha(T/f) for f in ["matched_km_thresholds.csv", "rival_counts_tt.parquet", "fascia_counts.csv"]},
           "metrics": names, "amendment": "D-086 (TT_amendment_1_pre_result.json): km reference and matched km from OSRM P1 distances"}, open(T/"manifest_counts.json", "w"), indent=2)
print("done", names)
