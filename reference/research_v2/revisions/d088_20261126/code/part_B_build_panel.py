"""Part B (D-078): weekly Tuesday panel 2019-01-01..2026-07-27 with record-year brand labels.
Spec: research_v2/specification/part_B_frozen.json. Run from repo root:
  .venv/Scripts/python.exe research_v2/code/part_B_build_panel.py
"""
import duckdb, hashlib, json, datetime, platform
from pathlib import Path

ROOT = Path(".").resolve()
V = Path("<D088_BUILD_WORKSPACE>")
OUT = V / "data/part_B"
spec = V / "specification/part_B_frozen.json"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
assert sha(spec) == (V / "specification/part_B_frozen.sha256").read_text().split()[0], "spec hash mismatch"
OUT.mkdir(parents=True, exist_ok=True)
assert not (OUT / "weekly_panel.parquet").exists(), "output exists; choose a new version"

inp = {
    "prices": "<D088_BUILD_WORKSPACE>/source_snapshot/prices.parquet",
    "src": "<D088_BUILD_WORKSPACE>/source_snapshot/source_records.parquet",
    "meta": "<D088_BUILD_WORKSPACE>/source_snapshot/station_metadata.csv",
    "taxon": "data/manual/reference/retailer_type_map_v0.csv",
    "ctx": "outputs/labels/site_context_v2/site_context_v2.csv",
    "saved_labels": "<D088_BUILD_WORKSPACE>/data/annual_brand_labels.csv",
}
c = duckdb.connect(); c.execute("SET threads=4"); c.execute("SET memory_limit='3GB'")
for k, p in inp.items():
    if p.endswith(".parquet"):
        c.execute(f"CREATE VIEW {k} AS SELECT * FROM read_parquet('{p}')")
    else:
        c.execute(f"CREATE VIEW {k} AS SELECT * FROM read_csv_auto('{p}', header=true, all_varchar=true)")

# 1. record-year labels, identical rule to prepare_unified_data.py, extended to 2026
c.execute("""
CREATE TABLE record_year AS
SELECT s.research_site_id, year(s.Date)::INTEGER AS year, s.StationId,
       CASE WHEN lower(trim(m.brand_norm))='cepsa' THEN 'moeve' ELSE nullif(lower(trim(m.brand_norm)),'') END brand,
       coalesce(t.type_l1,'unknown') type_l1
FROM src s LEFT JOIN meta m ON s.StationId=m.station_id
LEFT JOIN taxon t ON lower(trim(m.brand_norm))=lower(trim(t.brand_norm))
WHERE s.Date >= DATE '2019-01-01' AND s.Date <= DATE '2026-07-27'
GROUP BY ALL""")
c.execute("""
CREATE TABLE labels AS
WITH g AS (
 SELECT research_site_id, year, count(DISTINCT brand) n_brands, count(DISTINCT type_l1) n_types,
  count(*) FILTER(WHERE brand IS NULL) unlabelled_records,
  CASE WHEN count(DISTINCT brand)=1 AND count(*) FILTER(WHERE brand IS NULL)=0 THEN min(brand) END brand_record_year,
  CASE WHEN count(DISTINCT type_l1)=1 THEN min(type_l1) END type_l1_record_year
 FROM record_year GROUP BY 1,2)
SELECT *, CASE WHEN brand_record_year IS NULL THEN NULL
  WHEN type_l1_record_year='generic' OR brand_record_year IN ('generico','generic','sem marca') THEN 'SITE:'||research_site_id
  ELSE 'BRAND:'||brand_record_year END brand_identity,
  CASE WHEN brand_record_year IS NULL THEN NULL
  WHEN type_l1_record_year='generic' OR brand_record_year IN ('generico','generic','sem marca') THEN 'generic'
  ELSE brand_record_year END brand_category,
  CASE WHEN type_l1_record_year IS NULL THEN NULL WHEN type_l1_record_year='oil_major' THEN 'major'
       WHEN type_l1_record_year='hypermarket' THEN 'supermarket' ELSE 'other' END brand_group
FROM g""")
gate = c.execute("""
WITH s AS (SELECT research_site_id, year::INTEGER AS year, n_brands::INTEGER AS n_brands, brand_record_year,
                  type_l1_record_year, brand_identity FROM saved_labels),
     n AS (SELECT research_site_id, year, n_brands, brand_record_year, type_l1_record_year, brand_identity
           FROM labels WHERE year<=2025)
SELECT (SELECT count(*) FROM s), (SELECT count(*) FROM n),
       (SELECT count(*) FROM (SELECT * FROM s EXCEPT SELECT * FROM n)),
       (SELECT count(*) FROM (SELECT * FROM n EXCEPT SELECT * FROM s))""").fetchone()
print("label gate (saved rows, new rows, saved-new, new-saved):", gate)
assert gate[0] == gate[1] and gate[2] == 0 and gate[3] == 0, "record-year label gate failed"

# 2. site attributes
c.execute("""
CREATE TABLE sites AS
SELECT x.research_site_id, x.lat::DOUBLE lat, x.lon::DOUBLE lon, x.service_area::INTEGER service_area,
       m.district, m.municipality
FROM ctx x LEFT JOIN (SELECT research_site_id, min(district) district, min(municipality) municipality,
                             count(DISTINCT district) nd FROM meta WHERE research_site_id IS NOT NULL GROUP BY 1) m
USING(research_site_id)""")
assert c.execute("SELECT count(*) FROM sites WHERE district IS NULL").fetchone()[0] == 0

# 3. weekly Tuesday panel
c.execute("""
CREATE TABLE tue AS
SELECT p.research_site_id, p.FuelId fuel_id, p.Date::DATE AS date, date_trunc('week', p.Date)::DATE AS week,
       year(p.Date)::INTEGER AS year, 100*p.price_analysis price_cents, p.update_age_max,
       (p.update_age_max IS NOT NULL AND p.update_age_max<=2) fresh
FROM prices p WHERE p.FuelId IN ('2101','3201') AND isodow(p.Date)=2 AND p.price_analysis IS NOT NULL""")
c.execute("""
CREATE TABLE panel AS
WITH l AS (
 SELECT t.*, lag(date) OVER w prev_date, lag(price_cents) OVER w prev_price, lag(fresh) OVER w prev_fresh
 FROM tue t WINDOW w AS (PARTITION BY research_site_id, fuel_id ORDER BY date))
SELECT l.research_site_id, l.fuel_id, l.date, l.week, l.year, l.price_cents, l.update_age_max, l.fresh,
  CASE WHEN prev_date = date - INTERVAL 7 DAY AND fresh AND prev_fresh THEN round(price_cents-prev_price, 6) END delta_cents,
  (prev_date = date - INTERVAL 7 DAY AND fresh AND prev_fresh) fresh_pair,
  b.brand_record_year, b.brand_identity, b.brand_category, b.type_l1_record_year, b.brand_group,
  s.district, s.municipality, s.service_area
FROM l LEFT JOIN labels b USING(research_site_id, year) LEFT JOIN sites s USING(research_site_id)""")
c.execute("""ALTER TABLE panel ADD COLUMN direction INTEGER""")
c.execute("""UPDATE panel SET direction = CASE WHEN delta_cents IS NULL THEN NULL WHEN delta_cents>=0.05 THEN 1
                                              WHEN delta_cents<=-0.05 THEN -1 ELSE 0 END""")
c.execute(f"COPY (SELECT * FROM panel ORDER BY fuel_id, research_site_id, date) TO '{OUT/'weekly_panel.parquet'}' (FORMAT PARQUET, COMPRESSION ZSTD)")
c.execute(f"COPY (SELECT * FROM labels ORDER BY research_site_id, year) TO '{OUT/'site_year_labels.parquet'}' (FORMAT PARQUET, COMPRESSION ZSTD)")
c.execute(f"COPY (SELECT * FROM sites ORDER BY research_site_id) TO '{OUT/'site_attributes.csv'}' (HEADER)")
diag = c.execute("""
SELECT fuel_id, year, count(*) tuesdays, count(DISTINCT research_site_id) sites,
  avg(fresh::INT) share_fresh, sum(fresh_pair::INT) fresh_pairs,
  avg((brand_identity IS NULL)::INT) share_ambiguous_label, sum(service_area) service_area_rows
FROM panel GROUP BY ALL ORDER BY 1,2""").fetchall()
cols = ["fuel_id", "year", "tuesdays", "sites", "share_fresh", "fresh_pairs", "share_ambiguous_label", "service_area_rows"]
(OUT / "panel_coverage.csv").write_text(",".join(cols) + "\n" + "\n".join(",".join(str(x) for x in r) for r in diag) + "\n")
for r in diag: print(r)
manifest = {"created_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(), "spec_sha256": sha(spec),
            "code_sha256": sha(V / "code/part_B_build_panel.py"), "python": platform.python_version(),
            "duckdb": duckdb.__version__, "label_gate": {"saved_rows": gate[0], "recomputed_rows_2019_2025": gate[1], "differences": gate[2] + gate[3]},
            "inputs": {p: sha(p) for p in inp.values()},
            "outputs": {f.name: sha(f) for f in sorted(OUT.iterdir()) if f.name != "manifest.json"}}
(OUT / "manifest.json").write_text(json.dumps(manifest, indent=2))
print("done")
