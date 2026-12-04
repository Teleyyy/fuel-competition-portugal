"""Prepare D-076 labels, counts and model samples from frozen local data."""
import argparse
import hashlib
import json
import platform
import time
from datetime import datetime,timezone
from pathlib import Path

import duckdb

parser=argparse.ArgumentParser()
parser.add_argument("repository",type=Path)
parser.add_argument("version",type=Path)
args=parser.parse_args()
root=args.repository.resolve();version=args.version.resolve()
out=version/"data";diag=version/"diagnostics"
out.mkdir(exist_ok=True,parents=True);diag.mkdir(exist_ok=True,parents=True)
cfg=json.loads((version/"specification/design_D076_frozen.json").read_text(encoding="utf8"))
assert cfg["decision"]=="D-076"
def path(s):return str(root/s).replace("\\","/")
def quoted(s):return "'"+str(s).replace("\\","/").replace("'","''")+"'"
con=duckdb.connect()
con.execute("SET threads=2")
con.execute("SET memory_limit='1200MB'")
scratch=version/"_scratch";scratch.mkdir(exist_ok=True)
con.execute("SET temp_directory="+quoted(scratch))
inputs={}
def view(name,relative):
    p=root/relative
    assert p.is_file(),p
    inputs[relative]=p
    reader="read_parquet" if p.suffix==".parquet" else "read_csv_auto"
    option="" if p.suffix==".parquet" else ", header=true, all_varchar=true"
    con.execute(f"CREATE VIEW {name} AS SELECT * FROM {reader}({quoted(p)}{option})")
def export(query,name):
    p=(out if not name.startswith("diagnostic_") else diag)/name
    reader="PARQUET, COMPRESSION ZSTD" if p.suffix==".parquet" else "CSV, HEADER TRUE"
    con.execute(f"COPY ({query}) TO {quoted(p)} (FORMAT {reader})")
    print("Wrote "+p.name,flush=True)
view("src","data/derived/working_v2/source_records.parquet")
view("prices","data/derived/working_v2/prices.parquet")
view("meta","data/derived/working_v2/station_metadata.csv")
view("taxon","data/manual/reference/retailer_type_map_v0.csv")
view("annual_saved","outputs/distance_stage_final_v1/full/annual_feature_table.parquet")
view("context","outputs/labels/site_context_v2/site_context_v2.csv")
view("pair_e","data/derived/static_euclidean_pairs_v2/station_pairs_euclidean_40km.parquet")
view("pair_r","outputs/road_distance_40km_v1/pair_ledger.parquet")
view("attach","outputs/road_network_v1/station_attach.csv")
view("current_types","outputs/labels/retailer_type_v0/site_retailer_type_v0.csv")
traffic=out/"traffic_station_D076.csv"
assert traffic.exists(),"Run prepare_traffic.py first"
con.execute(f"CREATE VIEW traffic AS SELECT * FROM read_csv_auto({quoted(traffic)},header=true)")
con.execute("""
CREATE TABLE record_year AS
SELECT s.research_site_id,year(s.Date)::INTEGER AS year,s.StationId,
       CASE WHEN lower(trim(m.brand_norm))='cepsa' THEN 'moeve'
            ELSE nullif(lower(trim(m.brand_norm)),'') END brand,
       coalesce(t.type_l1,'unknown') type_l1,
       count(DISTINCT s.Date) observed_days
FROM src s LEFT JOIN meta m ON s.StationId=m.station_id
LEFT JOIN taxon t ON lower(trim(m.brand_norm))=lower(trim(t.brand_norm))
WHERE s.Date >= DATE '2019-01-01' AND s.Date < DATE '2026-01-01'
GROUP BY ALL
""")
con.execute("""
CREATE TABLE annual_labels AS
WITH grouped AS (
SELECT research_site_id,year,
 count(DISTINCT brand) n_brands,count(DISTINCT type_l1) n_types,
 count(*) FILTER(WHERE brand IS NULL) unlabelled_records,
 string_agg(DISTINCT brand,' | ' ORDER BY brand) brand_candidates,
 string_agg(DISTINCT StationId,' | ' ORDER BY StationId) station_ids,
 CASE WHEN count(DISTINCT brand)=1 AND count(*) FILTER(WHERE brand IS NULL)=0 THEN min(brand) END brand_record_year,
 CASE WHEN count(DISTINCT type_l1)=1 THEN min(type_l1) END type_l1_record_year
FROM record_year GROUP BY research_site_id,year)
SELECT *,CASE WHEN brand_record_year IS NULL THEN NULL
              WHEN type_l1_record_year='generic' OR brand_record_year IN ('generico','generic','sem marca')
                THEN 'SITE:'||research_site_id ELSE 'BRAND:'||brand_record_year END brand_identity
FROM grouped
""")
export("SELECT * FROM record_year ORDER BY research_site_id,year,StationId","record_year_label_support.csv")
export("SELECT * FROM annual_labels ORDER BY research_site_id,year","annual_brand_labels.csv")
export("""SELECT year,n_brands,n_types,unlabelled_records,count(*) site_years
FROM annual_labels GROUP BY ALL ORDER BY year,n_brands,n_types""","diagnostic_label_ambiguity.csv")
con.execute("""
CREATE TABLE roster AS
SELECT DISTINCT p.research_site_id,year(p.Date)::INTEGER AS year,p.FuelId fuel_id,
 l.brand_record_year,l.brand_identity,l.type_l1_record_year,
 c.service_area::INTEGER service_area,a.snap_status
FROM prices p JOIN annual_labels l
ON p.research_site_id=l.research_site_id AND year(p.Date)=l.year
JOIN context c ON p.research_site_id=c.research_site_id
LEFT JOIN attach a ON p.research_site_id=a.research_site_id
WHERE p.Date >= DATE '2019-01-01' AND p.Date < DATE '2026-01-01'
""")
assert con.execute("SELECT count(*)-count(DISTINCT (research_site_id,year,fuel_id)) FROM roster").fetchone()[0]==0
export("SELECT * FROM roster ORDER BY fuel_id,year,research_site_id","annual_reporting_roster.parquet")
# All three metrics are retained for the primary design and R8.
con.execute("""
CREATE TABLE distances AS
SELECT 'euclidean' metric,origin_research_site_id origin,destination_research_site_id destination,
 euclidean_distance_m::DOUBLE distance_m FROM pair_e WHERE euclidean_distance_m<=25000
UNION ALL
SELECT 'directed_road',origin,destination,distance_meters FROM pair_r
WHERE status='routed' AND distance_meters<=25000
UNION ALL
SELECT 'symmetric_road',a.origin,a.destination,greatest(a.distance_meters,b.distance_meters)
FROM pair_r a JOIN pair_r b ON a.origin=b.destination AND a.destination=b.origin
WHERE a.status='routed' AND b.status='routed' AND greatest(a.distance_meters,b.distance_meters)<=25000
""")
assert con.execute("SELECT count(*) FROM distances WHERE origin=destination").fetchone()[0]==0
assert con.execute("SELECT count(*)-count(DISTINCT(metric,origin,destination)) FROM distances").fetchone()[0]==0
# A not-reached-within-40km record is not globally unreachable.
export("""SELECT status,reason,count(*) pairs FROM pair_r GROUP BY ALL ORDER BY status,reason""",
       "diagnostic_routing_status.csv")
export("""SELECT e.origin_research_site_id origin,count(*) unresolved_destination_candidates_25km
FROM pair_e e JOIN attach a ON e.destination_research_site_id=a.research_site_id
WHERE e.euclidean_distance_m<=25000 AND a.snap_status<>'snapped' GROUP BY 1""",
       "diagnostic_unresolved_nearby_destinations.csv")
rads=[int(r*1000) for r in cfg["radii_km"]]
array="["+",".join(map(str,rads))+"]"
con.execute(f"""
CREATE TABLE pair_bins AS
SELECT d.*,list_count(list_filter({array}, x->x<distance_m))+1 band
FROM distances d
""")
con.execute("""
CREATE TABLE contributions AS
SELECT p.metric,a.research_site_id,a.year,a.fuel_id,p.band,
 count(*)::INTEGER n_total,
 count(*) FILTER(WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL
                  AND a.brand_identity=b.brand_identity)::INTEGER n_same,
 count(*) FILTER(WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL
                  AND a.brand_identity<>b.brand_identity)::INTEGER n_other,
 count(*) FILTER(WHERE a.brand_identity IS NULL OR b.brand_identity IS NULL)::INTEGER n_unknown,
 count(*) FILTER(WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL
                  AND a.brand_identity<>b.brand_identity AND b.type_l1_record_year='hypermarket')::INTEGER n_other_supermarket,
 count(*) FILTER(WHERE a.brand_identity IS NOT NULL AND b.brand_identity IS NOT NULL
                  AND a.brand_identity<>b.brand_identity AND b.type_l1_record_year IN ('oil_major','independent','generic'))::INTEGER n_other_non_supermarket
FROM pair_bins p JOIN roster a ON p.origin=a.research_site_id
JOIN roster b ON p.destination=b.research_site_id AND a.year=b.year AND a.fuel_id=b.fuel_id
WHERE b.service_area=0
GROUP BY p.metric,a.research_site_id,a.year,a.fuel_id,p.band
""")
# Focals with no rivals receive true zeros; route uncertainty stays in a separate table.
con.execute("""
CREATE TABLE count_grid AS
SELECT a.research_site_id,a.year,a.fuel_id,m.metric,range band
FROM roster a CROSS JOIN (VALUES ('euclidean'),('directed_road'),('symmetric_road')) m(metric)
CROSS JOIN range(1,21)
""")
base_cols=["n_total","n_same","n_other","n_unknown","n_other_supermarket","n_other_non_supermarket"]
coalesced=",".join(f"coalesce(c.{x},0)::INTEGER {x}" for x in base_cols)
con.execute(f"""
CREATE TABLE band_counts AS SELECT g.*,{coalesced}
FROM count_grid g LEFT JOIN contributions c USING(research_site_id,year,fuel_id,metric,band)
""")
windows=",".join(f"sum({x}) OVER w::INTEGER {x.replace('n_','cum_',1)}" for x in base_cols)
# Window CAST applies to each expression explicitly for supported DuckDB syntax.
windows=",".join(f"(sum({x}) OVER w)::INTEGER {x.replace('n_','cum_',1)}" for x in base_cols)
con.execute(f"""
CREATE TABLE counts AS SELECT *,n_total-n_same-n_other_supermarket-n_other_non_supermarket n_unknown_extended,
 {windows} FROM band_counts
WINDOW w AS(PARTITION BY research_site_id,year,fuel_id,metric ORDER BY band ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)
""")
export("""SELECT *,cum_total-cum_same-cum_other_supermarket-cum_other_non_supermarket cum_unknown_extended
FROM counts ORDER BY fuel_id,year,research_site_id,metric,band""","rival_counts_unified.parquet")
assert con.execute("SELECT count(*) FROM counts WHERE n_total<>n_same+n_other+n_unknown").fetchone()[0]==0
export("""SELECT fuel_id,metric,band,count(*) observations,avg(n_total) mean_band_rivals,
avg(cum_total) mean_cumulative_rivals,avg((n_total=0)::INTEGER) zero_band_share
FROM counts GROUP BY ALL ORDER BY fuel_id,metric,band""","diagnostic_rival_support.csv")
# Saved annual outcome and existing, audited controls are reused unchanged.
con.execute(f"CREATE VIEW unresolved AS SELECT * FROM read_csv_auto({quoted(diag/'diagnostic_unresolved_nearby_destinations.csv')},header=true)")
con.execute("""
CREATE TABLE features AS
SELECT f.*,l.brand_record_year,l.brand_identity,l.type_l1_record_year,l.n_brands,
 t.traffic_max_lv_adt_250m,t.traffic_mean_lv_adt_2500m,t.nilu_area_lv_adt_250m,
 cur.current_brand,cur.type_l1_current,
 coalesce(u.unresolved_destination_candidates_25km,0) unresolved_destination_candidates_25km
FROM annual_saved f JOIN annual_labels l USING(research_site_id,year)
LEFT JOIN traffic t USING(research_site_id)
LEFT JOIN current_types cur USING(research_site_id)
LEFT JOIN unresolved u ON f.research_site_id=u.origin
WHERE f.threshold_name='primary' AND f.year BETWEEN 2019 AND 2025
""")
export("SELECT * FROM features","annual_features_candidate.parquet")
rings=["0_1","1_2_5","2_5_5","5_10","10_20","20_40"]
nonmissing=" AND ".join([f"pop_ring_{ring}km IS NOT NULL" for ring in rings]+
 [f"{field} IS NOT NULL" for field in ["municipality","a_junction","ctrl_on_carriageway","ctrl_via_junction",
                                     "traffic_max_lv_adt_250m","traffic_mean_lv_adt_2500m"]])
gates=[
("annual_primary_180","nonmissing_price_days>=180"),
("exclude_service_areas","service_area=0"),
("border_25km","dist_es_border_m>25000"),
("road_attachment","road_focal_eligible AND unresolved_destination_candidates_25km=0"),
("unique_year_labels","brand_identity IS NOT NULL AND type_l1_record_year IN ('oil_major','hypermarket','independent','generic')"),
("complete_controls",nonmissing)]
history=[];condition="TRUE"
for gate,test in gates:
    condition+=f" AND ({test})"
    for fuel,n,s in con.execute(f"SELECT fuel_id,count(*),count(DISTINCT research_site_id) FROM features WHERE {condition} GROUP BY 1").fetchall():
        history.append({"gate":gate,"fuel_id":fuel,"rows":n,"sites":s})
con.execute(f"""CREATE TABLE pre_singleton AS SELECT * FROM features WHERE {condition}""")
con.execute("""CREATE TABLE common_sample AS SELECT * EXCLUDE(fe_cell_n)
FROM(SELECT *,count(*) OVER(PARTITION BY fuel_id,municipality,year) fe_cell_n FROM pre_singleton)
WHERE fe_cell_n>1""")
export("SELECT * FROM common_sample ORDER BY fuel_id,year,research_site_id","annual_common_sample.parquet")
export("""SELECT fuel_id,municipality,year,count(*) removed_rows
FROM pre_singleton ANTI JOIN common_sample USING(research_site_id,year,fuel_id)
GROUP BY ALL""","diagnostic_singleton_attrition.csv")
for fuel,n,s in con.execute("SELECT fuel_id,count(*),count(DISTINCT research_site_id) FROM common_sample GROUP BY 1").fetchall():
    history.append({"gate":"remove_municipality_year_singletons_once","fuel_id":fuel,"rows":n,"sites":s})
import csv
with (diag/"sample_gate_counts.csv").open("w",newline="",encoding="utf8") as f:
    w=csv.DictWriter(f,["gate","fuel_id","rows","sites"]);w.writeheader();w.writerows(history)
# Portable wide band dictionary.
with (out/"band_dictionary.csv").open("w",newline="",encoding="utf8") as f:
    w=csv.writer(f);w.writerow(["band","lower_m","upper_m","radius_km","boundary_rule"])
    for i,upper in enumerate(rads):
        w.writerow([i+1,0 if i==0 else rads[i-1],upper,upper/1000,"[0,upper]" if i==0 else "(lower,upper]"])
keys={}
for fuel, in con.execute("SELECT DISTINCT fuel_id FROM common_sample ORDER BY 1").fetchall():
    keyrows=con.execute("SELECT research_site_id,year,fuel_id FROM common_sample WHERE fuel_id=? ORDER BY research_site_id,year,fuel_id",[fuel]).fetchall()
    text="\n".join("|".join(map(str,x)) for x in keyrows)+"\n"
    keys[fuel]={"rows":len(keyrows),"sha256":hashlib.sha256(text.encode()).hexdigest()}
def digest(p):
    with p.open("rb") as f:return hashlib.file_digest(f,"sha256").hexdigest()
manifest={"created_utc":datetime.now(timezone.utc).isoformat(),"python":platform.python_version(),"duckdb":duckdb.__version__,
"code_sha256":digest(Path(__file__)),"specification_sha256":digest(version/"specification/design_D076_frozen.json"),
"inputs":{k:digest(p) for k,p in inputs.items()},"traffic_sha256":digest(traffic),"common_sample_keys":keys,
"outputs":{str(p.relative_to(version)):digest(p) for folder in [out,diag] for p in folder.iterdir() if p.is_file() and p.name!="preparation_manifest.json"},
"status":"PREPARED_NO_NEW_PRICE_REGRESSION","unknown_rivals":"Separate nuisance count; never assigned to same or other brands",
"road_missing":"Focal near unsnapped destination excluded jointly from both primary metrics; no route within40km does not imply global unreachability."}
(diag/"preparation_manifest.json").write_text(json.dumps(manifest,indent=2),encoding="utf8")
print(json.dumps(keys),flush=True)


