"""Build the frozen Part C Tuesday panel, baseline exposures and exact calendar lags."""
import argparse,csv,hashlib,json,platform
from datetime import datetime,timezone
from pathlib import Path
import duckdb

p=argparse.ArgumentParser();p.add_argument("repository",type=Path);p.add_argument("part_c",type=Path);a=p.parse_args()
root=a.repository.resolve();v=a.part_c.resolve();parent=Path("<D088_BUILD_WORKSPACE>")
active=json.loads((v/"specification/ACTIVE_SPEC.json").read_text())
specfile=v/"specification"/active["path"]
assert hashlib.sha256(specfile.read_bytes()).hexdigest()==active["sha256"]
cfg=json.loads(specfile.read_text())
c=duckdb.connect();c.execute("SET threads=1");c.execute("SET memory_limit='1200MB'")
(v/"_scratch").mkdir(exist_ok=True)
def q(x):return "'"+str(x).replace("\\","/").replace("'","''")+"'"
c.execute("SET temp_directory="+q(v/"_scratch"))
inputs={}
def view(name,path):
    assert path.is_file(),path
    inputs[str(path)]=path
    if path.suffix==".parquet":
        c.execute(f"CREATE VIEW {name} AS SELECT * FROM read_parquet({q(path)})")
    else:
        c.execute(f"CREATE VIEW {name} AS SELECT * FROM read_csv_auto({q(path)},header=true)")
def save(name,query,diagnostic=False):
    dest=(v/"diagnostics" if diagnostic else v/"data")/name
    fmt="PARQUET, COMPRESSION ZSTD" if name.endswith(".parquet") else "CSV,HEADER TRUE"
    c.execute(f"COPY ({query}) TO {q(dest)} (FORMAT {fmt})")
    print("Saved "+name,flush=True)
view("annual",parent/"data/annual_common_sample.parquet")
view("counts",parent/"data/rival_counts_unified.parquet")
view("daily",Path("<D088_BUILD_WORKSPACE>/source_snapshot/prices.parquet"))
view("records",Path("<D088_BUILD_WORKSPACE>/source_snapshot/source_records.parquet"))
view("meta",Path("<D088_BUILD_WORKSPACE>/source_snapshot/station_metadata.csv"))
view("cost",root/"outputs/erse_weekly_costs_v1/weekly_costs.csv")
view("taxdaily",root/"outputs/erse_fiscal_preflight_v1/daily_tax_calendar.csv")
view("national",Path("<PROJECT_ROOT>/research_v2/results/part_0/daily_price_quantiles.csv"))
c.execute("""
CREATE TABLE cohort AS
WITH first_year AS (
 SELECT research_site_id,cast(fuel_id AS VARCHAR) fuel_id,min(year)::INTEGER baseline_year
 FROM annual WHERE cast(fuel_id AS VARCHAR) IN ('2101','3201') GROUP BY 1,2)
SELECT f.research_site_id,f.fuel_id,f.baseline_year,an.municipality,
 an.type_l1_record_year baseline_type,an.brand_record_year baseline_brand,
 an.lat,an.lon,co.cum_other_supermarket::DOUBLE other_supermarkets_1500m,
 co.cum_other_non_supermarket::DOUBLE other_non_supermarkets_1500m,
 co.cum_unknown_extended::DOUBLE unknown_rivals_1500m
FROM first_year f JOIN annual an ON f.research_site_id=an.research_site_id
 AND f.fuel_id=cast(an.fuel_id AS VARCHAR) AND f.baseline_year=an.year
JOIN counts co ON f.research_site_id=co.research_site_id AND f.fuel_id=cast(co.fuel_id AS VARCHAR)
 AND f.baseline_year=co.year AND co.metric='euclidean' AND co.band=3
""")
assert c.execute("SELECT count(*)-count(DISTINCT(research_site_id,fuel_id)) FROM cohort").fetchone()[0]==0
assert c.execute("SELECT count(*) FROM cohort WHERE other_supermarkets_1500m<0 OR other_non_supermarkets_1500m<0").fetchone()[0]==0
c.execute("""CREATE TABLE reference AS SELECT fuel_id,median(other_non_supermarkets_1500m) other_reference,
 count(*) baseline_oil_major_sites FROM cohort WHERE baseline_type='oil_major' GROUP BY fuel_id""")
assert c.execute("SELECT count(*) FROM reference").fetchone()[0]==2
save("baseline_exposures.csv","SELECT * FROM cohort ORDER BY fuel_id,research_site_id")
save("baseline_reference.csv","SELECT * FROM reference ORDER BY fuel_id")
save("baseline_year_support.csv","SELECT fuel_id,baseline_year,baseline_type,count(*) sites FROM cohort GROUP BY ALL ORDER BY fuel_id,baseline_year,baseline_type",True)
# The price-only Tuesday panel covers all supplied history, with no freshness restriction.
c.execute("""
CREATE TABLE tuesday_prices AS
SELECT p.research_site_id,p.FuelId fuel_id,p.Date::DATE AS date,
 date_trunc('week',p.Date)::DATE AS week,100*p.price_analysis tuesday_price_cents,
 p.source_update_min,p.source_update_max,p.update_age_min,p.update_age_max
FROM daily p JOIN cohort co ON p.research_site_id=co.research_site_id AND p.FuelId=co.fuel_id
WHERE p.FuelId IN ('2101','3201') AND isodow(p.Date)=2 AND p.price_analysis IS NOT NULL
""")
c.execute("""
CREATE TABLE week_brand AS
WITH classified AS(
 SELECT s.research_site_id,s.FuelId fuel_id,s.Date::DATE AS date,
 CASE WHEN lower(trim(m.brand_norm))='cepsa' THEN 'moeve'
      ELSE nullif(lower(trim(m.brand_norm)),'') END brand
 FROM records s JOIN tuesday_prices p ON s.research_site_id=p.research_site_id
 AND s.FuelId=p.fuel_id AND s.Date=p.date
 LEFT JOIN meta m ON s.StationId=cast(m.station_id AS VARCHAR))
SELECT research_site_id,fuel_id,date,count(DISTINCT brand) n_brands,
 CASE WHEN count(DISTINCT brand)=1 AND count(*) FILTER(WHERE brand IS NULL)=0
 THEN min(brand) END brand_proxy
FROM classified GROUP BY 1,2,3
""")
c.execute("""
CREATE TABLE tuesdays AS
WITH lagged AS(
 SELECT p.*,b.brand_proxy,b.n_brands,
 lag(p.date) OVER w previous_date,lag(p.tuesday_price_cents) OVER w previous_price
 FROM tuesday_prices p LEFT JOIN week_brand b USING(research_site_id,fuel_id,date)
 WINDOW w AS(PARTITION BY p.research_site_id,p.fuel_id ORDER BY p.date))
SELECT *,CASE WHEN date=previous_date+INTERVAL 7 DAY
 THEN tuesday_price_cents-previous_price END delta_price_cents
FROM lagged
""")
save("tuesday_prices_full_history.parquet","SELECT * FROM tuesdays ORDER BY fuel_id,research_site_id,date")
c.execute("""
CREATE TABLE taxes AS
SELECT cast(fuel_id AS VARCHAR) fuel_id,date_trunc('week',cast(date AS DATE))::DATE AS week,
 cast(specific_mcent AS DOUBLE)/1000 specific_tax_cents
FROM taxdaily WHERE isodow(cast(date AS DATE))=2
""")
c.execute("""
CREATE TABLE tax_changes AS
SELECT a.fuel_id,a.week,a.specific_tax_cents-b.specific_tax_cents tax_change_cents
FROM taxes a LEFT JOIN taxes b ON a.fuel_id=b.fuel_id AND a.week=b.week+INTERVAL 7 DAY
""")
c.execute("""
CREATE TABLE cost_calendar AS
SELECT cast(fuel_id AS VARCHAR) fuel_id,cast(week AS DATE) quote_week,
 100*weekly_change_eur_l cost_change_cents,index,status,eur_l
FROM cost
""")
base="""SELECT cast(week AS DATE) AS week,fuel_id FROM
generate_series(DATE '2018-12-31',DATE '2026-07-20',INTERVAL 7 DAY) g(week)
CROSS JOIN (VALUES ('2101'),('3201')) f(fuel_id)"""
columns=["w.week","w.fuel_id"]
joins=[]
for lag in range(5):
    table=f"c{lag}"
    joins.append(f"LEFT JOIN cost_calendar {table} ON w.fuel_id={table}.fuel_id AND {table}.quote_week=w.week-INTERVAL {7*(lag+1)} DAY")
    columns += [f"{table}.cost_change_cents cost_lag{lag}",
        f"CASE WHEN {table}.cost_change_cents IS NOT NULL THEN greatest({table}.cost_change_cents,0) END cost_positive_lag{lag}",
        f"CASE WHEN {table}.cost_change_cents IS NOT NULL THEN least({table}.cost_change_cents,0) END cost_negative_lag{lag}"]
for lag in range(4):
    table=f"t{lag}"
    joins.append(f"LEFT JOIN tax_changes {table} ON w.fuel_id={table}.fuel_id AND {table}.week=w.week-INTERVAL {7*lag} DAY")
    columns += [f"{table}.tax_change_cents tax_lag{lag}"]
c.execute(f"CREATE TABLE calendar AS WITH w AS({base}) SELECT "+",".join(columns)+" FROM w "+" ".join(joins))
nonnull=" AND ".join([f"cost_lag{x} IS NOT NULL" for x in range(5)]+[f"tax_lag{x} IS NOT NULL" for x in range(4)])
c.execute(f"CREATE TABLE eligible_calendar AS SELECT *,({nonnull}) complete_calendar FROM calendar")
save("cost_tax_calendar.csv","SELECT * FROM eligible_calendar ORDER BY fuel_id,week")
c.execute("""
CREATE TABLE candidates AS
SELECT t.*,co.baseline_year,co.baseline_type,co.baseline_brand,co.municipality,
 co.other_supermarkets_1500m,co.other_non_supermarkets_1500m,co.unknown_rivals_1500m,
 co.other_non_supermarkets_1500m-ref.other_reference centred_other_non_supermarkets_1500m,
 (co.baseline_type='hypermarket')::INTEGER type_hypermarket,
 (co.baseline_type='independent')::INTEGER type_independent,
 (co.baseline_type='generic')::INTEGER type_generic,
 co.lat,co.lon,cal.* EXCLUDE(week,fuel_id),
 t.date>=make_date(co.baseline_year+1,1,1) after_baseline_year
FROM tuesdays t JOIN cohort co USING(research_site_id,fuel_id)
JOIN reference ref USING(fuel_id)
LEFT JOIN eligible_calendar cal USING(fuel_id,week)
""")
save("sample_attrition.csv","""SELECT fuel_id,count(*) observed_tuesdays,
 count(*) FILTER(WHERE after_baseline_year) after_baseline_tuesdays,
 count(*) FILTER(WHERE after_baseline_year AND delta_price_cents IS NOT NULL) valid_price_changes,
 count(*) FILTER(WHERE after_baseline_year AND delta_price_cents IS NOT NULL AND complete_calendar) cost_tax_supported,
 count(*) FILTER(WHERE after_baseline_year AND delta_price_cents IS NOT NULL AND complete_calendar AND brand_proxy IS NOT NULL) common_AB_rows
 FROM candidates GROUP BY fuel_id""",True)
c.execute("""
CREATE TABLE sample AS SELECT * FROM candidates
WHERE after_baseline_year AND delta_price_cents IS NOT NULL AND complete_calendar AND brand_proxy IS NOT NULL
""")
assert c.execute("SELECT count(*)-count(DISTINCT(research_site_id,fuel_id,week)) FROM sample").fetchone()[0]==0
save("regression_panel.parquet","SELECT * FROM sample ORDER BY fuel_id,research_site_id,week")
save("sample_keys.csv","SELECT research_site_id,fuel_id,week FROM sample ORDER BY fuel_id,research_site_id,week")
save("sample_support.csv","""SELECT fuel_id,count(*) observations,count(DISTINCT research_site_id) sites,
 count(DISTINCT municipality) municipalities,count(DISTINCT week) AS weeks,min(date) first_tuesday,max(date) last_tuesday,
 min(baseline_year) minimum_baseline_year,max(baseline_year) maximum_baseline_year
 FROM sample GROUP BY fuel_id""",True)
save("weekly_support.csv","""SELECT fuel_id,week,count(*) sites,count(DISTINCT brand_proxy) brands
 FROM sample GROUP BY fuel_id,week ORDER BY fuel_id,week""",True)
save("cost_calendar_coverage.csv","""SELECT fuel_id,year(week) AS year,count(*) calendar_weeks,
 count(*) FILTER(WHERE cost_lag0 IS NOT NULL) valid_current_cost,
 count(*) FILTER(WHERE cost_lag0 IS NOT NULL AND cost_lag1 IS NOT NULL AND cost_lag2 IS NOT NULL AND cost_lag3 IS NOT NULL AND cost_lag4 IS NOT NULL) full_cost_lags,
 count(*) FILTER(WHERE complete_calendar) full_cost_and_tax_lags FROM eligible_calendar GROUP BY ALL ORDER BY fuel_id,year""",True)
# The contextual figure uses national observations, rather than the restricted cost cohort.
episodes=[]
for name,date in cfg["episodic_figure"]["episodes"].items():
    episodes.append(f"SELECT {q(name)} episode,DATE {q(date)} event_date")
events=" UNION ALL ".join(episodes)
save("four_episode_daily_quantiles.csv",f"""WITH e AS({events})
SELECT e.*,n.*,date_diff('day',e.event_date,cast(n.Date AS DATE))/7.0 relative_week
FROM e JOIN national n ON cast(n.Date AS DATE) BETWEEN e.event_date-INTERVAL 56 DAY AND e.event_date+INTERVAL 56 DAY
WHERE cast(n.FuelId AS VARCHAR) IN ('2101','3201') ORDER BY episode,FuelId,Date""")
def sha(p):
    with p.open("rb") as f:return hashlib.file_digest(f,"sha256").hexdigest()
keys={}
for fuel in cfg["fuels"]:
    rows=c.execute("SELECT research_site_id,fuel_id,cast(week AS VARCHAR) FROM sample WHERE fuel_id=? ORDER BY research_site_id,fuel_id,week",[fuel]).fetchall()
    text="\n".join("|".join(x) for x in rows)+"\n"
    keys[fuel]={"rows":len(rows),"sha256":hashlib.sha256(text.encode()).hexdigest()}
manifest={"created_utc":datetime.now(timezone.utc).isoformat(),"design_sha256":active["sha256"],
"code_sha256":sha(Path(__file__)),"python":platform.python_version(),"duckdb":duckdb.__version__,
"inputs":{k:sha(p) for k,p in inputs.items()},"sample_keys":keys,
"outputs":{str(p.relative_to(v)):sha(p) for folder in [v/"data",v/"diagnostics"] for p in folder.iterdir() if p.is_file() and p.name!="preparation_manifest.json"},
"status":"PREPARED_BEFORE_ESTIMATION"}
(v/"diagnostics/preparation_manifest.json").write_text(json.dumps(manifest,indent=2),encoding="utf8")
print(json.dumps(keys),flush=True)



