"""Describe the DGEG panel for Part 0. No price regressions or event models."""
import argparse
import hashlib
import json
import platform
from datetime import datetime,timezone
from pathlib import Path

import duckdb

p=argparse.ArgumentParser();p.add_argument("repository",type=Path);p.add_argument("version",type=Path);a=p.parse_args()
root=a.repository.resolve();v=a.version.resolve();out=v/"results/part_0";out.mkdir(parents=True,exist_ok=True)
assert (v/"specification/design_D076_frozen.sha256").exists()
c=duckdb.connect();c.execute("SET threads=1");c.execute("SET memory_limit='1800MB'")
def q(p):return "'"+str(p).replace("\\","/").replace("'","''")+"'"
c.execute("SET temp_directory="+q(v/"_scratch"))
c.execute("CREATE VIEW p AS SELECT * FROM read_parquet("+q(Path("<D088_BUILD_WORKSPACE>/source_snapshot/prices.parquet"))+") WHERE FuelId IN ('2101','3201')")
c.execute("CREATE VIEW s AS SELECT * FROM read_parquet("+q(Path("<D088_BUILD_WORKSPACE>/source_snapshot/source_records.parquet"))+") WHERE FuelId IN ('2101','3201')")
c.execute("CREATE VIEW meta AS SELECT * FROM read_csv_auto("+q(Path("<D088_BUILD_WORKSPACE>/source_snapshot/station_metadata.csv"))+",header=true,all_varchar=true)")
c.execute("CREATE VIEW types AS SELECT * FROM read_csv_auto("+q(root/"outputs/labels/retailer_type_v0/site_retailer_type_v0.csv")+",header=true,all_varchar=true)")
def save(name,query):
    path=out/(name+".csv")
    c.execute("COPY ("+query+") TO "+q(path)+" (FORMAT CSV,HEADER TRUE)")
    print("Descriptive "+name,flush=True)
save("registry_reference_counts","SELECT count(*) source_station_records,count(distinct research_site_id) physical_site_keys FROM meta")
for unit,expr in [("year","year(Date)::VARCHAR"),("month","strftime(Date,'%Y-%m')")]:
    save("reporting_coverage_"+unit,f"""SELECT FuelId,{expr} period,
 count(DISTINCT research_site_id) reporting_sites,
 count(DISTINCT research_site_id) FILTER(WHERE price_analysis IS NOT NULL) sites_with_price,
 count(*) panel_rows,count(price_analysis) usable_price_days
 FROM p GROUP BY ALL ORDER BY FuelId,period""")
save("raw_all_product_coverage","""SELECT FuelId,year(Date) AS year,count(*) raw_rows,
 count(DISTINCT StationId) administrative_station_ids
 FROM read_csv_auto("""+q(root/"legacy_intake/Docs/PriceHistory.csv")+""",header=true)
 GROUP BY ALL ORDER BY FuelId,year""")
c.execute("""CREATE TABLE transitions AS
 SELECT research_site_id,FuelId,Date,price_analysis,lag(Date) OVER w previous_date,lag(price_analysis) OVER w previous_price
 FROM p WINDOW w AS(PARTITION BY research_site_id,FuelId ORDER BY Date)""")
c.execute("""CREATE VIEW adjacent AS SELECT *,100*(price_analysis-previous_price) delta_cents,
 (abs(price_analysis-previous_price)>0.000000001) changed
 FROM transitions WHERE Date=previous_date+INTERVAL 1 DAY
 AND price_analysis IS NOT NULL AND previous_price IS NOT NULL""")
save("adjacent_day_change_frequency","""SELECT FuelId,count(*) valid_adjacent_day_pairs,
 sum(changed::INTEGER) price_changes,avg(changed::INTEGER) change_share,
 1-avg(changed::INTEGER) repeated_price_share FROM adjacent GROUP BY FuelId""")
save("change_weekday","""SELECT FuelId,isodow(Date) weekday,count(*) valid_pairs,
 sum(changed::INTEGER) changes,
 sum(changed::INTEGER)::DOUBLE/sum(sum(changed::INTEGER)) OVER(PARTITION BY FuelId) share_of_changes
 FROM adjacent GROUP BY FuelId,isodow(Date) ORDER BY FuelId,weekday""")
save("update_age_source_records","""SELECT FuelId,update_age_days,count(*) source_rows
 FROM s GROUP BY ALL ORDER BY FuelId,update_age_days""")
save("update_age_physical_sites","""SELECT FuelId,update_age_min,update_age_max,count(*) site_fuel_days
 FROM p GROUP BY ALL ORDER BY FuelId,update_age_min,update_age_max""")
c.execute("""CREATE TABLE distinct_updates AS
 SELECT DISTINCT StationId,FuelId,PriceLastUpdated
 FROM s WHERE PriceLastUpdated>=TIMESTAMP '2019-01-01'
 AND PriceLastUpdated<TIMESTAMP '2026-07-28'""")
save("update_weekday_hour","""SELECT FuelId,isodow(PriceLastUpdated) weekday,
 hour(PriceLastUpdated) AS hour,count(*) distinct_recorded_updates FROM distinct_updates
 GROUP BY ALL ORDER BY FuelId,weekday,hour""")
save("change_size_distribution","""SELECT FuelId,CASE WHEN delta_cents>0 THEN 'increase' ELSE 'decrease' END direction,
 round(delta_cents,1) delta_cents,count(*) observations FROM adjacent WHERE changed
 GROUP BY ALL ORDER BY FuelId,direction,delta_cents""")
save("quality_by_fuel","""SELECT FuelId,count(*) site_fuel_days,
 sum(inferred_correction::INTEGER) corrected_keys,
 sum(approved_price_mask::INTEGER) approved_masks,
 sum(source_price_conflict::INTEGER) conflicting_source_keys,
 count(*) FILTER(WHERE price_analysis IS NULL) missing_analytical_prices
 FROM p GROUP BY FuelId""")
save("source_price_actions","SELECT FuelId,price_action,count(*) records FROM s GROUP BY ALL ORDER BY FuelId,price_action")
save("reporting_gaps","""SELECT FuelId,date_diff('day',previous_date,Date)-1 missing_calendar_days,
 count(*) gap_events FROM transitions WHERE Date>previous_date+INTERVAL 1 DAY
 GROUP BY ALL ORDER BY FuelId,missing_calendar_days""")
save("first_and_last_observed_reports","""WITH span AS(
 SELECT research_site_id,FuelId,min(Date) first_report,max(Date) last_report FROM p GROUP BY ALL)
 SELECT *,first_report=DATE '2019-01-01' left_censored,
 last_report=DATE '2026-07-27' right_censored FROM span ORDER BY FuelId,first_report""")
save("reporting_starts_and_ends_by_month","""WITH span AS(
 SELECT research_site_id,FuelId,min(Date) first_report,max(Date) last_report FROM p GROUP BY ALL),
 events AS(SELECT FuelId,'first_observed_report' kind,strftime(first_report,'%Y-%m') AS month FROM span
 UNION ALL SELECT FuelId,'last_observed_report',strftime(last_report,'%Y-%m') FROM span)
 SELECT FuelId,kind,month,count(*) sites FROM events GROUP BY ALL ORDER BY FuelId,kind,month""")
save("daily_price_quantiles","""SELECT Date,FuelId,count(price_analysis) sites,
 quantile_cont(price_analysis,0.1) p10,median(price_analysis) median,
 quantile_cont(price_analysis,0.9) p90 FROM p GROUP BY ALL ORDER BY FuelId,Date""")
c.execute("""CREATE TABLE weekly AS
 SELECT research_site_id,FuelId,date_trunc('week',Date)::DATE AS week,
 count(price_analysis) observed_price_days,avg(price_analysis) weekly_mean,
 max(price_analysis) FILTER(WHERE isodow(Date)=2) tuesday_price
 FROM p GROUP BY ALL""")
c.execute("""CREATE TABLE weekly_changes AS
 SELECT a.research_site_id,a.FuelId,date_trunc('week',a.Date)::DATE AS week,
 sum(a.changed::INTEGER) observed_changes,count(*) adjacent_pairs
 FROM adjacent a GROUP BY ALL""")
save("changes_per_week_by_brand","""SELECT a.FuelId,coalesce(t.current_brand,'unknown') recorded_current_brand,
 avg(a.observed_changes) mean_observed_changes_per_site_week,
 sum(a.observed_changes) changes,sum(a.adjacent_pairs) adjacent_day_pairs,
 count(*) observed_site_weeks
 FROM weekly_changes a LEFT JOIN types t USING(research_site_id)
 GROUP BY ALL ORDER BY FuelId,recorded_current_brand""")
save("weekly_aggregation_coverage","""SELECT FuelId,count(*) site_weeks,
 count(weekly_mean) weeks_with_mean,count(tuesday_price) weeks_with_tuesday,
 avg(observed_price_days) mean_observed_days FROM weekly GROUP BY FuelId""")
save("daily_reconstruction_error_by_aggregation","""SELECT p.FuelId,count(*) common_site_days,
 100*sqrt(avg(pow(p.price_analysis-w.tuesday_price,2))) tuesday_reconstruction_rmse_cents,
 100*sqrt(avg(pow(p.price_analysis-w.weekly_mean,2))) weekly_mean_reconstruction_rmse_cents,
 10000*var_pop(p.price_analysis) daily_variance_cents_squared,
 10000*var_pop(w.tuesday_price) repeated_tuesday_variance_cents_squared,
 10000*var_pop(w.weekly_mean) repeated_weekly_mean_variance_cents_squared
 FROM p JOIN weekly w ON p.research_site_id=w.research_site_id AND p.FuelId=w.FuelId
 AND date_trunc('week',p.Date)::DATE=w.week
 WHERE p.price_analysis IS NOT NULL AND w.tuesday_price IS NOT NULL AND w.weekly_mean IS NOT NULL
 GROUP BY p.FuelId""")
save("weekly_sample_changes","""WITH lagged AS(
 SELECT *,lag(week) OVER w prev_week,lag(tuesday_price) OVER w prev_tuesday,
 lag(weekly_mean) OVER w prev_mean FROM weekly
 WINDOW w AS(PARTITION BY research_site_id,FuelId ORDER BY week))
 SELECT FuelId,count(*) adjacent_weeks,
 count(*) FILTER(WHERE tuesday_price IS NOT NULL AND prev_tuesday IS NOT NULL) tuesday_pairs,
 count(*) FILTER(WHERE abs(tuesday_price-prev_tuesday)>0.000000001) tuesday_changes,
 count(*) FILTER(WHERE weekly_mean IS NOT NULL AND prev_mean IS NOT NULL) mean_pairs,
 count(*) FILTER(WHERE abs(weekly_mean-prev_mean)>0.000000001) weekly_mean_changes
 FROM lagged WHERE week=prev_week+INTERVAL 7 DAY GROUP BY FuelId""")
def sha(p):
    with p.open("rb") as f:return hashlib.file_digest(f,"sha256").hexdigest()
manifest={"created_utc":datetime.now(timezone.utc).isoformat(),"code_sha256":sha(Path(__file__)),
"design_sha256":sha(v/"specification/design_D076_frozen.json"),
"price_input_sha256":sha(Path("<D088_BUILD_WORKSPACE>/source_snapshot/prices.parquet")),
"source_records_sha256":sha(Path("<D088_BUILD_WORKSPACE>/source_snapshot/source_records.parquet")),
"python":platform.python_version(),"duckdb":duckdb.__version__,
"scope":"Descriptive summaries only. Monthly ends and starts concern reporting, not physical operation. Changes are observed consecutive-day changes, not all intraday transactions. Current brand grouping is a proxy. Update hours have unresolved time zone. Weekly reconstruction is evaluated only on actual observed site-days.",
"outputs":{p.name:sha(p) for p in out.glob("*.csv")}}
(out/"manifest.json").write_text(json.dumps(manifest,indent=2),encoding="utf8")




