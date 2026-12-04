"""D-085 step 1f: internal plausibility checks of the OSRM matrices + OSRM-km vs existing directed km.
Urban/rural splits are added once the TIPAU file is available (column urban in sites_urban.csv); until then reported overall.
Run from repo root: .venv/Scripts/python.exe research_v2/code/tt_checks.py"""
import duckdb, hashlib, json, datetime
from pathlib import Path
V = Path("research_v2"); T = V / "results/travel_time_v1"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
c = duckdb.connect(); c.execute("SET threads=8")
urban = T / "sites_classifications.csv"
has_urban = urban.exists()
c.execute(f"CREATE VIEW snap AS SELECT * FROM read_csv_auto('{(T/'snap_points.csv').as_posix()}')")
if has_urban:
    c.execute(f"CREATE VIEW u AS SELECT research_site_id, cast(urban_tipau AS BOOLEAN) AS urban FROM read_csv_auto('{urban.as_posix()}')")
else:
    c.execute("CREATE VIEW u AS SELECT research_site_id, NULL::BOOLEAN AS urban FROM snap")
c.execute(f"CREATE VIEW ledger AS SELECT origin, destination, distance_meters FROM read_parquet('{Path('outputs/road_distance_40km_v1/pair_ledger.parquet').as_posix()}') WHERE status='routed'")
res = {}
for P in ["P1", "P2", "P3"]:
    c.execute(f"""CREATE OR REPLACE VIEW m AS SELECT * FROM read_csv('{(T/f'matrix_{P}.csv').as_posix()}', header=true,
        columns={{'origin':'VARCHAR','destination':'VARCHAR','straight_m':'DOUBLE','duration_s':'DOUBLE','distance_m':'DOUBLE'}})""")
    c.execute(f"""COPY (SELECT '{P}' AS profile, s.edge_fclass AS origin_attach_class, coalesce(u.urban::VARCHAR,'unknown') AS urban,
        count(*) AS pairs, median(distance_m/1000/(duration_s/3600)) AS median_kmh,
        quantile_cont(distance_m/1000/(duration_s/3600), 0.05) AS p05_kmh, quantile_cont(distance_m/1000/(duration_s/3600), 0.95) AS p95_kmh,
        avg((distance_m/1000/(duration_s/3600) NOT BETWEEN 5 AND 130)::INT) AS share_outside_5_130
        FROM m JOIN snap s ON s.research_site_id=m.origin LEFT JOIN u ON u.research_site_id=m.origin
        WHERE duration_s>0 GROUP BY ALL ORDER BY 2,3) TO '{(T/f'check_implied_speed_{P}.csv').as_posix()}' (HEADER)""")
    c.execute(f"""COPY (SELECT * FROM m WHERE duration_s>0 AND distance_m/1000/(duration_s/3600) NOT BETWEEN 5 AND 130)
        TO '{(T/f'check_outside_5_130_{P}.csv').as_posix()}' (HEADER)""")
    r = c.execute("""SELECT count(*), count(*) FILTER (WHERE duration_s IS NULL), avg((duration_s>0 AND distance_m/1000/(duration_s/3600) NOT BETWEEN 5 AND 130)::INT),
                     corr(distance_m, duration_s), corr(distance_m, duration_s) FILTER (WHERE distance_m<2000) FROM m""").fetchone()
    res[P] = {"pairs": r[0], "no_route": r[1], "share_outside_5_130": r[2], "corr_km_min_all": r[3], "corr_km_min_lt2km": r[4]}
    if has_urban:
        res[P]["corr_by_urban"] = c.execute("""SELECT u.urban, corr(distance_m, duration_s), corr(distance_m, duration_s) FILTER (WHERE distance_m<2000)
            FROM m LEFT JOIN u ON u.research_site_id=m.origin GROUP BY 1""").fetchall()
    # minutes at 1 and 1.5 road km (pairs with OSRM distance within +-5%)
    res[P]["median_minutes_at"] = c.execute("""SELECT coalesce(u.urban::VARCHAR,'all') AS urban,
        median(duration_s/60) FILTER (WHERE distance_m BETWEEN 950 AND 1050) AS min_at_1km,
        median(duration_s/60) FILTER (WHERE distance_m BETWEEN 1425 AND 1575) AS min_at_1_5km
        FROM m LEFT JOIN u ON u.research_site_id=m.origin GROUP BY ROLLUP(u.urban)""").fetchall()
    if P == "P1":
        r = c.execute("""SELECT count(*), corr(m.distance_m, l.distance_meters), median(m.distance_m-l.distance_meters),
            avg((abs(m.distance_m-l.distance_meters) > 0.10*l.distance_meters)::INT),
            quantile_cont(m.distance_m/l.distance_meters, 0.05), quantile_cont(m.distance_m/l.distance_meters, 0.95)
            FROM m JOIN ledger l USING (origin, destination) WHERE l.distance_meters>0""").fetchone()
        res["osrm_vs_existing_km"] = {"pairs": r[0], "corr": r[1], "median_diff_m": r[2], "share_absdiff_gt_10pct": r[3], "ratio_p05": r[4], "ratio_p95": r[5]}
        c.execute(f"""COPY (SELECT m.origin, m.destination, m.distance_m AS osrm_m, l.distance_meters AS existing_m, m.distance_m/l.distance_meters AS ratio
            FROM m JOIN ledger l USING (origin, destination) WHERE l.distance_meters>0 AND abs(m.distance_m-l.distance_meters) > 0.10*l.distance_meters)
            TO '{(T/'check_osrm_vs_existing_gt10pct.csv').as_posix()}' (HEADER)""")
        r = c.execute("""SELECT count(*), corr(m.distance_m, l.distance_meters), avg((abs(m.distance_m-l.distance_meters) > 0.10*l.distance_meters)::INT)
            FROM m JOIN ledger l USING (origin, destination) WHERE l.distance_meters BETWEEN 1 AND 5000""").fetchone()
        res["osrm_vs_existing_km_lt5km"] = {"pairs": r[0], "corr": r[1], "share_absdiff_gt_10pct": r[2]}
res["urban_indicator_available"] = has_urban
res["created_utc"] = datetime.datetime.now(datetime.timezone.utc).isoformat()
res["code_sha256"] = sha(V / "code/tt_checks.py")
json.dump(res, open(T / ("checks_summary.json" if has_urban else "checks_summary_no_urban.json"), "w"), indent=2, default=str)
print(json.dumps(res, indent=1, default=str))
