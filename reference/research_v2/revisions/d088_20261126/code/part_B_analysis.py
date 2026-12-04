"""Part B (D-078) analyses a (synchronisation), c (persistence), d (site map values), e (time series), coverage.
Spec: research_v2/specification/part_B_frozen.json. Run from repo root after part_B_build_panel.py:
  .venv/Scripts/python.exe research_v2/code/part_B_analysis.py
"""
import duckdb, hashlib, json, datetime, platform
from pathlib import Path

V = Path("<D088_BUILD_WORKSPACE>")
spec = V / "specification/part_B_frozen.json"
sha = lambda p: hashlib.sha256(Path(p).read_bytes()).hexdigest()
assert sha(spec) == (V / "specification/part_B_frozen.sha256").read_text().split()[0]
panel = V / "data/part_B/weekly_panel.parquet"
OUT = V / "results/part_B_v1"
OUT.mkdir(parents=True, exist_ok=True)
c = duckdb.connect(); c.execute("SET threads=2"); c.execute("SET memory_limit='1400MB'")
c.execute(f"CREATE VIEW p AS SELECT * FROM read_parquet('{panel.as_posix()}')")

def save(name, q):
    c.execute(f"COPY ({q}) TO '{(OUT/name).as_posix()}' (HEADER)")
    print("saved", name, flush=True)

# ---------- support ----------
c.execute("""
CREATE TABLE site_year AS
SELECT fuel_id, research_site_id, year, any_value(brand_identity) brand_identity, any_value(brand_category) brand_category,
  any_value(brand_group) brand_group, any_value(district) district, any_value(service_area) service_area,
  count(*) FILTER (WHERE fresh) fresh_tuesdays, count(*) FILTER (WHERE fresh_pair) fresh_pairs,
  avg((direction=1)::DOUBLE) FILTER (WHERE fresh_pair) p_up, avg((direction=-1)::DOUBLE) FILTER (WHERE fresh_pair) p_dn,
  CASE WHEN year=2026 THEN 13 ELSE 26 END min_n
FROM p GROUP BY fuel_id, research_site_id, year""")
c.execute("ALTER TABLE site_year ADD COLUMN dyn_ok BOOLEAN; ALTER TABLE site_year ADD COLUMN lvl_ok BOOLEAN")
c.execute("UPDATE site_year SET dyn_ok = fresh_pairs>=min_n AND brand_identity IS NOT NULL, lvl_ok = fresh_tuesdays>=min_n AND brand_identity IS NOT NULL")
# constant-composition panel: dynamic-eligible every year 2019-2025, unchanged identity
c.execute("""
CREATE TABLE constant_sites AS
SELECT fuel_id, research_site_id FROM site_year WHERE year BETWEEN 2019 AND 2025
GROUP BY 1,2 HAVING count(*) FILTER (WHERE dyn_ok)=7 AND count(DISTINCT brand_identity)=1""")
save("coverage_by_year.csv", """
SELECT s.fuel_id, s.year, coalesce(s.brand_group,'ambiguous') brand_group, count(*) reporting_sites,
  count(*) FILTER (WHERE dyn_ok) dynamic_eligible, count(*) FILTER (WHERE lvl_ok) level_eligible,
  count(*) FILTER (WHERE k.research_site_id IS NOT NULL) constant_panel_sites, sum(service_area) service_area_sites
FROM site_year s LEFT JOIN constant_sites k USING (fuel_id, research_site_id)
GROUP BY ALL ORDER BY 1,2,3""")

# ---------- a) synchronisation ----------
def sync(tag, extra_filter):
    c.execute(f"""
    CREATE OR REPLACE TABLE obs AS
    SELECT x.fuel_id, x.year, x.week, x.research_site_id, x.brand_identity, x.district, x.direction,
           s.p_up, s.p_dn
    FROM p x JOIN site_year s USING (fuel_id, research_site_id, year)
    WHERE x.fresh_pair AND s.dyn_ok {extra_filter}""")
    agg = """count(*) N, count(*) FILTER (WHERE direction=1) nu, count(*) FILTER (WHERE direction=-1) nd,
             sum(p_up) su, sum(p_up*p_up) su2, sum(p_dn) sd, sum(p_dn*p_dn) sd2,
             sum(p_up+p_dn) sm, sum((p_up+p_dn)*(p_up+p_dn)) sm2"""
    cell = """N*(N-1) pairs, nu*(nu-1)+nd*(nd-1) same, (nu+nd)*(nu+nd-1) mpairs,
              (su*su-su2)+(sd*sd-sd2) ind, (sm*sm-sm2) mind"""
    c.execute(f"""CREATE OR REPLACE TABLE c_bn AS SELECT fuel_id, year, week, brand_identity, {agg} FROM obs
                  WHERE brand_identity LIKE 'BRAND:%' GROUP BY ALL""")
    c.execute(f"""CREATE OR REPLACE TABLE c_bd AS SELECT fuel_id, year, week, brand_identity, district, {agg} FROM obs
                  WHERE brand_identity LIKE 'BRAND:%' GROUP BY ALL""")
    c.execute(f"""CREATE OR REPLACE TABLE c_id_d AS SELECT fuel_id, year, week, brand_identity, district, {agg} FROM obs GROUP BY ALL""")
    c.execute(f"""CREATE OR REPLACE TABLE c_id_n AS SELECT fuel_id, year, week, brand_identity, {agg} FROM obs GROUP BY ALL""")
    c.execute(f"""CREATE OR REPLACE TABLE c_d AS SELECT fuel_id, year, week, district, {agg} FROM obs GROUP BY ALL""")
    c.execute(f"""CREATE OR REPLACE TABLE c_n AS SELECT fuel_id, year, week, {agg} FROM obs GROUP BY ALL""")
    # national brand support: >=20 dynamic-eligible sites in the year
    c.execute("""CREATE OR REPLACE TABLE bsup AS SELECT fuel_id, year, brand_identity FROM site_year
                 WHERE dyn_ok AND brand_identity LIKE 'BRAND:%' GROUP BY ALL HAVING count(*)>=20""")
    q = lambda t: f"SELECT *, {cell} FROM {t}"
    rows = f"""
    WITH bn AS ({q('c_bn')}), bd AS ({q('c_bd')}), idd AS ({q('c_id_d')}), idn AS ({q('c_id_n')}), d AS ({q('c_d')}), n AS ({q('c_n')}),
    within_nat AS (SELECT 'within_brand_national' AS scope, b.fuel_id, b.year, replace(b.brand_identity,'BRAND:','') AS brand,
        sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind, count(DISTINCT week) AS weeks
        FROM bn b JOIN bsup USING (fuel_id, year, brand_identity) WHERE N>=2 GROUP BY ALL),
    within_dis AS (SELECT 'within_brand_district' AS scope, b.fuel_id, b.year, replace(b.brand_identity,'BRAND:','') AS brand,
        sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind, count(DISTINCT week) AS weeks
        FROM bd b JOIN bsup USING (fuel_id, year, brand_identity) WHERE N>=3 GROUP BY ALL),
    cross_dis AS (SELECT 'cross_brand_district' AS scope, d.fuel_id, d.year, 'ALL' AS brand,
        d.pairs-w.pairs pairs, d.same-w.same same, d.mpairs-w.mpairs mpairs, d.ind-w.ind ind, d.mind-w.mind mind, d.weeks AS weeks
        FROM (SELECT fuel_id, year, sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind, count(DISTINCT week) AS weeks FROM d GROUP BY 1,2) d
        JOIN (SELECT fuel_id, year, sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind FROM idd GROUP BY 1,2) w USING (fuel_id, year)),
    cross_nat AS (SELECT 'cross_brand_national' AS scope, n.fuel_id, n.year, 'ALL' AS brand,
        n.pairs-w.pairs pairs, n.same-w.same same, n.mpairs-w.mpairs mpairs, n.ind-w.ind ind, n.mind-w.mind mind, n.weeks AS weeks
        FROM (SELECT fuel_id, year, sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind, count(DISTINCT week) AS weeks FROM n GROUP BY 1,2) n
        JOIN (SELECT fuel_id, year, sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs, sum(ind) ind, sum(mind) mind FROM idn GROUP BY 1,2) w USING (fuel_id, year)),
    pooled AS (SELECT scope, fuel_id, year, 'ALL_SUPPORTED_BRANDS' AS brand, sum(pairs) pairs, sum(same) same, sum(mpairs) mpairs,
        sum(ind) ind, sum(mind) mind, max(weeks) AS weeks FROM (SELECT * FROM within_nat UNION ALL SELECT * FROM within_dis) GROUP BY ALL),
    allrows AS (SELECT * FROM within_nat UNION ALL SELECT * FROM within_dis UNION ALL SELECT * FROM pooled
                UNION ALL SELECT * FROM cross_dis UNION ALL SELECT * FROM cross_nat)
    SELECT '{tag}' AS panel, scope, fuel_id, year, brand, weeks, pairs, same/pairs S_same_direction, ind/pairs S_independence,
      same/pairs - ind/pairs S_excess, (same/pairs)/(ind/pairs) S_ratio,
      mpairs, same/mpairs D_direction_agreement, ind/mind D_independence, same/mpairs - ind/mind D_excess
    FROM allrows ORDER BY scope, fuel_id, brand, year"""
    return rows

save("sync_yearly_main.csv", sync("main", ""))
save("sync_yearly_constant_panel.csv", sync("constant_2019_2025",
     "AND (x.fuel_id, x.research_site_id) IN (SELECT (fuel_id, research_site_id) FROM constant_sites)"))

# ---------- relative prices for c, d, e ----------
c.execute("""
CREATE TABLE lvl AS
SELECT x.fuel_id, x.year, x.week, x.research_site_id, x.price_cents, x.brand_identity, x.brand_category, x.brand_group,
       s.lvl_ok
FROM p x JOIN site_year s USING (fuel_id, research_site_id, year) WHERE x.fresh""")
c.execute("""
CREATE TABLE rel AS
SELECT l.*, price_cents - avg(price_cents) OVER (PARTITION BY fuel_id, week) r1,
  CASE WHEN brand_category IS NOT NULL AND count(*) OVER (PARTITION BY fuel_id, week, brand_category) >= 3
       THEN price_cents - avg(price_cents) OVER (PARTITION BY fuel_id, week, brand_category) END r2
FROM lvl l""")

# ---------- e) weekly time series ----------
save("weekly_series.csv", """
SELECT fuel_id, week, count(*) sites_fresh,
  avg(price_cents) mean_all,
  avg(price_cents) FILTER (WHERE brand_group='major') mean_major,
  avg(price_cents) FILTER (WHERE brand_group='supermarket') mean_supermarket,
  avg(price_cents) FILTER (WHERE brand_group='other') mean_other,
  avg(price_cents) FILTER (WHERE brand_group='supermarket') - avg(price_cents) FILTER (WHERE brand_group='major') gap_supermarket_minus_major,
  avg(price_cents) FILTER (WHERE brand_group='other') - avg(price_cents) FILTER (WHERE brand_group='major') gap_other_minus_major,
  stddev_samp(r1) sd_relative_to_week, stddev_samp(r2) sd_within_brand_week,
  count(*) FILTER (WHERE brand_group='major') n_major, count(*) FILTER (WHERE brand_group='supermarket') n_supermarket,
  count(*) FILTER (WHERE brand_group='other') n_other, count(*) FILTER (WHERE brand_group IS NULL) n_ambiguous
FROM rel GROUP BY 1,2 ORDER BY 1,2""")

# ---------- c) persistence ----------
c.execute("""
CREATE TABLE annual_pos AS
SELECT fuel_id, research_site_id, year, any_value(brand_identity) brand_identity, any_value(brand_group) brand_group,
  avg(r1) r1, avg(r2) r2, count(r2) r2_weeks
FROM rel WHERE lvl_ok GROUP BY 1,2,3""")
c.execute("""CREATE TABLE ap AS SELECT *, ntile(5) OVER (PARTITION BY fuel_id, year ORDER BY r1) q1,
  CASE WHEN r2 IS NOT NULL THEN ntile(5) OVER (PARTITION BY fuel_id, year, (r2 IS NULL) ORDER BY r2) END q2 FROM annual_pos""")
c.execute("""
CREATE TABLE pairs AS
SELECT a.fuel_id, a.year y0, b.year y1, a.research_site_id, a.brand_group g0, (a.brand_identity=b.brand_identity) same_identity,
  a.r1 r1_0, b.r1 r1_1, a.r2 r2_0, b.r2 r2_1, a.q1 q1_0, b.q1 q1_1, a.q2 q2_0, b.q2 q2_1
FROM ap a JOIN ap b ON a.fuel_id=b.fuel_id AND a.research_site_id=b.research_site_id AND b.year=a.year+1""")
save("persistence_rank_correlation.csv", """
WITH r AS (SELECT *, rank() OVER (PARTITION BY fuel_id, y0, measure, subset ORDER BY v0) k0,
                     rank() OVER (PARTITION BY fuel_id, y0, measure, subset ORDER BY v1) k1
  FROM (SELECT fuel_id, y0, y1, 'r1_vs_national_week' AS measure, 'all' AS subset, r1_0 v0, r1_1 v1 FROM pairs
        UNION ALL SELECT fuel_id, y0, y1, 'r1_vs_national_week', 'same_identity', r1_0, r1_1 FROM pairs WHERE same_identity
        UNION ALL SELECT fuel_id, y0, y1, 'r2_vs_brand_week', 'all', r2_0, r2_1 FROM pairs WHERE r2_0 IS NOT NULL AND r2_1 IS NOT NULL
        UNION ALL SELECT fuel_id, y0, y1, 'r2_vs_brand_week', 'same_identity', r2_0, r2_1 FROM pairs WHERE same_identity AND r2_0 IS NOT NULL AND r2_1 IS NOT NULL))
SELECT fuel_id, y0, y1, measure, subset, count(*) sites, corr(k0, k1) spearman, corr(v0, v1) pearson
FROM r GROUP BY ALL ORDER BY measure, subset, fuel_id, y0""")
save("persistence_quintile_transitions.csv", """
WITH t AS (
  SELECT fuel_id, 'r1_vs_national_week' AS measure, coalesce(g0,'ambiguous') AS g, q1_0 q0, q1_1 qn, y1=2026 partial_2026 FROM pairs
  UNION ALL
  SELECT fuel_id, 'r2_vs_brand_week', coalesce(g0,'ambiguous'), q2_0, q2_1, y1=2026 FROM pairs WHERE q2_0 IS NOT NULL AND q2_1 IS NOT NULL),
u AS (SELECT fuel_id, measure, 'all' AS group_t, partial_2026, q0, qn FROM t
      UNION ALL SELECT fuel_id, measure, g, partial_2026, q0, qn FROM t)
SELECT fuel_id, measure, group_t, partial_2026, q0, qn q1, count(*) n,
  count(*)::DOUBLE / sum(count(*)) OVER (PARTITION BY fuel_id, measure, group_t, partial_2026, q0) share_row
FROM u GROUP BY 1,2,3,4,5,6 ORDER BY 1,2,3,4,5,6""")

# ---------- d) site-level persistent levels for maps (local only) ----------
save("site_persistent_levels.csv", """
SELECT a.fuel_id, a.research_site_id, count(*) eligible_years, avg(a.r1) persistent_r1_vs_national_week,
  avg(a.r2) persistent_r2_vs_brand_week, count(a.r2) r2_years,
  arg_max(a.brand_identity, a.year) last_brand_identity, arg_max(a.brand_group, a.year) last_brand_group,
  s.lat, s.lon, s.service_area, s.district, s.municipality
FROM annual_pos a JOIN read_csv_auto('<D088_BUILD_WORKSPACE>/data/part_B/site_attributes.csv', header=true) s USING (research_site_id)
WHERE a.year BETWEEN 2019 AND 2025 GROUP BY ALL HAVING count(*)>=2 ORDER BY 1,2""")

manifest = {"created_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(), "spec_sha256": sha(spec),
            "code_sha256": sha(V / "code/part_B_analysis.py"), "panel_sha256": sha(panel),
            "python": platform.python_version(), "duckdb": duckdb.__version__,
            "outputs": {f.name: sha(f) for f in sorted(OUT.iterdir()) if f.suffix == ".csv"}}
(OUT / "manifest_analysis.json").write_text(json.dumps(manifest, indent=2))
print("done")
