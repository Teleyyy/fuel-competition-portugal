"""Build the price-free static Euclidean pair diagnostic from the active release."""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import math
import shutil
import subprocess
import sys
from datetime import datetime, timezone
from pathlib import Path

import duckdb
import pyproj


ROOT = Path(__file__).resolve().parents[1]


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        while chunk := handle.read(1024 * 1024):
            digest.update(chunk)
    return digest.hexdigest()


def sql_string(path: Path) -> str:
    return "'" + path.as_posix().replace("'", "''") + "'"


def write_json(path: Path, value: object) -> None:
    path.write_text(json.dumps(value, indent=2, sort_keys=True) + "\n", encoding="utf-8")


def git_state() -> tuple[str, str]:
    try:
        head = subprocess.check_output(
            ["git", "-c", f"safe.directory={ROOT}", "rev-parse", "HEAD"],
            cwd=ROOT,
            text=True,
            stderr=subprocess.DEVNULL,
        ).strip()
    except subprocess.CalledProcessError:
        head = "unavailable"
    try:
        dirty = subprocess.check_output(["git", "status", "--short"], cwd=ROOT, text=True, stderr=subprocess.DEVNULL).strip()
    except subprocess.CalledProcessError:
        dirty = "unavailable"
    return head, "clean" if not dirty else "dirty; code/config hashes identify this run"


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--overwrite", action="store_true", help="Replace only this artifact's output directories.")
    parser.add_argument("--config", default="analysis/static_euclidean_pairs_v1.json", help="Repository-relative geometry contract JSON.")
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    config_path = (ROOT / args.config).resolve()
    if not config_path.is_file() or ROOT not in config_path.parents:
        raise FileNotFoundError("Geometry config must be an existing file under the repository root")
    pointer_path = ROOT / "analysis" / "ACTIVE_DATASET.json"
    config = json.loads(config_path.read_text(encoding="utf-8"))
    pointer = json.loads(pointer_path.read_text(encoding="utf-8"))
    derived_dir = ROOT / config["outputs"]["derived_directory"]
    diagnostics_dir = ROOT / config["outputs"]["diagnostics_directory"]
    for directory in (derived_dir, diagnostics_dir):
        if directory.exists() and any(directory.iterdir()):
            if not args.overwrite:
                raise RuntimeError(f"Refusing to replace existing artifact directory without --overwrite: {directory}")
            shutil.rmtree(directory)
        directory.mkdir(parents=True, exist_ok=True)

    price_panel = ROOT / pointer["prices"]
    metadata_path = ROOT / pointer["station_metadata"]
    release_manifest_path = ROOT / pointer["manifest"]
    if not all(path.is_file() for path in (price_panel, metadata_path, release_manifest_path)):
        raise FileNotFoundError("One or more active-release paths are unavailable")
    radii_km = config["radii_km"]
    maximum_distance_m = config["geometry"]["maximum_distance_km"] * 1000
    if (
        radii_km != sorted(set(radii_km))
        or not radii_km
        or radii_km[-1] != config["geometry"]["maximum_distance_km"]
        or config["geometry"]["pair_orientation"] != "ordered"
        or config["geometry"]["self_pairs"] != "excluded"
    ):
        raise ValueError("Invalid ordered, non-self radius contract")

    connection = duckdb.connect()
    connection.execute("SET threads=2")
    connection.execute("SET memory_limit='1GB'")
    active_sites = [
        row[0]
        for row in connection.execute(
            f"SELECT DISTINCT research_site_id FROM read_parquet({sql_string(price_panel)}) ORDER BY research_site_id"
        ).fetchall()
    ]
    if not active_sites:
        raise ValueError("Active panel contains no research_site_id values")
    active_site_set = set(active_sites)

    groups: dict[str, list[dict[str, str]]] = {}
    with metadata_path.open("r", encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["research_site_id"] in active_site_set:
                groups.setdefault(row["research_site_id"], []).append(row)
    missing_metadata = sorted(active_site_set - set(groups))
    if missing_metadata:
        raise ValueError(f"Active sites missing metadata: {missing_metadata[:10]}")

    transformer = pyproj.Transformer.from_crs(
        config["geometry"]["input_crs"], config["geometry"]["calculation_crs"], always_xy=True
    )
    station_rows: list[tuple[object, ...]] = []
    coordinate_qa: list[dict[str, object]] = []
    for site in active_sites:
        records = groups[site]
        coordinate_pairs = {(row["analysis_latitude"], row["analysis_longitude"]) for row in records}
        if len(coordinate_pairs) != 1:
            raise ValueError(f"Within-site analysis-coordinate disagreement at {site}: {coordinate_pairs}")
        latitude_text, longitude_text = next(iter(coordinate_pairs))
        latitude, longitude = float(latitude_text), float(longitude_text)
        if not math.isfinite(latitude) or not math.isfinite(longitude) or not (-90 <= latitude <= 90 and -180 <= longitude <= 180):
            raise ValueError(f"Invalid WGS84 coordinate at {site}: {latitude}, {longitude}")
        x_m, y_m = transformer.transform(longitude, latitude)
        if not math.isfinite(x_m) or not math.isfinite(y_m):
            raise ValueError(f"Projection failed at {site}")
        decisions = "|".join(sorted({row["coordinate_decision"] for row in records}))
        sources = "|".join(sorted({row["coordinate_source"] for row in records}))
        time_basis = "|".join(sorted({row["attribute_time_basis"] for row in records}))
        station_rows.append((site, latitude, longitude, x_m, y_m, decisions, sources, time_basis, len(records)))
        coordinate_qa.append(
            {
                "research_site_id": site,
                "metadata_source_records": len(records),
                "coordinate_pair_count": len(coordinate_pairs),
                "analysis_latitude": latitude,
                "analysis_longitude": longitude,
                "coordinate_decisions": decisions,
                "coordinate_sources": sources,
                "attribute_time_basis_values": time_basis,
                "status": "accepted_unique_analysis_coordinate",
            }
        )

    connection.execute(
        """CREATE TABLE station_index (
            research_site_id VARCHAR PRIMARY KEY,
            latitude_deg DOUBLE,
            longitude_deg DOUBLE,
            x_3763_m DOUBLE,
            y_3763_m DOUBLE,
            coordinate_decisions VARCHAR,
            coordinate_sources VARCHAR,
            attribute_time_basis_values VARCHAR,
            metadata_source_records INTEGER
        )"""
    )
    connection.executemany("INSERT INTO station_index VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)", station_rows)
    station_index_path = derived_dir / "station_index.parquet"
    connection.execute(f"COPY (SELECT * FROM station_index ORDER BY research_site_id) TO {sql_string(station_index_path)} (FORMAT PARQUET, COMPRESSION ZSTD)")

    connection.execute(
        """CREATE TABLE station_pairs AS
        WITH candidate_pairs AS (
            SELECT
                origin.research_site_id AS origin_research_site_id,
                destination.research_site_id AS destination_research_site_id,
                destination.x_3763_m - origin.x_3763_m AS dx_m,
                destination.y_3763_m - origin.y_3763_m AS dy_m
            FROM station_index AS origin
            CROSS JOIN station_index AS destination
            WHERE origin.research_site_id <> destination.research_site_id
              AND ABS(destination.x_3763_m - origin.x_3763_m) <= ?
              AND ABS(destination.y_3763_m - origin.y_3763_m) <= ?
        ), measured_pairs AS (
            SELECT *, SQRT(POWER(dx_m, 2) + POWER(dy_m, 2)) AS euclidean_distance_m
            FROM candidate_pairs
        )
        SELECT
            origin_research_site_id,
            destination_research_site_id,
            euclidean_distance_m,
            euclidean_distance_m / 1000.0 AS euclidean_distance_km,
            euclidean_distance_m = 0 AS same_coordinate_flag,
            'EPSG:3763' AS geometry_crs,
            'projected_euclidean' AS distance_metric,
            'analysis_latitude_longitude_static_proxy' AS coordinate_basis
        FROM measured_pairs
        WHERE euclidean_distance_m <= ?
        """,
        [maximum_distance_m, maximum_distance_m, maximum_distance_m],
    )
    pairs_path = derived_dir / "station_pairs_euclidean_40km.parquet"
    connection.execute(
        f"COPY (SELECT * FROM station_pairs ORDER BY origin_research_site_id, euclidean_distance_m, destination_research_site_id) TO {sql_string(pairs_path)} (FORMAT PARQUET, COMPRESSION ZSTD)"
    )

    connection.execute("CREATE TABLE radii (radius_km DOUBLE PRIMARY KEY, radius_m DOUBLE)")
    connection.executemany("INSERT INTO radii VALUES (?, ?)", [(radius, radius * 1000) for radius in radii_km])
    connection.execute(
        """CREATE TABLE radius_neighbor_counts AS
        SELECT
            sites.research_site_id,
            radii.radius_km,
            COUNT(pairs.destination_research_site_id)::INTEGER AS neighbor_count,
            COUNT(pairs.destination_research_site_id) > 0 AS has_neighbor,
            MIN(pairs.euclidean_distance_km) AS nearest_neighbor_km
        FROM station_index AS sites
        CROSS JOIN radii
        LEFT JOIN station_pairs AS pairs
            ON sites.research_site_id = pairs.origin_research_site_id
            AND pairs.euclidean_distance_m <= radii.radius_m
        GROUP BY sites.research_site_id, radii.radius_km
        """
    )
    neighbor_counts_path = derived_dir / "radius_neighbor_counts.parquet"
    connection.execute(
        f"COPY (SELECT * FROM radius_neighbor_counts ORDER BY research_site_id, radius_km) TO {sql_string(neighbor_counts_path)} (FORMAT PARQUET, COMPRESSION ZSTD)"
    )
    summary_rows = connection.execute(
        """SELECT
            radius_km,
            COUNT(*) AS sites,
            SUM(neighbor_count) AS directed_links_within_radius,
            SUM(CASE WHEN neighbor_count = 0 THEN 1 ELSE 0 END) AS sites_without_neighbor,
            AVG(neighbor_count) AS mean_neighbor_count,
            MEDIAN(neighbor_count) AS median_neighbor_count,
            MIN(neighbor_count) AS min_neighbor_count,
            MAX(neighbor_count) AS max_neighbor_count
        FROM radius_neighbor_counts
        GROUP BY radius_km
        ORDER BY radius_km"""
    ).fetchall()
    radius_summary_path = diagnostics_dir / "radius_summary.csv"
    with radius_summary_path.open("w", encoding="utf-8", newline="") as handle:
        writer = csv.writer(handle)
        writer.writerow(["radius_km", "sites", "directed_links_within_radius", "sites_without_neighbor", "mean_neighbor_count", "median_neighbor_count", "min_neighbor_count", "max_neighbor_count"])
        writer.writerows(summary_rows)
    coordinate_qa_path = diagnostics_dir / "coordinate_qa.csv"
    with coordinate_qa_path.open("w", encoding="utf-8", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(coordinate_qa[0]))
        writer.writeheader()
        writer.writerows(coordinate_qa)

    scalar = lambda statement, values=None: connection.execute(statement, values or []).fetchone()[0]
    pair_count = scalar("SELECT COUNT(*) FROM station_pairs")
    checks = {
        "status": "PASS",
        "price_fields_used": False,
        "active_site_count": len(active_sites),
        "station_index_unique_key": scalar("SELECT COUNT(*) = COUNT(DISTINCT research_site_id) FROM station_index"),
        "station_index_matches_active_population": scalar("SELECT COUNT(*) FROM station_index") == len(active_sites),
        "all_coordinates_finite": scalar("SELECT COUNT(*) FROM station_index WHERE NOT ISFINITE(latitude_deg) OR NOT ISFINITE(longitude_deg) OR NOT ISFINITE(x_3763_m) OR NOT ISFINITE(y_3763_m)") == 0,
        "self_pairs": scalar("SELECT COUNT(*) FROM station_pairs WHERE origin_research_site_id = destination_research_site_id"),
        "negative_distances": scalar("SELECT COUNT(*) FROM station_pairs WHERE euclidean_distance_m < 0 OR NOT ISFINITE(euclidean_distance_m)"),
        "pairs_over_maximum_distance": scalar("SELECT COUNT(*) FROM station_pairs WHERE euclidean_distance_m > ?", [maximum_distance_m]),
        # Ordered (origin, destination) keys are unique (checked below), so an equality-only LEFT JOIN
        # plus a post-join distance test is equivalent to the former ANTI JOIN with a residual ABS()
        # predicate, which DuckDB evaluated without a hash join (about 2.5 h for v1; > 1,200 s host limit).
        "pair_key_duplicates": scalar(
            """SELECT COUNT(*) - COUNT(DISTINCT (origin_research_site_id, destination_research_site_id)) FROM station_pairs"""
        ),
        "reciprocal_pairs_missing": scalar(
            """SELECT COUNT(*) FROM station_pairs AS a LEFT JOIN station_pairs AS b
            ON a.origin_research_site_id = b.destination_research_site_id
            AND a.destination_research_site_id = b.origin_research_site_id
            WHERE b.origin_research_site_id IS NULL
               OR ABS(a.euclidean_distance_m - b.euclidean_distance_m) >= 0.000001"""
        ),
        "radius_rows": scalar("SELECT COUNT(*) FROM radius_neighbor_counts"),
        "expected_radius_rows": len(active_sites) * len(radii_km),
        "nonmonotone_radius_count_rows": scalar(
            """SELECT COUNT(*) FROM (
                SELECT research_site_id, neighbor_count,
                    LAG(neighbor_count) OVER (PARTITION BY research_site_id ORDER BY radius_km) AS previous_count
                FROM radius_neighbor_counts
            ) WHERE neighbor_count < previous_count"""
        ),
    }
    failed_zero_checks = ["self_pairs", "negative_distances", "pairs_over_maximum_distance", "pair_key_duplicates", "reciprocal_pairs_missing", "nonmonotone_radius_count_rows"]
    if any(checks[key] != 0 for key in failed_zero_checks) or not all(checks[key] for key in ["station_index_unique_key", "station_index_matches_active_population", "all_coordinates_finite"]) or checks["radius_rows"] != checks["expected_radius_rows"]:
        raise AssertionError(checks)
    write_json(diagnostics_dir / "checks.json", checks)

    requirements_path = ROOT / "requirements-static-euclidean.txt"
    inputs = {
        "active_pointer": {"path": str(pointer_path.relative_to(ROOT)), "sha256": sha256_file(pointer_path)},
        "release_manifest": {"path": str(release_manifest_path.relative_to(ROOT)), "sha256": sha256_file(release_manifest_path)},
        "price_panel_key_source": {"path": str(price_panel.relative_to(ROOT)), "sha256": sha256_file(price_panel), "columns_read": ["research_site_id"]},
        "station_metadata": {"path": str(metadata_path.relative_to(ROOT)), "sha256": sha256_file(metadata_path)},
    }
    head, worktree = git_state()
    output_paths = [station_index_path, pairs_path, neighbor_counts_path, radius_summary_path, coordinate_qa_path, diagnostics_dir / "checks.json"]
    manifest = {
        "artifact_id": config["artifact_id"],
        "created_utc": datetime.now(timezone.utc).isoformat(),
        "status": config["status"],
        "authority": config["authority"],
        "scope": config["scope"],
        "inputs": inputs,
        "config_path": str(config_path.relative_to(ROOT)),
        "config_sha256": sha256_file(config_path),
        "code_path": str(Path(__file__).relative_to(ROOT)),
        "code_sha256": sha256_file(Path(__file__)),
        "environment": {
            "local_venv": ".venv",
            "requirements_path": str(requirements_path.relative_to(ROOT)),
            "requirements_sha256": sha256_file(requirements_path),
            "interpreter": sys.executable,
        },
        "python": sys.version,
        "duckdb": duckdb.__version__,
        "pyproj": pyproj.__version__,
        "proj": pyproj.proj_version_str,
        "git_head": head,
        "working_tree": worktree,
        "geometry": config["geometry"],
        "radii_km": radii_km,
        "population": {**config["population"], "active_site_count": len(active_sites)},
        "pair_count_within_maximum_distance": pair_count,
        "coordinate_qa": {"missing_active_metadata": len(missing_metadata), "accepted_sites": len(coordinate_qa)},
        "not_run": ["price values", "price regressions", "routing", "settlement classification", "economic competitor eligibility", "causal analysis"],
        "limitations": config["limitations"],
        "outputs": [{"path": str(path.relative_to(ROOT)), "sha256": sha256_file(path), "byte_size": path.stat().st_size} for path in output_paths],
    }
    write_json(diagnostics_dir / "manifest.json", manifest)
    connection.close()


if __name__ == "__main__":
    main()
