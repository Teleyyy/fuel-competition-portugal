"""Extract native OSM tags from the frozen Portugal snapshot; no label inference."""
import csv
import hashlib
import importlib.metadata
import json
import sqlite3
import sys
from collections import Counter
from pathlib import Path

import osmium

ROOT = Path(__file__).resolve().parents[1]
BASE = ROOT / "data/external/osm_20261028"
PBF = BASE / "portugal-261028.osm.pbf"
OUT = BASE / "derived"
ROAD = "highway ref int_ref name official_name oneway motorroad expressway dual_carriageway toll toll:hgv operator access motor_vehicle maxspeed lanes junction layer bridge tunnel".split()
POI = "highway amenity name brand operator access ref".split()
KEEP = {"motorway", "motorway_link", "trunk", "trunk_link", "primary", "primary_link"}
ROAD_CSV = OUT / "osm_road_tags_20261028.csv"
POI_CSV = OUT / "osm_services_fuel_20261028.csv"

def digest(p):
    with p.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()

def poi(tags):
    return tags.get("highway") in {"services", "rest_area"} or tags.get("amenity") == "fuel"

class Extract:
    def __init__(self, road, objects):
        self.way_pois = []
        self.road, self.objects = road, objects
        self.ids = set()
        self.counts = Counter()

    def node(self, n):
        if poi(n.tags):
            self.emit("node", n, [n.location] if n.location.valid() else [])

    def way(self, w):
        if w.tags.get("highway") in KEEP:
            self.road.writerow([w.id, *(w.tags.get(k, "") for k in ROAD)])
            self.ids.add(w.id)
            self.counts["road:" + w.tags["highway"]] += 1
        if poi(w.tags):
            refs = [n.ref for n in w.nodes]
            if len(refs) > 1 and refs[0] == refs[-1]:
                refs.pop()
            self.way_pois.append((w.id, [w.tags.get(k, "") for k in POI], refs))

    def finish(self):
        needed = {i for _, _, refs in self.way_pois for i in refs}
        locations = {}
        source = str(PBF)
        tags = osmium.filter.TagFilter(("highway", "services"), ("highway", "rest_area"), ("amenity", "fuel"))
        for n in osmium.FileProcessor(source, osmium.osm.NODE).with_filter(tags):
            self.node(n)
        print("POI nodes:", self.counts["node"], "vertices required:", len(needed), flush=True)
        for n in osmium.FileProcessor(source, osmium.osm.NODE).with_filter(osmium.filter.IdFilter(needed)):
            if n.location.valid():
                locations[n.id] = (n.location.lat, n.location.lon)
        for i, tags, refs in self.way_pois:
            points = [locations[k] for k in refs if k in locations]
            if len(points) != len(refs):
                self.counts["way:missing_node_locations"] += 1
            if not points:
                self.counts["way:no_coordinates"] += 1
            self.counts["way"] += 1
            xy = [round(sum(vals) / len(points), 8) for vals in zip(*points)] if points else ["", ""]
            self.objects.writerow(["way", i, *tags, *xy])

    def emit(self, kind, obj, locations):
        self.counts[kind] += 1
        xy = [round(sum(getattr(p, a) for p in locations) / len(locations), 8)
              for a in ("lat", "lon")] if locations else ["", ""]
        if not locations:
            self.counts[kind + ":no_coordinates"] += 1
        self.objects.writerow([kind, obj.id, *(obj.tags.get(k, "") for k in POI), *xy])

def main():
    OUT.mkdir(parents=True, exist_ok=True)
    with ROAD_CSV.open("w", newline="", encoding="utf-8") as rf, POI_CSV.open("w", newline="", encoding="utf-8") as pf:
        road, objects = csv.writer(rf), csv.writer(pf)
        road.writerow(["osm_way_id", *(k.replace(":", "_") for k in ROAD)])
        objects.writerow(["osm_type", "osm_id", *POI, "lat", "lon"])
        h = Extract(road, objects)
        filt = osmium.filter.TagFilter(*[("highway", k) for k in sorted(KEEP | {"services", "rest_area"})], ("amenity", "fuel"))
        for way in osmium.FileProcessor(str(PBF), osmium.osm.WAY).with_filter(filt):
            h.way(way)
        print("Road pass:", len(h.ids), flush=True)
        h.finish()
        print("Node pass complete", flush=True)
    gpkg = BASE / "portugal.gpkg"
    with sqlite3.connect(gpkg.as_uri() + "?mode=ro", uri=True) as db:
        reference = {int(x[0]) for x in db.execute(
            "SELECT DISTINCT osm_id FROM gis_osm_roads_free WHERE fclass IN ('motorway','trunk')")}
    matched = len(reference & h.ids)
    manifest = {
        "command": "python python/extract_osm_pbf_tags.py",
        "python": sys.version, "osmium": importlib.metadata.version("osmium"),
        "inputs_sha256": {p.name: digest(p) for p in (PBF, gpkg)},
        "script_sha256": digest(Path(__file__)),
        "outputs_sha256": {p.name: digest(p) for p in (ROAD_CSV, POI_CSV)},
        "road_rows": len(h.ids), "poi_rows": h.counts["node"] + h.counts["way"],
        "counts": dict(h.counts), "join": {"distinct_reference_ids": len(reference),
        "matched": matched, "coverage": matched / len(reference),
        "missing_ids": sorted(reference - h.ids)},
        "coordinates": "WGS84 lat/lon; way = arithmetic mean of available vertices excluding repeated closing vertex, not an area centroid; relations excluded by scope",
        "empty_tag": "Absent in PBF; not a negative observation"
    }
    (OUT / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(manifest, indent=2))
    if matched / len(reference) < .99:
        raise SystemExit("Join coverage below 99%")

if __name__ == "__main__":
    main()
